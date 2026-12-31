//! The bytecode dispatch machine, eucalypt's execution engine.
//!
//! This holds `BytecodeMachine`: a dispatch loop over the opcode stream,
//! either pre-decoded (`step_predecoded`, the default) or read byte by byte
//! (`step`), the `IntrinsicMachine` implementation through which intrinsics
//! read and build values, and the re-entrant evaluation they use to force
//! one.

use std::cmp::Ordering;
use std::num::NonZeroUsize;

use indexmap::IndexSet;
use lru::LruCache;
use regex::Regex;
use serde_json::Number;
use smallvec::SmallVec;

use crate::common::sourcemap::Smid;
use crate::eval::emit::{Emitter, NullEmitter};
use crate::eval::error::{ExecutionError, NOT_VALUE_FUNCTION_APPLICATION};
use crate::eval::intrinsics::IntrinsicIndex;
use crate::eval::machine::crash;
use crate::eval::machine::cx::Root;
use crate::eval::machine::interrupt::interrupted;
use crate::eval::machine::intrinsic::{
    AbiClosure, IntrinsicMachine, Omission, Place, StgIntrinsic,
};
use crate::eval::machine::metrics::{Clock, Metrics, ThreadOccupation};
use crate::eval::memory::alloc::ScopedAllocator;
use crate::eval::memory::array::Array;
use crate::eval::memory::collect::{
    collect as gc_collect, CollectorHeapView, CollectorScope, GcScannable, ScanPtr,
};
use crate::eval::memory::heap::{Heap, HeapStats};
use crate::eval::memory::infotable::{InfoTable, InfoTagged};
use crate::eval::memory::mutator::MutatorHeapView;
use crate::eval::memory::string::HeapString;
use crate::eval::memory::symbol::{SymbolId, SymbolPool};
use crate::eval::memory::syntax::{Native, Ref, RefPtr};
use crate::eval::stg::render_to_string::OwnedCaptureEmitter;
use crate::eval::stg::support::{machine_return_str, native_type};
use crate::eval::stg::tags::{DataConstructor, Tag};

use super::closure::{scan_native, update_native};
use super::program::{read_u16, read_u32, read_u8};
use super::{
    decode_program, BcClosure, BcContinuation, BcEnvBuilder, BcEnvFrame, BcValue, BytecodeProgram,
    CodeRef, DecodedProgram, GlobalForm, Op, Profiler, FOLDED_STACK_DEPTH, FORM_LAMBDA, FORM_THUNK,
    NO_BRANCH, REF_G, REF_L, REF_V,
};

/// Inline-capacity buffers for per-instruction operand decoding. On nearly
/// every reduction step the hot dispatch loop reads a short argument list
/// (the atom offsets of an App/Cons/Bif, and — for a `Bif` — the decoded arg
/// refs it defers); backing these with `SmallVec` keeps the common
/// small-arity case entirely on the stack, eliminating the system-heap
/// `malloc`/`free` churn a fresh `Vec` per step would incur. Application and
/// intrinsic arities are naturally small, so the inline capacity of 8 is
/// never exceeded on the hot path (a larger list would simply spill to the
/// heap, exactly as a `Vec` does). Operand lists whose length is unbounded
/// by arity — the densified branch table of a `Case` (up to the full
/// data-constructor tag range) and a let/letrec binding-header list — avoid the
/// system heap differently: the branch table and a non-recursive `Let`'s
/// headers are decoded straight into their final GC `Array` (see `Op::Case`,
/// `Op::Let`); a recursive `LetRec`, which must fill its array in a second pass
/// over the frame, buffers its headers in an inline `FormHeaders` `SmallVec`
/// (decoded once, spilling to the heap only for an unusually large group).
type ArgOffsets = SmallVec<[CodeRef; 8]>;
type ArgRefs = SmallVec<[DecodedRef; 8]>;
/// Inline buffer for a `LetRec`'s form headers. Recursive bindings must be
/// closed over the frame *after* it is allocated, so — unlike `Op::Let`, which
/// reads each header straight into the managed array in one pass — `Op::LetRec`
/// buffers the headers to fill the array in a second pass. Decoding once into
/// an inline `SmallVec` keeps the common small-arity case off the system heap
/// (no per-`LETREC` `malloc`) without re-decoding the byte stream (eu-cj1h.3).
type FormHeaders = SmallVec<[FormHeader; 8]>;

/// A decoded inline `Ref` operand from the byte stream.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DecodedRef {
    /// Local (de Bruijn) index into the environment.
    Local(u32),
    /// Global slot index.
    Global(u32),
    /// Index into the prepared constant pool.
    Value(u32),
}

/// Read an inline ref (tag byte + `u32` payload) at `*pc`, advancing it.
#[inline]
pub fn read_ref(code: &[u8], pc: &mut usize) -> Result<DecodedRef, ExecutionError> {
    let tag = read_u8(code, pc);
    let payload = read_u32(code, pc);
    match tag {
        REF_L => Ok(DecodedRef::Local(payload)),
        REF_G => Ok(DecodedRef::Global(payload)),
        REF_V => Ok(DecodedRef::Value(payload)),
        other => Err(ExecutionError::Panic(
            Default::default(),
            format!("bytecode: invalid ref tag {other:#x}"),
        )),
    }
}

/// The error for a local reference past the end of its environment.
///
/// Callers build it lazily (`ok_or_else`) so that the successful read on
/// the hot path neither constructs nor drops an `ExecutionError` (eu-esr0r);
/// `#[cold]` keeps it out of line.
#[cold]
fn bad_environment_index(i: usize) -> ExecutionError {
    ExecutionError::BadEnvironmentIndex(i)
}

/// The error for a global reference past the end of the globals frame;
/// see [`bad_environment_index`].
#[cold]
fn bad_global_index(i: usize) -> ExecutionError {
    ExecutionError::BadGlobalIndex(i)
}

/// Resolve a decoded ref to a runtime value.
///
/// - `Local(i)` → the closure's environment slot `i`.
/// - `Global(i)` → the globals frame slot `i`.
/// - `Value(k)` → the prepared constant `k` (always a native), as a
///   `BcValue::Native`.
///
/// `constants` is the prepared pool (`BytecodeProgram::prepare_constants`),
/// whose entries are all `Ref::V(Native)`.
pub fn resolve_ref(
    view: MutatorHeapView<'_>,
    constants: &[Ref],
    env: RefPtr<BcEnvFrame>,
    globals: RefPtr<BcEnvFrame>,
    dref: DecodedRef,
) -> Result<BcValue, ExecutionError> {
    match dref {
        DecodedRef::Local(i) => view
            .scoped(env)
            .get(&view, i as usize)
            .ok_or_else(|| bad_environment_index(i as usize)),
        DecodedRef::Global(i) => view
            .scoped(globals)
            .get(&view, i as usize)
            .ok_or_else(|| bad_global_index(i as usize)),
        DecodedRef::Value(k) => match constants.get(k as usize) {
            Some(Ref::V(native)) => Ok(BcValue::Native(native.clone())),
            _ => Err(ExecutionError::Panic(
                Default::default(),
                format!("bytecode: constant {k} missing or not a native"),
            )),
        },
    }
}

/// Describe a non-native closure for a "not a value" error: the head
/// opcode names the shape, and a `Cons` opcode's tag distinguishes the data
/// constructors (a boolean, a list, a block, …). `pc` must sit just past the
/// opcode byte; for a `Cons` the tag byte that follows is read here. The
/// returned string is the `context` passed to `format_not_value` (error.rs).
fn not_value_description(op: Option<Op>, code: &[u8], pc: &mut usize) -> &'static str {
    match op {
        Some(Op::Cons) => match DataConstructor::try_from(read_u8(code, pc)) {
            Ok(DataConstructor::BoolTrue) => "a boolean (true)",
            Ok(DataConstructor::BoolFalse) => "a boolean (false)",
            Ok(DataConstructor::ListCons) | Ok(DataConstructor::ListNil) => "a list",
            Ok(DataConstructor::Block) => "a block",
            Ok(DataConstructor::BoxedTypeData) => "type data",
            _ => "a data constructor",
        },
        Some(Op::App) | Some(Op::DirectApp) => NOT_VALUE_FUNCTION_APPLICATION,
        Some(Op::Bif) => "an intrinsic function call",
        Some(Op::Case) => "a case expression",
        Some(Op::Let) | Some(Op::LetRec) => "a let binding",
        Some(Op::Meta) | Some(Op::DeMeta) => "a metadata expression",
        Some(Op::Seq) => "a strict evaluation",
        Some(Op::LookupLit) => "a lookup expression",
        Some(Op::BlackHole) => "an uninitialised value (possible cycle)",
        Some(Op::Ann) => "an annotated expression",
        Some(Op::FusedPrimop) => "a fused primop dispatch",
        // `Atom` is followed transparently by the caller, so it should not
        // reach here; treat any residual/unknown opcode as a bare atom.
        Some(Op::Atom) | None => "an atom",
    }
}

/// Read an arg-offset list (`u8` count then that many `u32` offsets), as
/// emitted for App/DirectApp/Cons/Bif operands.
pub fn read_arg_offsets(code: &[u8], pc: &mut usize) -> ArgOffsets {
    let n = read_u8(code, pc) as usize;
    (0..n).map(|_| read_u32(code, pc)).collect()
}

/// A decoded lambda-form header (Let/LetRec binding, or a global form).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FormHeader {
    /// Form kind (`FORM_*`), with the `FORM_CLOSED` bit stripped into `closed`.
    pub kind: u8,
    /// The binding is closed: close it over a slotless annotation spine
    /// (eu-oaz72.175).
    pub closed: bool,
    pub arity: u8,
    pub smid: Smid,
    pub body: CodeRef,
}

/// Read a lambda-form header (`kind`, `arity`, `smid`, `body` offset).
pub fn read_form_header(code: &[u8], pc: &mut usize) -> FormHeader {
    let kind_byte = read_u8(code, pc);
    let kind = kind_byte & !super::FORM_CLOSED;
    let closed = kind_byte & super::FORM_CLOSED != 0;
    let arity = read_u8(code, pc);
    let smid = Smid::from(read_u32(code, pc));
    let body = read_u32(code, pc);
    FormHeader {
        kind,
        closed,
        arity,
        smid,
        body,
    }
}

/// Read a densified branch table (`min_tag`, `len`, then `len` `u32`
/// entries, `NO_BRANCH` → `None`). `pc` must sit at the `min_tag` byte
/// (i.e. after the Case scrutinee offset).
pub fn read_branch_table(code: &[u8], pc: &mut usize) -> (Tag, Vec<Option<CodeRef>>) {
    let min_tag = read_u8(code, pc);
    let len = read_u8(code, pc) as usize;
    let entries = (0..len)
        .map(|_| {
            let e = read_u32(code, pc);
            if e == NO_BRANCH {
                None
            } else {
                Some(e)
            }
        })
        .collect();
    (min_tag, entries)
}

/// A single active BIF dispatch: the env the intrinsic's `Ref::L` operands
/// index into, plus its resolved argument refs. Held on the [`BcMachineState`]
/// `bif_frames` stack — and therefore scanned as GC roots — so that a
/// collection triggered mid-`execute` (an intrinsic force → `run_to_whnf` →
/// `gc_collect`) forwards the env frame and any `Ref::V` heap-backed constant
/// the still-running intrinsic dereferences afterwards (eu-zryh). Re-entrant:
/// one frame per nested dispatch, innermost on top.
pub struct BifFrame {
    /// The dispatching Bif closure's env frame.
    pub env: RefPtr<BcEnvFrame>,
    /// The intrinsic's resolved argument refs; `Ref::V` constants carry heap
    /// string/set/vec pointers the collector must forward across a force.
    ///
    /// This is a `Vec<Ref>` (not an inline `SmallVec`) *deliberately*: the
    /// dispatch tail captures a raw `*const [Ref]` into this buffer and holds
    /// it across `execute`, during which a nested BIF dispatch may push another
    /// `BifFrame` and reallocate the `bif_frames` `Vec` — moving this struct.
    /// A `Vec`'s backing buffer lives on the system heap independent of the
    /// struct, so the raw slice stays valid; inline storage would move with the
    /// struct and dangle. The per-dispatch `malloc`/`free` this would otherwise
    /// incur is avoided by recycling buffers through `BcMachineState`'s
    /// `bif_arg_pool` (eu-cj1h.3).
    pub args: Vec<Ref>,
}

/// The bytecode machine's runtime state (its GC roots point in from here).
///
/// The current value, the continuation stack, and the two environment
/// roots range over `BcValue`; the constant pool holds prepared native
/// values (`Ref::V`). The heap / intrinsics / emitter / metrics are held
/// alongside.
pub struct BcMachineState {
    /// The value currently being evaluated or returned.
    pub current: BcValue,
    /// Continuation stack (off-heap `Vec`, scanned as GC roots).
    pub stack: Vec<BcContinuation>,
    /// Globals frame (intrinsic wrappers then prelude bindings).
    pub globals: RefPtr<BcEnvFrame>,
    /// The empty root environment.
    pub root_env: RefPtr<BcEnvFrame>,
    /// Prepared constant pool (all `Ref::V(Native)`), a GC root set.
    pub constants: Vec<Ref>,
    /// Termination flag.
    pub terminated: bool,
    /// Annotation to stamp on allocations / attach to errors.
    ///
    /// This is a **scope-accurate** register: it tracks the source location of
    /// the code currently being evaluated. `Op::Ann` and closure entry set it;
    /// popping a `SeqBind`/`ApplyTo` continuation, and resuming a case
    /// continuation (`Branch`/`BranchPredecoded`, `FusedPrimopLeft`/`Right`)
    /// into a branch body, fallback, next operand or fused intrinsic, restores
    /// the annotation that was live where that continuation was pushed. A
    /// value scrutinised by a `case` therefore no longer leaks the location
    /// of whatever annotated code computed it into the code that continues —
    /// an intrinsic forcing its arguments reports its own call site
    /// (eu-oaz72.63). The restore applies *including* when the annotation is
    /// `Smid::default()`, which is what a synthetic (library-generated) frame
    /// such as the render loop's per-item `force` carries. Restoring the
    /// default is essential: without it a valid annotation established while
    /// rendering one top-level binding survives into the next one and every
    /// later continuation is stamped with it (eu-og3u6).
    ///
    /// It is therefore frequently invalid, and is *not* a good last-resort
    /// location for an error raised in synthetic code — see
    /// [`BcMachineState::last_annotation`] for that.
    pub annotation: Smid,
    /// The most recent **valid** value [`BcMachineState::annotation`] has held:
    /// "where in the source were we last, before ending up in unannotated
    /// code?". Unlike `annotation` it is monotone in execution time — it is
    /// never restored to an older value and never cleared.
    ///
    /// A BIF can raise from a synthetic context where `annotation` is
    /// legitimately `Smid::default()` (e.g. an intrinsic's deferred argument
    /// check, reached after the enclosing `force` has completed — the eu-0lvf
    /// case). The error then carries no location of its own and the
    /// continuation stack has no user frame either. `attach_trace` carries
    /// this register on `ExecutionError::Traced` alongside the two traces —
    /// as a separate element, *not* as a trace frame, since it is not a
    /// pending call — and `to_diagnostic` consults it only once the error's
    /// own Smid and both traces have failed to yield a user-file location.
    pub last_annotation: Smid,
    /// The most recent [`BcMachineState::last_annotation`] that lies in a
    /// user-authored file, per [`BcMachineState::user_locations`]
    /// (eu-oaz72.202). This, not `last_annotation`, is the error-reporting
    /// fallback.
    ///
    /// In blob mode the two agree for prelude code, which carries
    /// `Smid::global_slot` identities that `last_annotation` already skips.
    /// In source-prelude mode prelude code carries real prelude locations,
    /// so `last_annotation` ends on (say) `io.shell`'s body — a location
    /// diagnostics rightly refuse as a primary label — and the user call
    /// site was lost in that mode alone. Filtering by file gives both modes
    /// the same fallback. `last_annotation` is kept as is for the
    /// profiler, which wants library locations too.
    pub last_user_annotation: Smid,
    /// The user-file annotation tracked for operand blame (eu-5qt7x): written
    /// with [`BcMachineState::last_user_annotation`], but suspended and
    /// restored across a WHNF sub-run with the stack, whereas
    /// `last_user_annotation` is monotone. Whether it is still live is told
    /// by [`BcMachineState::user_annotation_depth`] and
    /// [`BcMachineState::user_annotation_floor`].
    pub live_user_annotation: Smid,
    /// The continuation-stack depth at which
    /// [`BcMachineState::live_user_annotation`] was last written (eu-5qt7x).
    pub user_annotation_depth: usize,
    /// The lowest continuation-stack depth since
    /// [`BcMachineState::live_user_annotation`] was last written: the depth
    /// at the write, lowered by every pop below it (eu-5qt7x).
    ///
    /// When an error is raised with the stack at exactly
    /// [`BcMachineState::user_annotation_depth`] and this still equal to it,
    /// the code that wrote the annotation is the code raising: it has not
    /// returned to any frame that was pending at the write, and no frame it
    /// pushed since is pending either. The annotation is then nearer the
    /// failure than every frame on the stack. That is the case of a failing
    /// call that is an operand: `nth(5, xs) + 1` pushes the operator's
    /// frame, then enters the operand and annotates the call, which pushes no
    /// frame of its own. Once that code returns, or fails beneath a frame it
    /// pushed (a callee's own continuation), the annotation is not where the
    /// failure is. See [`BcMachineState::inner_user_annotation`].
    pub user_annotation_floor: usize,
    /// Bitset of Smid indices that lie in user-authored files (see
    /// `SourceMap::user_location_mask`). Empty when the driver supplied
    /// none, in which case [`BcMachineState::fallback_annotation`] uses
    /// `last_annotation` unfiltered.
    pub user_locations: Box<[u64]>,
    /// Deferred BIF intrinsic index (set by the `Bif` arm, run in `step`).
    pub pending_bif: Option<IntrinsicIndex>,
    /// The deferred BIF's decoded argument refs (spec §6.3): captured by the
    /// `Bif` arm and read by the deferred dispatch (there is no live node to
    /// re-read).
    pub pending_bif_args: ArgRefs,
    /// Set by a `CaptureEnd` continuation to signal `step` to finish an
    /// emitter capture.
    pub capture_end_pending: bool,
    /// Requested capture format (set by `start_capture`); the machine loop
    /// reads it to push a capture emitter.
    pub pending_capture_start: Option<String>,
    /// Set (with `terminated`) when an IO constructor reaches the top with
    /// nothing to consume it — the io-run driver inspects `current`.
    pub yielded_io: bool,
    /// Offset of the shared `OP_BLACKHOLE` node (`BytecodeProgram::blackhole`),
    /// used to overwrite a thunk's slot while forcing it.
    pub blackhole: CodeRef,
    /// Closures/values stashed live across a nested `evaluate_to_whnf`
    /// sub-evaluation (and the io-run driver), kept as GC roots.
    pub stash: Vec<BcValue>,
    /// The slots of the `Rooted` built-ins that are running, innermost last
    /// (`machine/cx.rs`).
    pub roots: Vec<Root>,
    /// Continuation stacks suspended during nested `evaluate_to_whnf` calls;
    /// their heap pointers must stay live for the sub-evaluation.
    pub suspended_stacks: Vec<Vec<BcContinuation>>,
    /// The caller's [`BcMachineState::live_user_annotation`],
    /// [`BcMachineState::user_annotation_depth`] and
    /// [`BcMachineState::user_annotation_floor`], suspended with its stack in
    /// [`BcMachineState::suspended_stacks`] and restored with it, so a WHNF
    /// sub-run neither discards the caller's live annotation nor leaves its
    /// own record over the caller's stack (eu-5qt7x).
    pub suspended_annotation_marks: Vec<(Smid, usize, usize)>,
    /// Active BIF dispatch frames (env + resolved arg refs), kept as GC roots
    /// so a collection triggered by an intrinsic force forwards the pointers
    /// the in-flight intrinsic still dereferences (eu-zryh). See [`BifFrame`].
    pub bif_frames: Vec<BifFrame>,
    /// Free-list of recycled `BifFrame::args` buffers. Each BIF dispatch draws
    /// a `Vec<Ref>` from here (or allocates one on a cold miss) and returns it,
    /// cleared, when the frame is popped — eliminating per-dispatch system-heap
    /// `malloc`/`free` after warmup while keeping the args buffer address-stable
    /// (see [`BifFrame::args`]). Pooled buffers are always empty, so they hold
    /// no live `Ref`s and need no GC scanning (eu-cj1h.3).
    pub bif_arg_pool: Vec<Vec<Ref>>,
    /// Closures allocated by `let`/`letrec` bindings, accumulated across every
    /// execution phase (main run, io-run drives, nested `evaluate_to_whnf`).
    /// One per `let`/`letrec` binding; reported by `-S`.
    pub allocs: u64,
    /// Diagnostic messages recorded during this run (e.g. `EXPECT FAILED`
    /// from `__EXPECT`).
    pub diagnostics: Vec<String>,
    /// The fields that the output left out, in order.
    pub omissions: IndexSet<Omission>,
    /// The errors that stopped sub-evaluations, each with the frame that its
    /// failed thunks' holes are over ([`fail_updates`]). Added to only when a
    /// sub-evaluation fails, which nearly always ends the program too.
    pub failures: Vec<(RefPtr<BcEnvFrame>, ExecutionError)>,
    /// Metadata stripped by the most recent top-of-stack `Meta` return.
    /// A live heap handle, so it is scanned and pointer-updated with the other roots.
    pub stripped_meta: Option<BcValue>,
    /// Source-level profiler (`eu run --profile`, eu-oaz72.37). `None` —
    /// the default — selects the unprofiled dispatch loops, which never
    /// touch it. Holds no heap pointers, so it is not a GC root.
    pub profiler: Option<Box<Profiler>>,
}

impl BcMachineState {
    /// Create a fresh state with the given roots and constant pool. The
    /// initial `current` value is the program-root closure.
    pub fn new(
        current: BcValue,
        globals: RefPtr<BcEnvFrame>,
        root_env: RefPtr<BcEnvFrame>,
        constants: Vec<Ref>,
    ) -> Self {
        BcMachineState {
            current,
            stack: Vec::new(),
            globals,
            root_env,
            constants,
            terminated: false,
            annotation: Smid::default(),
            last_annotation: Smid::default(),
            live_user_annotation: Smid::default(),
            user_annotation_depth: 0,
            user_annotation_floor: 0,
            last_user_annotation: Smid::default(),
            user_locations: Box::default(),
            pending_bif: None,
            pending_bif_args: SmallVec::new(),
            capture_end_pending: false,
            pending_capture_start: None,
            yielded_io: false,
            blackhole: 0,
            stash: Vec::new(),
            roots: Vec::new(),
            suspended_stacks: Vec::new(),
            suspended_annotation_marks: Vec::new(),
            bif_frames: Vec::new(),
            bif_arg_pool: Vec::new(),
            allocs: 0,
            diagnostics: Vec::new(),
            omissions: IndexSet::new(),
            failures: Vec::new(),
            stripped_meta: None,
            profiler: None,
        }
    }

    /// Move the live annotation to `smid`, remembering it in
    /// [`BcMachineState::last_annotation`] when it is a real location.
    ///
    /// Every write to `annotation` goes through here so the two registers
    /// cannot drift: `annotation` follows the evaluation scope exactly
    /// (defaults included, including a `Smid::global_slot` identity when
    /// entering an unstamped prelude global), `last_annotation` keeps the
    /// most recent *source* location — gated on
    /// [`Smid::is_source_location`], not `is_valid`, so entering a prelude
    /// global does not clobber the real call site that preceded it
    /// (eu-1tkk.7.21) — for use as an error-reporting fallback.
    #[inline]
    pub fn set_annotation(&mut self, smid: Smid) {
        self.annotation = smid;
        if smid.is_source_location() {
            self.last_annotation = smid;
            if self.is_user_location(smid) {
                self.last_user_annotation = smid;
                self.live_user_annotation = smid;
                self.user_annotation_depth = self.stack.len();
                self.user_annotation_floor = self.stack.len();
            }
        }
    }

    /// Pop the innermost continuation, lowering
    /// [`BcMachineState::user_annotation_floor`] when the stack drops below
    /// it. Every pop of the live stack goes through here.
    #[inline]
    fn pop_continuation(&mut self) -> Option<BcContinuation> {
        let cont = self.stack.pop();
        let depth = self.stack.len();
        if depth < self.user_annotation_floor {
            self.user_annotation_floor = depth;
        }
        cont
    }

    /// The live user-file annotation, when the code that wrote it is the code
    /// raising beneath a pending user frame (see
    /// [`BcMachineState::user_annotation_floor`]); `Smid::default()`
    /// otherwise, including when no user frame is pending or no user mask
    /// was supplied (eu-5qt7x).
    ///
    /// Such an annotation marks code entered *after* every pending frame was
    /// pushed and not yet returned from — typically a call that is an
    /// operand, which annotates its call site but pushes no frame. It is
    /// therefore nearer the failure than any pending frame, and
    /// `to_diagnostic` prefers it to the stack trace's innermost user frame.
    pub fn inner_user_annotation(&self, view: MutatorHeapView<'_>) -> Smid {
        let depth = self.user_annotation_depth;
        let live = self.stack.len() == depth && self.user_annotation_floor == depth;
        let user_frame_pending = self
            .stack
            .iter()
            .any(|cont| self.is_user_location(Self::frame_smid(cont, view)));
        if live
            && user_frame_pending
            && !self.user_locations.is_empty()
            && self.live_user_annotation.is_valid()
        {
            self.live_user_annotation
        } else {
            Smid::default()
        }
    }

    /// Whether `smid` is marked in [`BcMachineState::user_locations`].
    #[inline]
    fn is_user_location(&self, smid: Smid) -> bool {
        smid.get().is_some_and(|i| {
            self.user_locations
                .get(i / 64)
                .is_some_and(|w| (w >> (i % 64)) & 1 == 1)
        })
    }

    /// The last-known location to fall back on when an error carries none
    /// of its own: the last user-file location when a mask was supplied,
    /// else `last_annotation` (eu-oaz72.202).
    pub fn fallback_annotation(&self) -> Smid {
        if self.user_locations.is_empty() {
            self.last_annotation
        } else {
            self.last_user_annotation
        }
    }

    /// Collect the annotation trace of the environment chain currently in
    /// scope, for error diagnostics: the environment of the closure being
    /// evaluated. The current value is that closure while an op or BIF is executing; a
    /// native `current` has no environment and yields an empty trace.
    pub fn env_trace(&self, view: MutatorHeapView<'_>) -> Vec<Smid> {
        match self.current.as_closure() {
            Some(c) => view.scoped(c.env()).annotation_trace(&view),
            None => Vec::new(),
        }
    }

    /// Collect the annotation trace of the continuation stack (innermost first,
    /// de-duplicating adjacent repeats), for error diagnostics. The
    /// case/apply/seq/lookup continuations carry a source annotation directly;
    /// `Update` now also carries the annotation live at the point the thunk was
    /// forced (the user's call site), preferred over its captured environment's
    /// stamped-at-creation (definition-site) annotation — the latter is used
    /// only as a fallback when the force-site annotation is invalid
    /// (eu-1tkk.7.18). `DeMeta` carries its push-time annotation
    /// (eu-oaz72.122), but only to restore the live annotation when it resumes;
    /// its trace frame still borrows its environment's, so traces are unchanged
    /// by that fix.
    pub fn stack_trace(&self, view: MutatorHeapView<'_>) -> Vec<Smid> {
        self.stack_trace_capped(view, usize::MAX)
    }

    /// [`Self::stack_trace`], stopping once `cap` frames are collected (the
    /// innermost `cap`), so a profiler sample on a deep stack stays cheap.
    pub fn stack_trace_capped(&self, view: MutatorHeapView<'_>, cap: usize) -> Vec<Smid> {
        Self::continuation_trace(self.stack.iter().rev(), view, cap)
    }

    /// The `--profile` folded-stack trace (eu-oaz72.37): the live stack,
    /// then the stacks suspended under each enclosing force sub-run, so a
    /// sample taken while an intrinsic forces a thunk keeps its callers.
    /// Innermost first, at most `cap` frames.
    pub fn profile_trace(&self, view: MutatorHeapView<'_>, cap: usize) -> Vec<Smid> {
        let frames = self.stack.iter().rev().chain(
            self.suspended_stacks
                .iter()
                .rev()
                .flat_map(|stack| stack.iter().rev()),
        );
        Self::continuation_trace(frames, view, cap)
    }

    /// The source location a continuation frame stands for in a trace.
    fn frame_smid(cont: &BcContinuation, view: MutatorHeapView<'_>) -> Smid {
        match cont {
            BcContinuation::Branch { annotation, .. }
            | BcContinuation::BranchPredecoded { annotation, .. }
            | BcContinuation::ApplyTo { annotation, .. }
            | BcContinuation::SeqBind { annotation, .. }
            | BcContinuation::FusedPrimopLeft { annotation, .. }
            | BcContinuation::FusedPrimopRight { annotation, .. } => *annotation,
            BcContinuation::LookupLitForce { smid, .. } => *smid,
            // Resolved when pushed, frame fallback included (`push_update`).
            BcContinuation::Update { annotation, .. } => *annotation,
            BcContinuation::DeMeta { environment, .. } => view.scoped(*environment).annotation(),
            BcContinuation::CaptureEnd => Smid::default(),
        }
    }

    fn continuation_trace<'s>(
        frames: impl Iterator<Item = &'s BcContinuation>,
        view: MutatorHeapView<'_>,
        cap: usize,
    ) -> Vec<Smid> {
        let mut trace = Vec::with_capacity(cap.min(64));
        let mut prev = Smid::default();
        for cont in frames {
            if trace.len() >= cap {
                break;
            }
            let smid = Self::frame_smid(cont, view);
            if smid != Smid::default() && smid != prev {
                prev = smid;
                trace.push(smid);
            }
        }
        trace
    }
}

/// The source location a profiled tick is charged to: the live annotation
/// when valid; else the annotation of the closure being evaluated; else that
/// of its environment (stamped where the closure was created); else the last
/// valid annotation, so library plumbing with no annotation of its own is
/// charged to the code that reached it.
fn profile_location(state: &BcMachineState, heap: &Heap) -> Smid {
    if state.annotation.is_valid() {
        return state.annotation;
    }
    if let Some(c) = state.current.as_closure() {
        let ann = c.annotation();
        if ann.is_valid() {
            return ann;
        }
        let env_ann = MutatorHeapView::new(heap).scoped(c.env()).annotation();
        if env_ann.is_valid() {
            return env_ann;
        }
    }
    state.last_annotation
}

/// Profiled-loop hook (eu-oaz72.37): attribute the dispatch just completed,
/// and any allocation since the previous record, to the live annotation, and
/// take a folded-stack sample when one is due. Called only from the
/// `PROFILE = true` instantiations of the dispatch loops.
#[inline(never)]
fn profile_tick(state: &mut BcMachineState, heap: &Heap) {
    let location = profile_location(state, heap);
    let allocs = state.allocs;
    let due = match state.profiler.as_deref_mut() {
        Some(p) => p.record(location, allocs, heap.bytes_allocated()),
        None => return,
    };
    if let Some(charged) = due {
        let trace = state.profile_trace(MutatorHeapView::new(heap), FOLDED_STACK_DEPTH);
        if let Some(p) = state.profiler.as_deref_mut() {
            p.sample(charged, trace);
        }
    }
}

/// Profiled force sub-run entry (eu-oaz72.37): charge what the forcing
/// intrinsic has allocated so far to its own dispatch's location.
fn profile_enter_force(state: &mut BcMachineState, heap: &Heap, location: Smid) {
    let allocs = state.allocs;
    if let Some(p) = state.profiler.as_deref_mut() {
        p.enter_force(location, allocs, heap.bytes_allocated());
    }
}

/// Wrap a raised machine error with the environment and continuation-stack
/// annotation traces captured from the current state. Building the traces here
/// — before the Rust stack unwinds — captures the environment and continuation
/// stack live at the raise point, so `to_diagnostic` can walk them to recover
/// the user call site when the error's own Smid is synthetic or points into the
/// prelude. A nested sub-evaluation error may be wrapped twice; the outer
/// traces then win in `to_diagnostic`. [`traced_once`] is for where they must
/// not.
///
/// [`BcMachineState::last_annotation`] rides along as a third element. It is
/// deliberately *not* a trace frame — it is not a pending call and has no
/// place in the frame ordering — but it is the only location available when
/// an error is raised from unannotated synthetic code (see
/// `ExecutionError::last_annotation`). The fourth element is
/// [`BcMachineState::inner_user_annotation`], likewise not a frame (see
/// `ExecutionError::inner_annotation`).
fn attach_trace(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    e: ExecutionError,
) -> ExecutionError {
    let env_trace = state.env_trace(view);
    let stack_trace = state.stack_trace(view);
    ExecutionError::Traced(
        Box::new(e),
        Box::new((
            env_trace,
            stack_trace,
            state.fallback_annotation(),
            state.inner_user_annotation(view),
        )),
    )
}

/// [`attach_trace`], unless the error has its traces already. A step raises
/// such an error only for a thunk that failed earlier ([`hole_error`]), and
/// the traces of that failure are the ones that say where it was.
fn traced_once(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    e: ExecutionError,
) -> ExecutionError {
    if matches!(e, ExecutionError::Traced(..)) {
        e
    } else {
        attach_trace(state, view, e)
    }
}

/// Mark the heap pointer embedded in a prepared constant (`Ref::V(native)`),
/// if it has one. The constant pool is an off-heap root set rather than part
/// of the code graph.
#[deny(clippy::wildcard_enum_match_arm)]
fn scan_const<'a>(
    r: &'a Ref,
    scope: &'a dyn CollectorScope,
    marker: &mut CollectorHeapView<'a>,
    out: &mut Vec<ScanPtr<'a>>,
) {
    match r {
        Ref::V(native) => scan_native(native, scope, marker, out),
        // Indices, not pointers.
        Ref::L(_) | Ref::G(_) => {}
    }
}

/// Rewrite the heap pointer embedded in a prepared constant, if it has one
/// and its object moved: the update half of [`scan_const`].
#[deny(clippy::wildcard_enum_match_arm)]
fn update_const(r: &mut Ref, heap: &CollectorHeapView<'_>) {
    match r {
        Ref::V(native) => update_native(native, heap),
        // Indices, not pointers.
        Ref::L(_) | Ref::G(_) => {}
    }
}

/// Materialise the deferred BIF's captured `DecodedRef`s into ABI `Ref`s. Local
/// / global refs become indices; a `Value(k)` clones the prepared constant
/// `state.constants[k]` (a `Ref::V` that may carry a heap pointer — rooted for
/// the dispatch via the `BifFrame`, see [`BifFrame`] and eu-zryh). Shared by
/// the top-level dispatch tail and the re-entrant sub-loop.
fn materialize_bif_args(state: &mut BcMachineState) -> Vec<Ref> {
    // Take the decoded refs into an owned local so the constant-pool access
    // below does not conflict with borrowing `state.pending_bif_args`.
    let pending = std::mem::take(&mut state.pending_bif_args);
    // Recycle a buffer from the pool (cold miss allocates) rather than
    // `malloc`ing a fresh `Vec` per dispatch (eu-cj1h.3).
    let mut args = state.bif_arg_pool.pop().unwrap_or_default();
    args.clear();
    args.reserve(pending.len());
    for d in &pending {
        args.push(match *d {
            DecodedRef::Local(i) => Ref::L(i as usize),
            DecodedRef::Global(i) => Ref::G(i as usize),
            DecodedRef::Value(k) => state.constants[k as usize].clone(),
        });
    }
    args
}

impl BcMachineState {
    /// Bytes the continuation stacks — the running one and those suspended
    /// by WHNF sub-runs — hold off the heap (eu-rskpd).
    ///
    /// Capacity, not length. A stack grows by doubling and every frame it
    /// held was written, so all but the top half of its capacity has been
    /// touched and stays resident after the frames are popped: length would
    /// miss memory the process still holds, and capacity overstates it by
    /// at most two to one, on the safe side of the limit. (The collector's
    /// record of live objects is charged at its length instead: it is built
    /// afresh by each collection, so nothing past its length is ever
    /// written.) [`BcMachineState::shrink_continuations`] keeps a stack that
    /// has fallen well below its capacity from being charged for a deep
    /// recursion long past.
    pub fn continuation_bytes(&self) -> usize {
        let frames = self.stack.capacity()
            + self
                .suspended_stacks
                .iter()
                .map(Vec::capacity)
                .sum::<usize>();
        frames * std::mem::size_of::<BcContinuation>()
            + self.roots.capacity() * std::mem::size_of::<Root>()
    }

    /// Give back the memory of a continuation stack that has fallen to a
    /// quarter of its capacity, keeping twice its length, once that
    /// capacity exceeds [`SHRINK_STACK_BYTES`] (eu-rskpd). Called at each GC
    /// poll, so one deep recursion is not charged against the heap limit —
    /// nor held resident — for the rest of the run. The halving margin
    /// means a stack that swings in depth is not reallocated at every poll.
    pub fn shrink_continuations(&mut self) {
        shrink_stack(&mut self.stack);
        self.suspended_stacks.iter_mut().for_each(shrink_stack);
        shrink_stack(&mut self.roots);
    }
}

/// One stack's part of [`BcMachineState::shrink_continuations`].
fn shrink_stack<T>(stack: &mut Vec<T>) {
    let frame = std::mem::size_of::<T>();
    if stack.capacity() * frame > SHRINK_STACK_BYTES && stack.len() < stack.capacity() / 4 {
        stack.shrink_to(stack.len() * 2);
    }
}

/// Continuation-stack capacity, in bytes, below which
/// [`BcMachineState::shrink_continuations`] leaves a stack alone: small
/// stacks are not worth reallocating.
const SHRINK_STACK_BYTES: usize = 1 << 20;

#[cfg(test)]
mod shrink_tests {
    use super::*;

    /// Frames that make up `bytes` of stack.
    fn frames(bytes: usize) -> usize {
        bytes / std::mem::size_of::<BcContinuation>()
    }

    #[test]
    fn a_stack_far_below_its_capacity_is_shrunk() {
        let deep = frames(8 * SHRINK_STACK_BYTES);
        let mut stack: Vec<BcContinuation> = Vec::with_capacity(deep);
        stack.extend((0..deep).map(|_| BcContinuation::CaptureEnd));
        // Popped to an eighth: shrunk to twice its length.
        stack.truncate(deep / 8);
        shrink_stack(&mut stack);
        assert!(stack.capacity() >= deep / 4 && stack.capacity() < deep / 2);
        assert_eq!(stack.len(), deep / 8);
        // At a third of its (new) capacity, it is left alone.
        let cap = stack.capacity();
        stack.truncate(cap / 3);
        shrink_stack(&mut stack);
        assert_eq!(stack.capacity(), cap);
    }

    #[test]
    fn a_small_stack_is_left_alone() {
        let n = frames(SHRINK_STACK_BYTES / 2);
        let mut stack: Vec<BcContinuation> = Vec::with_capacity(n);
        stack.push(BcContinuation::CaptureEnd);
        shrink_stack(&mut stack);
        assert_eq!(stack.capacity(), n);
    }
}

/// Return a popped `BifFrame`'s args buffer to the recycling pool, cleared so
/// it holds no live `Ref`s (see [`BcMachineState::bif_arg_pool`]). Paired with
/// every `bif_frames.pop()` that follows a `materialize_bif_args` dispatch.
fn recycle_bif_args(state: &mut BcMachineState, frame: BifFrame) {
    let mut args = frame.args;
    args.clear();
    state.bif_arg_pool.push(args);
}

/// One GC poll shared by every drive loop (`run`, `drive_whnf`,
/// `drive_to_whnf`), so the interrupt check and collection cadence cannot drift
/// between the three hand-written loops (eu-apn7). Returns `Err(Interrupted)`
/// if an interrupt is pending, otherwise collects when the heap policy asks.
fn gc_poll(
    state: &mut BcMachineState,
    heap: &mut Heap,
    clock: &mut Clock,
    metrics: &Metrics,
    dump_heap: bool,
) -> Result<(), ExecutionError> {
    if interrupted() {
        return Err(ExecutionError::Interrupted);
    }
    collect_if_due(state, heap, clock, metrics, dump_heap)
}

/// Collect if the heap policy asks, holding the heap to its limit: the
/// body of every [`gc_poll`], and the collection a drive loop makes when it
/// stops (`run`, `drive_whnf`). The continuation stacks live off the heap
/// but answer to its limit, so first give back what they no longer need
/// and report what they hold (eu-rskpd). An io-run program stops and
/// re-enters the machine once per IO action, so the stop needs the limit
/// checks as much as a poll does (eu-oaz72.91).
///
/// A crash report shows the counters recorded here, first, so that they
/// describe a crash in the collection too (eu-92f0m.8).
fn collect_if_due(
    state: &mut BcMachineState,
    heap: &mut Heap,
    clock: &mut Clock,
    metrics: &Metrics,
    dump_heap: bool,
) -> Result<(), ExecutionError> {
    crash::record_vm(
        metrics.ticks(),
        state.allocs,
        metrics.max_stack(),
        state.stack.len(),
        &heap.stats(),
    );
    state.shrink_continuations();
    heap.note_machine_bytes(state.continuation_bytes());
    if heap.policy_requires_collection() {
        collect_within_limit(state, heap, clock, dump_heap)?;
    }
    Ok(())
}

/// Collect, then hold the heap to `--heap-limit-mib`: release the free
/// blocks the footprint policy asks for, and report live data or blocks
/// held that the limit cannot accommodate as an error.
fn collect_within_limit(
    state: &mut BcMachineState,
    heap: &mut Heap,
    clock: &mut Clock,
    dump_heap: bool,
) -> Result<(), ExecutionError> {
    gc_collect(state, heap, clock, dump_heap);
    clock.switch(ThreadOccupation::Mutator);
    // Live data the limit cannot hold is an error, not a reason to
    // collect on every poll or grow past the limit (eu-oaz72.4).
    if let Some((live_mib, limit_mib)) = heap.heap_limit_exceeded() {
        return Err(ExecutionError::HeapLimitExceeded(live_mib, limit_mib));
    }
    // Nor may the blocks held outgrow it (eu-oaz72.73).
    if let Some((held_mib, limit_mib)) = heap.enforce_footprint_limit() {
        return Err(ExecutionError::HeapLimitExceeded(held_mib, limit_mib));
    }
    Ok(())
}

/// Start or end a `render-as` capture, as the last dispatch asks, and give the
/// text of one that ended.
///
/// A `render-as` intrinsic sets `pending_capture_start`; the `CaptureEnd` it
/// left on the stack sets `capture_end_pending`, whereupon the captured text is
/// to become the machine's current value. `captures` holds the captures under
/// way in the run whose stack that is, innermost last.
///
/// It runs after every step, so the usual answer, nothing to do, is inlined.
#[inline(always)]
fn step_captures(
    state: &mut BcMachineState,
    captures: &mut Vec<OwnedCaptureEmitter>,
) -> Result<Option<String>, ExecutionError> {
    if state.pending_capture_start.is_none() && !state.capture_end_pending {
        return Ok(None);
    }
    change_captures(state, captures)
}

/// The work of [`step_captures`] when a capture starts or ends.
#[cold]
fn change_captures(
    state: &mut BcMachineState,
    captures: &mut Vec<OwnedCaptureEmitter>,
) -> Result<Option<String>, ExecutionError> {
    if let Some(format) = state.pending_capture_start.take() {
        let mut capture = OwnedCaptureEmitter::new(&format, state.annotation)?;
        capture.stream_start();
        captures.push(capture);
    }
    if !std::mem::take(&mut state.capture_end_pending) {
        return Ok(None);
    }
    let mut capture = captures.pop().ok_or_else(|| {
        ExecutionError::Panic(
            state.annotation,
            "bytecode: no active capture emitter".to_string(),
        )
    })?;
    capture.stream_end();
    capture.into_string(state.annotation).map(Some)
}

/// Give every thunk that a failed sub-evaluation was evaluating the error that
/// stopped it. Called with the sub-run's stack still in place.
///
/// Each such thunk's slot holds a black hole, which the `Update` that would
/// have replaced it is about to be dropped with the stack. An intrinsic may
/// swallow the error and let the program go on, so the slot can be read again:
/// left as it is, that would report a cycle where there is none. Evaluating
/// the thunk again would at best fail in the same way, and a stream would go
/// on past the record at fault, so the slot gets a hole over a frame listed in
/// [`BcMachineState::failures`], and [`hole_error`] raises the error listed
/// with it.
///
/// Skipped for an error that no intrinsic may swallow, and where there is no
/// memory to do it: then the result is `false`.
fn fail_updates(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    error: &ExecutionError,
) -> bool {
    if !error.is_program_error() {
        return false;
    }
    let live = |cont: &BcContinuation| matches!(cont, BcContinuation::Update { bindings, .. } if bindings.allocated_data().is_some());
    if !state.stack.iter().any(live) {
        // The `Update` of the slot forced fired before the error, if it had
        // one: what it wrote is a value with a part that failed, and that
        // part's own `Update` would still be here if it had one.
        return true;
    }
    // Without the memory for the frame the holes stay: the program is about
    // to stop for the same want of it.
    let Ok(frame) = view.frame_from_value(
        BcValue::Native(Native::Num(state.failures.len().into())),
        state.root_env,
        state.annotation,
    ) else {
        return false;
    };
    for cont in &mut state.stack {
        if let BcContinuation::Update {
            bindings, index, ..
        } = cont
        {
            let hole = BcValue::Closure(BcClosure::new(state.blackhole, frame));
            // The slot was written when its `Update` was pushed.
            let _ = BcContinuation::update_slot(bindings, *index, hole);
        }
    }
    // Traced here, where it was raised: a later reader's own trace would put
    // the error at the reader. A step error already is, a built-in's is not.
    let error = traced_once(state, view, error.clone());
    state.failures.push((frame, error));
    true
}

/// The error for entering a hole over `env`: the one that its thunk failed
/// with, if it did ([`fail_updates`]), and otherwise that it needs its own
/// value.
#[cold]
fn hole_error(state: &BcMachineState, env: RefPtr<BcEnvFrame>) -> ExecutionError {
    state
        .failures
        .iter()
        .find(|(frame, _)| *frame == env)
        .map_or(ExecutionError::BlackHole(state.annotation), |(_, e)| {
            e.clone()
        })
}

/// Enter a WHNF sub-evaluation: suspend the caller's continuation stack and
/// stash its `current` value (both become GC roots for the sub-run), seat
/// `value` as the new `current`, and clear the termination / yield flags.
/// Returns the caller's `terminated` flag for [`exit_whnf_subrun`] to restore.
///
/// This is the single shared entry half of the stash/suspend/swap/restore
/// choreography used by both `run_to_whnf` (a BIF forcing a thunk) and
/// `evaluate_to_whnf_for_io` (the io-run driver forcing a spec field), so the
/// protocol can no longer drift between them (eu-apn7).
fn enter_whnf_subrun(state: &mut BcMachineState, value: BcValue) -> bool {
    let saved_stack = std::mem::take(&mut state.stack);
    state.suspended_stacks.push(saved_stack);
    // The sub-run's stack starts empty: an annotation written before the
    // swap belongs to the suspended stack, not to anything on this one
    // (eu-5qt7x). Suspend its record with that stack and mark it stale here;
    // the next user annotation written in the sub-run is tracked afresh.
    state.suspended_annotation_marks.push((
        state.live_user_annotation,
        state.user_annotation_depth,
        state.user_annotation_floor,
    ));
    state.user_annotation_depth = usize::MAX;
    state.user_annotation_floor = 0;
    let saved_current = std::mem::replace(&mut state.current, value);
    state.stash.push(saved_current);
    let saved_terminated = state.terminated;
    state.terminated = false;
    state.yielded_io = false;
    // Any metadata recorded by an earlier force belongs to an earlier value;
    // `take_stripped_meta` reports on *this* sub-run only.
    state.stripped_meta = None;
    saved_terminated
}

/// What a sub-evaluation does when its value is an IO action.
#[derive(Clone, Copy)]
enum OnIo {
    /// Raise an error: its caller needs a pure value.
    Refuse,
    /// Return the action, unperformed.
    Accept,
}

impl OnIo {
    fn yield_err_msg(self) -> Option<&'static str> {
        match self {
            OnIo::Refuse => {
                Some("bytecode: thunk evaluation unexpectedly yielded an IO constructor")
            }
            OnIo::Accept => None,
        }
    }
}

/// An environment frame, and a slot in it.
type FrameSlot = (RefPtr<BcEnvFrame>, usize);

/// Exit a WHNF sub-evaluation: pop the stashed `current` and suspended stack
/// and restore them, then the requested post-run flags.
///
/// INVARIANT (eu-apn7): the caller's stack / current / flags are restored
/// **before** `run_result` is propagated, so an intrinsic that swallows a
/// sub-run force error (e.g. `debug::boxed_native` `.ok()`,
/// `block::collect_block_keys` `Err(_) =>`) resumes stepping on the intact
/// caller continuation stack rather than the truncated sub-run stack. Mirrors
/// the ordering `evaluate_to_whnf_for_io` already relied on.
///
/// `post_terminated` / `post_yielded_io` are the flag values the caller wants
/// after the sub-run (the io path forces a yield; the thunk path restores the
/// saved flag). `yield_err_msg` is raised if the sub-run itself yielded on an
/// IO constructor (spec fields / forced thunks must be pure), unless it is
/// `None`: then the constructor is the result, as any other value is.
fn exit_whnf_subrun(
    state: &mut BcMachineState,
    run_result: Result<(), ExecutionError>,
    post_terminated: bool,
    post_yielded_io: bool,
    yield_err_msg: Option<&'static str>,
) -> Result<BcValue, ExecutionError> {
    let saved_current = state.stash.pop().expect("bytecode whnf stash underflow");
    let saved_stack = state
        .suspended_stacks
        .pop()
        .expect("bytecode whnf suspended-stack underflow");

    let sub_yielded = state.yielded_io;
    let result = std::mem::replace(&mut state.current, saved_current);
    state.terminated = post_terminated;
    state.yielded_io = post_yielded_io;
    state.stack = saved_stack;
    // The caller's live-annotation record comes back with its stack
    // (eu-5qt7x); `last_user_annotation` stays monotone, as before.
    let (live, depth, floor) = state
        .suspended_annotation_marks
        .pop()
        .expect("bytecode whnf annotation-mark underflow");
    state.live_user_annotation = live;
    state.user_annotation_depth = depth;
    state.user_annotation_floor = floor;

    // Restore-before-propagate: state is now the caller's; only now unwind.
    run_result?;

    match yield_err_msg {
        Some(message) if sub_yielded => Err(ExecutionError::InvalidInput(
            state.annotation,
            message.to_string(),
        )),
        _ => Ok(result),
    }
}

impl GcScannable for BcMachineState {
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        let BcMachineState {
            current,
            stack,
            globals,
            root_env,
            constants,
            stash,
            roots,
            suspended_stacks,
            bif_frames,
            failures,
            stripped_meta,
            // No heap pointer in any of these.
            terminated: _,
            annotation: _,
            last_annotation: _,
            last_user_annotation: _,
            live_user_annotation: _,
            user_annotation_depth: _,
            user_annotation_floor: _,
            user_locations: _,
            pending_bif: _,
            // Decoded refs: indices, a constant by its place in `constants`.
            pending_bif_args: _,
            capture_end_pending: _,
            pending_capture_start: _,
            yielded_io: _,
            // An offset into the off-heap code.
            blackhole: _,
            suspended_annotation_marks: _,
            // Pooled buffers are always empty.
            bif_arg_pool: _,
            allocs: _,
            diagnostics: _,
            omissions: _,
            profiler: _,
        } = self;
        if marker.mark(*globals) {
            out.push(ScanPtr::from_non_null(scope, *globals));
        }
        if marker.mark(*root_env) {
            out.push(ScanPtr::from_non_null(scope, *root_env));
        }
        // The current value ranges over `BcValue` (a closure or native); its
        // `GcScannable` impl marks the env pointer / heap-backed native.
        out.push(ScanPtr::new(scope, current));
        // Continuations live inline in the `Vec` (off the eucalypt heap); scan
        // their internal heap pointers directly.
        for cont in stack {
            cont.scan(scope, marker, out);
        }
        // The prepared constant pool is a root set of heap-backed natives.
        for r in constants {
            scan_const(r, scope, marker, out);
        }
        // Values stashed across a nested evaluate_to_whnf / io-run.
        for stashed in stash {
            out.push(ScanPtr::new(scope, stashed));
        }
        // Values and dict keys the running built-ins hold.
        for root in roots {
            root.scan(scope, marker, out);
        }
        // Continuation stacks suspended during nested evaluations.
        for suspended in suspended_stacks {
            for cont in suspended {
                cont.scan(scope, marker, out);
            }
        }
        // Active BIF dispatch frames — env + resolved arg refs (eu-zryh).
        for BifFrame { env, args } in bif_frames {
            if marker.mark(*env) {
                out.push(ScanPtr::from_non_null(scope, *env));
            }
            for r in args {
                scan_const(r, scope, marker, out);
            }
        }
        for (frame, _) in failures {
            if marker.mark(*frame) {
                out.push(ScanPtr::from_non_null(scope, *frame));
            }
        }
        // Metadata held for `take_stripped_meta` is live until collected.
        if let Some(meta) = stripped_meta {
            out.push(ScanPtr::new(scope, meta));
        }
    }

    fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
        let BcMachineState {
            current,
            stack,
            globals,
            root_env,
            constants,
            stash,
            roots,
            suspended_stacks,
            bif_frames,
            failures,
            stripped_meta,
            // No heap pointer in any of these.
            terminated: _,
            annotation: _,
            last_annotation: _,
            last_user_annotation: _,
            live_user_annotation: _,
            user_annotation_depth: _,
            user_annotation_floor: _,
            user_locations: _,
            pending_bif: _,
            // Decoded refs: indices, a constant by its place in `constants`.
            pending_bif_args: _,
            capture_end_pending: _,
            pending_capture_start: _,
            yielded_io: _,
            // An offset into the off-heap code.
            blackhole: _,
            suspended_annotation_marks: _,
            // Pooled buffers are always empty.
            bif_arg_pool: _,
            allocs: _,
            diagnostics: _,
            omissions: _,
            profiler: _,
        } = self;
        if let Some(new) = heap.forwarded_to(*root_env) {
            *root_env = new;
        }
        if let Some(new) = heap.forwarded_to(*globals) {
            *globals = new;
        }
        current.scan_and_update(heap);
        for cont in stack {
            cont.scan_and_update(heap);
        }
        for r in constants {
            update_const(r, heap);
        }
        for stashed in stash {
            stashed.scan_and_update(heap);
        }
        for root in roots {
            root.scan_and_update(heap);
        }
        for suspended in suspended_stacks {
            for cont in suspended {
                cont.scan_and_update(heap);
            }
        }
        for (frame, _) in failures {
            if let Some(new) = heap.forwarded_to(*frame) {
                *frame = new;
            }
        }
        if let Some(meta) = stripped_meta {
            meta.scan_and_update(heap);
        }
        for BifFrame { env, args } in bif_frames {
            if let Some(new) = heap.forwarded_to(*env) {
                *env = new;
            }
            for r in args {
                update_const(r, heap);
            }
        }
    }

    /// Clear every `Update` continuation, live or suspended, whose slot
    /// marking did not reach (`BcContinuation::release_unreachable_slot`,
    /// eu-x4ygj). These are the only continuations `scan` holds weakly.
    fn process_weak(&mut self, heap: &CollectorHeapView<'_>) {
        for cont in self
            .stack
            .iter_mut()
            .chain(self.suspended_stacks.iter_mut().flatten())
        {
            cont.release_unreachable_slot(heap);
        }
    }
}

/// Physical-slot pattern for the shared-env optimisation. Sharing the
/// constructor's backing frame with the case branch — rather than copying field
/// values — lets a thunk update (memoisation) in one traversal be visible to
/// every other reference to the same data value. This is required for the
/// correctness of side-effecting thunks such as `PRODUCER_NEXT`'s tail.
enum BcArgPattern {
    /// Physical slots are `0, 1, ..., n-1` covering the full backing — share
    /// with an identity mapping (no remap).
    SequentialFromZero,
    /// All args are locals within the top frame (`len <= 4`) — share the full
    /// backing with a logical→physical remap table.
    Remapped { remap: [u8; 4], len: usize },
    /// Non-local refs, more than 4 args, or an index reaching a deeper frame —
    /// must copy into fresh storage.
    RequiresCopy,
}

/// Classify a constructor's arg slice for the shared-env optimisation.
fn bc_classify_args(
    args: &[DecodedRef],
    logical_len: usize,
    backing_len: usize,
    env_physical_index: impl Fn(usize) -> usize,
) -> BcArgPattern {
    if args.len() > 4 {
        return BcArgPattern::RequiresCopy;
    }
    let mut remap = [0u8; 4];
    let mut is_identity = true;
    for (j, a) in args.iter().enumerate() {
        match a {
            DecodedRef::Local(i) if (*i as usize) < logical_len => {
                let phys = env_physical_index(*i as usize);
                if phys > u8::MAX as usize {
                    return BcArgPattern::RequiresCopy;
                }
                remap[j] = phys as u8;
                if phys != j {
                    is_identity = false;
                }
            }
            _ => return BcArgPattern::RequiresCopy,
        }
    }
    if is_identity && args.len() == backing_len {
        BcArgPattern::SequentialFromZero
    } else {
        BcArgPattern::Remapped {
            remap,
            len: args.len(),
        }
    }
}

/// Build a branch/handler env frame from the constructor's fields, sharing
/// the constructor's backing array where the arg pattern allows. Sharing preserves thunk
/// memoisation across traversals; the `RequiresCopy` cases fall back to
/// `env_from_data_args_copy`.
fn env_from_data_args(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    args: &[DecodedRef],
    atoms: &[CodeRef],
    next: RefPtr<BcEnvFrame>,
) -> Result<RefPtr<BcEnvFrame>, ExecutionError> {
    let cons_env = state
        .current
        .as_closure()
        .ok_or_else(|| {
            ExecutionError::Panic(
                state.annotation,
                "return_data on a native value".to_string(),
            )
        })?
        .env();
    let constructor_env = view.scoped(cons_env);
    let logical_len = (*constructor_env).logical_len();
    let backing_len = (*constructor_env).backing_len();

    match bc_classify_args(args, logical_len, backing_len, |i| {
        (*constructor_env).physical_index(i)
    }) {
        BcArgPattern::SequentialFromZero => {
            // Identity mapping over the full backing — share directly.
            let shared = (*constructor_env).shared_bindings_full();
            Ok(view
                .alloc(BcEnvFrame::new(shared, state.annotation, Some(next)))?
                .as_ptr())
        }
        BcArgPattern::Remapped { remap, len } => {
            // Share the full backing with a logical→physical remap table.
            let shared = (*constructor_env).shared_bindings_full();
            Ok(view
                .alloc(BcEnvFrame::new_remapped(
                    shared,
                    &remap[..len],
                    state.annotation,
                    Some(next),
                ))?
                .as_ptr())
        }
        BcArgPattern::RequiresCopy => env_from_data_args_copy(state, view, args, atoms, next),
    }
}

/// Build a branch/handler env frame by copying the constructor's field values.
/// Used when the arg pattern cannot share backing (non-local refs, > 4 args, or
/// an index reaching a deeper frame).
///
/// A `Local` or `Global` field whose slot still holds an unevaluated update thunk is not
/// copied: a copy would be forced and updated in the branch frame while the
/// constructor's own slot stayed unevaluated, so every traversal of the value
/// would recompute it (eu-oaz72.36). Such a field is bound instead to a lazy
/// alias closure over its `OP_ATOM` node (`atoms`, run-parallel to `args`) in
/// the constructor's env (the form `make_arg_array` once used for every
/// unsettled argument; it now boxes an unevaluated thunk argument into a
/// shared cell instead, eu-j9mbo) — so forcing it enters, black-holes and
/// updates the original slot. Evaluated values are copied directly, as before.
fn env_from_data_args_copy(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    args: &[DecodedRef],
    atoms: &[CodeRef],
    next: RefPtr<BcEnvFrame>,
) -> Result<RefPtr<BcEnvFrame>, ExecutionError> {
    let cons_env = state
        .current
        .as_closure()
        .ok_or_else(|| {
            ExecutionError::Panic(
                state.annotation,
                "return_data on a native value".to_string(),
            )
        })?
        .env();
    let local = view.scoped(cons_env);
    let globals = view.scoped(state.globals);

    // An unevaluated update thunk is bound as an alias over its atom so that
    // forcing it updates the slot it lives in, not a copy.
    let share = |v: BcValue, j: usize| match atoms.get(j) {
        Some(atom) => share_unevaluated(v, *atom, cons_env),
        None => v,
    };

    let mut array = Array::with_capacity(&view, args.len())?;
    for (j, a) in args.iter().enumerate() {
        let v = match a {
            DecodedRef::Local(i) => share(
                (*local)
                    .get(&view, *i as usize)
                    .ok_or_else(|| bad_environment_index(*i as usize))?,
                j,
            ),
            DecodedRef::Global(i) => share(
                (*globals)
                    .get(&view, *i as usize)
                    .ok_or_else(|| bad_global_index(*i as usize))?,
                j,
            ),
            DecodedRef::Value(k) => match state.constants.get(*k as usize) {
                Some(Ref::V(n)) => BcValue::Native(n.clone()),
                _ => {
                    return Err(ExecutionError::Panic(
                        state.annotation,
                        format!("bytecode: constant {k} missing or not a native"),
                    ))
                }
            },
        };
        array.push(&view, v)?;
    }
    Ok(view
        .alloc(BcEnvFrame::new(array, state.annotation, Some(next)))?
        .as_ptr())
}

/// Decode a data-constructor closure's `OP_CONS` node into `(tag, arg
/// offsets)`; the fields live in `c.env()`. `None` if `c` is not a `Cons`.
///
/// A closure of arity > 0 is a function, never data, even when its body is a
/// constructor (`f(x): [x]`): its field refs name the parameters, which its
/// env does not hold until it is applied, so it is `None` too (eu-cvntu).
fn decode_cons(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    c: &BcClosure,
) -> Option<(Tag, ArgOffsets)> {
    if c.arity() > 0 {
        return None;
    }
    decode_cons_body(prog, decoded, c)
}

/// The constructor node that `c` holds or, if `c` is a function, that its
/// body is.
fn decode_cons_body(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    c: &BcClosure,
) -> Option<(Tag, ArgOffsets)> {
    let code = prog.code.as_slice();
    let mut pc = peek_pc(decoded, c);
    if Op::from_u8(read_u8(code, &mut pc)) != Some(Op::Cons) {
        return None;
    }
    let tag = read_u8(code, &mut pc);
    let offsets = read_arg_offsets(code, &mut pc);
    Some((tag, offsets))
}

/// The most `OP_ATOM` indirections (and box unwrappings) a static walker
/// over a runtime value follows before giving up: `value_symbol`,
/// `native_from_value`, `scalar_string_inner`, `describe_non_scalar`,
/// `follow_aliases`, `plan_share` and the IO spec peelers all stop
/// here, iteratively, so no chain of indirections, however long, can
/// exhaust the native stack (eu-sqt2u). Each walker treats a chain that
/// reaches the cap as one that does not end in what it looks for.
pub(crate) const ATOM_HOP_LIMIT: usize = 64;

/// Resolve a runtime value to an interned symbol id, following `OP_ATOM`
/// indirections and unwrapping a `BoxedSymbol` (the bytecode analogue of
/// `block::pair_key_symbol_id`'s key resolution).
///
/// At most [`ATOM_HOP_LIMIT`] steps are followed; a longer chain is `None`,
/// as it is in `BytecodeMachine::peel_io_spec_tag`.
fn value_symbol(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    value: BcValue,
) -> Option<SymbolId> {
    let code = prog.code.as_slice();
    let mut current = value;
    for _ in 0..ATOM_HOP_LIMIT {
        let c = match current {
            BcValue::Native(Native::Sym(id)) => return Some(id),
            BcValue::Native(_) => return None,
            // A function is never a symbol, and its `OP_ATOM` body is not an
            // indirection: its refs name parameters that an unapplied
            // closure's env does not hold (eu-sylbt, eu-xr446).
            BcValue::Closure(c) if c.arity() > 0 => return None,
            BcValue::Closure(c) => c,
        };
        let mut pc = peek_pc(decoded, &c);
        let next_ref = match Op::from_u8(read_u8(code, &mut pc)) {
            Some(Op::Atom) => read_ref(code, &mut pc).ok()?,
            Some(Op::Cons) => {
                let tag = read_u8(code, &mut pc);
                if tag != DataConstructor::BoxedSymbol.tag() {
                    return None;
                }
                let offsets = read_arg_offsets(code, &mut pc);
                arg_ref(code, *offsets.first()?).ok()?
            }
            _ => return None,
        };
        current = resolve_ref(view, &state.constants, c.env(), state.globals, next_ref).ok()?;
    }
    None
}

/// The interned symbol key of a `BlockPair` value, if it is one.
fn pair_key_symbol(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    pair: &BcValue,
) -> Option<SymbolId> {
    let BcValue::Closure(c) = pair else {
        return None;
    };
    let (tag, offsets) = decode_cons(prog, decoded, c)?;
    if tag != DataConstructor::BlockPair.tag() {
        return None;
    }
    let key_ref = arg_ref(prog.code.as_slice(), *offsets.first()?).ok()?;
    let key = resolve_ref(view, &state.constants, c.env(), state.globals, key_ref).ok()?;
    value_symbol(prog, decoded, state, view, key)
}

/// A constructor field's value as it may be handed out of the constructor:
/// an unevaluated update thunk becomes a lazy alias closure over the field's
/// `OP_ATOM` node (`atom`, a closure code ref) in the constructor's env
/// `env`; anything else is returned as it is. Forcing a copy of the thunk
/// would update the copy and leave the constructor's slot unevaluated, so
/// every later read would recompute it; forcing the alias enters,
/// black-holes and updates the original slot. Used when a constructor is
/// taken apart (`env_from_data_args_copy`, eu-oaz72.36) and when a block
/// field is read with `.` (`bc_lookup_in_block`, eu-oaz72.87).
fn share_unevaluated(value: BcValue, atom: CodeRef, env: RefPtr<BcEnvFrame>) -> BcValue {
    match &value {
        BcValue::Closure(c) if c.update() => BcValue::Closure(BcClosure::new(atom, env)),
        _ => value,
    }
}

/// Literal-key lookup on a forced block (`DataConstructor::Block`). Linear
/// scan of the entry list of `BlockPair`s. `None` on miss / non-block.
fn bc_lookup_in_block(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    block: &BcClosure,
    target: SymbolId,
) -> Option<BcValue> {
    let (tag, offsets) = decode_cons(prog, decoded, block)?;
    if tag != DataConstructor::Block.tag() {
        return None;
    }
    // A block's one field is its list of entries.
    let list_ref = arg_ref(prog.code.as_slice(), *offsets.first()?).ok()?;
    let mut current =
        resolve_ref(view, &state.constants, block.env(), state.globals, list_ref).ok()?;
    loop {
        let c = match &current {
            BcValue::Closure(c) => *c,
            BcValue::Native(_) => return None,
        };
        let (ltag, loffs) = decode_cons(prog, decoded, &c)?;
        if ltag != DataConstructor::ListCons.tag() {
            // ListNil or anything else: key not present.
            return None;
        }
        let head_ref = arg_ref(prog.code.as_slice(), *loffs.first()?).ok()?;
        let pair = resolve_ref(view, &state.constants, c.env(), state.globals, head_ref).ok()?;
        if pair_key_symbol(prog, decoded, state, view, &pair) == Some(target) {
            let BcValue::Closure(pair_closure) = &pair else {
                return None;
            };
            let (_, poffs) = decode_cons(prog, decoded, pair_closure)?;
            let val_off = *poffs.get(1)?;
            let val_ref = arg_ref(prog.code.as_slice(), val_off).ok()?;
            let value = resolve_ref(
                view,
                &state.constants,
                pair_closure.env(),
                state.globals,
                val_ref,
            )
            .ok()?;
            // Returning a copy of an unevaluated field would leave the
            // pair's slot unevaluated, so every `.key` lookup on the block
            // would recompute the field (eu-oaz72.87).
            return Some(share_unevaluated(
                value,
                peek_code_ref(decoded, val_off),
                pair_closure.env(),
            ));
        }
        let tail_ref = arg_ref(prog.code.as_slice(), *loffs.get(1)?).ok()?;
        current = resolve_ref(view, &state.constants, c.env(), state.globals, tail_ref).ok()?;
    }
}

/// Return a data constructor (`current` is the constructor closure) into
/// the top continuation.
///
/// `args` are the constructor's field refs (decoded from its `OP_CONS`).
pub fn return_data(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    tag: Tag,
    args: &[DecodedRef],
    atoms: &[CodeRef],
) -> Result<(), ExecutionError> {
    // `closed::branch_frame_size` (shared by `free_slots` and the closedness
    // analysis) sizes a case branch's frame by the constructor's arity; the
    // frame built here is `args.len()` wide. They must agree.
    debug_assert!(
        DataConstructor::try_from(tag).map_or(true, |c| c.arity() == args.len()),
        "constructor arity differs from the node's argument count (tag {tag})"
    );
    // A constructor with no fields (`true`, `[]`) reads nothing from its
    // environment, so it is closed over the root frame. Otherwise the frame it
    // was reached in, and all that frame holds, would live as long as the
    // value does: a loop whose state is a boolean would keep every step
    // (eu-awt2c).
    if args.is_empty() {
        if let BcValue::Closure(c) = &mut state.current {
            c.set_env(state.root_env);
        }
    }
    let Some(cont) = state.pop_continuation() else {
        state.terminated = true;
        if DataConstructor::is_io_constructor(tag) {
            state.yielded_io = true;
        }
        return Ok(());
    };
    match cont {
        BcContinuation::Branch {
            min_tag,
            branch_table,
            fallback,
            environment,
            annotation,
        } => {
            let body = if tag >= min_tag {
                branch_table.get((tag - min_tag) as usize).flatten()
            } else {
                None
            };
            if let Some(body) = body {
                state.set_annotation(annotation);
                let env = if args.is_empty() {
                    environment
                } else {
                    env_from_data_args(state, view, args, atoms, environment)?
                };
                state.current = BcValue::Closure(BcClosure::new(body, env));
            } else if let Some(fb) = fallback {
                state.set_annotation(annotation);
                let cur = state.current.clone();
                let env = view.frame_from_value(cur, environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(fb, env));
            } else {
                let expected = branch_table_expected(&branch_table, min_tag);
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                return Err(ExecutionError::NoBranchForDataTag(ann, tag, expected));
            }
        }
        BcContinuation::BranchPredecoded {
            min_tag,
            branch_start,
            branch_len,
            fallback,
            environment,
            annotation,
        } => {
            // Same control flow as `Branch`, resolving the branch run from the
            // off-heap `branches` pool instead of a GC `Array`.
            let body = branch_pool_match(decoded, branch_start, branch_len, min_tag, tag);
            if let Some(body) = body {
                state.set_annotation(annotation);
                let env = if args.is_empty() {
                    environment
                } else {
                    env_from_data_args(state, view, args, atoms, environment)?
                };
                state.current = BcValue::Closure(BcClosure::new(body, env));
            } else if fallback != NO_BRANCH {
                state.set_annotation(annotation);
                let cur = state.current.clone();
                let env = view.frame_from_value(cur, environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(fallback, env));
            } else {
                let expected = branch_pool_expected(decoded, branch_start, branch_len, min_tag);
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                return Err(ExecutionError::NoBranchForDataTag(ann, tag, expected));
            }
        }
        BcContinuation::Update {
            mut bindings,
            index,
            ..
        } => {
            let cur = state.current.clone();
            BcContinuation::update_slot(&mut bindings, index, cur)?;
        }
        BcContinuation::ApplyTo {
            args: apply_args,
            callable_meta,
            annotation,
        } => {
            // Block application: blocks are callable as functions, delegating
            // to the MERGE global. This is the only data type with callable
            // semantics. Append the block (the callable, held in
            // `state.current`) as MERGE's final argument, re-push the ApplyTo,
            // and enter MERGE — it is then applied to [applied-args…, block].
            // Any metadata taken off the block on the way here goes back on
            // it, as what becomes of it is for MERGE to say.
            if tag == DataConstructor::Block.tag() {
                let mut block_val = state.current.clone();
                // The first layer of the chain is the innermost, so goes back on
                // first; the chain ends at the root frame, which is empty. Step
                // from frame to frame, as `get(layer)` would walk the chain from
                // its head for each layer.
                let mut next = callable_meta;
                while let Some(frame) = next {
                    let frame = view.scoped(frame);
                    let Some(meta) = frame.get(&view, 0) else {
                        break;
                    };
                    let env = view.frame_from_values(
                        [meta, block_val].into_iter(),
                        2,
                        state.root_env,
                        annotation,
                    )?;
                    block_val = BcValue::Closure(BcClosure::new(prog.meta_template, env));
                    next = frame.next_frame();
                }
                let mut merged: Vec<BcValue> = apply_args.as_slice().to_vec();
                merged.push(block_val);
                state.stack.push(BcContinuation::ApplyTo {
                    args: Array::from_slice(&view, &merged)?,
                    callable_meta: None,
                    annotation,
                });
                // Restore the application-site annotation so any type-mismatch
                // raised inside the MERGE wrapper carries the user's location.
                state.set_annotation(annotation);
                let merge_idx = crate::eval::intrinsics::index("MERGE")
                    .expect("MERGE intrinsic must be registered");
                enter_callable(
                    state,
                    view,
                    prog,
                    decoded,
                    state.root_env,
                    DecodedRef::Global(merge_idx as u32),
                )?;
            } else {
                let type_name = DataConstructor::try_from(tag)
                    .map(|dc| dc.to_string())
                    .unwrap_or_else(|()| format!("data (tag {tag})"));
                // A boxed scalar names its value (eu-cro39).
                let value = boxed_native_field(state, view, tag, args)
                    .and_then(|n| describe_called_native(view, &n));
                return Err(ExecutionError::NotCallable(annotation, type_name, value));
            }
        }
        BcContinuation::DeMeta {
            or_else,
            environment,
            annotation,
            ..
        } => {
            // Restore the push-time annotation, as Branch and SeqBind do
            // (eu-oaz72.122).
            state.set_annotation(annotation);
            let cur = state.current.clone();
            let env = view.frame_from_value(cur, environment, state.annotation)?;
            state.current = BcValue::Closure(BcClosure::new(or_else, env));
        }
        BcContinuation::SeqBind {
            body,
            environment,
            annotation,
        } => {
            state.current = BcValue::Closure(BcClosure::new(body, environment));
            // Restore the annotation live where this `Seq` was pushed, even
            // when that is `Smid::default()`. A synthetic `force` — the render
            // loop's per-item one, say — legitimately carries no location, and
            // leaving the inner binding's annotation in place would stamp it
            // onto every continuation created for the *next* binding, blaming
            // the first annotated declaration in the unit for a failure
            // anywhere after it (eu-og3u6). Errors raised in the unannotated
            // window fall back to `state.fallback_annotation()` (see `attach_trace`),
            // which is what preserves the locations eu-0lvf recovered.
            state.set_annotation(annotation);
        }
        BcContinuation::LookupLitForce {
            key,
            smid,
            default_closure,
            annotation,
        } => {
            // The forced value has arrived. If it is a block, perform the
            // deferred key lookup; otherwise it is a type error.
            if tag == DataConstructor::Block.tag() {
                let block = *state.current.as_closure().ok_or_else(|| {
                    ExecutionError::Panic(
                        state.annotation,
                        "bytecode: LookupLitForce block is not a closure".to_string(),
                    )
                })?;
                // Restore the push-time annotation before resuming
                // (eu-oaz72.122).
                state.set_annotation(annotation);
                state.current = bc_lookup_in_block(prog, decoded, state, view, &block, key)
                    .unwrap_or(BcValue::Closure(default_closure));
            } else {
                let ann = if smid.is_valid() {
                    smid
                } else {
                    state.annotation
                };
                return Err(ExecutionError::NoBranchForDataTag(
                    ann,
                    tag,
                    vec![DataConstructor::Block.tag()],
                ));
            }
        }
        BcContinuation::CaptureEnd => {
            state.capture_end_pending = true;
        }
        BcContinuation::FusedPrimopLeft {
            primop_id,
            right,
            environment,
            annotation,
        } => {
            if let Some(field) = fused_boxed_field(state, view, tag, args)? {
                // Boxed native (e.g. `Zdt(field)`): the box has been forced to
                // WHNF, but its *field* may itself be an unevaluated thunk —
                // for `BoxedZdt` it is the `ZDT(..)` intrinsic call
                // (`arith.rs`), an `Op::Bif` node that `native_from_value` will
                // not force. The unfused `binary_wrapper` handles this by
                // `force(local(0), ..)` *after* `unbox_any` (`arith.rs`), so
                // the fused path must force the field too. Re-push this same
                // continuation and re-enter with the field as the value being
                // forced; when it reaches WHNF the `return_native`/`return_data`
                // arm captures the raw native (handling a nested box the same
                // way, if one ever occurs).
                state.stack.push(BcContinuation::FusedPrimopLeft {
                    primop_id,
                    right,
                    environment,
                    annotation,
                });
                state.current = field;
            } else {
                // Non-boxed data operand (bool/list/block/…): bind the whole
                // value; `execute()`'s `num_arg`/`ordered_cmp` classify and
                // error on it exactly as the unfused path does.
                state.set_annotation(annotation);
                let resolved = state.current.clone();
                state.stack.push(BcContinuation::FusedPrimopRight {
                    primop_id,
                    left: resolved,
                    environment,
                    annotation,
                });
                state.current = BcValue::Closure(BcClosure::new(right, environment));
            }
        }
        BcContinuation::FusedPrimopRight {
            primop_id,
            left,
            environment,
            annotation,
        } => {
            if let Some(field) = fused_boxed_field(state, view, tag, args)? {
                // As above (left operand): force the boxed field to WHNF before
                // capturing it, re-entering this continuation.
                state.stack.push(BcContinuation::FusedPrimopRight {
                    primop_id,
                    left,
                    environment,
                    annotation,
                });
                state.current = field;
            } else {
                state.set_annotation(annotation);
                let resolved = state.current.clone();
                finish_fused_primop(state, view, primop_id, left, resolved, environment)?;
            }
        }
    }
    Ok(())
}

/// A `FusedPrimop` operand has returned as a data value (`return_data`'s own
/// `tag`/`args`). If it is one of the four boxed-native constructors
/// (`BoxedNumber`/`BoxedString`/`BoxedSymbol`/`BoxedZdt`, all arity 1), return
/// `Some(field_value)` — the single field, resolved against the constructor's
/// own env exactly as `env_from_data_args` reads it — so the caller can force
/// that field to WHNF (mirroring `unbox_any` + `force` in `binary_wrapper`,
/// `arith.rs`). Return `None` for any other tag (bool/list/block/…), signalling
/// the caller to bind the whole value and let `execute()` classify/error on it.
fn fused_boxed_field(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    tag: Tag,
    args: &[DecodedRef],
) -> Result<Option<BcValue>, ExecutionError> {
    match DataConstructor::try_from(tag) {
        Ok(DataConstructor::BoxedNumber)
        | Ok(DataConstructor::BoxedString)
        | Ok(DataConstructor::BoxedSymbol)
        | Ok(DataConstructor::BoxedZdt) => {
            let cons_env = state
                .current
                .as_closure()
                .ok_or_else(|| {
                    ExecutionError::Panic(
                        state.annotation,
                        "bytecode: fused-primop operand resolution on a native value".to_string(),
                    )
                })?
                .env();
            let field = args.first().ok_or_else(|| {
                ExecutionError::Panic(
                    state.annotation,
                    "bytecode: boxed-native constructor missing its field".to_string(),
                )
            })?;
            Ok(Some(resolve_ref(
                view,
                &state.constants,
                cons_env,
                state.globals,
                *field,
            )?))
        }
        _ => Ok(None),
    }
}

/// Complete a `FusedPrimop` dispatch once both operands are resolved: bind
/// them into a small scratch environment and defer to the *unmodified*
/// `Op::Bif` dispatch tail via `pending_bif`/`pending_bif_args` — the same
/// mechanism `Op::Bif` itself uses (design §5.6). This function's only job is
/// operand-gathering; it does not perform, or know anything about, the
/// arithmetic/comparison the deferred intrinsic will run.
fn finish_fused_primop(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    primop_id: IntrinsicIndex,
    left: BcValue,
    right: BcValue,
    environment: RefPtr<BcEnvFrame>,
) -> Result<(), ExecutionError> {
    let mut backing = Array::with_capacity(&view, 2)?;
    backing.push(&view, left)?;
    backing.push(&view, right)?;
    let scratch_env = view
        .alloc(BcEnvFrame::new(
            backing,
            state.annotation,
            Some(environment),
        ))?
        .as_ptr();

    state.pending_bif = Some(primop_id);
    let mut pending_args = ArgRefs::new();
    pending_args.push(DecodedRef::Local(0));
    pending_args.push(DecodedRef::Local(1));
    state.pending_bif_args = pending_args;
    // `dispatch()`'s tail reads `state.current.as_closure().map(|c| c.env())`
    // for the `BifFrame`'s rooted env (machine.rs `dispatch`) — this closure
    // is never entered (`pending_bif` short-circuits normal execution before
    // `state.current` is re-entered), so any harmless code offset works;
    // `state.blackhole` is the existing sentinel used for exactly this
    // "placeholder closure, only its env matters" role elsewhere (e.g.
    // `enter_local`'s black-holing).
    state.current = BcValue::Closure(BcClosure::new(state.blackhole, scratch_env));
    Ok(())
}

/// Return a native WHNF value into the top continuation (or terminate).
///
/// The native is carried directly rather than via an `Atom` closure.
pub fn return_native(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    decoded: &DecodedProgram,
    value: Native,
) -> Result<(), ExecutionError> {
    let Some(cont) = state.pop_continuation() else {
        // Nothing left to consume the value: it is the program result.
        state.current = BcValue::Native(value);
        state.terminated = true;
        return Ok(());
    };
    match cont {
        BcContinuation::Branch {
            min_tag,
            branch_table,
            fallback,
            environment,
            annotation,
            ..
        } => {
            // Case fallbacks handle natives; the native is bound as slot 0.
            if let Some(fb) = fallback {
                state.set_annotation(annotation);
                let env =
                    view.frame_from_value(BcValue::Native(value), environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(fb, env));
            } else {
                // Blame the case's own push-time annotation, as the
                // data-tag arm does: `state.annotation` is whatever the
                // scrutinee's evaluation left live (eu-oaz72.122).
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                return Err(ExecutionError::NoBranchForNative(
                    ann,
                    Box::new((
                        native_type(&value),
                        branch_table_expected(&branch_table, min_tag),
                    )),
                ));
            }
        }
        BcContinuation::BranchPredecoded {
            min_tag,
            branch_start,
            branch_len,
            fallback,
            environment,
            annotation,
            ..
        } => {
            // A native only ever takes the fallback (it matches no data tag), so
            // the branch pool is consulted only to say what was expected.
            if fallback != NO_BRANCH {
                state.set_annotation(annotation);
                let env =
                    view.frame_from_value(BcValue::Native(value), environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(fallback, env));
            } else {
                // Blame the case's own push-time annotation, as the
                // data-tag arm does: `state.annotation` is whatever the
                // scrutinee's evaluation left live (eu-oaz72.122).
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                return Err(ExecutionError::NoBranchForNative(
                    ann,
                    Box::new((
                        native_type(&value),
                        branch_pool_expected(decoded, branch_start, branch_len, min_tag),
                    )),
                ));
            }
        }
        BcContinuation::Update {
            mut bindings,
            index,
            ..
        } => {
            // Memoise the value into the thunk's slot; leave `current` as the
            // native so it is re-processed against the next continuation.
            BcContinuation::update_slot(&mut bindings, index, BcValue::Native(value))?;
        }
        BcContinuation::ApplyTo { annotation, .. } => {
            return Err(not_callable_native(annotation, view, &value));
        }
        BcContinuation::DeMeta {
            or_else,
            environment,
            annotation,
            ..
        } => {
            state.set_annotation(annotation);
            let env =
                view.frame_from_value(BcValue::Native(value), environment, state.annotation)?;
            state.current = BcValue::Closure(BcClosure::new(or_else, env));
        }
        BcContinuation::SeqBind {
            body,
            environment,
            annotation,
        } => {
            // Force-and-discard: enter the body without binding the result.
            state.current = BcValue::Closure(BcClosure::new(body, environment));
            // Restore the annotation live where this `Seq` was pushed, even
            // when that is `Smid::default()`. A synthetic `force` — the render
            // loop's per-item one, say — legitimately carries no location, and
            // leaving the inner binding's annotation in place would stamp it
            // onto every continuation created for the *next* binding, blaming
            // the first annotated declaration in the unit for a failure
            // anywhere after it (eu-og3u6). Errors raised in the unannotated
            // window fall back to `state.fallback_annotation()` (see `attach_trace`),
            // which is what preserves the locations eu-0lvf recovered.
            state.set_annotation(annotation);
        }
        BcContinuation::LookupLitForce { smid, .. } => {
            // A native is not a block — type error.
            let ann = if smid.is_valid() {
                smid
            } else {
                state.annotation
            };
            return Err(ExecutionError::NoBranchForNative(
                ann,
                Box::new((native_type(&value), vec![DataConstructor::Block.tag()])),
            ));
        }
        BcContinuation::CaptureEnd => {
            state.capture_end_pending = true;
        }
        BcContinuation::FusedPrimopLeft {
            primop_id,
            right,
            environment,
            annotation,
        } => {
            state.set_annotation(annotation);
            state.stack.push(BcContinuation::FusedPrimopRight {
                primop_id,
                left: BcValue::Native(value),
                environment,
                annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(right, environment));
        }
        BcContinuation::FusedPrimopRight {
            primop_id,
            left,
            environment,
            annotation,
        } => {
            state.set_annotation(annotation);
            finish_fused_primop(
                state,
                view,
                primop_id,
                left,
                BcValue::Native(value),
                environment,
            )?;
        }
    }
    Ok(())
}

/// Return a function value (`current` is a closure of arity > 0) into the
/// top continuation.
pub fn return_fun(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
) -> Result<(), ExecutionError> {
    let Some(cont) = state.pop_continuation() else {
        state.terminated = true;
        return Ok(());
    };
    let fun = *state.current.as_closure().ok_or_else(|| {
        ExecutionError::Panic(state.annotation, "return_fun on a native value".to_string())
    })?;

    match cont {
        BcContinuation::ApplyTo {
            args, annotation, ..
        } => {
            // Restore the application-site annotation before applying, as
            // `Branch` does on resuming its alternatives: evaluating the
            // callable (a thunk such as `arr.get`'s block lookup) may leave
            // its own internal location in the register, which would
            // otherwise be blamed for an error the applied function raises
            // (eu-5qt7x).
            state.set_annotation(annotation);
            let excess = args.len() as isize - fun.arity() as isize;
            match excess.cmp(&0) {
                Ordering::Equal => {
                    state.current = BcValue::Closure(view.saturate_with_array(&fun, args)?);
                }
                Ordering::Less => {
                    // Partial application: build a PAP trampoline closure. Its
                    // env is `[f, supplied…]` chaining onto `f`'s env; its code
                    // is the pre-encoded `App(L(pending), …)` template; its
                    // arity is the number still pending (spec §6.1).
                    state.current = BcValue::Closure(partially_apply(view, prog, &fun, args)?);
                }
                Ordering::Greater => {
                    let (quorum, surplus) = args.as_slice().split_at(args.len() - excess as usize);
                    state.current = BcValue::Closure(view.saturate(&fun, quorum)?);
                    state.stack.push(BcContinuation::ApplyTo {
                        args: Array::from_slice(&view, surplus)?,
                        callable_meta: None,
                        annotation,
                    });
                }
            }
        }
        BcContinuation::Branch {
            min_tag,
            branch_table,
            fallback,
            environment,
            annotation,
        } => {
            // Dynamic typing: code may `case` a value and find it is a lambda.
            if let Some(body) = fallback {
                state.set_annotation(annotation);
                let env =
                    view.frame_from_value(BcValue::Closure(fun), environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(body, env));
            } else {
                let expected = branch_table_expected(&branch_table, min_tag);
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                // Carry the function's own location (eu-oaz72.151).
                return Err(ExecutionError::CannotReturnFunToCase(
                    ann,
                    expected,
                    fun.annotation(),
                ));
            }
        }
        BcContinuation::BranchPredecoded {
            min_tag,
            branch_start,
            branch_len,
            fallback,
            environment,
            annotation,
        } => {
            // Dynamic typing: a `case` scrutinee may resolve to a lambda; it
            // takes the fallback, or errors listing the branched tags.
            if fallback != NO_BRANCH {
                state.set_annotation(annotation);
                let env =
                    view.frame_from_value(BcValue::Closure(fun), environment, state.annotation)?;
                state.current = BcValue::Closure(BcClosure::new(fallback, env));
            } else {
                let expected = branch_pool_expected(decoded, branch_start, branch_len, min_tag);
                let ann = if annotation.is_valid() {
                    annotation
                } else {
                    state.annotation
                };
                // Carry the function's own location (eu-oaz72.151).
                return Err(ExecutionError::CannotReturnFunToCase(
                    ann,
                    expected,
                    fun.annotation(),
                ));
            }
        }
        BcContinuation::Update {
            mut bindings,
            index,
            ..
        } => {
            BcContinuation::update_slot(&mut bindings, index, BcValue::Closure(fun))?;
        }
        BcContinuation::DeMeta {
            or_else,
            environment,
            annotation,
            ..
        } => {
            state.set_annotation(annotation);
            let env =
                view.frame_from_value(BcValue::Closure(fun), environment, state.annotation)?;
            state.current = BcValue::Closure(BcClosure::new(or_else, env));
        }
        BcContinuation::SeqBind {
            body,
            environment,
            annotation,
        } => {
            state.current = BcValue::Closure(BcClosure::new(body, environment));
            // Restore the annotation live where this `Seq` was pushed, even
            // when that is `Smid::default()`. A synthetic `force` — the render
            // loop's per-item one, say — legitimately carries no location, and
            // leaving the inner binding's annotation in place would stamp it
            // onto every continuation created for the *next* binding, blaming
            // the first annotated declaration in the unit for a failure
            // anywhere after it (eu-og3u6). Errors raised in the unannotated
            // window fall back to `state.fallback_annotation()` (see `attach_trace`),
            // which is what preserves the locations eu-0lvf recovered.
            state.set_annotation(annotation);
        }
        BcContinuation::LookupLitForce { smid, .. } => {
            // A literal `.key` lookup forced its target and found a function
            // rather than a block. This is a lookup-target type error, not a
            // callability error — reporting it via `NotCallable` with
            // actual_type = "function" produced the self-contradictory
            // "tried to call a function as a function" (eu-m93j). The key
            // name is not included here: this dispatch-loop free function
            // has no access to the symbol pool (see `format_lookup_on_function`
            // doc comment).
            let ann = if smid.is_valid() {
                smid
            } else {
                state.annotation
            };
            return Err(ExecutionError::LookupOnFunction(ann, None));
        }
        BcContinuation::CaptureEnd => {
            state.capture_end_pending = true;
        }
        BcContinuation::FusedPrimopLeft {
            primop_id,
            right,
            environment,
            annotation,
        } => {
            // A function value is not a valid primop operand, but this path
            // does not special-case that: bind it opaque, exactly like
            // `return_data`'s non-boxed-native fallback, and let `execute()`'s
            // `resolve_native`/`num_arg`/`ordered_cmp` raise the identical
            // type error the unfused path raises today.
            state.set_annotation(annotation);
            state.stack.push(BcContinuation::FusedPrimopRight {
                primop_id,
                left: BcValue::Closure(fun),
                environment,
                annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(right, environment));
        }
        BcContinuation::FusedPrimopRight {
            primop_id,
            left,
            environment,
            annotation,
        } => {
            state.set_annotation(annotation);
            finish_fused_primop(
                state,
                view,
                primop_id,
                left,
                BcValue::Closure(fun),
                environment,
            )?;
        }
    }
    Ok(())
}

/// Handle a metadata-annotated value (`OP_META`) reaching the top of the stack:
/// a `DeMeta` continuation binds `[meta, body]` into its handler; otherwise the
/// metadata is stripped and the body flows on. `meta_ref`/`body_ref` resolve in
/// `env` (the Meta node's environment).
///
/// The metadata-transparent branches (no continuation, or any continuation
/// other than `DeMeta`/`Update`) must *enter* `body_ref` through
/// [`enter_local`]/[`enter_global`] rather than a bare [`resolve_ref`]
/// (eu-bc34x). A `Meta` node has no update slot of its own whenever it is
/// compiled as a Value form (`take_lambda_form`/`is_whnf` — unconditionally
/// true for `Meta`, so it's every metadata-annotated binding, including a
/// plain doc string), so it is re-entered from scratch by every reader; that
/// alone is cheap. But `resolve_ref` is a bare environment-slot read with no
/// thunk-forcing ceremony — if `body_ref` names a `Local`/`Global` slot that
/// is still an unevaluated, updateable thunk, a bare read hands back that
/// thunk without ever black-holing its slot or pushing an `Update`
/// continuation for it, so the underlying computation never memoises: every
/// reader of the `Meta` node independently re-runs and re-allocates it in
/// full, rather than only the first paying the cost.
fn return_meta(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    env: RefPtr<BcEnvFrame>,
    meta_ref: DecodedRef,
    body_ref: DecodedRef,
) -> Result<(), ExecutionError> {
    let Some(cont) = state.pop_continuation() else {
        // Nothing consumes the metadata: strip it and continue with the body.
        // Record the metadata first — an intrinsic that forced this value (the
        // PP serialiser) needs the metadata it carried, and this is the one
        // point at which it is discarded. No continuation is on the stack here,
        // so there is no eu-bc34x push-ordering concern — `enter_meta_body`
        // still forces `body_ref` properly (black-hole + `Update`) rather than
        // the bare `resolve_ref` this branch used before that fix.
        state.stripped_meta = Some(resolve_ref(
            view,
            &state.constants,
            env,
            state.globals,
            meta_ref,
        )?);
        enter_meta_body(state, view, prog, decoded, env, body_ref)?;
        return Ok(());
    };
    match cont {
        BcContinuation::DeMeta {
            handler,
            environment,
            annotation,
            ..
        } => {
            state.set_annotation(annotation);
            let meta_v = resolve_ref(view, &state.constants, env, state.globals, meta_ref)?;
            let body_v = resolve_ref(view, &state.constants, env, state.globals, body_ref)?;
            let frame = view.frame_from_values(
                [meta_v, body_v].into_iter(),
                2,
                environment,
                state.annotation,
            )?;
            state.current = BcValue::Closure(BcClosure::new(handler, frame));
        }
        BcContinuation::Update {
            mut bindings,
            index,
            ..
        } => {
            // Memoise the metadata-annotated value itself (the current Meta
            // closure); it is re-processed against the next continuation on
            // the following step.
            let cur = state.current.clone();
            BcContinuation::update_slot(&mut bindings, index, cur)?;
        }
        mut other => {
            // An application keeps each layer of metadata, for a callable
            // that turns out to be a block. A body that is already a
            // function, as a documented one is, has no use for it.
            if let BcContinuation::ApplyTo {
                callable_meta,
                annotation,
                ..
            } = &mut other
            {
                let body = resolve_ref(view, &state.constants, env, state.globals, body_ref)?;
                let is_function = matches!(&body, BcValue::Closure(c) if c.arity() > 0);
                if !is_function {
                    let meta = resolve_ref(view, &state.constants, env, state.globals, meta_ref)?;
                    let outer = callable_meta.unwrap_or(state.root_env);
                    *callable_meta = Some(view.frame_from_value(meta, outer, *annotation)?);
                }
            }
            // Any other continuation is metadata-transparent: strip and
            // re-offer the body, restoring the continuation.
            //
            // Order matters here (eu-bc34x follow-up): `other` must go back
            // on the stack BEFORE `enter_meta_body` runs, not after. If
            // `body_ref` names an updateable thunk, `enter_meta_body`
            // pushes its own `Update` continuation for that thunk's slot —
            // and that `Update` must end up *above* `other` (fire first,
            // memoising the thunk) exactly as it would if this thunk had
            // been entered directly via `Op::Atom` with `other` already
            // sitting on the stack underneath. Pushing `other` afterwards
            // put it on top instead: the thunk's completion value then went
            // to `other` first (e.g. applying pending args to it), and only
            // the *result of that* landed in the thunk's own slot — silently
            // replacing what should have been memoised (e.g. a function)
            // with whatever `other` produced from it (e.g. a list), a wrong
            // value rather than a crash.
            state.stack.push(other);
            enter_meta_body(state, view, prog, decoded, env, body_ref)?;
        }
    }
    Ok(())
}

/// Resolve a `Meta` node's `body_ref` as a genuine force to WHNF: a `Local`
/// or `Global` ref naming an unevaluated, updateable thunk is entered
/// through [`enter_local`]/[`enter_global`] (black-hole + `Update`-push),
/// exactly as `Op::Atom` does, instead of the bare slot read `resolve_ref`
/// performs. A `Value` ref is trivially WHNF already, so `resolve_ref`
/// remains correct for it. See [`return_meta`]'s doc comment for why this
/// matters (eu-bc34x).
fn enter_meta_body(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    env: RefPtr<BcEnvFrame>,
    body_ref: DecodedRef,
) -> Result<(), ExecutionError> {
    match body_ref {
        DecodedRef::Local(i) => enter_local(state, view, prog, decoded, env, i as usize),
        DecodedRef::Global(i) => enter_global(state, view, prog, decoded, i as usize),
        DecodedRef::Value(_) => {
            state.current = resolve_ref(view, &state.constants, env, state.globals, body_ref)?;
            Ok(())
        }
    }
}

/// Build a partial-application (PAP) trampoline closure for a function
/// applied to too few args. The result closes `[f, supplied…]` over `f`'s
/// env and points at the pre-encoded `App(L(pending), …)` template
/// (`prog.pap`); its arity is the count still pending. `pub` so
/// `benches/alloc.rs` can measure it directly.
pub fn partially_apply(
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    fun: &BcClosure,
    args: Array<BcValue>,
) -> Result<BcClosure, ExecutionError> {
    let supplied = args.len();
    let pending = fun.arity() as usize - supplied;
    let tmpl = prog.pap_offset(supplied, pending).ok_or_else(|| {
        ExecutionError::PartialApplicationTooLarge(fun.annotation(), supplied, pending)
    })?;
    let env = view.frame_from_values(
        std::iter::once(BcValue::Closure(*fun)).chain(args.as_slice().iter().cloned()),
        supplied + 1,
        fun.env(),
        fun.annotation(),
    )?;
    Ok(BcClosure::new_annotated_lambda(
        tmpl,
        pending as u8,
        env,
        fun.annotation(),
    ))
}

/// The function that `closure` applies to too few arguments, if it is what
/// [`partially_apply`] builds.
fn partially_applied(
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    closure: &BcClosure,
) -> Option<BcClosure> {
    let pending = closure.arity() as usize;
    if pending == 0 {
        return None;
    }
    (1..)
        .map_while(|supplied| prog.pap_offset(supplied, pending))
        .find(|template| *template == closure.code())?;
    match view.scoped(closure.env()).get(&view, 0) {
        Some(BcValue::Closure(function)) => Some(function),
        _ => None,
    }
}

/// Decode the field ref of an arg atom-offset (skip the `OP_ATOM` byte and
/// read the inline ref).
fn arg_ref(code: &[u8], atom_off: CodeRef) -> Result<DecodedRef, ExecutionError> {
    let mut pc = atom_off as usize + 1;
    read_ref(code, &mut pc)
}

/// Whether an environment slot's closure can never change, and so may be
/// passed to a callee by value instead of behind a lazy `OP_ATOM` alias
/// closure over the caller's frame.
///
/// The byte-dispatch twin of [`bc_is_settled_pd`]; the two argument-array
/// builders must not drift. A slot is only ever overwritten when the update
/// thunk in it is entered (black hole, then `Update`) or boxed into a cell
/// ([`box_thunk_arg`]), so every *non-updatable* closure in a slot is final:
/// a lambda/PAP, an `OP_ATOM` node, a data constructor, a metadata-wrapped
/// value or a value-form (update-elided) closure. Passing it straight
/// through is equivalent to aliasing it — entering the alias enters exactly
/// this closure — and, unlike the alias, it does not keep the caller's
/// frame (and every value in it, such as the head of a list being consumed)
/// alive for as long as the callee holds the argument (eu-wpswc, eu-j9mbo).
///
/// A black hole is not settled: it stands for a thunk under evaluation whose
/// `Update` will overwrite the slot, so the alias must stay to see the
/// result. A `BcValue::Native` is settled: no code path overwrites a slot
/// that holds one (only update thunks are written back, by `Update` or
/// [`box_thunk_arg`]), and an eager (`FLAG_EAGER`) argument already reaches
/// callees as a bare native, so every structural walker over env slots
/// (`value_symbol`, `follow_aliases`, `plan_detach`, the IO spec peelers) handles
/// it. Aliasing it instead pinned the caller's whole frame for as long as
/// the callee held a number or string argument (eu-mjbfu).
#[inline]
fn bc_is_settled(code: &[u8], value: &BcValue) -> bool {
    let BcValue::Closure(c) = value else {
        return true;
    };
    if c.update() {
        return false;
    }
    if c.arity() > 0 {
        return true;
    }
    code.get(c.code() as usize)
        .is_some_and(|op| *op != Op::BlackHole as u8)
}

/// The pre-decoded twin of [`bc_is_settled`]: identical predicate, reading the
/// opcode from the decoded instruction pool rather than the byte stream.
#[inline]
fn bc_is_settled_pd(decoded: &DecodedProgram, value: &BcValue) -> bool {
    let BcValue::Closure(c) = value else {
        return true;
    };
    if c.update() {
        return false;
    }
    if c.arity() > 0 {
        return true;
    }
    decoded
        .instrs
        .get(c.code() as usize)
        .is_some_and(|i| i.op != Op::BlackHole)
}

/// Pass the unevaluated update thunk `thunk`, found in slot `i` of `env`, as
/// a lazy argument without keeping `env` alive (eu-j9mbo).
///
/// The thunk moves into a fresh one-slot frame `F` (parent: the root env,
/// annotated as `env`), the shared cell `arg_cell_template` (`Atom(L0)`) over
/// `F` is written back into `env[i]`, and the cell is returned as the
/// argument. The caller's slot and the callee's argument then name the same
/// `F[0]`: the thunk is still evaluated at most once, on first demand from
/// either side, and memoised for both — the same sharing an `OP_ATOM` alias
/// over `env` gave — but the argument reaches only the thunk, not the
/// caller's other slots. This is the argument-passing form of the dict
/// value cell (`plan_share`, eu-oaz72.21), under its own template
/// so the dict store walkers can tell the two apart: a dict cell is already
/// trimmed and terminal, while an argument cell is followed into its slot
/// exactly as the `OP_ATOM` alias it replaces would have been.
///
/// Only an update thunk that is not under evaluation qualifies: entering one
/// black-holes its slot first, so a slot that still holds it has no pending
/// `Update` naming it. The cell itself is settled (`OP_ATOM`), so a
/// threaded argument is boxed once and passed through thereafter.
#[inline]
fn box_thunk_arg(
    view: MutatorHeapView<'_>,
    env: RefPtr<BcEnvFrame>,
    i: usize,
    thunk: BcValue,
    root_env: RefPtr<BcEnvFrame>,
    cell_template: CodeRef,
) -> Result<BcValue, ExecutionError> {
    let annotation = view.scoped(env).annotation();
    let frame = view.frame_from_value(thunk, root_env, annotation)?;
    let cell = BcValue::Closure(BcClosure::new(cell_template, frame));
    view.scoped(env).update(&view, i, cell.clone())?;
    Ok(cell)
}

/// Build an application's argument array. A lazy arg is a closure over its
/// pre-encoded `OP_ATOM`, *unless* it is a `Local` naming a settled slot, in
/// which case that value is passed straight through (eu-wpswc — this is what
/// stops per-iteration alias chains forming on lazily-threaded function
/// parameters), or a `Local` naming an unevaluated update thunk, which is
/// boxed into a shared cell ([`box_thunk_arg`]); an eager (`FLAG_EAGER`)
/// `Local` arg is always resolved directly from the env (CG3 — avoids O(n)
/// indirection chains).
///
/// A `Global` or `Value` arg never reads the environment, so its atom closes
/// over the root env rather than the caller's frame. Neither form keeps the
/// caller's frame alive, which would otherwise pin everything in it — a
/// list head above all — for as long as the callee holds the argument, e.g.
/// the `l2` that `append` threads unforced through every step (eu-j9mbo).
fn make_arg_array(
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    env: RefPtr<BcEnvFrame>,
    root_env: RefPtr<BcEnvFrame>,
    arg_offs: &[CodeRef],
    eager: bool,
) -> Result<Array<BcValue>, ExecutionError> {
    let code = prog.code.as_slice();
    let mut array = Array::with_capacity(&view, arg_offs.len())?;
    for off in arg_offs {
        let v = match arg_ref(code, *off)? {
            DecodedRef::Local(i) => {
                let slot = view.scoped(env).get(&view, i as usize);
                match slot {
                    Some(v) if eager || bc_is_settled(code, &v) => v,
                    Some(BcValue::Closure(c)) if c.update() => box_thunk_arg(
                        view,
                        env,
                        i as usize,
                        BcValue::Closure(c),
                        root_env,
                        prog.arg_cell_template,
                    )?,
                    Some(_) => BcValue::Closure(BcClosure::new(*off, env)),
                    None if eager => return Err(ExecutionError::BadEnvironmentIndex(i as usize)),
                    None => BcValue::Closure(BcClosure::new(*off, env)),
                }
            }
            _ => BcValue::Closure(BcClosure::new(*off, root_env)),
        };
        array.push(&view, v)?;
    }
    Ok(array)
}

/// Build the static part of a closure from a form kind/arity/annotation
/// and its body offset (shared by let bindings and global forms).
fn form_info(kind: u8, arity: u8, smid: Smid, body: CodeRef) -> InfoTagged<CodeRef> {
    match kind {
        FORM_THUNK => InfoTagged::thunk(body),
        FORM_LAMBDA => InfoTagged::new(arity, body, smid),
        _ => InfoTagged::value(body), // FORM_VALUE
    }
}

/// The environment a *closed* binding closes over (eu-oaz72.175): a chain
/// of empty frames mirroring the annotations of the chain the binding would
/// otherwise have captured: the head frame carries exactly the original
/// head's annotation, and each deeper frame with a valid annotation is kept
/// in order (default annotations are invisible to every reader of those). A closed closure never reads
/// its captured environment, so it must not keep the enclosing frames (and
/// the values in their slots, e.g. a list head) alive; but `env_trace`, the
/// `DeMeta` continuation trace and the profiler read the closure's
/// environment chain, so the annotations are kept, in order, on slotless
/// frames. The longest slotless suffix of the chain (typically the spine of
/// an enclosing closed binding) is shared rather than copied, so only the
/// slot-bearing prefix is allocated. Allocated lazily, once per `Let`. `rec`
/// marks a `LetRec`, whose own frame (annotated with the current annotation)
/// heads the chain the binding would have captured.
fn closed_env(
    view: MutatorHeapView<'_>,
    state: &BcMachineState,
    cache: &mut Option<RefPtr<BcEnvFrame>>,
    env: RefPtr<BcEnvFrame>,
    rec: bool,
) -> Result<RefPtr<BcEnvFrame>, ExecutionError> {
    if let Some(f) = *cache {
        return Ok(f);
    }
    let mut frames: SmallVec<[(Smid, RefPtr<BcEnvFrame>, bool); 16]> = SmallVec::new();
    let mut cur = Some(env);
    while let Some(p) = cur {
        let f = view.scoped(p);
        frames.push((f.annotation(), p, f.logical_len() == 0));
        cur = f.next_frame();
    }
    // Everything from `shared` on is already slotless: reuse it as the tail.
    let mut shared = frames.len();
    while shared > 0 && frames[shared - 1].2 {
        shared -= 1;
    }
    if shared == 0 && !rec {
        // `env` itself heads a slotless chain.
        *cache = Some(env);
        return Ok(env);
    }
    let mut next = frames.get(shared).map(|f| f.1);
    let mk = |smid: Smid, next: Option<RefPtr<BcEnvFrame>>| {
        view.alloc(BcEnvFrame::new(Array::with_capacity(&view, 0)?, smid, next))
            .map(|p| p.as_ptr())
    };
    // The head frame (read directly by the `DeMeta` continuation trace and
    // the profiler) keeps its own annotation, default included; deeper
    // frames matter only through `annotation_trace`, which skips default
    // annotations, so those are not allocated at all.
    for (i, (smid, _, _)) in frames[..shared].iter().enumerate().rev() {
        if (i == 0 && !rec) || smid.is_valid() {
            next = Some(mk(*smid, next)?);
        }
    }
    if rec {
        next = Some(mk(state.annotation, next)?);
    }
    let frame = next.expect("the chain always has at least `env`");
    *cache = Some(frame);
    Ok(frame)
}

/// Build the static part of a closure from a decoded form header.
fn bc_info(h: &FormHeader) -> InfoTagged<CodeRef> {
    form_info(h.kind, h.arity, h.smid, h.body)
}

/// Black-hole the update thunk in slot `i` of `frame` and push the `Update`
/// that memoises its value there.
///
/// The `Update` names the slot by the bindings array holding it and its
/// physical index, not by `frame`, and the collector holds it weakly
/// (`BcContinuation::Update`, eu-x4ygj), so a thunk that runs for a long time
/// does not keep `frame`'s parent chain or its other slots alive. Its trace
/// annotation is the force site (`state.annotation`), else `fallback` (the
/// thunk's own location), else `frame`'s annotation, which `stack_trace`
/// read from the frame before the frame stopped being held.
fn push_update(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    frame: RefPtr<BcEnvFrame>,
    i: usize,
    fallback: impl FnOnce() -> Smid,
) -> Result<(), ExecutionError> {
    let mut annotation = if state.annotation.is_valid() {
        state.annotation
    } else {
        fallback()
    };
    let frame_ref = view.scoped(frame);
    if !annotation.is_valid() {
        annotation = frame_ref.annotation();
    }
    let (mut bindings, index) = frame_ref
        .slot(&view, i)
        .ok_or(ExecutionError::BadEnvironmentIndex(i))?;
    bindings.set(
        index,
        BcValue::Closure(BcClosure::new(state.blackhole, frame)),
    )?;
    state.stack.push(BcContinuation::Update {
        bindings,
        index,
        annotation,
    });
    Ok(())
}

/// Enter a local env slot, black-holing it and pushing an `Update`
/// continuation if it is a thunk (memoisation + cycle detection).
fn enter_local(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    env: RefPtr<BcEnvFrame>,
    i: usize,
) -> Result<(), ExecutionError> {
    let v = view
        .scoped(env)
        .get(&view, i)
        .ok_or_else(|| bad_environment_index(i))?;
    enter_slot(state, view, prog, decoded, env, i, v)
}

/// Enter a global slot, black-holing it and pushing an `Update` continuation
/// if it is a thunk. Mirrors [`enter_local`] but targets the shared, long-lived
/// globals frame, so a prelude global (stored in the blob as an arity-0
/// updatable thunk) is memoised — computed once and shared by every reference
/// rather than recomputed each time. Restoring this global-thunk sharing is the
/// BV5 blob perf fix (eu-fhoo); without it the blob path re-allocates every
/// prelude combinator/CAF for ~5.6× the allocation of the source pipeline.
fn enter_global(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    i: usize,
) -> Result<(), ExecutionError> {
    let v = view
        .scoped(state.globals)
        .get(&view, i)
        .ok_or_else(|| bad_global_index(i))?;
    let globals = state.globals;
    enter_slot(state, view, prog, decoded, globals, i, v)
}

/// Make `v`, just read from slot `i` of `frame`, the current value. If it is
/// an update thunk, black-hole the slot and push the `Update` that memoises
/// its value there first ([`push_update`]), so the thunk is evaluated once
/// and a re-entry during its evaluation reports a cycle.
///
/// Every path that enters a thunk read from a frame slot and makes it the
/// current value goes through here: a plain reference ([`enter_local`],
/// [`enter_global`]), a `DirectApp` callee and `LookupLit`'s slow path. The
/// one other memoising path, `run_to_whnf_updating`, forces a slot in a
/// nested sub-run and restores it on error, so it calls [`push_update`]
/// itself. Three earlier bugs (eu-fhoo,
/// eu-0iba, eu-oaz72.94) were a path that memoised local slots but not
/// global ones; one helper keeps the paths from drifting apart again.
fn enter_slot(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    frame: RefPtr<BcEnvFrame>,
    i: usize,
    v: BcValue,
) -> Result<(), ExecutionError> {
    if let BcValue::Closure(c) = &v {
        if c.update() {
            push_update(state, view, frame, i, || {
                target_annotation(prog, decoded, c)
            })?;
        }
    }
    state.current = v;
    Ok(())
}

/// Resolve and enter an application's callable (mirrors `resolve_callable`
/// + the callable thunk dance).
fn enter_callable(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    env: RefPtr<BcEnvFrame>,
    callable: DecodedRef,
) -> Result<(), ExecutionError> {
    match callable {
        DecodedRef::Local(i) => enter_local(state, view, prog, decoded, env, i as usize),
        DecodedRef::Global(i) => enter_global(state, view, prog, decoded, i as usize),
        DecodedRef::Value(_) => Err(ExecutionError::NotCallable(
            state.annotation,
            "native value".to_string(),
            None,
        )),
    }
}

/// Execute the code node of the current (arity-0) closure.
///
/// A thunk entered from a frame slot is memoised (black hole + `Update`)
/// through [`enter_slot`].
pub fn handle_op(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
) -> Result<(), ExecutionError> {
    let code = prog.code.as_slice();
    let closure = *state.current.as_closure().ok_or_else(|| {
        ExecutionError::Panic(state.annotation, "handle_op on a native value".to_string())
    })?;
    let env = closure.env();
    if closure.annotation().is_valid() {
        state.set_annotation(closure.annotation());
    }

    let mut pc = closure.code() as usize;
    let op = Op::from_u8(read_u8(code, &mut pc)).ok_or_else(|| {
        ExecutionError::Panic(state.annotation, "bytecode: invalid opcode".to_string())
    })?;

    match op {
        Op::Atom => {
            let dref = read_ref(code, &mut pc)?;
            match dref {
                DecodedRef::Local(i) => {
                    enter_local(state, view, prog, decoded, env, i as usize)?;
                }
                DecodedRef::Global(i) => {
                    enter_global(state, view, prog, decoded, i as usize)?;
                }
                DecodedRef::Value(k) => {
                    let native = match state.constants.get(k as usize) {
                        Some(Ref::V(n)) => n.clone(),
                        _ => {
                            return Err(ExecutionError::Panic(
                                state.annotation,
                                format!("bytecode: constant {k} missing or not a native"),
                            ))
                        }
                    };
                    return_native(state, view, decoded, native)?;
                }
            }
        }
        Op::Cons => {
            let tag = read_u8(code, &mut pc);
            let arg_offs = read_arg_offsets(code, &mut pc);
            let arg_refs: ArgRefs = arg_offs
                .iter()
                .map(|off| arg_ref(code, *off))
                .collect::<Result<_, _>>()?;
            return_data(state, view, prog, decoded, tag, &arg_refs, &arg_offs)?;
        }
        Op::Case => {
            let scr_off = read_u32(code, &mut pc);
            // Decode the densified branch table straight into its final GC
            // `Array` (its home in the `Branch` continuation). The table can
            // span the full data-constructor tag range, so buffering it in a
            // transient `Vec`/`SmallVec` first would either malloc per `Case`
            // or overflow an inline buffer — reading directly avoids both.
            let min_tag = read_u8(code, &mut pc);
            let len = read_u8(code, &mut pc) as usize;
            let mut branch_table = Array::with_capacity(&view, len)?;
            for _ in 0..len {
                let e = read_u32(code, &mut pc);
                branch_table.push(&view, if e == NO_BRANCH { None } else { Some(e) })?;
            }
            let has_fb = read_u8(code, &mut pc);
            let fallback = if has_fb == 1 {
                Some(read_u32(code, &mut pc))
            } else {
                None
            };
            state.stack.push(BcContinuation::Branch {
                min_tag,
                branch_table,
                fallback,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(scr_off, env));
        }
        Op::Seq => {
            let scr_off = read_u32(code, &mut pc);
            let body_off = read_u32(code, &mut pc);
            state.stack.push(BcContinuation::SeqBind {
                body: body_off,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(scr_off, env));
        }
        Op::Ann => {
            let smid = Smid::from(read_u32(code, &mut pc));
            let body_off = read_u32(code, &mut pc);
            state.set_annotation(smid);
            state.current = BcValue::Closure(BcClosure::new(body_off, env));
        }
        Op::FusedPrimop => {
            // Force the first (source-order) operand to WHNF, mirroring
            // `Op::Seq`'s decode exactly (design §5.4/§6.2) — the second
            // operand is entered only once the first has resolved.
            let primop_id = read_u16(code, &mut pc);
            let left_off = read_u32(code, &mut pc);
            let right_off = read_u32(code, &mut pc);
            state.stack.push(BcContinuation::FusedPrimopLeft {
                primop_id,
                right: right_off,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(left_off, env));
        }
        Op::BlackHole => {
            return Err(hole_error(state, env));
        }
        Op::App => {
            let flags = read_u8(code, &mut pc);
            let eager = flags & super::FLAG_EAGER != 0;
            let callable = read_ref(code, &mut pc)?;
            let arg_offs = read_arg_offsets(code, &mut pc);
            let args = make_arg_array(view, prog, env, state.root_env, &arg_offs, eager)?;
            state.stack.push(BcContinuation::ApplyTo {
                args,
                callable_meta: None,
                annotation: state.annotation,
            });
            enter_callable(state, view, prog, decoded, env, callable)?;
        }
        Op::Let => {
            // Non-recursive: bindings close over the enclosing env. Decode the
            // `u32` count (BV1 wire format v2, eu-2sa6.11 — a large imported
            // literal exceeds the old `u16` limit) then read each form header
            // straight into the managed env-frame `Array` — mirroring
            // `Op::Case`'s branch-table read — so no transient `Vec<FormHeader>`
            // is malloc'd on the system heap per `LET` (the dominant alloc-bound
            // per-op cost, eu-cj1h.3).
            let count = read_u32(code, &mut pc) as usize;
            state.allocs += count as u64;
            let mut array = Array::with_capacity(&view, count)?;
            let mut closed_cache: Option<RefPtr<BcEnvFrame>> = None;
            for _ in 0..count {
                let h = read_form_header(code, &mut pc);
                let close_env = if h.closed {
                    closed_env(view, state, &mut closed_cache, env, false)?
                } else {
                    env
                };
                array.push(
                    &view,
                    BcValue::Closure(BcClosure::close(&bc_info(&h), close_env)),
                )?;
            }
            let body_off = read_u32(code, &mut pc);
            let new_env = view
                .alloc(BcEnvFrame::new(array, state.annotation, Some(env)))?
                .as_ptr();
            state.current = BcValue::Closure(BcClosure::new(body_off, new_env));
        }
        Op::LetRec => {
            // Recursive: bindings close over the new frame itself, so buffer the
            // form headers (decoded once into an inline `SmallVec` — no system
            // heap for the common small-arity case, no re-decode), pre-size the
            // array with dangling closures, allocate the frame, then fill each
            // slot with a closure over that frame (eu-cj1h.3).
            // `u32` binding count (BV1 wire format v2, eu-2sa6.11).
            let count = read_u32(code, &mut pc) as usize;
            let mut headers: FormHeaders = SmallVec::with_capacity(count);
            for _ in 0..count {
                headers.push(read_form_header(code, &mut pc));
            }
            let body_off = read_u32(code, &mut pc);
            state.allocs += count as u64;
            let mut array = Array::with_capacity(&view, count)?;
            for _ in 0..count {
                array.push(
                    &view,
                    BcValue::Closure(BcClosure::new(0, RefPtr::dangling())),
                )?;
            }
            let frame = view
                .alloc(BcEnvFrame::new(array.clone(), state.annotation, Some(env)))?
                .as_ptr();
            let mut closed_cache: Option<RefPtr<BcEnvFrame>> = None;
            for (i, h) in headers.iter().enumerate() {
                let close_env = if h.closed {
                    closed_env(view, state, &mut closed_cache, env, true)?
                } else {
                    frame
                };
                // SAFETY: array was pre-sized to `count` and i < count.
                unsafe {
                    array.set_unchecked(
                        i,
                        BcValue::Closure(BcClosure::close(&bc_info(h), close_env)),
                    );
                }
            }
            state.current = BcValue::Closure(BcClosure::new(body_off, frame));
        }
        Op::DirectApp => {
            let flags = read_u8(code, &mut pc);
            let eager = flags & super::FLAG_EAGER != 0;
            let smid = Smid::from(read_u32(code, &mut pc));
            let callable = read_ref(code, &mut pc)?;
            let arg_offs = read_arg_offsets(code, &mut pc);
            // Inline smid replaces a wrapping Ann.
            state.set_annotation(smid);
            let args = make_arg_array(view, prog, env, state.root_env, &arg_offs, eager)?;

            let (callee_env, callee) = match callable {
                DecodedRef::Local(i) => (
                    env,
                    view.scoped(env)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_environment_index(i as usize))?,
                ),
                DecodedRef::Global(i) => (
                    state.globals,
                    view.scoped(state.globals)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_global_index(i as usize))?,
                ),
                DecodedRef::Value(_) => {
                    return Err(ExecutionError::NotCallable(
                        state.annotation,
                        "native value".to_string(),
                        None,
                    ))
                }
            };
            let c = match callee {
                BcValue::Closure(c) => c,
                BcValue::Native(n) => return Err(not_callable_native(state.annotation, view, &n)),
            };

            // Thunk callee: force it before applying the args. This is
            // reachable for a *global* callee too — every pre-compiled prelude
            // binding is stored as an arity-0 updatable thunk (see the blob build's
            // `LambdaForm::thunk` wrapping), so e.g. `cons`/`if`/`nil?` are
            // thunks that yield their lambda when forced. Both a local and a
            // global thunk callee are memoised (blackhole + `Update`) below —
            // see the inner comment for why the shared globals frame is
            // updated too (eu-fhoo). Earlier this arm only handled the local
            // case, so a `DirectApp` to an unforced global thunk left
            // `state.current` unchanged and spun forever (eu-0iba).
            if c.update() {
                state.stack.push(BcContinuation::ApplyTo {
                    args,
                    callable_meta: None,
                    annotation: state.annotation,
                });
                // Memoise the thunk callee. `callee_env` is the local frame for
                // a `Local` callable and the shared globals frame for a
                // `Global` one, so the same blackhole + `Update` dance memoises
                // both: a prelude global (an arity-0 updatable thunk) is
                // computed once and shared, rather than recomputed on every
                // reference. Restoring this global-thunk sharing is the BV5
                // blob perf fix (eu-fhoo); previously only `Local` was memoised.
                if let DecodedRef::Local(i) | DecodedRef::Global(i) = callable {
                    enter_slot(state, view, prog, decoded, callee_env, i as usize, callee)?;
                } else {
                    state.current = callee;
                }
            } else if c.arity() as usize == args.len() {
                // Fast path: exact arity → saturate, skip the ApplyTo push.
                state.current = BcValue::Closure(view.saturate_with_array(&c, args)?);
            } else {
                // Arity mismatch: degrade to normal App semantics.
                state.stack.push(BcContinuation::ApplyTo {
                    args,
                    callable_meta: None,
                    annotation: state.annotation,
                });
                state.current = callee;
            }
        }
        Op::Bif => {
            // Defer execution to the dispatch tail (needs the full machine /
            // intrinsic context). Capture the intrinsic index and its decoded
            // arg refs — there is no live node to re-read (spec §6.3).
            let intrinsic = read_u16(code, &mut pc);
            let arg_offs = read_arg_offsets(code, &mut pc);
            let arg_refs: ArgRefs = arg_offs
                .iter()
                .map(|off| arg_ref(code, *off))
                .collect::<Result<_, _>>()?;
            state.pending_bif = Some(intrinsic);
            state.pending_bif_args = arg_refs;
        }
        Op::Meta => {
            // Operands are atom offsets for the meta and body refs.
            let meta_off = read_u32(code, &mut pc);
            let body_off = read_u32(code, &mut pc);
            let meta_ref = arg_ref(code, meta_off)?;
            let body_ref = arg_ref(code, body_off)?;
            return_meta(state, view, prog, decoded, env, meta_ref, body_ref)?;
        }
        Op::DeMeta => {
            let scr_off = read_u32(code, &mut pc);
            let handler_off = read_u32(code, &mut pc);
            let or_else_off = read_u32(code, &mut pc);
            state.stack.push(BcContinuation::DeMeta {
                handler: handler_off,
                or_else: or_else_off,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(scr_off, env));
        }
        Op::LookupLit => {
            let smid = Smid::from(read_u32(code, &mut pc));
            let key = read_ref(code, &mut pc)?;
            let obj = read_ref(code, &mut pc)?;
            let default_off = read_u32(code, &mut pc);
            state.set_annotation(smid);

            // The key is always a `V`-const symbol.
            let sym_id = match key {
                DecodedRef::Value(k) => match state.constants.get(k as usize) {
                    Some(Ref::V(Native::Sym(id))) => *id,
                    _ => {
                        return Err(ExecutionError::NotValue(
                            smid,
                            "non-symbol key in LookupLit".to_string(),
                        ))
                    }
                },
                _ => {
                    return Err(ExecutionError::NotValue(
                        smid,
                        "non-symbol key in LookupLit".to_string(),
                    ))
                }
            };

            // The default is pre-encoded as an atom; wrap it as a closure.
            let default_closure = BcClosure::new(default_off, env);

            // Resolve the object (a local or global) to a closure.
            let (obj_slot, obj_value) = match obj {
                DecodedRef::Local(i) => (
                    (env, i as usize),
                    view.scoped(env)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_environment_index(i as usize))?,
                ),
                DecodedRef::Global(i) => (
                    (state.globals, i as usize),
                    view.scoped(state.globals)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_global_index(i as usize))?,
                ),
                DecodedRef::Value(_) => {
                    return Err(ExecutionError::NotCallable(
                        smid,
                        "native value".to_string(),
                        None,
                    ))
                }
            };
            let obj_closure = match obj_value {
                BcValue::Closure(obj_closure) => obj_closure,
                BcValue::Native(n) => return Err(not_callable_native(smid, view, &n)),
            };

            // Fast path: the object is already a WHNF block — look up now.
            // An unevaluated field is shared by `share_unevaluated`, as on
            // the forced path. No gating test reaches this with one
            // (eu-oaz72.94): the compiler binds each local `.key` object to
            // a per-use alias thunk, so a local arrives unforced and takes
            // the slow path; a WHNF object here is in practice an
            // already-forced prelude namespace global (blob mode), whose
            // thunk members are cheap CAFs such as `cal.epoch`.
            let is_block = decode_cons(prog, decoded, &obj_closure)
                .is_some_and(|(t, _)| t == DataConstructor::Block.tag());
            if is_block {
                state.current =
                    bc_lookup_in_block(prog, decoded, state, view, &obj_closure, sym_id)
                        .unwrap_or(BcValue::Closure(default_closure));
            } else {
                // Slow path: force the object, then do the lookup in the
                // LookupLitForce continuation.
                state.stack.push(BcContinuation::LookupLitForce {
                    key: sym_id,
                    smid,
                    default_closure,
                    annotation: state.annotation,
                });
                // Black-hole + Update if the object is a thunk, in the frame
                // it lives in: the local env, or the shared globals frame. A
                // prelude namespace (`set`, `str`, ...) is a global arity-0
                // thunk in blob mode; without the Update, every `set.size`
                // that reached it unforced rebuilt the namespace block
                // (eu-oaz72.94), as `enter_global` (eu-fhoo) prevents for a
                // plain reference.
                let (frame, i) = obj_slot;
                enter_slot(
                    state,
                    view,
                    prog,
                    decoded,
                    frame,
                    i,
                    BcValue::Closure(obj_closure),
                )?;
            }
        }
    }
    Ok(())
}

/// One machine step: dispatch on the current value.
///
/// - `Native` → return it into the top continuation.
/// - `Closure` with arity > 0 → `return_fun` (apply / partial / default).
/// - `Closure` with arity 0 → execute its code node.
pub fn step(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
) -> Result<(), ExecutionError> {
    enum Dispatch {
        Native(Native),
        Fun(Smid),
        Op,
    }
    let dispatch = match &state.current {
        BcValue::Native(n) => Dispatch::Native(n.clone()),
        BcValue::Closure(c) if c.arity() > 0 => Dispatch::Fun(c.annotation()),
        BcValue::Closure(_) => Dispatch::Op,
    };
    match dispatch {
        Dispatch::Native(n) => return_native(state, view, decoded, n),
        Dispatch::Fun(annotation) => {
            // Refresh `state.annotation` from the closure's own annotation
            // before dispatching, exactly as `handle_op`/`handle_op_predecoded`
            // do for an arity-0 closure. Without this, a remaining-arity
            // value (e.g. a partial application returned as the final WHNF of
            // a force) never passes through that refresh at all — `step`
            // routes it straight to `return_fun`, which can terminate the run
            // immediately (empty continuation stack) without ever touching
            // `state.annotation`. The stale annotation left over from
            // whatever internal node was last stepped then leaks into any
            // error raised against this value by its caller (e.g. `export`'s
            // `native_from_value`), rather than the value's own call-site
            // smid. So the annotation is refreshed unconditionally, before
            // the arity check (eu-gvci).
            if annotation.is_valid() {
                state.set_annotation(annotation);
            }
            return_fun(state, view, prog, decoded)
        }
        Dispatch::Op => handle_op(state, view, prog, decoded),
    }
}

// ════════════════════════════════════════════════════════════════════════
// Pre-decoded execution IR dispatch (EU_PREDECODE, bead eu-2sa6.13)
//
// The typed twin of `handle_op`/`step`: identical control flow and side
// effects, but every operand comes from a pre-decoded `Instr` record (and the
// side pools of `decoded`) instead of a byte read. Closures and continuations
// carry instruction *ordinals*, indexed straight into `decoded.instrs`. The
// shared runtime helpers (`return_data`/`return_fun`/`return_native`/
// `enter_*`/`partially_apply`/the io-run driver) build closures from ordinals
// too — the machine remaps every root offset table into ordinal space at load
// (see `BytecodeMachine::new`), so no helper needs a byte-vs-ordinal branch.
// ════════════════════════════════════════════════════════════════════════

/// Build an application's argument array from the `offsets` pool (App/
/// DirectApp). Each entry is the *ordinal* of a pre-decoded `OP_ATOM` node: a
/// lazy arg is a closure over that ordinal, *unless* it is a `Local` naming a
/// settled slot, in which case that value is passed straight through
/// (eu-wpswc); an eager (`FLAG_EAGER`) `Local` arg is always resolved directly
/// from the env. The typed twin of `make_arg_array`.
fn make_arg_array_pd(
    view: MutatorHeapView<'_>,
    decoded: &DecodedProgram,
    env: RefPtr<BcEnvFrame>,
    root_env: RefPtr<BcEnvFrame>,
    arg_ords: &[CodeRef],
    eager: bool,
) -> Result<Array<BcValue>, ExecutionError> {
    let mut array = Array::with_capacity(&view, arg_ords.len())?;
    for ord in arg_ords {
        let v = match decoded.instrs[*ord as usize].atom_ref() {
            DecodedRef::Local(i) => {
                let slot = view.scoped(env).get(&view, i as usize);
                match slot {
                    Some(v) if eager || bc_is_settled_pd(decoded, &v) => v,
                    Some(BcValue::Closure(c)) if c.update() => box_thunk_arg(
                        view,
                        env,
                        i as usize,
                        BcValue::Closure(c),
                        root_env,
                        decoded.arg_cell_template,
                    )?,
                    Some(_) => BcValue::Closure(BcClosure::new(*ord, env)),
                    None if eager => return Err(ExecutionError::BadEnvironmentIndex(i as usize)),
                    None => BcValue::Closure(BcClosure::new(*ord, env)),
                }
            }
            _ => BcValue::Closure(BcClosure::new(*ord, root_env)),
        };
        array.push(&view, v)?;
    }
    Ok(array)
}

/// Resolve a [`BcContinuation::BranchPredecoded`] run for `tag`: the body
/// ordinal for that tag, or `None` if the tag is out of range or has no branch.
/// Reads the off-heap `branches` pool by index (no per-Case GC allocation).
fn branch_pool_match(
    decoded: &DecodedProgram,
    branch_start: u32,
    branch_len: u16,
    min_tag: Tag,
    tag: Tag,
) -> Option<CodeRef> {
    if tag < min_tag {
        return None;
    }
    let idx = (tag - min_tag) as usize;
    if idx >= branch_len as usize {
        return None;
    }
    match decoded.branches[branch_start as usize + idx] {
        NO_BRANCH => None,
        ord => Some(ord),
    }
}

/// The data tags a [`BcContinuation::Branch`] table actually branches on, for
/// the "no branch for" error messages.
fn branch_table_expected(branch_table: &Array<Option<CodeRef>>, min_tag: Tag) -> Vec<u8> {
    (0..branch_table.len())
        .filter(|i| branch_table.get(*i).flatten().is_some())
        .map(|i| min_tag + i as u8)
        .collect()
}

/// The data tags a [`BcContinuation::BranchPredecoded`] run actually branches
/// on, for the "no branch for tag" error messages. Mirrors the byte path's
/// `Branch` error-list construction over the pool instead of a GC `Array`.
fn branch_pool_expected(
    decoded: &DecodedProgram,
    branch_start: u32,
    branch_len: u16,
    min_tag: Tag,
) -> Vec<u8> {
    (0..branch_len as usize)
        .filter(|i| decoded.branches[branch_start as usize + i] != NO_BRANCH)
        .map(|i| min_tag + i as u8)
        .collect()
}

/// Execute the current (arity-0) closure's node from its pre-decoded `Instr`.
/// The typed twin of [`handle_op`].
pub fn handle_op_predecoded(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
) -> Result<(), ExecutionError> {
    let closure = *state.current.as_closure().ok_or_else(|| {
        ExecutionError::Panic(state.annotation, "handle_op on a native value".to_string())
    })?;
    let env = closure.env();
    if closure.annotation().is_valid() {
        state.set_annotation(closure.annotation());
    }

    let ord = closure.code() as usize;

    // BV2 fold-in (design §3): `Op::Ann` is gone from dispatch. Its role — set
    // `state.annotation` before the wrapped node runs — is folded into every
    // op's prologue as a single `smids` side-table read, so an annotated node
    // carries its source location without a separate dispatch step. The
    // `DirectApp`/`LookupLit` inline smids live in the same table (recorded at
    // decode), so their arms no longer set the annotation themselves. Applied
    // only for a valid smid, exactly as the byte path set the annotation only
    // for the ops that carried one.
    let smid = decoded.smids[ord];
    if smid.is_valid() {
        state.set_annotation(smid);
    }

    let instr = decoded.instrs[ord];

    match instr.op {
        Op::Atom => match instr.atom_ref() {
            DecodedRef::Local(i) => {
                enter_local(state, view, prog, decoded, env, i as usize)?;
            }
            DecodedRef::Global(i) => {
                enter_global(state, view, prog, decoded, i as usize)?;
            }
            DecodedRef::Value(k) => {
                let native = match state.constants.get(k as usize) {
                    Some(Ref::V(n)) => n.clone(),
                    _ => {
                        return Err(ExecutionError::Panic(
                            state.annotation,
                            format!("bytecode: constant {k} missing or not a native"),
                        ))
                    }
                };
                return_native(state, view, decoded, native)?;
            }
        },
        Op::Cons => {
            let (start, len) = instr.pool();
            let atoms = instr.b as usize;
            return_data(
                state,
                view,
                prog,
                decoded,
                instr.tag_byte(),
                &decoded.refs[start..start + len],
                &decoded.offsets[atoms..atoms + len],
            )?;
        }
        Op::Bif => {
            let (start, len) = instr.pool();
            state.pending_bif = Some(instr.intrinsic_index());
            state.pending_bif_args = decoded.refs[start..start + len].iter().copied().collect();
        }
        Op::Case => {
            // Reference the decode-time branch run in the off-heap `branches`
            // pool by `(start, len)` — no per-Case GC `Array` rebuild (design
            // §1.2). `min_tag`/`fallback` (with the `NO_BRANCH` sentinel) and the
            // indices are inert, so the pushed continuation scans only its env.
            let (start, len) = instr.pool();
            state.stack.push(BcContinuation::BranchPredecoded {
                min_tag: instr.min_tag(),
                branch_start: start as u32,
                branch_len: len as u16,
                fallback: instr.b,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(instr.a, env));
        }
        Op::Seq => {
            state.stack.push(BcContinuation::SeqBind {
                body: instr.b,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(instr.a, env));
        }
        Op::Ann => {
            // BV2 (design §3): `Ann` is peeled at decode and never gets an
            // ordinal, so no `Instr` is ever an `Ann` — this arm is unreachable.
            unreachable!("Op::Ann is eliminated from the pre-decoded dispatch (BV2 §3)");
        }
        Op::FusedPrimop => {
            state.stack.push(BcContinuation::FusedPrimopLeft {
                primop_id: instr.primop_id(),
                right: instr.b,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(instr.a, env));
        }
        Op::BlackHole => {
            return Err(hole_error(state, env));
        }
        Op::App => {
            let (start, len) = instr.pool();
            let args = make_arg_array_pd(
                view,
                decoded,
                env,
                state.root_env,
                &decoded.offsets[start..start + len],
                instr.eager(),
            )?;
            let callable = instr.callable_ref();
            state.stack.push(BcContinuation::ApplyTo {
                args,
                callable_meta: None,
                annotation: state.annotation,
            });
            enter_callable(state, view, prog, decoded, env, callable)?;
        }
        Op::Let => {
            let (start, len) = instr.header_pool();
            state.allocs += len as u64;
            let mut array = Array::with_capacity(&view, len)?;
            let mut closed_cache: Option<RefPtr<BcEnvFrame>> = None;
            for h in &decoded.headers[start..start + len] {
                let close_env = if h.closed {
                    closed_env(view, state, &mut closed_cache, env, false)?
                } else {
                    env
                };
                array.push(
                    &view,
                    BcValue::Closure(BcClosure::close(&bc_info(h), close_env)),
                )?;
            }
            let new_env = view
                .alloc(BcEnvFrame::new(array, state.annotation, Some(env)))?
                .as_ptr();
            state.current = BcValue::Closure(BcClosure::new(instr.a, new_env));
        }
        Op::LetRec => {
            let (start, len) = instr.header_pool();
            state.allocs += len as u64;
            let mut array = Array::with_capacity(&view, len)?;
            for _ in 0..len {
                array.push(
                    &view,
                    BcValue::Closure(BcClosure::new(0, RefPtr::dangling())),
                )?;
            }
            let frame = view
                .alloc(BcEnvFrame::new(array.clone(), state.annotation, Some(env)))?
                .as_ptr();
            let mut closed_cache: Option<RefPtr<BcEnvFrame>> = None;
            for (i, h) in decoded.headers[start..start + len].iter().enumerate() {
                let close_env = if h.closed {
                    closed_env(view, state, &mut closed_cache, env, true)?
                } else {
                    frame
                };
                // SAFETY: array was pre-sized to `len` and i < len.
                unsafe {
                    array.set_unchecked(
                        i,
                        BcValue::Closure(BcClosure::close(&bc_info(h), close_env)),
                    );
                }
            }
            state.current = BcValue::Closure(BcClosure::new(instr.a, frame));
        }
        Op::DirectApp => {
            // Annotation already applied from the smid side table in the
            // prologue (BV2 §3), replacing the byte path's inline `Ann`.
            let (start, len) = instr.pool();
            let args = make_arg_array_pd(
                view,
                decoded,
                env,
                state.root_env,
                &decoded.offsets[start..start + len],
                instr.eager(),
            )?;
            let callable = instr.callable_ref();

            let (callee_env, callee) = match callable {
                DecodedRef::Local(i) => (
                    env,
                    view.scoped(env)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_environment_index(i as usize))?,
                ),
                DecodedRef::Global(i) => (
                    state.globals,
                    view.scoped(state.globals)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_global_index(i as usize))?,
                ),
                DecodedRef::Value(_) => {
                    return Err(ExecutionError::NotCallable(
                        state.annotation,
                        "native value".to_string(),
                        None,
                    ))
                }
            };
            let c = match callee {
                BcValue::Closure(c) => c,
                BcValue::Native(n) => return Err(not_callable_native(state.annotation, view, &n)),
            };

            if c.update() {
                state.stack.push(BcContinuation::ApplyTo {
                    args,
                    callable_meta: None,
                    annotation: state.annotation,
                });
                if let DecodedRef::Local(i) | DecodedRef::Global(i) = callable {
                    enter_slot(state, view, prog, decoded, callee_env, i as usize, callee)?;
                } else {
                    state.current = callee;
                }
            } else if c.arity() as usize == args.len() {
                state.current = BcValue::Closure(view.saturate_with_array(&c, args)?);
            } else {
                state.stack.push(BcContinuation::ApplyTo {
                    args,
                    callable_meta: None,
                    annotation: state.annotation,
                });
                state.current = callee;
            }
        }
        Op::Meta => {
            return_meta(
                state,
                view,
                prog,
                decoded,
                env,
                instr.first_ref(),
                instr.second_ref(),
            )?;
        }
        Op::DeMeta => {
            state.stack.push(BcContinuation::DeMeta {
                handler: instr.b,
                or_else: instr.c,
                environment: env,
                annotation: state.annotation,
            });
            state.current = BcValue::Closure(BcClosure::new(instr.a, env));
        }
        Op::LookupLit => {
            // Annotation already applied from the smid side table in the
            // prologue (BV2 §3); `smid` is kept here for the error messages.
            let smid = decoded.smids[ord];

            let sym_id = match instr.first_ref() {
                DecodedRef::Value(k) => match state.constants.get(k as usize) {
                    Some(Ref::V(Native::Sym(id))) => *id,
                    _ => {
                        return Err(ExecutionError::NotValue(
                            smid,
                            "non-symbol key in LookupLit".to_string(),
                        ))
                    }
                },
                _ => {
                    return Err(ExecutionError::NotValue(
                        smid,
                        "non-symbol key in LookupLit".to_string(),
                    ))
                }
            };

            let default_closure = BcClosure::new(instr.c, env);

            let (obj_slot, obj_value) = match instr.second_ref() {
                DecodedRef::Local(i) => (
                    (env, i as usize),
                    view.scoped(env)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_environment_index(i as usize))?,
                ),
                DecodedRef::Global(i) => (
                    (state.globals, i as usize),
                    view.scoped(state.globals)
                        .get(&view, i as usize)
                        .ok_or_else(|| bad_global_index(i as usize))?,
                ),
                DecodedRef::Value(_) => {
                    return Err(ExecutionError::NotCallable(
                        smid,
                        "native value".to_string(),
                        None,
                    ))
                }
            };
            let obj_closure = match obj_value {
                BcValue::Closure(obj_closure) => obj_closure,
                BcValue::Native(n) => return Err(not_callable_native(smid, view, &n)),
            };

            let is_block = decode_cons(prog, decoded, &obj_closure)
                .is_some_and(|(t, _)| t == DataConstructor::Block.tag());
            // Fast path: see the comment in `handle_op`.
            if is_block {
                state.current =
                    bc_lookup_in_block(prog, decoded, state, view, &obj_closure, sym_id)
                        .unwrap_or(BcValue::Closure(default_closure));
            } else {
                state.stack.push(BcContinuation::LookupLitForce {
                    key: sym_id,
                    smid,
                    default_closure,
                    annotation: state.annotation,
                });
                let (frame, i) = obj_slot;
                enter_slot(
                    state,
                    view,
                    prog,
                    decoded,
                    frame,
                    i,
                    BcValue::Closure(obj_closure),
                )?;
            }
        }
    }
    Ok(())
}

/// The byte offset a static-peel helper reads from for closure `c`. Under
/// pre-decode the closure carries an instruction ordinal, so recover its byte
/// offset via `decoded.off_of`; on the byte path `decoded` is empty (a
/// `DecodedProgram::default()`) and the code field is already a byte offset.
/// Lets every byte-stream peeker (`decode_cons`, the io-run driver, the
/// intrinsic-support helpers) work unchanged under either dispatch path — only
/// this entry conversion differs.
#[inline]
fn peek_pc(decoded: &DecodedProgram, c: &BcClosure) -> usize {
    if decoded.off_of.is_empty() {
        c.code() as usize
    } else {
        decoded.byte_off(c.code())
    }
}

/// The `code` field for a closure a static-peel helper builds over a child byte
/// offset it read from the byte stream: an ordinal under pre-decode (so the
/// closure dispatches / re-peels uniformly), the byte offset itself on the byte
/// path.
#[inline]
fn peek_code_ref(decoded: &DecodedProgram, byte_off: CodeRef) -> CodeRef {
    if decoded.off_of.is_empty() {
        byte_off
    } else {
        decoded.ordinal(byte_off)
    }
}

/// The best available source annotation for a closure about to be forced —
/// used as the fallback stamped on its `Update` continuation when the
/// forcing site itself has no live annotation (`state.annotation` invalid at
/// push time; e.g. a value reached via native Rust code, such as the
/// document-render walk, rather than a compiled call/reference site).
///
/// A `Thunk`/`Value`/`Closing` `LambdaForm` header carries no smid of its own
/// (`BcClosure::annotation()` returns `Smid::default()` for those kinds —
/// only `Lambda` headers carry one) — the compiler instead wraps the thunk's
/// body in a leading `Ann` node. Byte dispatch keeps that `Op::Ann` in the
/// stream, so peek it directly at the closure's byte offset; pre-decode folds
/// `Op::Ann` out of dispatch at decode time (BV2 design §3), recording its
/// smid in the `smids` side table at the *body's own* ordinal instead — and
/// `closure.code()` under pre-decode already *is* that ordinal (an `Ann`
/// offset is aliased straight to its body's ordinal and never gets one of its
/// own), so no byte-peek is needed on that path (eu-1tkk.7.18).
///
/// A binding group can sit ahead of that `Ann` — e.g. the inliner's
/// argument-sharing `Let` (eu-gua64) wraps `Ann(App)` as `Let(...,
/// Ann(App))` when a callee's non-duplicable argument is used more than
/// once — which hides the leading `Ann` from a single-node peek and
/// silently drops the annotation (eu-7fjiq). Unlike `Op::Ann`, `Op::Let`/
/// `Op::LetRec` are NOT folded out of dispatch — they allocate bindings and
/// must still run — so this walks *past* them to find the annotation without
/// touching how `ordinal_for`/`step`/`step_predecoded` treat them. Repeated
/// inlining can stack more than one such wrapper, so the walk loops rather
/// than peeking just one level.
fn target_annotation(
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
    closure: &BcClosure,
) -> Smid {
    if closure.annotation().is_valid() {
        return closure.annotation();
    }
    if decoded.off_of.is_empty() {
        let code = prog.code.as_slice();
        let mut off = closure.code() as usize;
        loop {
            if off >= code.len() {
                return Smid::default();
            }
            match Op::from_u8(code[off]) {
                Some(Op::Ann) => {
                    let mut pc = off + 1;
                    return Smid::from(read_u32(code, &mut pc));
                }
                Some(Op::Let) | Some(Op::LetRec) => {
                    // `[op][u32 count][count * form header][u32 body_off]` —
                    // skip past the bindings to the trailing body offset
                    // (mirrors the `Op::Let`/`Op::LetRec` decode in `step`).
                    let mut pc = off + 1;
                    let count = read_u32(code, &mut pc) as usize;
                    for _ in 0..count {
                        read_form_header(code, &mut pc);
                    }
                    off = read_u32(code, &mut pc) as usize;
                }
                _ => return Smid::default(),
            }
        }
    } else {
        let mut ord = closure.code() as usize;
        loop {
            match decoded.smids.get(ord).copied() {
                Some(smid) if smid.is_valid() => return smid,
                Some(_) => {}
                None => return Smid::default(),
            }
            match decoded.instrs.get(ord).map(|i| i.op) {
                Some(Op::Let) | Some(Op::LetRec) => {
                    // `Instr::a` holds the body ordinal for Let/LetRec
                    // (`predecode.rs` `Decoder::decode_node`), so follow it
                    // rather than re-parsing the byte stream.
                    ord = decoded.instrs[ord].a as usize;
                }
                _ => return Smid::default(),
            }
        }
    }
}

/// The pre-decoded twin of [`step`]: dispatch on the current value, routing an
/// arity-0 closure through [`handle_op_predecoded`].
pub fn step_predecoded(
    state: &mut BcMachineState,
    view: MutatorHeapView<'_>,
    prog: &BytecodeProgram,
    decoded: &DecodedProgram,
) -> Result<(), ExecutionError> {
    enum Dispatch {
        Native(Native),
        Fun(Smid),
        Op,
    }
    let dispatch = match &state.current {
        BcValue::Native(n) => Dispatch::Native(n.clone()),
        BcValue::Closure(c) if c.arity() > 0 => Dispatch::Fun(c.annotation()),
        BcValue::Closure(_) => Dispatch::Op,
    };
    match dispatch {
        Dispatch::Native(n) => return_native(state, view, decoded, n),
        Dispatch::Fun(annotation) => {
            // See the identical fix in `step` (eu-gvci) — refresh before
            // dispatch.
            if annotation.is_valid() {
                state.set_annotation(annotation);
            }
            return_fun(state, view, prog, decoded)
        }
        Dispatch::Op => handle_op_predecoded(state, view, prog, decoded),
    }
}

// Test-only override for which dispatch path `BytecodeMachine::new` selects
// (eu-ntwg.3, the 3-mode differential gate). Production construction always
// reads `EU_PREDECODE` via `predecode_enabled()`; the differential harness
// needs to build a byte-path machine and a pre-decoded machine in the same
// process without racing on that process-global env var across parallel
// `cargo test` threads, so it uses a thread-local override instead. A
// `thread_local` gives each test thread independent state, and `None` (the
// default) falls back to `predecode_enabled()` — byte-identical to
// production behaviour when the override is never used.
#[cfg(test)]
thread_local! {
    static PREDECODE_OVERRIDE: std::cell::Cell<Option<bool>> = const { std::cell::Cell::new(None) };
}

/// Run `f` with the pre-decoded dispatch path forced to `force` for any
/// `BytecodeMachine::new` call made on this thread during `f`, regardless of
/// `EU_PREDECODE`. `#[cfg(test)]`-only; used by the differential harness
/// (eu-ntwg.3) to construct byte-path and pre-decoded machines side by side.
#[cfg(test)]
pub(crate) fn with_predecode_override<T>(force: bool, f: impl FnOnce() -> T) -> T {
    // RAII guard so the override is cleared even if `f` panics (e.g. an
    // `.expect()` on a failed build) — an unwinding panic must not leak a
    // forced dispatch mode into whichever test runs next on this thread.
    struct Guard;
    impl Drop for Guard {
        fn drop(&mut self) {
            PREDECODE_OVERRIDE.with(|c| c.set(None));
        }
    }
    PREDECODE_OVERRIDE.with(|c| c.set(Some(force)));
    let _guard = Guard;
    f()
}

#[cfg(not(test))]
fn resolve_predecode() -> bool {
    super::predecode_enabled()
}

#[cfg(test)]
fn resolve_predecode() -> bool {
    PREDECODE_OVERRIDE
        .with(|c| c.get())
        .unwrap_or_else(super::predecode_enabled)
}

/// The bytecode execution machine: owns the heap, program and machine state,
/// and drives the `step` dispatch loop with periodic GC (spec §6).
///
/// Intrinsic (`Bif`) dispatch runs through a [`BcBifContext`].
pub struct BytecodeMachine<'a> {
    heap: Heap,
    program: BytecodeProgram,
    state: BcMachineState,
    metrics: Metrics,
    clock: Clock,
    dump_heap: bool,
    /// Symbol pool (interned symbols), shared with intrinsic dispatch.
    symbol_pool: SymbolPool,
    /// Regex cache used by string intrinsics.
    rcache: LruCache<String, Regex>,
    /// Whether `__EXPECT` failures return `false` rather than panicking.
    test_mode: bool,
    /// Intrinsic implementations, indexed by intrinsic index (spec §6.3).
    intrinsics: Vec<&'a dyn StgIntrinsic>,
    /// Output emitter.
    emitter: Box<dyn Emitter + 'a>,
    /// Active `render-as` capture emitters (a stack); emit BIFs route to the
    /// top one when non-empty, else to `emitter`.
    capture_emitters: Vec<OwnedCaptureEmitter>,
    /// Pre-decoded IR (EU_PREDECODE, eu-2sa6.13): when true, dispatch runs the
    /// typed `Instr` records in `decoded` instead of re-reading the byte
    /// stream. Off ⇒ byte-identical current behaviour.
    predecode: bool,
    /// Pre-decoded program (empty unless `predecode`). Holds no GC pointers and
    /// is never scanned by the collector — code stays off the GC heap.
    decoded: DecodedProgram,
}

impl<'a> BytecodeMachine<'a> {
    /// Build a machine for an encoded program rooted at `root_off`. A
    /// `heap_limit_mib` of 0 means an unbounded managed heap. `intrinsics`
    /// must be indexed by intrinsic index (e.g. `runtime.intrinsics()`).
    pub fn new(
        mut program: BytecodeProgram,
        root_off: CodeRef,
        global_forms: &[GlobalForm],
        intrinsics: Vec<&'a dyn StgIntrinsic>,
        emitter: Box<dyn Emitter + 'a>,
        heap_limit_mib: usize,
        test_mode: bool,
    ) -> Result<Self, ExecutionError> {
        let heap = if heap_limit_mib == 0 {
            Heap::new()
        } else {
            Heap::with_limit(heap_limit_mib)
        };
        let mut pool = SymbolPool::new();

        // Pre-decoded IR (eu-2sa6.13): decode the whole program once into typed
        // `Instr` records + side pools, then remap `program`'s root offset
        // tables into ordinal space so the shared runtime helpers
        // (`return_data`/`partially_apply`/the io-run driver) build closures
        // whose `code` is an ordinal without any per-helper byte-vs-ordinal
        // branch. The byte stream stays as the blob wire format but is not read
        // by the pre-decoded dispatch path.
        let predecode = resolve_predecode();
        let decoded = if predecode {
            let d = decode_program(&program, root_off, global_forms)?;
            program.blackhole = d.blackhole;
            program.templates = d.templates.clone();
            program.meta_template = d.meta_template;
            program.apply1_template = d.apply1_template;
            program.apply2_template = d.apply2_template;
            program.producer_tail_template = d.producer_tail_template;
            program.cell_template = d.cell_template;
            program.arg_cell_template = d.arg_cell_template;
            program.pap = d.pap.clone();
            d
        } else {
            DecodedProgram::default()
        };
        // The program root and each global-form body, in whichever space the
        // active dispatch reads (ordinal under `predecode`, byte offset else).
        let root_entry = if predecode { decoded.root } else { root_off };

        let (constants, root_env, globals) = {
            let view = MutatorHeapView::new(&heap);
            let constants = program.prepare_constants(view, &mut pool)?;
            let root_env = view.alloc(BcEnvFrame::default())?.as_ptr();
            // The globals frame holds one closure per encoded global form.
            // Cross-global references compile to `Ref::G(i)` (resolved against
            // this frame), so the closures need only close over `root_env`.
            let globals = if global_forms.is_empty() {
                root_env
            } else {
                view.frame_from_values(
                    global_forms.iter().enumerate().map(|(i, gf)| {
                        let entry = if predecode {
                            decoded.global_entries[i]
                        } else {
                            gf.entry
                        };
                        BcValue::Closure(BcClosure::close(
                            &form_info(gf.kind, gf.arity, gf.smid, entry),
                            root_env,
                        ))
                    }),
                    global_forms.len(),
                    root_env,
                    Smid::default(),
                )?
            };
            (constants, root_env, globals)
        };
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(root_entry, root_env)),
            globals,
            root_env,
            constants,
        );
        state.blackhole = program.blackhole;
        Ok(BytecodeMachine {
            heap,
            program,
            state,
            metrics: Metrics::default(),
            clock: Clock::default(),
            dump_heap: false,
            symbol_pool: pool,
            rcache: LruCache::new(
                NonZeroUsize::new(100).expect("regex cache size must be non-zero"),
            ),
            test_mode,
            intrinsics,
            emitter,
            capture_emitters: Vec::new(),
            predecode,
            decoded,
        })
    }

    /// Run to termination (or `limit` ticks), returning the process exit
    /// code. Polls for GC every 500 ticks (spec §6).
    pub fn run(&mut self, limit: Option<usize>) -> Result<Option<u8>, ExecutionError> {
        // The profiled loop is a separate instantiation, selected once per
        // run, so the unprofiled loop carries no profiling code (eu-oaz72.37).
        if self.state.profiler.is_some() {
            self.run_loop::<true>(limit)
        } else {
            self.run_loop::<false>(limit)
        }
    }

    fn run_loop<const PROFILE: bool>(
        &mut self,
        limit: Option<usize>,
    ) -> Result<Option<u8>, ExecutionError> {
        self.clock.switch(ThreadOccupation::Mutator);
        let gc_check_freq: u32 = 500;
        let mut gc_countdown: u32 = gc_check_freq;

        while !self.state.terminated {
            if let Some(limit) = limit {
                if self.metrics.ticks() as usize >= limit {
                    return Err(ExecutionError::DidntTerminate(limit));
                }
            }
            gc_countdown -= 1;
            if gc_countdown == 0 {
                gc_countdown = gc_check_freq;
                gc_poll(
                    &mut self.state,
                    &mut self.heap,
                    &mut self.clock,
                    &self.metrics,
                    self.dump_heap,
                )?;
            }
            let dispatched = self.dispatch();
            if PROFILE {
                profile_tick(&mut self.state, &self.heap);
            }
            dispatched?;
            if self.heap.take_poll_request() {
                gc_countdown = 1;
            }
        }

        // The stack has unwound since the last poll: collect now if the
        // policy asks, with the same heap-limit checks (eu-oaz72.91).
        let collected = collect_if_due(
            &mut self.state,
            &mut self.heap,
            &mut self.clock,
            &self.metrics,
            self.dump_heap,
        );
        self.clock.stop();
        collected?;
        Ok(self.exit_code())
    }

    /// Turn on source-level profiling (`eu run --profile`, eu-oaz72.37)
    /// from this point on; `folded` also samples folded stacks. Every later
    /// `run`/force loop takes its profiled instantiation.
    pub fn enable_profiler(&mut self, folded: bool) {
        self.state.profiler = Some(Box::new(Profiler::new(
            self.state.allocs,
            self.heap.bytes_allocated(),
            folded,
        )));
    }

    /// The accumulated profile, if profiling was enabled.
    pub fn profiler(&self) -> Option<&Profiler> {
        self.state.profiler.as_deref()
    }

    /// Machine metrics (ticks, max stack) accumulated across every phase.
    /// Note: allocation counts live on the shared machine state (see
    /// [`Self::allocs`]) because they are recorded inside the free `handle_op`
    /// dispatch, which has no access to the metrics record.
    pub fn metrics(&self) -> &Metrics {
        &self.metrics
    }

    /// Closures allocated by `let`/`letrec` across every execution phase,
    /// as reported by `-S`.
    pub fn allocs(&self) -> u64 {
        self.state.allocs
    }

    /// GC / occupation timings.
    pub fn clock(&self) -> &Clock {
        &self.clock
    }

    /// Heap statistics (blocks, LOBs, collection counts).
    pub fn heap_stats(&self) -> HeapStats {
        self.heap.stats()
    }

    /// One dispatch step over the shared machine state (the free `step`),
    /// followed by the deferred `Bif` dispatch tail (spec §6.3): when the
    /// `Bif` arm captured an intrinsic, run it through a [`BcBifContext`].
    fn dispatch(&mut self) -> Result<(), ExecutionError> {
        self.metrics.tick();
        self.metrics.stack(self.state.stack.len());
        {
            let view = MutatorHeapView::new(&self.heap);
            // Attach the env/stack traces at the raise point, before
            // unwinding.
            let res = if self.predecode {
                step_predecoded(&mut self.state, view, &self.program, &self.decoded)
            } else {
                step(&mut self.state, view, &self.program, &self.decoded)
            };
            if let Err(e) = res {
                return Err(traced_once(&self.state, view, e));
            }
        }

        if let Some(idx) = self.state.pending_bif.take() {
            // Materialise the captured arg refs (there is no live code node to
            // re-read) and push a rooted `BifFrame` holding the
            // env + args, so a collection triggered by an intrinsic force
            // forwards both across the dispatch (eu-zryh). The Bif closure is
            // still `current`; its env holds the (strict, pre-evaluated) args
            // that `Ref::L` operands index into.
            let args = materialize_bif_args(&mut self.state);
            let env = self
                .state
                .current
                .as_closure()
                .map(|c| c.env())
                .unwrap_or(self.state.root_env);
            self.state.bif_frames.push(BifFrame { env, args });
            let bif = self.intrinsics[idx as usize];
            // SAFETY: the view borrows the heap only for the `execute` call and
            // is not retained; `ctx` also holds `&mut heap` for a possible
            // nested `evaluate_to_whnf`.
            let view = unsafe { MutatorHeapView::from_raw_heap(&self.heap as *const Heap) };
            // Borrow the rooted args by raw pointer so the `&mut state` in `ctx`
            // can coexist. A GC during `execute` rewrites the `BifFrame` in
            // place (the `Vec<Ref>` buffer address is stable — pushing a nested
            // frame may move the `BifFrame` struct but not its args buffer), so
            // the slice stays valid and its `Ref::V` pointers are forwarded.
            let args_ptr: *const [Ref] = self
                .state
                .bif_frames
                .last()
                .expect("bif frame just pushed")
                .args
                .as_slice();
            let call = self.heap.enter_call();
            // Scope `ctx`/`emitter` so their `&mut self` borrows are released
            // before we build the error trace (which reborrows `self.state`).
            let bif_result = {
                let mut ctx = BcBifContext {
                    state: &mut self.state,
                    program: &self.program,
                    symbol_pool: &mut self.symbol_pool,
                    rcache: &mut self.rcache,
                    test_mode: self.test_mode,
                    heap: &mut self.heap,
                    intrinsics: &self.intrinsics,
                    metrics: &mut self.metrics,
                    clock: &mut self.clock,
                    dump_heap: self.dump_heap,
                    predecode: self.predecode,
                    decoded: &self.decoded,
                };
                // Emit BIFs route to the active capture emitter, else the main one.
                let emitter: &mut dyn Emitter = match self.capture_emitters.last_mut() {
                    Some(capture) => capture,
                    None => self.emitter.as_mut(),
                };
                // SAFETY: see the `args_ptr` comment — the slice aliases the
                // rooted frame, which is only read (never resized) during
                // the call; GC updates it in place.
                unsafe { bif.call(&mut ctx, view, emitter, args_ptr) }
            };
            self.heap.leave_call(call);
            if let Some(frame) = self.state.bif_frames.pop() {
                recycle_bif_args(&mut self.state, frame);
            }
            // The Bif closure is still `current`, so its env yields the trace
            // at the raise point.
            if let Err(e) = bif_result {
                let e = e.locate_heap_limit(self.state.annotation);
                let view = MutatorHeapView::new(&self.heap);
                return Err(attach_trace(&self.state, view, e));
            }
        }

        if let Some(result) = step_captures(&mut self.state, &mut self.capture_emitters)? {
            let view = MutatorHeapView::new(&self.heap);
            let ptr = view.alloc(HeapString::from_str(&view, &result)?)?.as_ptr();
            // `RENDER_TO_STRING` returns here, not through its wrapper: box the
            // string as `machine_return_str` does.
            self.state.current = self.build_data(
                DataConstructor::BoxedString.tag(),
                &[BcValue::Native(Native::Str(ptr))],
            )?;
        }
        Ok(())
    }

    /// Recover the emitter after a run (so the caller can `stream_end` and
    /// read its output), replacing it with a `NullEmitter`.
    pub fn take_emitter(&mut self) -> Box<dyn Emitter + 'a> {
        std::mem::replace(&mut self.emitter, Box::new(NullEmitter))
    }

    /// The events recorded by the active emitter (empty unless it is a
    /// `CapturingEmitter`, e.g. under test). Test-only assertion helper.
    #[cfg(test)]
    pub fn captures(&self) -> &[crate::eval::emit::Event] {
        self.emitter.captures()
    }

    /// The process exit code from a terminated machine's result value
    /// (a numeric result is the code, a
    /// tag-0 success constructor exits 0, anything else exits 1).
    fn exit_code(&self) -> Option<u8> {
        if !self.state.terminated {
            return None;
        }
        Some(match &self.state.current {
            BcValue::Native(Native::Num(n)) => {
                n.as_i64().and_then(|i| u8::try_from(i).ok()).unwrap_or(1)
            }
            BcValue::Native(_) => 1,
            // A function is not the success constructor, even when its body
            // is one (eu-cvntu).
            BcValue::Closure(c) if c.arity() > 0 => 1,
            BcValue::Closure(c) => {
                let mut pc = peek_pc(&self.decoded, c);
                match Op::from_u8(read_u8(&self.program.code, &mut pc)) {
                    Some(Op::Cons) if read_u8(&self.program.code, &mut pc) == 0 => 0,
                    _ => 1,
                }
            }
        })
    }

    /// Force a collection now (tests: prove the root set survives GC).
    #[cfg(test)]
    fn gc_now(&mut self) {
        gc_collect(
            &mut self.state,
            &mut self.heap,
            &mut self.clock,
            self.dump_heap,
        );
    }
}

// ── io-run driver support (spec §6; eu-lka7) ────────────────────────────────
//
// The public surface the bytecode io-run driver (`driver::bytecode_io_run`)
// needs to drive the IO monad: yield inspection, GC-safe stashing, re-entry,
// re-entrant WHNF sub-evaluation, and the data-synthesis / navigation helpers
// that build IO result values and read IO action spec blocks.
impl BytecodeMachine<'_> {
    /// Whether the machine has yielded on an IO constructor at the top.
    pub fn io_yielded(&self) -> bool {
        self.state.yielded_io
    }

    /// Drain diagnostic messages recorded during this run (see
    /// `BcMachineState::diagnostics` doc). Leaves the buffer empty for the
    /// next run.
    pub fn take_diagnostics(&mut self) -> Vec<String> {
        std::mem::take(&mut self.state.diagnostics)
    }

    /// Drain the fields that the output left out.
    pub fn take_omissions(&mut self) -> IndexSet<Omission> {
        std::mem::take(&mut self.state.omissions)
    }

    /// The current source annotation (stamped onto IO errors).
    pub fn annotation(&self) -> Smid {
        self.state.annotation
    }

    /// The most recent **valid** source annotation, for error reporting when
    /// the live annotation has been reset by unstamped (prelude) code — see
    /// [`BcMachineState::last_annotation`].
    pub fn last_annotation(&self) -> Smid {
        self.state.last_annotation
    }

    /// See [`BcMachineState::fallback_annotation`].
    pub fn fallback_annotation(&self) -> Smid {
        self.state.fallback_annotation()
    }

    /// Supply the bitset of user-file Smids (from
    /// `SourceMap::user_location_mask`) that selects which locations the
    /// error-reporting fallback remembers (eu-oaz72.202).
    pub fn set_user_location_mask(&mut self, mask: Vec<u64>) {
        self.state.user_locations = mask.into_boxed_slice();
    }

    /// The current machine value (a clone; GC roots stay in the state).
    pub fn current(&self) -> BcValue {
        self.state.current.clone()
    }

    /// Whether the machine has terminated (reached WHNF with an empty
    /// continuation stack). Test-only assertion helper.
    #[cfg(test)]
    pub fn terminated(&self) -> bool {
        self.state.terminated
    }

    /// The terminated machine's current value as a bare native, if it is one (a
    /// data-constructor closure, e.g. a boxed number, is not). Test-only
    /// assertion helper: a bytecode native has no code to live in, so there is
    /// no indirection to follow — it is simply the current value or it isn't.
    #[cfg(test)]
    pub fn native_return(&self) -> Option<Native> {
        if !self.state.terminated {
            return None;
        }
        match &self.state.current {
            BcValue::Native(n) => Some(n.clone()),
            BcValue::Closure(_) => None,
        }
    }

    /// Retrieve a native string return value if it exists. Test-only
    /// assertion helper.
    #[cfg(test)]
    pub fn string_return(&self) -> Option<String> {
        if !self.state.terminated {
            return None;
        }
        if let BcValue::Native(Native::Str(rp)) = &self.state.current {
            let view = MutatorHeapView::new(&self.heap);
            Some((*view.scoped(*rp)).as_str().to_string())
        } else {
            None
        }
    }

    /// The current value as a boolean, if it is one. Test-only assertion
    /// helper.
    #[cfg(test)]
    pub fn bool_return(&self) -> Option<bool> {
        if !self.state.terminated {
            return None;
        }
        let c = self.state.current.as_closure()?;
        let (tag, _) = decode_cons(&self.program, &self.decoded, c)?;
        if tag == DataConstructor::BoolTrue.tag() {
            Some(true)
        } else if tag == DataConstructor::BoolFalse.tag() {
            Some(false)
        } else {
            None
        }
    }

    /// Whether the current value is unit. Test-only assertion helper.
    #[cfg(test)]
    pub fn unit_return(&self) -> bool {
        if !self.state.terminated {
            return false;
        }
        let Some(c) = self.state.current.as_closure() else {
            return false;
        };
        matches!(
            decode_cons(&self.program, &self.decoded, c),
            Some((tag, _)) if tag == DataConstructor::Unit.tag()
        )
    }

    /// The empty root environment frame.
    pub fn root_env(&self) -> RefPtr<BcEnvFrame> {
        self.state.root_env
    }

    /// Intern a symbol into the machine's pool, returning its id.
    pub fn intern_symbol(&mut self, s: &str) -> SymbolId {
        self.symbol_pool.intern(s)
    }

    /// Push a value onto the GC-visible stash (a root across `run`/WHNF calls).
    pub fn stash_push(&mut self, value: BcValue) {
        self.state.stash.push(value);
    }

    /// Pop the top stashed value.
    pub fn stash_pop(&mut self) -> BcValue {
        self.state
            .stash
            .pop()
            .expect("bytecode io-run stash underflow")
    }

    /// Peek a stashed value `depth` slots from the top (0 = top).
    pub fn stash_peek(&self, depth: usize) -> BcValue {
        let len = self.state.stash.len();
        self.state.stash[len - 1 - depth].clone()
    }

    /// Resume execution with a new value after an IO yield: clear the
    /// terminated / yielded flags and re-seat `current`. A subsequent `run`
    /// drives from the new value.
    pub fn resume(&mut self, value: BcValue) {
        self.state.terminated = false;
        self.state.yielded_io = false;
        self.state.current = value;
    }

    /// The IO constructor tag the machine yielded on, or `None` if it has not
    /// yielded on an IO constructor.
    pub fn yielded_io_tag(&self) -> Option<Tag> {
        if !self.state.yielded_io {
            return None;
        }
        let c = self.state.current.as_closure()?;
        decode_cons(&self.program, &self.decoded, c).map(|(tag, _)| tag)
    }

    /// Resolve the argument values of the IO constructor the machine yielded
    /// on, in declaration order. `None` if it has not yielded on one.
    pub fn yielded_io_args(&self) -> Option<Vec<BcValue>> {
        if !self.state.yielded_io {
            return None;
        }
        let view = MutatorHeapView::new(&self.heap);
        let c = *self.state.current.as_closure()?;
        let (_, offsets) = decode_cons(&self.program, &self.decoded, &c)?;
        let code = self.program.code.as_slice();
        let mut out = Vec::with_capacity(offsets.len());
        for off in offsets {
            let dref = arg_ref(code, off).ok()?;
            let v = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                dref,
            )
            .ok()?;
            out.push(v);
        }
        Some(out)
    }

    /// Evaluate `value` to WHNF on a fresh continuation stack, then restore the
    /// IO yield state so the driver sees a consistent post-yield machine.
    /// Errors if the sub-evaluation itself yields an IO constructor (spec
    /// fields are pure).
    pub fn evaluate_to_whnf_for_io(&mut self, value: BcValue) -> Result<BcValue, ExecutionError> {
        // Shared suspend/stash/swap choreography (eu-apn7). The io path forces
        // the yield state (`terminated`/`yielded_io` = true) on exit so the
        // driver sees a consistent post-yield machine, whether or not the
        // sub-run errored.
        let _ = enter_whnf_subrun(&mut self.state, value);
        let run_result = self.drive_whnf();
        exit_whnf_subrun(
            &mut self.state,
            run_result,
            true,
            true,
            Some("bytecode: IO spec field evaluation unexpectedly yielded an IO constructor"),
        )
    }

    /// The re-entrant dispatch loop for `evaluate_to_whnf_for_io`: drives
    /// `dispatch` (which runs the deferred `Bif` tail + capture lifecycle)
    /// until the sub-evaluation terminates. Mirrors `run` — both the loop body
    /// and, crucially, its tail: the clock is **stopped** on return so the
    /// mutator segment does not keep ticking after the sub-run ends.
    ///
    /// `evaluate_to_whnf_for_io` is invoked directly by the io-run driver
    /// (`bytecode_io_run`), which then blocks on a subprocess wait (`run_spec`)
    /// before re-entering the machine. If the clock were left running in the
    /// mutator segment (as it was before eu-yhih), that blocking wait would be
    /// committed to VM-Mutator on the next `switch`, so an IO-dominated
    /// program's whole subprocess wait would be mis-attributed to the mutator —
    /// contradicting the `-S` top bar's "IO ~100%". So the clock stops
    /// here, as it does at the tail of `run`.
    fn drive_whnf(&mut self) -> Result<(), ExecutionError> {
        if self.state.profiler.is_some() {
            self.drive_whnf_loop::<true>()
        } else {
            self.drive_whnf_loop::<false>()
        }
    }

    fn drive_whnf_loop<const PROFILE: bool>(&mut self) -> Result<(), ExecutionError> {
        self.clock.switch(ThreadOccupation::Mutator);
        let gc_check_freq: u32 = 500;
        let mut gc_countdown: u32 = gc_check_freq;
        while !self.state.terminated {
            gc_countdown -= 1;
            if gc_countdown == 0 {
                gc_countdown = gc_check_freq;
                gc_poll(
                    &mut self.state,
                    &mut self.heap,
                    &mut self.clock,
                    &self.metrics,
                    self.dump_heap,
                )?;
            }
            let dispatched = self.dispatch();
            if PROFILE {
                profile_tick(&mut self.state, &self.heap);
            }
            dispatched?;
            if self.heap.take_poll_request() {
                gc_countdown = 1;
            }
        }

        // The stack has unwound since the last poll: collect now if the
        // policy asks, with the same heap-limit checks (eu-oaz72.91).
        let collected = collect_if_due(
            &mut self.state,
            &mut self.heap,
            &mut self.clock,
            &self.metrics,
            self.dump_heap,
        );
        self.clock.stop();
        collected?;
        Ok(())
    }

    /// Statically peel an `IoAction` spec block.
    ///
    /// The spec block produced by `io.shell`/`io.exec`/`io.fail` is a
    /// `let`-bound `Meta(tag, block-thunk)` value whose field refs are relative
    /// to the **let frame** (the container), while the `Meta` closure's own env
    /// is the enclosing scope. Forcing the `Meta` naively resolves its body ref
    /// against the wrong (own) env — grabbing an enclosing binding rather than
    /// the block — so we follow `OP_ATOM` indirections tracking the container
    /// frame, and when we reach a `Meta` resolve its body ref against that
    /// container, yielding the block-thunk closure (whose own env is correct
    /// for its interior refs). For parameterised (App-thunk) spec blocks
    /// (`io.shell-with`, `io.exec-with`) no static `Meta` is visible; the spec
    /// is returned unchanged and forcing it evaluates the application to the
    /// block directly (the machine strips the `Meta` as nothing consumes it).
    /// A function (a closure of arity > 0) is returned unchanged too: its
    /// `OP_ATOM` body is not an indirection (eu-xr446).
    pub fn peel_io_spec(&self, spec: BcValue) -> BcValue {
        let view = MutatorHeapView::new(&self.heap);
        let code = self.program.code.as_slice();
        let mut current = spec;
        let mut container: Option<RefPtr<BcEnvFrame>> = None;
        for _ in 0..ATOM_HOP_LIMIT {
            let c = match &current {
                // A function is not a spec indirection (see `value_symbol`):
                // hand it back unchanged (eu-xr446).
                BcValue::Closure(c) if c.arity() > 0 => break,
                BcValue::Closure(c) => *c,
                BcValue::Native(_) => break,
            };
            let mut pc = peek_pc(&self.decoded, &c);
            match Op::from_u8(read_u8(code, &mut pc)) {
                Some(Op::Atom) => {
                    let Ok(dref) = read_ref(code, &mut pc) else {
                        break;
                    };
                    match dref {
                        DecodedRef::Local(i) => {
                            let env = c.env();
                            match view.scoped(env).get(&view, i as usize) {
                                Some(inner) => {
                                    container = Some(env);
                                    current = inner;
                                }
                                None => break,
                            }
                        }
                        DecodedRef::Global(i) => {
                            match view.scoped(self.state.globals).get(&view, i as usize) {
                                Some(inner) => current = inner,
                                None => break,
                            }
                        }
                        DecodedRef::Value(_) => break,
                    }
                }
                Some(Op::Ann) => {
                    // Source annotation: transparent to spec navigation.
                    let _smid = read_u32(code, &mut pc);
                    let body_off = read_u32(code, &mut pc);
                    current = BcValue::Closure(BcClosure::new(
                        peek_code_ref(&self.decoded, body_off),
                        c.env(),
                    ));
                }
                Some(Op::Meta) => {
                    let _meta_off = read_u32(code, &mut pc);
                    let body_off = read_u32(code, &mut pc);
                    let Ok(body_ref) = arg_ref(code, body_off) else {
                        break;
                    };
                    // Resolve the body against the container frame (the let
                    // frame that holds this Meta binding), falling back to the
                    // Meta's own env when reached without an indirection.
                    let env = container.unwrap_or_else(|| c.env());
                    match resolve_ref(
                        view,
                        &self.state.constants,
                        env,
                        self.state.globals,
                        body_ref,
                    ) {
                        Ok(body) => return body,
                        Err(_) => break,
                    }
                }
                _ => break,
            }
        }
        current
    }

    /// Recover the static meta tag symbol (`io-shell` / `io-exec` / `io-fail`)
    /// of an `IoAction` spec block, if it is an inline `Meta`-tagged block.
    ///
    /// This mirrors the navigation of [`Self::peel_io_spec`] but resolves the
    /// `Meta` node's *meta* ref (rather than its body) to a symbol name. It is
    /// a read-only accessor (eu-xqab): forcing the spec block strips the
    /// `Meta` wrapper, so the tag must be read statically here — before forcing
    /// — for the driver to dispatch on it.
    ///
    /// Returns `None` for parameterised (App-thunk) spec blocks
    /// (`io.shell-with` / `io.exec-with`) whose `Meta` is not statically
    /// visible, and for a function (a closure of arity > 0, eu-xr446); the
    /// caller then falls back to field-based inference.
    pub fn peel_io_spec_tag(&self, spec: BcValue) -> Option<String> {
        let view = MutatorHeapView::new(&self.heap);
        let code = self.program.code.as_slice();
        let mut current = spec;
        let mut container: Option<RefPtr<BcEnvFrame>> = None;
        for _ in 0..ATOM_HOP_LIMIT {
            let c = match &current {
                // A function is not a spec indirection (see `value_symbol`).
                BcValue::Closure(c) if c.arity() > 0 => return None,
                BcValue::Closure(c) => *c,
                BcValue::Native(_) => return None,
            };
            let mut pc = peek_pc(&self.decoded, &c);
            match Op::from_u8(read_u8(code, &mut pc)) {
                Some(Op::Atom) => {
                    let dref = read_ref(code, &mut pc).ok()?;
                    match dref {
                        DecodedRef::Local(i) => {
                            let env = c.env();
                            let inner = view.scoped(env).get(&view, i as usize)?;
                            container = Some(env);
                            current = inner;
                        }
                        DecodedRef::Global(i) => {
                            current = view.scoped(self.state.globals).get(&view, i as usize)?;
                        }
                        DecodedRef::Value(_) => return None,
                    }
                }
                Some(Op::Ann) => {
                    let _smid = read_u32(code, &mut pc);
                    let body_off = read_u32(code, &mut pc);
                    current = BcValue::Closure(BcClosure::new(
                        peek_code_ref(&self.decoded, body_off),
                        c.env(),
                    ));
                }
                Some(Op::Meta) => {
                    let meta_off = read_u32(code, &mut pc);
                    let _body_off = read_u32(code, &mut pc);
                    let meta_ref = arg_ref(code, meta_off).ok()?;
                    // Resolve the meta ref against the container frame (the let
                    // frame that holds this Meta binding), falling back to the
                    // Meta's own env when reached without an indirection.
                    let env = container.unwrap_or_else(|| c.env());
                    let meta_v = resolve_ref(
                        view,
                        &self.state.constants,
                        env,
                        self.state.globals,
                        meta_ref,
                    )
                    .ok()?;
                    return value_symbol(&self.program, &self.decoded, &self.state, view, meta_v)
                        .map(|id| self.symbol_pool.resolve(id).to_string());
                }
                _ => return None,
            }
        }
        None
    }

    // ── Data synthesis (pre-encoded templates; no per-call code alloc) ──────

    /// Build a data-constructor value of `tag` over `fields` using the
    /// pre-encoded constructor template (mirrors `BcBifContext::build_data`).
    pub fn build_data(&self, tag: Tag, fields: &[BcValue]) -> Result<BcValue, ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        let code = self
            .program
            .templates
            .get(tag as usize)
            .copied()
            .ok_or_else(|| {
                ExecutionError::Panic(
                    self.state.annotation,
                    format!("bytecode: no constructor template for tag {tag}"),
                )
            })?;
        let env = if fields.is_empty() {
            self.state.root_env
        } else {
            view.frame_from_values(
                fields.iter().cloned(),
                fields.len(),
                self.state.root_env,
                self.state.annotation,
            )?
        };
        Ok(BcValue::Closure(BcClosure::new(code, env)))
    }

    /// Build a lazy `f(arg)` application thunk via the `apply1` template.
    ///
    /// Not updatable: the io-run driver forces it once through `resume` and
    /// never stores it. A thunk that is stored as a value must be built
    /// updatable (`apply1_thunk`), or every read re-runs it (eu-282w4).
    pub fn build_apply1(&self, f: BcValue, arg: BcValue) -> Result<BcValue, ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        let env = view.frame_from_values(
            [f, arg].into_iter(),
            2,
            self.state.root_env,
            self.state.annotation,
        )?;
        Ok(BcValue::Closure(BcClosure::new(
            self.program.apply1_template,
            env,
        )))
    }

    /// Build a lazy `f(a0, a1)` application thunk via the `apply2` template.
    ///
    /// Not updatable: the io-run driver forces it once through `resume` and
    /// never stores it. A thunk that is stored as a value must be built
    /// updatable (`apply2_thunk`), or every read re-runs it (eu-282w4).
    pub fn build_apply2(
        &self,
        f: BcValue,
        a0: BcValue,
        a1: BcValue,
    ) -> Result<BcValue, ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        let env = view.frame_from_values(
            [f, a0, a1].into_iter(),
            3,
            self.state.root_env,
            self.state.annotation,
        )?;
        Ok(BcValue::Closure(BcClosure::new(
            self.program.apply2_template,
            env,
        )))
    }

    /// The zero-field `Unit` constructor value (the initial world token).
    pub fn build_unit(&self) -> Result<BcValue, ExecutionError> {
        self.build_data(DataConstructor::Unit.tag(), &[])
    }

    /// Resolve a global slot to its runtime value (e.g. the `RENDER_DOC`
    /// intrinsic wrapper closure) so it can be applied as an ordinary callable.
    pub fn global_value(&self, index: usize) -> Result<BcValue, ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        view.scoped(self.state.globals)
            .get(&view, index)
            .ok_or_else(|| bad_global_index(index))
    }

    /// Build the shell result block `{stdout: Str, stderr: Str, exit-code: Num}`
    /// on the heap. Strings are wrapped in
    /// `BoxedString` and the exit code in `BoxedNumber` so eucalypt intrinsics
    /// that case-match those tags receive them in the expected form.
    pub fn build_io_result_block(
        &mut self,
        stdout: &str,
        stderr: &str,
        exit_code: i64,
    ) -> Result<BcValue, ExecutionError> {
        let stdout_sym = self.symbol_pool.intern("stdout");
        let stderr_sym = self.symbol_pool.intern("stderr");
        let exitcode_sym = self.symbol_pool.intern("exit-code");

        let view = MutatorHeapView::new(&self.heap);
        let stdout_ptr = view.alloc(HeapString::from_str(&view, stdout)?)?.as_ptr();
        let stderr_ptr = view.alloc(HeapString::from_str(&view, stderr)?)?.as_ptr();

        let stdout_box = self.build_data(
            DataConstructor::BoxedString.tag(),
            &[BcValue::Native(Native::Str(stdout_ptr))],
        )?;
        let stderr_box = self.build_data(
            DataConstructor::BoxedString.tag(),
            &[BcValue::Native(Native::Str(stderr_ptr))],
        )?;
        let exit_box = self.build_data(
            DataConstructor::BoxedNumber.tag(),
            &[BcValue::Native(Native::Num(Number::from(exit_code)))],
        )?;

        // Three BlockPair(key-sym, value) entries.
        let pair0 = self.build_data(
            DataConstructor::BlockPair.tag(),
            &[BcValue::Native(Native::Sym(stdout_sym)), stdout_box],
        )?;
        let pair1 = self.build_data(
            DataConstructor::BlockPair.tag(),
            &[BcValue::Native(Native::Sym(stderr_sym)), stderr_box],
        )?;
        let pair2 = self.build_data(
            DataConstructor::BlockPair.tag(),
            &[BcValue::Native(Native::Sym(exitcode_sym)), exit_box],
        )?;

        // Cons list, tail-first: nil → [pair2] → [pair1] → [pair0].
        let nil = self.build_data(DataConstructor::ListNil.tag(), &[])?;
        let c2 = self.build_data(DataConstructor::ListCons.tag(), &[pair2, nil])?;
        let c1 = self.build_data(DataConstructor::ListCons.tag(), &[pair1, c2])?;
        let c0 = self.build_data(DataConstructor::ListCons.tag(), &[pair0, c1])?;

        self.build_data(DataConstructor::Block.tag(), &[c0])
    }

    /// Build `IoReturn(world, value)` to resume the io-run loop.
    pub fn build_io_return(
        &self,
        world: BcValue,
        value: BcValue,
    ) -> Result<BcValue, ExecutionError> {
        self.build_data(DataConstructor::IoReturn.tag(), &[world, value])
    }

    // ── Navigation of forced IO values (read-only) ─────────────────────────

    /// If `value` is a WHNF scalar (native, boxed scalar, unit, bool), extract
    /// its string form (mirrors `render_to_string::extract_scalar_string` over
    /// `BcValue`). `None` for complex values (blocks, lists) or non-scalars.
    pub fn whnf_scalar_string(&self, value: &BcValue) -> Option<String> {
        let view = MutatorHeapView::new(&self.heap);
        self.scalar_string_inner(view, value)
    }

    /// Follows at most [`ATOM_HOP_LIMIT`] `OP_ATOM` indirections and box
    /// unwrappings; a longer chain has no scalar rendering (`None`).
    fn scalar_string_inner(&self, view: MutatorHeapView<'_>, value: &BcValue) -> Option<String> {
        let code = self.program.code.as_slice();
        let mut current = value.clone();
        for _ in 0..ATOM_HOP_LIMIT {
            let c = match &current {
                BcValue::Native(n) => return scalar_from_native(&self.symbol_pool, view, n),
                // A function is never a scalar, and its `OP_ATOM` body is not
                // an indirection: see `native_from_value` (eu-sylbt).
                BcValue::Closure(c) if c.arity() > 0 => return None,
                BcValue::Closure(c) => *c,
            };
            let mut pc = peek_pc(&self.decoded, &c);
            let next_ref = match Op::from_u8(read_u8(code, &mut pc)) {
                Some(Op::Atom) => read_ref(code, &mut pc).ok()?,
                Some(Op::Cons) => {
                    let tag = read_u8(code, &mut pc);
                    match DataConstructor::try_from(tag).ok()? {
                        DataConstructor::Unit => return Some(String::new()),
                        DataConstructor::BoolTrue => return Some("true".to_string()),
                        DataConstructor::BoolFalse => return Some("false".to_string()),
                        DataConstructor::BoxedNumber
                        | DataConstructor::BoxedString
                        | DataConstructor::BoxedSymbol
                        | DataConstructor::BoxedZdt => {
                            let offsets = read_arg_offsets(code, &mut pc);
                            arg_ref(code, *offsets.first()?).ok()?
                        }
                        _ => return None,
                    }
                }
                _ => return None,
            };
            current = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                next_ref,
            )
            .ok()?;
        }
        None
    }

    /// Describe a WHNF value that has no scalar rendering, for an IO spec
    /// error (eu-2f4c1): "a function", "a block", "a list", "a set", ….
    pub fn describe_non_scalar(&self, value: &BcValue) -> String {
        let view = MutatorHeapView::new(&self.heap);
        let code = self.program.code.as_slice();
        let mut current = value.clone();
        // Follow `OP_ATOM` indirections, as `scalar_string_inner` does, but
        // in a bounded loop (as the io spec peel helpers are bounded).
        for _ in 0..ATOM_HOP_LIMIT {
            match &current {
                BcValue::Native(n) => {
                    let kind = n.type_description();
                    let article = if kind.starts_with('a') { "an" } else { "a" };
                    return format!("{article} {kind}");
                }
                BcValue::Closure(c) if c.arity() > 0 => return "a function".to_string(),
                BcValue::Closure(c) => {
                    let mut pc = peek_pc(&self.decoded, c);
                    let op = Op::from_u8(read_u8(code, &mut pc));
                    if op == Some(Op::Atom) {
                        if let Some(inner) = read_ref(code, &mut pc).ok().and_then(|dref| {
                            resolve_ref(
                                view,
                                &self.state.constants,
                                c.env(),
                                self.state.globals,
                                dref,
                            )
                            .ok()
                        }) {
                            current = inner;
                            continue;
                        }
                    }
                    return not_value_description(op, code, &mut pc).to_string();
                }
            }
        }
        "an atom".to_string()
    }

    /// Whether `value` is a list (`ListCons`/`ListNil`) constructor.
    pub fn value_is_list(&self, value: &BcValue) -> bool {
        let BcValue::Closure(c) = value else {
            return false;
        };
        match decode_cons(&self.program, &self.decoded, c) {
            Some((tag, _)) => {
                tag == DataConstructor::ListCons.tag() || tag == DataConstructor::ListNil.tag()
            }
            None => false,
        }
    }

    /// Collect the raw (unevaluated) element values of a `ListCons` chain, as
    /// far as it is evaluated. If it stops short of the end of the list, the
    /// second result is the tail it stopped at, for the caller to evaluate.
    pub fn list_element_values(
        &self,
        value: &BcValue,
    ) -> Result<(Vec<BcValue>, Option<BcValue>), ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        let code = self.program.code.as_slice();
        let mut out = Vec::new();
        let mut current = value.clone();
        loop {
            let BcValue::Closure(c) = current.clone() else {
                return Ok((out, Some(current)));
            };
            let offsets = match decode_cons(&self.program, &self.decoded, &c) {
                Some((tag, _)) if tag == DataConstructor::ListNil.tag() => return Ok((out, None)),
                Some((tag, offsets)) if tag == DataConstructor::ListCons.tag() => offsets,
                _ => return Ok((out, Some(current))),
            };
            let head_ref = arg_ref(
                code,
                *offsets.first().ok_or_else(|| {
                    ExecutionError::Panic(self.state.annotation, "malformed list cons".to_string())
                })?,
            )?;
            let head = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                head_ref,
            )?;
            out.push(head);
            let tail_ref = arg_ref(
                code,
                *offsets.get(1).ok_or_else(|| {
                    ExecutionError::Panic(self.state.annotation, "malformed list cons".to_string())
                })?,
            )?;
            current = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                tail_ref,
            )?;
        }
    }

    /// If `value` is a boxed scalar whose inner field is still an unevaluated
    /// closure (e.g. `BoxedString` wrapping a format-expr thunk), return the
    /// inner value so the driver can force it. `None` if already a native or
    /// not a box.
    pub fn peel_box_inner(&self, value: &BcValue) -> Option<BcValue> {
        let view = MutatorHeapView::new(&self.heap);
        let BcValue::Closure(c) = value else {
            return None;
        };
        let (tag, offsets) = decode_cons(&self.program, &self.decoded, c)?;
        let is_box = tag == DataConstructor::BoxedString.tag()
            || tag == DataConstructor::BoxedNumber.tag()
            || tag == DataConstructor::BoxedSymbol.tag()
            || tag == DataConstructor::BoxedZdt.tag();
        if !is_box {
            return None;
        }
        let field_ref = arg_ref(self.program.code.as_slice(), *offsets.first()?).ok()?;
        let inner = resolve_ref(
            view,
            &self.state.constants,
            c.env(),
            self.state.globals,
            field_ref,
        )
        .ok()?;
        // Only re-force closures; a native is already fully evaluated.
        match inner {
            BcValue::Closure(_) => Some(inner),
            BcValue::Native(_) => None,
        }
    }

    /// Read the raw (unevaluated) field values of an evaluated IO spec block,
    /// keyed by symbol-key name;
    /// keys that are not readable symbols are skipped.
    pub fn block_field_values(
        &self,
        block: &BcValue,
    ) -> Result<Vec<(String, BcValue)>, ExecutionError> {
        let view = MutatorHeapView::new(&self.heap);
        let code = self.program.code.as_slice();
        let BcValue::Closure(bc) = block else {
            return Err(ExecutionError::Panic(
                self.state.annotation,
                "bytecode: IO spec block is not a block value".to_string(),
            ));
        };
        let (btag, boffs) = decode_cons(&self.program, &self.decoded, bc).ok_or_else(|| {
            ExecutionError::Panic(
                self.state.annotation,
                "bytecode: IO spec block did not evaluate to a Block constructor".to_string(),
            )
        })?;
        if btag != DataConstructor::Block.tag() {
            return Err(ExecutionError::Panic(
                self.state.annotation,
                "bytecode: IO spec block did not evaluate to a Block constructor".to_string(),
            ));
        }
        let list_ref = arg_ref(
            code,
            *boffs.first().ok_or_else(|| {
                ExecutionError::Panic(self.state.annotation, "malformed Block".to_string())
            })?,
        )?;
        let mut current = resolve_ref(
            view,
            &self.state.constants,
            bc.env(),
            self.state.globals,
            list_ref,
        )?;

        let mut fields = Vec::new();
        while let BcValue::Closure(c) = current.clone() {
            let Some((tag, offs)) = decode_cons(&self.program, &self.decoded, &c) else {
                break;
            };
            if tag == DataConstructor::ListNil.tag() {
                break;
            }
            if tag != DataConstructor::ListCons.tag() {
                break;
            }
            let head_ref = arg_ref(
                code,
                *offs.first().ok_or_else(|| {
                    ExecutionError::Panic(self.state.annotation, "malformed list cons".to_string())
                })?,
            )?;
            let head = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                head_ref,
            )?;
            if let BcValue::Closure(pc) = &head {
                if let Some((ptag, poffs)) = decode_cons(&self.program, &self.decoded, pc) {
                    if ptag == DataConstructor::BlockPair.tag() && poffs.len() >= 2 {
                        let key_ref = arg_ref(code, poffs[0])?;
                        let key = resolve_ref(
                            view,
                            &self.state.constants,
                            pc.env(),
                            self.state.globals,
                            key_ref,
                        )?;
                        if let Some(sym) =
                            value_symbol(&self.program, &self.decoded, &self.state, view, key)
                        {
                            let val_ref = arg_ref(code, poffs[1])?;
                            let val = resolve_ref(
                                view,
                                &self.state.constants,
                                pc.env(),
                                self.state.globals,
                                val_ref,
                            )?;
                            fields.push((self.symbol_pool.resolve(sym).to_string(), val));
                        }
                    }
                }
            }
            let tail_ref = arg_ref(
                code,
                *offs.get(1).ok_or_else(|| {
                    ExecutionError::Panic(self.state.annotation, "malformed list cons".to_string())
                })?,
            )?;
            current = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                tail_ref,
            )?;
        }
        Ok(fields)
    }
}

/// The evaluated native inside a boxed scalar (`BoxedNumber`, `BoxedString`,
/// `BoxedZdt`) held in `state.current`, if its one field is already a value.
fn boxed_native_field(
    state: &BcMachineState,
    view: MutatorHeapView<'_>,
    tag: Tag,
    args: &[DecodedRef],
) -> Option<Native> {
    let boxed = [
        DataConstructor::BoxedNumber,
        DataConstructor::BoxedString,
        DataConstructor::BoxedZdt,
    ];
    if !boxed.iter().any(|dc| dc.tag() == tag) {
        return None;
    }
    let [field] = args else {
        return None;
    };
    let value = match field {
        DecodedRef::Local(i) => {
            let env = state.current.as_closure()?.env();
            (*view.scoped(env)).get(&view, *i as usize)?
        }
        DecodedRef::Global(i) => (*view.scoped(state.globals)).get(&view, *i as usize)?,
        DecodedRef::Value(k) => match state.constants.get(*k as usize) {
            Some(Ref::V(n)) => BcValue::Native(n.clone()),
            _ => return None,
        },
    };
    match value {
        BcValue::Native(n) => Some(n),
        BcValue::Closure(_) => None,
    }
}

/// The error for a native value applied to arguments, naming the value where
/// it can be rendered without the symbol pool (eu-cro39).
fn not_callable_native(smid: Smid, view: MutatorHeapView<'_>, native: &Native) -> ExecutionError {
    ExecutionError::NotCallable(
        smid,
        native.type_description().to_string(),
        describe_called_native(view, native),
    )
}

/// Render a called native value for a "not callable" error: numbers and
/// date-times in full, strings quoted and truncated.  Symbols need the
/// symbol pool, which the return path does not hold, so are not rendered.
fn describe_called_native(view: MutatorHeapView<'_>, native: &Native) -> Option<String> {
    match native {
        Native::Num(n) => Some(n.to_string()),
        Native::Zdt(dt) => Some(dt.to_string()),
        Native::Str(s) => {
            let scoped = view.scoped(*s);
            Some(crate::eval::error::describe_called_string(
                (*scoped).as_str(),
            ))
        }
        _ => None,
    }
}

/// Convert a native value to its string representation (bytecode analogue of
/// `render_to_string::scalar_from_native`).
fn scalar_from_native(
    pool: &SymbolPool,
    view: MutatorHeapView<'_>,
    native: &Native,
) -> Option<String> {
    match native {
        Native::Num(n) => Some(n.to_string()),
        Native::Str(s) => Some((*view.scoped(*s)).as_str().to_string()),
        Native::Sym(id) => Some(pool.resolve(*id).to_string()),
        // As `cal.format` and output write it.
        Native::Zdt(dt) => Some(dt.to_rfc3339()),
        _ => None,
    }
}

/// The `IntrinsicMachine` implementation for the bytecode engine (spec §5.5).
///
/// It implements the neutral, code-type-agnostic ABI methods to operate over
/// `BcValue`s (resolving refs against the Bif closure's env / the globals
/// frame / the constant pool, and returning results by mutating the machine
/// `current`). This is the sole implementor.
struct BcBifContext<'ctx, 'a> {
    state: &'ctx mut BcMachineState,
    program: &'ctx BytecodeProgram,
    symbol_pool: &'ctx mut SymbolPool,
    rcache: &'ctx mut LruCache<String, Regex>,
    test_mode: bool,
    /// The machine heap (for the re-entrant `evaluate_to_whnf` sub-run).
    heap: &'ctx mut Heap,
    /// Intrinsics, indexed by intrinsic index (for nested `Bif` dispatch).
    intrinsics: &'ctx [&'a dyn StgIntrinsic],
    metrics: &'ctx mut Metrics,
    clock: &'ctx mut Clock,
    dump_heap: bool,
    /// Pre-decoded IR (eu-2sa6.13): route the re-entrant force loop
    /// (`drive_to_whnf`) and the static-peel helpers through the pre-decoded
    /// representation, matching the main dispatch loop.
    predecode: bool,
    /// The machine's pre-decoded program (shared, read-only).
    decoded: &'ctx DecodedProgram,
}

impl BcBifContext<'_, '_> {
    /// The work of [`IntrinsicMachine::alloc_poll`] when there is any.
    ///
    /// A collection holds the heap to its limit, so the running call's own
    /// count of what it has allocated starts again after one.
    #[cold]
    fn alloc_poll_now(&mut self) -> Result<(), ExecutionError> {
        if self.heap.intrinsic_collect_due() {
            self.heap.retire_allocation_blocks();
            gc_collect(self.state, self.heap, self.clock, self.dump_heap);
            self.heap.reclaim_after_debug_collection();
            self.clock.switch(ThreadOccupation::Mutator);
        } else {
            gc_poll(
                self.state,
                self.heap,
                self.clock,
                self.metrics,
                self.dump_heap,
            )?;
        }
        self.heap.note_alloc_poll();
        Ok(())
    }

    /// The env of the innermost active BIF dispatch — the frame this
    /// intrinsic's `Ref::L` operands index into. Read from the rooted
    /// `bif_frames` stack (not a cached copy) so a collection triggered by a
    /// force resolves to the forwarded frame (eu-zryh).
    fn bif_env(&self) -> RefPtr<BcEnvFrame> {
        self.state
            .bif_frames
            .last()
            .map(|f| f.env)
            .unwrap_or(self.state.root_env)
    }

    /// Resolve a runtime value to a native, following `OP_ATOM` indirections.
    ///
    /// At most [`ATOM_HOP_LIMIT`] indirections are followed; a longer chain
    /// is not a value, and is reported as "an atom", as
    /// `BytecodeMachine::describe_non_scalar` reports it (eu-sqt2u).
    fn native_from_value(
        &self,
        view: MutatorHeapView<'_>,
        value: BcValue,
    ) -> Result<Native, ExecutionError> {
        let code = self.program.code.as_slice();
        let mut current = value;
        for _ in 0..ATOM_HOP_LIMIT {
            let c = match current {
                BcValue::Native(n) => return Ok(n),
                BcValue::Closure(c) => c,
            };
            if c.arity() > 0 {
                // A function (an under-applied call): carry its own
                // location, as `num_arg` does, so the diagnostic can
                // blame the operand rather than the operator it was
                // handed to (eu-oaz72.151).
                //
                // This must be checked before following an `OP_ATOM`
                // body (eu-sylbt): a lambda whose body is a bare ref
                // (`identity` is `λ{1} L0`) is not an indirection. Its
                // locals are numbered against an argument frame that an
                // unapplied closure does not have, so reading the ref in
                // the closure's own env hits the wrong slot — an
                // out-of-range index, or the lambda itself (a cycle).
                return Err(ExecutionError::UnexpectedFunction(
                    self.state.annotation,
                    "a primitive value",
                    c.annotation(),
                ));
            }
            let mut pc = peek_pc(self.decoded, &c);
            let op = Op::from_u8(read_u8(code, &mut pc));
            if op != Some(Op::Atom) {
                // Classify the non-native closure so the diagnostic names
                // what was found (a boolean, a list, a block, …):
                // decode the head opcode, reading a `Cons` tag to
                // distinguish the data constructors. `pc` already sits just
                // past the opcode byte.
                let description = not_value_description(op, code, &mut pc);
                return Err(ExecutionError::NotValue(
                    self.state.annotation,
                    description.to_string(),
                ));
            }
            let dref = read_ref(code, &mut pc)?;
            current = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                dref,
            )?;
        }
        Err(ExecutionError::NotValue(
            self.state.annotation,
            "an atom".to_string(),
        ))
    }

    /// Resolve a ref to a runtime `BcValue` (the neutral resolve rule: locals
    /// and globals looked up, `V` returned as a native).
    fn resolve_value(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<BcValue, ExecutionError> {
        match arg {
            Ref::V(n) => Ok(BcValue::Native(n.clone())),
            Ref::L(i) => view
                .scoped(self.bif_env())
                .get(&view, *i)
                .ok_or_else(|| bad_environment_index(*i)),
            Ref::G(i) => view
                .scoped(self.state.globals)
                .get(&view, *i)
                .ok_or_else(|| bad_global_index(*i)),
        }
    }

    /// Build a data-constructor value of `tag` over `fields` using the
    /// pre-encoded constructor template (`BytecodeProgram::templates[tag]`).
    /// The fields become an env frame; the template's `OP_CONS tag [L0..]`
    /// reads them back. Zero-field constructors close over `root_env`.
    fn build_data(
        &self,
        view: MutatorHeapView<'_>,
        tag: Tag,
        fields: &[BcValue],
    ) -> Result<BcValue, ExecutionError> {
        let code = self
            .program
            .templates
            .get(tag as usize)
            .copied()
            .ok_or_else(|| {
                ExecutionError::Panic(
                    self.state.annotation,
                    format!("bytecode: no constructor template for tag {tag}"),
                )
            })?;
        let env = if fields.is_empty() {
            self.state.root_env
        } else {
            view.frame_from_values(
                fields.iter().cloned(),
                fields.len(),
                self.state.root_env,
                self.state.annotation,
            )?
        };
        Ok(BcValue::Closure(BcClosure::new(code, env)))
    }

    /// If `value` is a data-constructor closure, return its `(tag, env, arg
    /// offsets)`; otherwise `None`. Decodes the `OP_CONS` node the closure
    /// points at (a template or an encoded `Cons`). A function whose body is
    /// a constructor is not data: see [`decode_cons`].
    fn cons_of(&self, value: &AbiClosure) -> Option<(Tag, RefPtr<BcEnvFrame>, ArgOffsets)> {
        let AbiClosure::Byte(BcValue::Closure(c)) = value else {
            return None;
        };
        decode_cons(self.program, self.decoded, c).map(|(tag, offsets)| (tag, c.env(), offsets))
    }

    /// Evaluate `value` to WHNF on a fresh continuation stack, restoring the
    /// caller's stack/current afterwards. Used by `force`.
    fn run_to_whnf(&mut self, value: BcValue, io: OnIo) -> Result<BcValue, ExecutionError> {
        // Shared suspend/stash/swap choreography (eu-apn7). `exit_whnf_subrun`
        // restores the caller's stack/current/flags BEFORE propagating a
        // sub-run error, so an intrinsic that swallows the force error resumes
        // on the intact caller stack (was: the error was propagated first,
        // leaving the caller on the truncated sub-run stack).
        // The forcing intrinsic's site, taken before the sub-run puts the
        // thunk in `current` (whose location the fallback would otherwise
        // pick when the annotation register is invalid).
        let force_site = self
            .state
            .profiler
            .is_some()
            .then(|| profile_location(self.state, self.heap));
        let saved_terminated = enter_whnf_subrun(self.state, value);
        let run_result = self.drive_to_whnf(force_site);
        self.fail_updates_of(&run_result);
        exit_whnf_subrun(
            self.state,
            run_result,
            saved_terminated,
            false,
            io.yield_err_msg(),
        )
    }

    /// Field `idx` of the data value `closure`, with the frame and slot that the
    /// field names, when it names one. `None` if there is no such field.
    fn field_slot(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Result<Option<(Option<FrameSlot>, BcValue)>, ExecutionError> {
        let Some((_, env, offsets)) = self.cons_of(closure) else {
            return Ok(None);
        };
        let Some(&off) = offsets.get(idx) else {
            return Ok(None);
        };
        let dref = arg_ref(self.program.code.as_slice(), off)?;
        let value = resolve_ref(view, &self.state.constants, env, self.state.globals, dref)?;
        let slot = match dref {
            DecodedRef::Local(i) => Some((env, i as usize)),
            DecodedRef::Global(i) => Some((self.state.globals, i as usize)),
            DecodedRef::Value(_) => None,
        };
        Ok(Some((slot, value)))
    }

    /// Evaluate `value`, which was read from `slot` if that is given, to WHNF,
    /// and memoise the result there.
    fn force_slot(
        &mut self,
        view: MutatorHeapView<'_>,
        slot: Option<FrameSlot>,
        value: BcValue,
        io: OnIo,
    ) -> Result<AbiClosure, ExecutionError> {
        let value = match (slot, value) {
            // As in `force`.
            (_, value @ BcValue::Native(_)) => {
                self.state.stripped_meta = None;
                value
            }
            (Some((frame, i)), BcValue::Closure(c)) if c.update() => {
                self.run_to_whnf_updating(view, frame, i, c, io)?
            }
            // Not an update thunk: nothing to memoise in this slot. An
            // `OP_ATOM` alias or argument cell memoises the slot it names
            // when the sub-run enters it.
            (_, value) => self.run_to_whnf(value, io)?,
        };
        Ok(AbiClosure::Byte(value))
    }

    /// [`fail_updates`], if the sub-run failed. Says whether the thunks it was
    /// evaluating need no more done: there was no failure, or they have it.
    fn fail_updates_of(&mut self, run_result: &Result<(), ExecutionError>) -> bool {
        if let Err(e) = run_result {
            // SAFETY: the view borrows the heap for this scope only, and
            // nothing here uses `self.heap` or collects.
            let view = unsafe { MutatorHeapView::from_raw_heap(self.heap as *const Heap) };
            fail_updates(self.state, view, e)
        } else {
            true
        }
    }

    /// Evaluate the update thunk `thunk`, held in slot `i` of `frame`, to
    /// WHNF on a fresh continuation stack, memoising the result in that slot
    /// (eu-14ya9). The sub-run's stack starts with the black-hole and
    /// `Update` that [`enter_local`] pushes for the same slot, so the slot is
    /// written exactly as if ordinary evaluation had entered it, and a
    /// re-entry during the force is caught as a cycle.
    ///
    /// If the force fails, the slot keeps the error for its next reader
    /// ([`fail_updates`]). Evaluating the thunk again would not do: a stream
    /// has moved past the record it failed on. Only where the error could not
    /// be kept does the slot get its thunk back, so that the next reader does
    /// not meet a black hole and report a spurious cycle. The thunk and the
    /// frame are rooted in the stash for that, and the frame is re-read from
    /// there after the sub-run, which may have moved it.
    fn run_to_whnf_updating(
        &mut self,
        view: MutatorHeapView<'_>,
        frame: RefPtr<BcEnvFrame>,
        i: usize,
        thunk: BcClosure,
        io: OnIo,
    ) -> Result<BcValue, ExecutionError> {
        let force_site = self
            .state
            .profiler
            .is_some()
            .then(|| profile_location(self.state, self.heap));
        // Root the thunk, and the frame (as a black-hole closure over it,
        // which the collector traces and keeps current), for the restore.
        let thunk_root = self.state.stash.len();
        self.state.stash.push(BcValue::Closure(thunk));
        self.state.stash.push(BcValue::Closure(BcClosure::new(
            self.state.blackhole,
            frame,
        )));
        let saved_terminated = enter_whnf_subrun(self.state, BcValue::Closure(thunk));
        let (program, decoded) = (self.program, self.decoded);
        let mut run_result = push_update(self.state, view, frame, i, || {
            target_annotation(program, decoded, &thunk)
        });
        if run_result.is_ok() {
            run_result = self.drive_to_whnf(force_site);
        }
        if !self.fail_updates_of(&run_result) {
            // Always put the thunk back in the field's own slot, through the
            // rooted frame (never through whichever `Update` is at the bottom
            // of the stack: once ours fires, a metadata body entered after it
            // pushes its own there). Even when our `Update` has already
            // written the slot — a metadata value whose body then failed —
            // the memoised value would hold that body's black hole, so the
            // thunk goes back. The restore cannot fail (the slot was read
            // through this frame before the sub-run) and must not skip
            // restoring the caller's stack below, so a failure is ignored.
            if let BcValue::Closure(root) = &self.state.stash[thunk_root + 1] {
                let frame = root.env();
                let original = self.state.stash[thunk_root].clone();
                let _ = view.scoped(frame).update(&view, i, original);
            }
        }
        let result = exit_whnf_subrun(
            self.state,
            run_result,
            saved_terminated,
            false,
            io.yield_err_msg(),
        );
        self.state.stash.truncate(thunk_root);
        result
    }

    /// The re-entrant dispatch loop for `run_to_whnf`: drives `step` (with a
    /// NullEmitter and the `Bif` dispatch tail) until the sub-evaluation
    /// terminates. `force_site` is `Some` exactly when profiling: the location
    /// of the intrinsic's dispatch that is forcing.
    ///
    /// The heap limit's count of what the forcing intrinsic has itself
    /// allocated is suspended meanwhile ([`Heap::suspend_call`]).
    fn drive_to_whnf(&mut self, force_site: Option<Smid>) -> Result<(), ExecutionError> {
        let call = self.heap.suspend_call();
        let result = self.drive_to_whnf_profiled(force_site);
        self.heap.resume_call(call);
        result
    }

    fn drive_to_whnf_profiled(&mut self, force_site: Option<Smid>) -> Result<(), ExecutionError> {
        if let Some(site) = force_site {
            profile_enter_force(self.state, self.heap, site);
            let result = self.drive_to_whnf_loop::<true>();
            if let Some(p) = self.state.profiler.as_deref_mut() {
                p.exit_force();
            }
            result
        } else {
            self.drive_to_whnf_loop::<false>()
        }
    }

    fn drive_to_whnf_loop<const PROFILE: bool>(&mut self) -> Result<(), ExecutionError> {
        // The `render-as` calls under way in this sub-run. Each run has its own,
        // as it has its own stack: the `CaptureEnd` that ends one is there.
        let mut captures: Vec<OwnedCaptureEmitter> = Vec::new();
        let gc_check_freq: u32 = 500;
        let mut gc_countdown: u32 = if self.heap.take_poll_request() {
            1
        } else {
            gc_check_freq
        };
        while !self.state.terminated {
            gc_countdown -= 1;
            if gc_countdown == 0 {
                gc_countdown = gc_check_freq;
                gc_poll(
                    self.state,
                    self.heap,
                    self.clock,
                    self.metrics,
                    self.dump_heap,
                )?;
            }
            self.metrics.tick();
            self.metrics.stack(self.state.stack.len());
            // As in `run_loop`, a dispatch is profiled before its error
            // propagates, so a failing dispatch is still charged
            // (eu-oaz72.146).
            let dispatched = self.subrun_dispatch(&mut captures);
            if PROFILE {
                profile_tick(self.state, self.heap);
            }
            dispatched?;
            if self.heap.take_poll_request() {
                gc_countdown = 1;
            }
        }
        Ok(())
    }

    /// One dispatch of the `run_to_whnf` sub-run: a step, the intrinsic it
    /// left pending, and the capture lifecycle.
    ///
    /// What an intrinsic emits goes to the innermost of `captures`, and
    /// nowhere when there is none.
    fn subrun_dispatch(
        &mut self,
        captures: &mut Vec<OwnedCaptureEmitter>,
    ) -> Result<(), ExecutionError> {
        {
            // SAFETY: the view borrows the heap for this scope only and is
            // dropped before any `&mut self.heap` use.
            let view = unsafe { MutatorHeapView::from_raw_heap(self.heap as *const Heap) };
            // Wrap the step error with traces here. The nested BIF error
            // (below) is left raw: it is wrapped once at the outer BIF site
            // when it unwinds.
            let res = if self.predecode {
                step_predecoded(self.state, view, self.program, self.decoded)
            } else {
                step(self.state, view, self.program, self.decoded)
            };
            if let Err(e) = res {
                return Err(traced_once(self.state, view, e));
            }
        }
        if let Some(idx) = self.state.pending_bif.take() {
            match captures.last_mut() {
                Some(capture) => self.dispatch_pending_bif(idx, capture)?,
                None => self.dispatch_pending_bif(idx, &mut NullEmitter)?,
            }
        }
        if let Some(result) = step_captures(self.state, captures)? {
            // SAFETY: as above.
            let view = unsafe { MutatorHeapView::from_raw_heap(self.heap as *const Heap) };
            machine_return_str(self, view, result)?;
        }
        Ok(())
    }

    /// Run one captured pending BIF through `self` (re-entrant): materialise
    /// its args and push a rooted [`BifFrame`] pointing at the Bif closure's
    /// frame, so the env + `Ref::V` args survive a collection triggered inside
    /// `execute` (eu-zryh).
    fn dispatch_pending_bif(
        &mut self,
        idx: IntrinsicIndex,
        emitter: &mut dyn Emitter,
    ) -> Result<(), ExecutionError> {
        let args = materialize_bif_args(self.state);
        let bif_env = self
            .state
            .current
            .as_closure()
            .map(|c| c.env())
            .unwrap_or(self.state.root_env);
        self.state.bif_frames.push(BifFrame { env: bif_env, args });
        let bif = self.intrinsics[idx as usize];
        // SAFETY: as above — the view is confined to the execute call.
        let view = unsafe { MutatorHeapView::from_raw_heap(self.heap as *const Heap) };
        // Borrow the rooted args by raw pointer (see the outer dispatch tail
        // for the aliasing rationale); GC forwards the frame in place.
        let args_ptr: *const [Ref] = self
            .state
            .bif_frames
            .last()
            .expect("bif frame just pushed")
            .args
            .as_slice();
        let call = self.heap.enter_call();
        // SAFETY: the slice aliases the rooted frame, only read during the call.
        let result = unsafe { bif.call(self, view, emitter, args_ptr) };
        self.heap.leave_call(call);
        if let Some(frame) = self.state.bif_frames.pop() {
            recycle_bif_args(self.state, frame);
        }
        result.map_err(|e| e.locate_heap_limit(self.state.annotation))
    }
}

/// The most data constructors `memo_cell` rebuilds for one stored value
/// (`BcBifContext::detach`): enough for a tuple or small record, while a
/// large evaluated structure is stored as it is rather than copied on every
/// update.
const DETACH_BUDGET: usize = 64;

/// What `plan_detach`, `plan_share` and `plan_env` share for one
/// `memo_cell` call: the constructor budget, the constructors (code and
/// environment) whose rebuild is in progress, the slots whose sharing is in
/// progress, and the plan built so far.
///
/// A value that refers back to itself reaches its own constructor again
/// through a stored thunk; that re-entry is refused at once, so the thunk is
/// shared through one cell instead of being trimmed afresh at every level
/// until the budget runs out. A thunk that reads a constructor holding that
/// same thunk reaches its own slot again the same way; that too is refused
/// (`active_slots`), so the slot is never planned a second cell while its
/// first is being planned.
///
/// The walk only plans (eu-oaz72.157): it allocates and writes nothing, so a
/// value refused anywhere in it costs no copies, and `build_plan` allocates
/// the steps only once the whole value is accepted. A constructor reached
/// twice (`[p, p]`) and a slot shared twice are planned once (`cons_memo`,
/// `slot_memo`), so the copy keeps the original's sharing.
struct DetachState {
    budget: usize,
    active: SmallVec<[ConsKey; 8]>,
    active_slots: SmallVec<[SlotKey; 8]>,
    steps: Vec<DetachStep>,
    cons_memo: SmallVec<[(ConsKey, usize); 8]>,
    slot_memo: SmallVec<[(SlotKey, usize); 8]>,
}

/// A constructor value: its code and the frame it closes over.
type ConsKey = (CodeRef, RefPtr<BcEnvFrame>);

/// An env slot, canonically: the address of the bindings array that holds
/// it and its physical index there (`EnvironmentFrame::slot`, where an
/// update writes). Env indices are flat across a frame's parent chain, and
/// frames can share a backing array, so one slot can be named through
/// several `(frame, index)` pairs; this key is the same for all of them.
type SlotKey = (usize, usize);

impl DetachState {
    fn new() -> Self {
        DetachState {
            budget: DETACH_BUDGET,
            active: SmallVec::new(),
            active_slots: SmallVec::new(),
            steps: Vec::new(),
            cons_memo: SmallVec::new(),
            slot_memo: SmallVec::new(),
        }
    }

    /// Append a step and return its index.
    fn push(&mut self, step: DetachStep) -> usize {
        self.steps.push(step);
        self.steps.len() - 1
    }

    /// Drop the steps from `mark` on, and the memo entries naming them: a
    /// sub-plan that was refused leaves nothing behind. (The budget it used
    /// stays used: the budget bounds the walk, not just the copy.)
    fn truncate(&mut self, mark: usize) {
        self.steps.truncate(mark);
        self.cons_memo.retain(|(_, i)| *i < mark);
        self.slot_memo.retain(|(_, i)| *i < mark);
    }
}

/// One step of a detach plan (eu-oaz72.157). A step names only earlier
/// steps, so `build_plan` allocates them in order.
enum DetachStep {
    /// A value stored as it is: a native, a function, a nullary constructor
    /// over the root env, or (in a minimal environment) a constructor that
    /// could not be rebuilt.
    Keep(BcValue),
    /// A nullary constructor rebuilt over the root env.
    Nullary(Tag),
    /// A constructor rebuilt over a fresh frame (parent: the root env)
    /// holding the values of `fields`, stamped with the original frame's
    /// annotation.
    Cons {
        code: CodeRef,
        annotation: Smid,
        fields: SmallVec<[usize; 4]>,
    },
    /// A minimal environment (`plan_env`): one frame per original inner
    /// frame (`frames`: size and annotation, innermost first) over `tail`;
    /// each inner slot holds its step's value, or a black hole when `None`.
    Env {
        tail: RefPtr<BcEnvFrame>,
        frames: SmallVec<[(usize, Smid); 8]>,
        slots: Vec<Option<usize>>,
    },
    /// A memoising cell: `thunk`'s code and annotation over the environment
    /// `env` builds (or over `thunk`'s own environment when `None`), in a
    /// one-slot frame stamped with `annotation`, under `cell_template`; when
    /// `slot` is given the cell is also written back into it (`plan_share`).
    Cell {
        thunk: BcClosure,
        env: Option<usize>,
        annotation: Smid,
        slot: Option<(RefPtr<BcEnvFrame>, usize)>,
    },
}

/// What a built step is: a value, or (for `DetachStep::Env`) a frame.
#[derive(Clone)]
enum DetachBuilt {
    Value(BcValue),
    Env(RefPtr<BcEnvFrame>),
}

/// `plan_env` copies the innermost frames, those starting below this flat
/// index, and shares the rest of the chain by pointer: loop state lives in
/// the few frames of one iteration, while the frames beyond (a unit's
/// top-level bindings, say) live for the whole run anyway.
const MINIMAL_ENV_OUTER: usize = 16;

/// The most slots `plan_env` will rebuild; a larger inner region is stored
/// over its original chain.
const MINIMAL_ENV_SLOTS: usize = 64;

/// The most code nodes `free_slots` visits for one closure; a larger body is
/// stored over its original chain, so the scan costs a bounded amount per
/// stored value.
const FREE_VAR_SCAN_NODES: usize = 1024;

impl IntrinsicMachine for BcBifContext<'_, '_> {
    fn rcache(&mut self) -> &mut LruCache<String, Regex> {
        self.rcache
    }

    fn symbol_pool(&self) -> &SymbolPool {
        self.symbol_pool
    }

    fn symbol_pool_mut(&mut self) -> &mut SymbolPool {
        self.symbol_pool
    }

    fn annotation(&self) -> Smid {
        self.state.annotation
    }

    fn test_mode(&self) -> bool {
        self.test_mode
    }

    fn is_user_location(&self, smid: Smid) -> bool {
        self.state.is_user_location(smid)
    }

    fn evaluation_depth(&self) -> usize {
        self.state.suspended_stacks.len()
    }

    fn diagnostic_count(&self) -> usize {
        self.state.diagnostics.len()
    }

    fn forget_diagnostics(&mut self, from: usize) {
        self.state.diagnostics.truncate(from);
    }

    fn record_diagnostic(&mut self, msg: String) {
        self.state.diagnostics.push(msg);
    }

    fn record_omission(&mut self, omission: Omission) {
        self.state.omissions.insert(omission);
    }

    // ── Emitter capture lifecycle (spec §6; render-as) ──────────────

    fn start_capture(&mut self, format: &str) -> Result<(), ExecutionError> {
        // The machine loop reads this and pushes a capture emitter.
        self.state.pending_capture_start = Some(format.to_string());
        Ok(())
    }

    fn push_capture_end(&mut self, _view: MutatorHeapView<'_>) -> Result<(), ExecutionError> {
        self.state.stack.push(BcContinuation::CaptureEnd);
        Ok(())
    }

    fn take_capture_result(&mut self) -> Result<String, ExecutionError> {
        // The captured string is installed as the machine value directly by
        // the capture-end handler, so this hook is unused.
        Err(ExecutionError::Panic(
            self.state.annotation,
            "bytecode: take_capture_result is unused (result flows via current)".to_string(),
        ))
    }

    // ── Neutral ABI over `BcValue` (spec §5.5) ──────────────────────

    fn resolve_native(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<Native, ExecutionError> {
        let value = match arg {
            Ref::V(n) => return Ok(n.clone()),
            Ref::L(i) => view
                .scoped(self.bif_env())
                .get(&view, *i)
                .ok_or_else(|| bad_environment_index(*i))?,
            Ref::G(i) => view
                .scoped(self.state.globals)
                .get(&view, *i)
                .ok_or_else(|| bad_global_index(*i))?,
        };
        self.native_from_value(view, value)
    }

    fn return_native(
        &mut self,
        _view: MutatorHeapView<'_>,
        native: Native,
    ) -> Result<(), ExecutionError> {
        self.state.current = BcValue::Native(native);
        Ok(())
    }

    fn resolve_closure(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<AbiClosure, ExecutionError> {
        Ok(AbiClosure::Byte(self.resolve_value(view, arg)?))
    }

    fn resolve_callable_closure(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<AbiClosure, ExecutionError> {
        match self.resolve_value(view, arg)? {
            v @ BcValue::Closure(_) => Ok(AbiClosure::Byte(v)),
            BcValue::Native(n) => Err(not_callable_native(self.state.annotation, view, &n)),
        }
    }

    fn set_result(&mut self, closure: AbiClosure) -> Result<(), ExecutionError> {
        let AbiClosure::Byte(v) = closure;
        self.state.current = v;
        Ok(())
    }

    fn tail_apply_global(
        &mut self,
        view: MutatorHeapView<'_>,
        global_idx: usize,
        arg_refs: &[Ref],
    ) -> Result<(), ExecutionError> {
        // Resolve the args in the current (bif) env, push an `ApplyTo` for
        // them, then enter the global closure — the machine's `return_fun`
        // applies it, mirroring `Op::App`. No runtime code synthesis.
        let global = view
            .scoped(self.state.globals)
            .get(&view, global_idx)
            .ok_or_else(|| bad_global_index(global_idx))?;
        if !arg_refs.is_empty() {
            let args: Vec<BcValue> = arg_refs
                .iter()
                .map(|r| self.resolve_value(view, r))
                .collect::<Result<_, _>>()?;
            self.state.stack.push(BcContinuation::ApplyTo {
                args: Array::from_slice(&view, &args)?,
                callable_meta: None,
                annotation: self.state.annotation,
            });
        }
        self.state.current = global;
        Ok(())
    }

    fn force(&mut self, closure: AbiClosure) -> Result<AbiClosure, ExecutionError> {
        let AbiClosure::Byte(v) = closure;
        match v {
            // A native is already WHNF — no sub-run, so clear here rather than
            // leaving an earlier force's metadata visible to
            // `take_stripped_meta` (`run_to_whnf` clears via
            // `enter_whnf_subrun`).
            v @ BcValue::Native(_) => {
                self.state.stripped_meta = None;
                Ok(AbiClosure::Byte(v))
            }
            v => Ok(AbiClosure::Byte(self.run_to_whnf(v, OnIo::Refuse)?)),
        }
    }

    fn force_any(
        &mut self,
        view: MutatorHeapView<'_>,
        place: Place<'_>,
    ) -> Result<Option<AbiClosure>, ExecutionError> {
        match place {
            Place::Arg(i) => {
                let arg = self.arg(i)?;
                let value = self.resolve_value(view, &arg)?;
                let slot = match arg {
                    Ref::L(i) => Some((self.bif_env(), i)),
                    Ref::G(i) => Some((self.state.globals, i)),
                    Ref::V(_) => None,
                };
                self.force_slot(view, slot, value, OnIo::Accept).map(Some)
            }
            Place::Field(closure, idx) => match self.field_slot(view, closure, idx)? {
                Some((slot, value)) => self.force_slot(view, slot, value, OnIo::Accept).map(Some),
                None => Ok(None),
            },
            Place::Value(AbiClosure::Byte(value)) => {
                self.force_slot(view, None, value, OnIo::Accept).map(Some)
            }
        }
    }

    fn force_field(
        &mut self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Result<Option<AbiClosure>, ExecutionError> {
        match self.field_slot(view, closure, idx)? {
            Some((slot, value)) => self.force_slot(view, slot, value, OnIo::Refuse).map(Some),
            None => Ok(None),
        }
    }

    fn root_len(&self) -> usize {
        self.state.roots.len()
    }

    fn root_push(&mut self, root: Root) -> usize {
        self.state.roots.push(root);
        self.state.roots.len() - 1
    }

    fn root_get(&self, idx: usize) -> Root {
        self.state.roots[idx].clone()
    }

    fn root_set(&mut self, idx: usize, root: Root) {
        self.state.roots[idx] = root;
    }

    fn root_truncate(&mut self, len: usize) {
        self.state.roots.truncate(len);
    }

    #[inline]
    fn alloc_poll(&mut self) -> Result<(), ExecutionError> {
        if self.heap.alloc_poll_due() {
            self.alloc_poll_now()
        } else {
            Ok(())
        }
    }

    fn forked(&mut self) {
        self.heap.forked();
    }

    fn arg(&self, i: usize) -> Result<Ref, ExecutionError> {
        self.state
            .bif_frames
            .last()
            .and_then(|frame| frame.args.get(i))
            .cloned()
            .ok_or_else(|| {
                ExecutionError::Panic(
                    self.state.annotation,
                    format!("bytecode: the built-in has no argument {i}"),
                )
            })
    }

    fn take_stripped_meta(&mut self) -> Option<AbiClosure> {
        self.state.stripped_meta.take().map(AbiClosure::Byte)
    }

    // ── Data construction over templates (spec §5.5) ────────────────

    fn return_unit(&mut self, view: MutatorHeapView<'_>) -> Result<(), ExecutionError> {
        self.state.current = self.build_data(view, DataConstructor::Unit.tag(), &[])?;
        Ok(())
    }

    fn return_boxed_num(
        &mut self,
        view: MutatorHeapView<'_>,
        n: Number,
    ) -> Result<(), ExecutionError> {
        self.state.current = self.build_data(
            view,
            DataConstructor::BoxedNumber.tag(),
            &[BcValue::Native(Native::Num(n))],
        )?;
        Ok(())
    }

    fn return_bool(&mut self, view: MutatorHeapView<'_>, b: bool) -> Result<(), ExecutionError> {
        let tag = if b {
            DataConstructor::BoolTrue.tag()
        } else {
            DataConstructor::BoolFalse.tag()
        };
        self.state.current = self.build_data(view, tag, &[])?;
        Ok(())
    }

    // ── Data inspection (spec §5.5) ─────────────────────────────────

    fn data_tag(&self, _view: MutatorHeapView<'_>, closure: &AbiClosure) -> Option<Tag> {
        self.cons_of(closure).map(|(tag, _, _)| tag)
    }

    fn named_value(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> AbiClosure {
        let AbiClosure::Byte(value) = closure;
        let mut value = value.clone();
        for _ in 0..ATOM_HOP_LIMIT {
            value = match self.follow_aliases(view, value.clone(), true) {
                Ok(named) => named,
                Err(_) => break,
            };
            match self.under_metadata(view, &value) {
                Some(body) => value = body,
                None => break,
            }
        }
        AbiClosure::Byte(value)
    }

    fn only_builds_data(&self, closure: &AbiClosure) -> bool {
        let AbiClosure::Byte(BcValue::Closure(c)) = closure else {
            return false;
        };
        if c.arity() > 0 {
            return false;
        }
        let code = self.program.code.as_slice();
        let mut pc = peek_pc(self.decoded, c);
        // A node comes after its body in the code, so this ends.
        loop {
            match Op::from_u8(read_u8(code, &mut pc)) {
                Some(Op::Cons) => return true,
                Some(Op::Let | Op::LetRec) => {
                    for _ in 0..read_u32(code, &mut pc) {
                        read_form_header(code, &mut pc);
                    }
                }
                Some(Op::Ann) => {
                    read_u32(code, &mut pc);
                }
                _ => return false,
            }
            pc = read_u32(code, &mut pc) as usize;
        }
    }

    fn written_at(&self, closure: &AbiClosure) -> Smid {
        match closure {
            AbiClosure::Byte(BcValue::Closure(c)) => self
                .program
                .value_sites
                .get(&(peek_pc(self.decoded, c) as CodeRef))
                .copied()
                .unwrap_or_default(),
            AbiClosure::Byte(BcValue::Native(_)) => Smid::default(),
        }
    }

    fn is_unperformed_io(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> bool {
        let AbiClosure::Byte(BcValue::Closure(mut function)) = closure.clone() else {
            return false;
        };
        if function.arity() != 1 {
            return false;
        }
        // The function that was applied to all but the world. Each step finds
        // one of more parameters, so this ends.
        while let Some(applied) = partially_applied(view, self.program, &function) {
            function = applied;
        }
        decode_cons_body(self.program, self.decoded, &function)
            .is_some_and(|(tag, _)| DataConstructor::is_io_constructor(tag))
    }

    fn data_field(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Option<AbiClosure> {
        let (_, env, offsets) = self.cons_of(closure)?;
        let off = *offsets.get(idx)?;
        let dref = arg_ref(self.program.code.as_slice(), off).ok()?;
        let value = resolve_ref(view, &self.state.constants, env, self.state.globals, dref).ok()?;
        Some(AbiClosure::Byte(value))
    }

    fn field_native(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Option<Native> {
        let AbiClosure::Byte(v) = self.data_field(view, closure, idx)?;
        self.native_from_value(view, v).ok()
    }

    fn value_native(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> Option<Native> {
        let AbiClosure::Byte(v) = closure;
        match v {
            BcValue::Native(n) => Some(n.clone()),
            // A bare-native Atom → follow it; a boxed scalar → its field 0.
            BcValue::Closure(_) => self
                .native_from_value(view, v.clone())
                .ok()
                .or_else(|| self.field_native(view, closure, 0)),
        }
    }

    fn native_value(
        &self,
        _view: MutatorHeapView<'_>,
        native: Native,
    ) -> Result<AbiClosure, ExecutionError> {
        Ok(AbiClosure::Byte(BcValue::Native(native)))
    }

    fn data_value(
        &self,
        view: MutatorHeapView<'_>,
        tag: Tag,
        fields: &[AbiClosure],
    ) -> Result<AbiClosure, ExecutionError> {
        let bc_fields: Vec<BcValue> = fields
            .iter()
            .map(|c| {
                let AbiClosure::Byte(v) = c;
                v.clone()
            })
            .collect();
        Ok(AbiClosure::Byte(self.build_data(view, tag, &bc_fields)?))
    }

    fn meta_value(
        &self,
        view: MutatorHeapView<'_>,
        meta: AbiClosure,
        body: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError> {
        let unwrap = |c: AbiClosure| {
            let AbiClosure::Byte(v) = c;
            v
        };
        let env = view.frame_from_values(
            [unwrap(meta), unwrap(body)].into_iter(),
            2,
            self.state.root_env,
            self.state.annotation,
        )?;
        Ok(AbiClosure::Byte(BcValue::Closure(BcClosure::new(
            self.program.meta_template,
            env,
        ))))
    }

    fn return_closure_list(
        &mut self,
        view: MutatorHeapView<'_>,
        items: Vec<AbiClosure>,
    ) -> Result<(), ExecutionError> {
        // Fold ListCons over the items from a ListNil tail, building each cell
        // from the constructor template (no runtime code synthesis).
        let mut acc = self.build_data(view, DataConstructor::ListNil.tag(), &[])?;
        for item in items.into_iter().rev() {
            let AbiClosure::Byte(head) = item;
            acc = self.build_data(view, DataConstructor::ListCons.tag(), &[head, acc])?;
        }
        self.state.current = acc;
        Ok(())
    }

    // ── Fixed-shape thunk construction (spec §5.5, arena analysis) ──────

    fn apply1_thunk(
        &self,
        view: MutatorHeapView<'_>,
        f: AbiClosure,
        a: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError> {
        let (AbiClosure::Byte(fv), AbiClosure::Byte(av)) = (f, a);
        // A GC-heap env frame `[f, a]` over the fixed `App(L0,[L1])` template.
        let env = view.frame_from_values(
            [fv, av].into_iter(),
            2,
            self.state.root_env,
            self.state.annotation,
        )?;
        // Updatable, so the slot it is stored in memoises it (eu-282w4).
        Ok(AbiClosure::Byte(BcValue::Closure(BcClosure::close(
            &InfoTagged::thunk(self.program.apply1_template),
            env,
        ))))
    }

    fn apply2_thunk(
        &self,
        view: MutatorHeapView<'_>,
        f: AbiClosure,
        a0: AbiClosure,
        a1: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError> {
        let (AbiClosure::Byte(fv), AbiClosure::Byte(a0v), AbiClosure::Byte(a1v)) = (f, a0, a1);
        // A GC-heap env frame `[f, a0, a1]` over the fixed `App(L0,[L1,L2])`
        // template — zero arena growth.
        let env = view.frame_from_values(
            [fv, a0v, a1v].into_iter(),
            3,
            self.state.root_env,
            self.state.annotation,
        )?;
        // Updatable, as the trait promises: `MERGEWITH` stores the thunk in a
        // block pair, and reading that field must evaluate `f(a0, a1)` once
        // and memoise it in the pair's slot. Built non-updatable, it counted
        // as settled, was copied rather than aliased and was re-run on every
        // read — and as each combination's `a0` is the previous one, reading
        // a field combined `n` times re-ran all `n` (eu-282w4).
        Ok(AbiClosure::Byte(BcValue::Closure(BcClosure::close(
            &InfoTagged::thunk(self.program.apply2_template),
            env,
        ))))
    }

    fn bif_tail_thunk(
        &self,
        view: MutatorHeapView<'_>,
        _bif_index: IntrinsicIndex,
        handle: u64,
    ) -> Result<AbiClosure, ExecutionError> {
        // The template already targets PRODUCER_NEXT; the handle is slot 0.
        // `InfoTagged::thunk` marks it updatable, so entering it black-holes
        // and pushes `Update` (memoisation).
        let env = view.frame_from_value(
            BcValue::Native(Native::Num(handle.into())),
            self.state.root_env,
            self.state.annotation,
        )?;
        Ok(AbiClosure::Byte(BcValue::Closure(BcClosure::close(
            &InfoTagged::thunk(self.program.producer_tail_template),
            env,
        ))))
    }

    fn memo_cell(
        &self,
        view: MutatorHeapView<'_>,
        value: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError> {
        let AbiClosure::Byte(original) = value;
        // An argument usually arrives as an `OP_ATOM` alias over the caller's
        // frame. Storing the alias would keep that frame alive — and the
        // frame can hold the previous version of the very dict being updated
        // (`acc dict.assoc(k, v)` in a loop), so every version would be
        // retained. Look through aliases to the value they name.
        // An updatable `Atom` thunk (`thunk ✳i`) is looked through too, as
        // `plan_detach` does (eu-oaz72.157): the target is used below only when
        // it is a value or an existing cell; an unevaluated target falls
        // through to cell the original, keeping its memoisation.
        let target = self.follow_aliases(view, original.clone(), true)?;
        // One state for the whole call: `plan_detach`, `plan_share` and
        // `plan_env` recurse into each other (a stored value that refers back
        // to itself), and its budget is what ends that recursion.
        let mut st = DetachState::new();
        let BcValue::Closure(c) = target else {
            // Only a native is not a closure.
            return Ok(AbiClosure::Byte(target));
        };
        let target = AbiClosure::Byte(target);
        if self.data_tag(view, &target).is_some() {
            // An evaluated data constructor closes over the frame it was
            // built in — for a let-bound `[i, i]` or `{a: i}`, the caller's
            // frame — so it is rebuilt over fresh frames where it can be
            // (`plan_detach`); otherwise it is stored as it is.
            let AbiClosure::Byte(value) = &target;
            return Ok(match self.plan_detach(view, value.clone(), &mut st)? {
                Some(root) => AbiClosure::Byte(self.build_plan(view, &st, root)?),
                None => target,
            });
        }
        if (c.arity() > 0 && !c.update()) || c.code() == self.program.cell_template {
            // A lambda or partial application, or an existing cell.
            return Ok(target);
        }
        // Not yet evaluated. Cell the original value: entering an alias
        // enters (and memoises) the slot it names, so the value is shared
        // with any other reader of that slot; the cell then memoises the
        // result itself, dropping the alias once evaluated. The update flag
        // (keeping code, env and annotation) makes entering the cell's slot
        // memoise even a non-updatable thunk.
        let BcValue::Closure(oc) = original else {
            return Ok(target);
        };
        // Stamp the original's frame annotation, not the intrinsic's own
        // (eu-oaz72.157): it is the call site a trace reports.
        let frame_ann = view.scoped(oc.env()).annotation();
        // An alias of a thunk whose free variables are all values: share one
        // trimmed cell with the slot the alias names (`plan_share`).
        let root = match self.plan_share(view, &oc, None, frame_ann, &mut st)? {
            Some(root) => root,
            None => {
                // When every free variable is already a value, close over a
                // minimal copy of the environment instead of the whole chain
                // it was built in (`plan_env`); otherwise keep the original
                // chain, and with it the sharing of any thunk the code reads.
                let env = self.plan_env(view, &oc, &mut st)?;
                st.push(DetachStep::Cell {
                    thunk: oc,
                    env,
                    annotation: frame_ann,
                    slot: None,
                })
            }
        };
        Ok(AbiClosure::Byte(self.build_plan(view, &st, root)?))
    }
}

impl BcBifContext<'_, '_> {
    /// Rebuild an evaluated value over fresh env frames (parent: the root
    /// env), so it no longer keeps alive the frames it was built in
    /// (eu-oaz72.70, dict design note §12): `plan_detach`, then `build_plan`.
    /// `None`, having allocated and changed nothing, where `plan_detach`
    /// refuses.
    #[cfg(test)]
    fn detach(
        &self,
        view: MutatorHeapView<'_>,
        value: BcValue,
        st: &mut DetachState,
    ) -> Result<Option<BcValue>, ExecutionError> {
        match self.plan_detach(view, value, st)? {
            Some(root) => self.build_plan(view, st, root).map(Some),
            None => Ok(None),
        }
    }

    /// Plan the rebuild of an evaluated value over fresh env frames, and
    /// return the index of its step. A native is kept as it is; a data
    /// constructor is rebuilt field by field, following `OP_ATOM` aliases
    /// (an updatable `Atom` thunk, `thunk ✳i`, too: its value is the value
    /// its slot names, and one not yet evaluated is refused below anyway); a
    /// nullary constructor over the root env is kept. A constructor already
    /// planned in this call is not planned again: its step is reused, so a
    /// value that shares a part (`[p, p]`) is rebuilt sharing it
    /// (eu-oaz72.157).
    ///
    /// `None`, leaving `st.steps` as it found them, if any reachable field
    /// is not a native or a data constructor and cannot be shared as a
    /// trimmed cell (`plan_share`: a function, an existing cell, a thunk with
    /// a free variable that is not a value), or if more than `st.budget`
    /// constructors would be rebuilt. The budget is shared with the
    /// `plan_share` and `plan_env` calls it makes, so a value that refers
    /// back to itself ends the recursion. Reads only: it never forces,
    /// allocates or writes.
    fn plan_detach(
        &self,
        view: MutatorHeapView<'_>,
        value: BcValue,
        st: &mut DetachState,
    ) -> Result<Option<usize>, ExecutionError> {
        let value = self.follow_aliases(view, value, true)?;
        let closure = AbiClosure::Byte(value);
        let Some((tag, env, offsets)) = self.cons_of(&closure) else {
            let AbiClosure::Byte(value) = closure;
            return Ok(
                matches!(value, BcValue::Native(_)).then(|| st.push(DetachStep::Keep(value)))
            );
        };
        let AbiClosure::Byte(BcValue::Closure(c)) = &closure else {
            return Ok(None);
        };
        if offsets.is_empty() && env == self.state.root_env {
            let AbiClosure::Byte(value) = closure;
            return Ok(Some(st.push(DetachStep::Keep(value))));
        }
        let key = (c.code(), env);
        if let Some(&(_, i)) = st.cons_memo.iter().find(|(k, _)| *k == key) {
            return Ok(Some(i));
        }
        if st.active.contains(&key) || st.budget == 0 {
            return Ok(None);
        }
        st.budget -= 1;
        st.active.push(key);
        let result = self.plan_cons(view, &closure, tag, env, &offsets, st);
        st.active.pop();
        let result = result?;
        if let Some(i) = result {
            st.cons_memo.push((key, i));
        }
        Ok(result)
    }

    /// `plan_detach`'s rebuild of one constructor's fields.
    fn plan_cons(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        tag: Tag,
        env: RefPtr<BcEnvFrame>,
        offsets: &ArgOffsets,
        st: &mut DetachState,
    ) -> Result<Option<usize>, ExecutionError> {
        let mark = st.steps.len();
        let mut fields: SmallVec<[usize; 4]> = SmallVec::with_capacity(offsets.len());
        for idx in 0..offsets.len() {
            let Some(AbiClosure::Byte(field)) = self.data_field(view, closure, idx) else {
                st.truncate(mark);
                return Ok(None);
            };
            if let Some(f) = self.plan_detach(view, field.clone(), st)? {
                fields.push(f);
                continue;
            }
            // An unevaluated field: share a trimmed cell with the
            // constructor's own slot (eu-oaz72.84).
            let BcValue::Closure(fc) = &field else {
                st.truncate(mark);
                return Ok(None);
            };
            let slot = match arg_ref(self.program.code.as_slice(), offsets[idx]) {
                Ok(DecodedRef::Local(j)) => Some((env, j as usize)),
                _ => None,
            };
            let ann = view.scoped(env).annotation();
            match self.plan_share(view, fc, slot, ann, st)? {
                Some(f) => fields.push(f),
                None => {
                    st.truncate(mark);
                    return Ok(None);
                }
            }
        }
        if fields.is_empty() {
            return Ok(Some(st.push(DetachStep::Nullary(tag))));
        }
        // Keep the original frame's annotation (eu-oaz72.83): it is the call
        // site an error trace reports as "called from here". Falling back to
        // the intrinsic's own site would blame the dict operation instead. (A
        // closure annotation is not observable in any trace, so it is not
        // copied.)
        let code = self
            .program
            .templates
            .get(tag as usize)
            .copied()
            .ok_or_else(|| {
                ExecutionError::Panic(
                    self.state.annotation,
                    format!("bytecode: no constructor template for tag {tag}"),
                )
            })?;
        Ok(Some(st.push(DetachStep::Cons {
            code,
            annotation: view.scoped(env).annotation(),
            fields,
        })))
    }

    /// Allocate a plan's steps in order, write each shared cell back into
    /// its slot, and return the value of step `root`. Nothing is collected
    /// while it runs, since an intrinsic does not reach a safe point between
    /// allocations, so the values the plan holds stay valid.
    fn build_plan(
        &self,
        view: MutatorHeapView<'_>,
        st: &DetachState,
        root: usize,
    ) -> Result<BcValue, ExecutionError> {
        let root_env = self.state.root_env;
        let mut built: Vec<DetachBuilt> = Vec::with_capacity(st.steps.len());
        let value_of = |built: &[DetachBuilt], i: usize| -> Result<BcValue, ExecutionError> {
            match built.get(i) {
                Some(DetachBuilt::Value(v)) => Ok(v.clone()),
                _ => Err(ExecutionError::Panic(
                    self.state.annotation,
                    format!("bytecode: detach plan step {i} is not a value"),
                )),
            }
        };
        for step in &st.steps {
            let done = match step {
                DetachStep::Keep(value) => DetachBuilt::Value(value.clone()),
                DetachStep::Nullary(tag) => DetachBuilt::Value(self.build_data(view, *tag, &[])?),
                DetachStep::Cons {
                    code,
                    annotation,
                    fields,
                } => {
                    let values = fields
                        .iter()
                        .map(|&i| value_of(&built, i))
                        .collect::<Result<SmallVec<[BcValue; 4]>, _>>()?;
                    let env = view.frame_from_values(
                        values.into_iter(),
                        fields.len(),
                        root_env,
                        *annotation,
                    )?;
                    DetachBuilt::Value(BcValue::Closure(BcClosure::new(*code, env)))
                }
                DetachStep::Env {
                    tail,
                    frames,
                    slots,
                } => {
                    let hole = BcValue::Closure(BcClosure::new(self.program.blackhole, root_env));
                    let values = slots
                        .iter()
                        .map(|s| match s {
                            Some(i) => value_of(&built, *i),
                            None => Ok(hole.clone()),
                        })
                        .collect::<Result<Vec<BcValue>, _>>()?;
                    // Rebuild the chain outermost frame first, so each new
                    // frame's parent is the one beyond it.
                    let mut parent = *tail;
                    let mut end = values.len();
                    for &(len, ann) in frames.iter().rev() {
                        let start = end - len;
                        parent = view.frame_from_values(
                            values[start..end].iter().cloned(),
                            len,
                            parent,
                            ann,
                        )?;
                        end = start;
                    }
                    DetachBuilt::Env(parent)
                }
                DetachStep::Cell {
                    thunk,
                    env,
                    annotation,
                    slot,
                } => {
                    let env = match env {
                        Some(i) => match built.get(*i) {
                            Some(DetachBuilt::Env(e)) => *e,
                            _ => {
                                return Err(ExecutionError::Panic(
                                    self.state.annotation,
                                    format!("bytecode: detach plan step {i} is not an env"),
                                ))
                            }
                        },
                        None => thunk.env(),
                    };
                    let thunk = BcValue::Closure(BcClosure::close(
                        &InfoTagged::thunk_annotated(thunk.code(), thunk.annotation()),
                        env,
                    ));
                    let frame = view.frame_from_value(thunk, root_env, *annotation)?;
                    let cell = BcClosure::new(self.program.cell_template, frame);
                    if let Some((slot_env, slot_idx)) = slot {
                        view.scoped(*slot_env)
                            .update(&view, *slot_idx, BcValue::Closure(cell))?;
                    }
                    DetachBuilt::Value(BcValue::Closure(cell))
                }
            };
            built.push(done);
        }
        value_of(&built, root)
    }

    /// The flat environment indices a thunk's code reads from the frame it
    /// closes over (with repeats), or `None` when the scan gives up (more
    /// than [`FREE_VAR_SCAN_NODES`] nodes, a malformed node).
    ///
    /// The scan follows binders. A flat index `n` read at binder depth `d`
    /// (the slots bound inside the code so far) names the closure's own
    /// environment at `n - d` when `n >= d`, and a local binding otherwise.
    /// Depth grows by the frame each binder pushes: a `Let`/`LetRec` by its
    /// binding count, a lambda form by its arity, a case branch by its
    /// constructor's arity, a case fallback by one, a `DeMeta` handler by two
    /// and its `or_else` by one (`return_data`, `return_native`,
    /// `return_meta`). Overestimating a frame would drop a free index, so
    /// each size is the one the machine allocates.
    fn free_slots(&self, start: usize) -> Option<SmallVec<[usize; 16]>> {
        let code = self.program.code.as_slice();
        let mut free: SmallVec<[usize; 16]> = SmallVec::new();
        let mut work: SmallVec<[(usize, usize); 16]> = SmallVec::new();
        work.push((start, 0));
        let mut nodes = 0usize;
        let note = |free: &mut SmallVec<[usize; 16]>, r: DecodedRef, depth: usize| -> Option<()> {
            if let DecodedRef::Local(n) = r {
                if let Some(i) = (n as usize).checked_sub(depth) {
                    free.push(i);
                }
            }
            Some(())
        };
        while let Some((off, depth)) = work.pop() {
            nodes += 1;
            if nodes > FREE_VAR_SCAN_NODES {
                return None;
            }
            let mut pc = off;
            match Op::from_u8(read_u8(code, &mut pc))? {
                Op::Atom => note(&mut free, read_ref(code, &mut pc).ok()?, depth)?,
                Op::Case => {
                    let scr = read_u32(code, &mut pc);
                    let min_tag = read_u8(code, &mut pc);
                    let len = read_u8(code, &mut pc);
                    work.push((scr as usize, depth));
                    for i in 0..len {
                        let entry = read_u32(code, &mut pc);
                        if entry != NO_BRANCH {
                            let tag = min_tag.checked_add(i)?;
                            let arity = super::closed::branch_frame_size(tag)?;
                            work.push((entry as usize, depth + arity));
                        }
                    }
                    if read_u8(code, &mut pc) == 1 {
                        work.push((
                            read_u32(code, &mut pc) as usize,
                            depth + super::closed::FALLBACK_FRAME,
                        ));
                    }
                }
                Op::Cons => {
                    let _tag = read_u8(code, &mut pc);
                    for a in read_arg_offsets(code, &mut pc) {
                        work.push((a as usize, depth));
                    }
                }
                Op::App | Op::DirectApp => {
                    let op_is_direct = code[off] == Op::DirectApp as u8;
                    let _flags = read_u8(code, &mut pc);
                    if op_is_direct {
                        let _smid = read_u32(code, &mut pc);
                    }
                    note(&mut free, read_ref(code, &mut pc).ok()?, depth)?;
                    for a in read_arg_offsets(code, &mut pc) {
                        work.push((a as usize, depth));
                    }
                }
                Op::Bif => {
                    let _intrinsic = read_u16(code, &mut pc);
                    for a in read_arg_offsets(code, &mut pc) {
                        work.push((a as usize, depth));
                    }
                }
                Op::Let | Op::LetRec => {
                    let count = read_u32(code, &mut pc) as usize;
                    // A `Let`'s bindings close over the enclosing frame; a
                    // `LetRec`'s over the frame it allocates.
                    let inner = if code[off] == Op::LetRec as u8 {
                        depth + count
                    } else {
                        depth
                    };
                    for _ in 0..count {
                        let h = read_form_header(code, &mut pc);
                        work.push((h.body as usize, inner + h.arity as usize));
                    }
                    work.push((read_u32(code, &mut pc) as usize, depth + count));
                }
                Op::Ann => {
                    let _smid = read_u32(code, &mut pc);
                    work.push((read_u32(code, &mut pc) as usize, depth));
                }
                Op::Meta => {
                    work.push((read_u32(code, &mut pc) as usize, depth));
                    work.push((read_u32(code, &mut pc) as usize, depth));
                }
                Op::DeMeta => {
                    work.push((read_u32(code, &mut pc) as usize, depth));
                    work.push((
                        read_u32(code, &mut pc) as usize,
                        depth + super::closed::DEMETA_HANDLER_FRAME,
                    ));
                    work.push((
                        read_u32(code, &mut pc) as usize,
                        depth + super::closed::DEMETA_OR_ELSE_FRAME,
                    ));
                }
                Op::Seq => {
                    work.push((read_u32(code, &mut pc) as usize, depth));
                    work.push((read_u32(code, &mut pc) as usize, depth));
                }
                Op::LookupLit => {
                    let _smid = read_u32(code, &mut pc);
                    note(&mut free, read_ref(code, &mut pc).ok()?, depth)?;
                    note(&mut free, read_ref(code, &mut pc).ok()?, depth)?;
                    work.push((read_u32(code, &mut pc) as usize, depth));
                }
                Op::FusedPrimop => {
                    let _id = read_u16(code, &mut pc);
                    work.push((read_u32(code, &mut pc) as usize, depth));
                    work.push((read_u32(code, &mut pc) as usize, depth));
                }
                Op::BlackHole => {}
            }
        }
        Some(free)
    }

    /// Store an unevaluated thunk reached through `OP_ATOM` aliases without
    /// pinning the frame the alias lives in (eu-oaz72.84).
    ///
    /// `alias` (found in `slot`, when it is a slot's value rather than a bare
    /// alias argument) names a slot `(E, k)` whose value is an unevaluated thunk `T`
    /// with all its free variables already values (`plan_env`). Plan a
    /// one-slot frame `F` holding `T` over its minimal environment, the
    /// shared cell `cell_template` over `F` (as `memo_cell` does for a lazy
    /// value), and the write of that cell back into `E[k]`, and return the
    /// cell's step (`build_plan` carries it out). The caller's
    /// slot and the stored value then name the same `F[0]`: `T` is evaluated
    /// once and memoised for both, as before, but the stored value no longer
    /// reaches `E`. Replacing `E[k]` is invisible to readers of it: the cell
    /// enters `T` and yields the same value.
    ///
    /// A slot already shared in this call reuses its cell's step, so two
    /// fields naming one thunk store one cell (eu-oaz72.157). A slot whose
    /// sharing is still being planned (its thunk reads a constructor that
    /// holds the thunk) is refused, for the same reason: that constructor is
    /// then kept as it is, and reads the cell through the slot's write-back.
    ///
    /// `None`, leaving `st.steps` as it found them, unless the walk ends at a thunk that is a
    /// plain unevaluated one: not a function, an existing cell, a black hole
    /// (under evaluation: its `Update` continuation still names the slot), a
    /// global or constant, or one with a free variable that is not a value.
    fn plan_share(
        &self,
        view: MutatorHeapView<'_>,
        alias: &BcClosure,
        mut slot: Option<(RefPtr<BcEnvFrame>, usize)>,
        annotation: Smid,
        st: &mut DetachState,
    ) -> Result<Option<usize>, ExecutionError> {
        let code = self.program.code.as_slice();
        let mut cur = *alias;
        for _ in 0..ATOM_HOP_LIMIT {
            if cur.code() == self.program.cell_template || cur.code() == self.program.blackhole {
                return Ok(None);
            }
            if cur.update() || cur.arity() > 0 {
                break;
            }
            let mut pc = peek_pc(self.decoded, &cur);
            if Op::from_u8(read_u8(code, &mut pc)) != Some(Op::Atom) {
                break;
            }
            let DecodedRef::Local(k) = read_ref(code, &mut pc)? else {
                return Ok(None);
            };
            let Some(BcValue::Closure(next)) = view.scoped(cur.env()).get(&view, k as usize) else {
                return Ok(None);
            };
            slot = Some((cur.env(), k as usize));
            cur = next;
        }
        // The walk may have run out of hops without testing its last `cur`.
        if cur.code() == self.program.cell_template || cur.code() == self.program.blackhole {
            return Ok(None);
        }
        let Some((slot_env, slot_idx)) = slot else {
            return Ok(None);
        };
        // The slot as an update would find it. A slot that cannot be named
        // so is refused: its write-back would fail anyway.
        let Some(slot_key) = view
            .scoped(slot_env)
            .slot(&view, slot_idx)
            .and_then(|(arr, i)| arr.allocated_data().map(|p| (p.as_ptr() as usize, i)))
        else {
            return Ok(None);
        };
        if let Some(&(_, i)) = st.slot_memo.iter().find(|(k, _)| *k == slot_key) {
            return Ok(Some(i));
        }
        if st.active_slots.contains(&slot_key) {
            return Ok(None);
        }
        if cur.arity() > 0
            || self
                .cons_of(&AbiClosure::Byte(BcValue::Closure(cur)))
                .is_some()
        {
            return Ok(None);
        }
        st.active_slots.push(slot_key);
        let env = self.plan_env(view, &cur, st);
        st.active_slots.pop();
        let Some(env) = env? else {
            return Ok(None);
        };
        let cell = st.push(DetachStep::Cell {
            thunk: cur,
            env: Some(env),
            annotation,
            slot: Some((slot_env, slot_idx)),
        });
        st.slot_memo.push((slot_key, cell));
        Ok(Some(cell))
    }

    /// A minimal environment for an unevaluated closure about to be stored
    /// (eu-oaz72.84): one frame standing for the innermost frames of its
    /// chain (the first `MINIMAL_ENV_OUTER` slots' worth), holding only the
    /// values the closure's code reads, at the flat indices the code already
    /// uses, so nothing is renumbered and the bytecode is unchanged. Its
    /// parent is the original chain from the first outer frame on, shared, so
    /// a variable out there is read through the same slot as before. Every
    /// other inner slot holds a black hole, so a read the scan missed is a
    /// loud error and not a wrong value.
    ///
    /// `None` (the caller keeps the original chain) unless every free
    /// variable in the inner region is already a value: a native, a function,
    /// or an evaluated data constructor (rebuilt by `plan_detach` where it can
    /// be). A free variable there that is still a thunk is shared through its
    /// slot, and a copy would evaluate it again, so it is never copied. Reads only: it never
    /// forces, allocates or writes.
    fn plan_env(
        &self,
        view: MutatorHeapView<'_>,
        closure: &BcClosure,
        st: &mut DetachState,
    ) -> Result<Option<usize>, ExecutionError> {
        let root = self.state.root_env;
        if closure.arity() > 0 || closure.env() == root {
            return Ok(None);
        }
        // Walk to the first frame starting at `MINIMAL_ENV_OUTER` or beyond:
        // everything before it (`inner` slots) is copied, it and the rest
        // are shared. The inner frames' sizes and annotations are recorded so
        // the copy keeps one frame per original (error traces read the
        // annotation of each frame in the chain).
        let mut inner = 0usize;
        let mut tail = closure.env();
        let mut frames: SmallVec<[(usize, Smid); 8]> = SmallVec::new();
        while tail != root && inner < MINIMAL_ENV_OUTER {
            let frame = view.scoped(tail);
            let len = frame.logical_len();
            inner += len;
            frames.push((len, frame.annotation()));
            match frame.next_frame() {
                Some(next) => tail = next,
                None => {
                    tail = root;
                    break;
                }
            }
        }
        if inner > MINIMAL_ENV_SLOTS {
            return Ok(None);
        }
        let Some(mut free) = self.free_slots(peek_pc(self.decoded, closure)) else {
            return Ok(None);
        };
        // A constructor read twice is planned once (and `plan_detach`'s memo
        // would reuse its step anyway).
        free.sort_unstable();
        free.dedup();
        let mark = st.steps.len();
        let env = view.scoped(closure.env());
        let mut slots: Vec<Option<usize>> = vec![None; inner];
        for &i in free.iter().filter(|&&i| i < inner) {
            let Some(value) = env.get(&view, i) else {
                st.truncate(mark);
                return Ok(None);
            };
            let value = self.follow_aliases(view, value, false)?;
            let step = match &value {
                BcValue::Native(_) => st.push(DetachStep::Keep(value)),
                BcValue::Closure(c) if c.arity() > 0 => st.push(DetachStep::Keep(value)),
                BcValue::Closure(_) => {
                    let as_abi = AbiClosure::Byte(value.clone());
                    if self.cons_of(&as_abi).is_none() {
                        st.truncate(mark);
                        return Ok(None);
                    }
                    match self.plan_detach(view, value.clone(), st)? {
                        Some(step) => step,
                        None => st.push(DetachStep::Keep(value)),
                    }
                }
            };
            slots[i] = Some(step);
        }
        Ok(Some(st.push(DetachStep::Env {
            tail,
            frames,
            slots,
        })))
    }

    /// The value that an `OP_META` closure gives metadata to, if it is one.
    fn under_metadata(&self, view: MutatorHeapView<'_>, value: &BcValue) -> Option<BcValue> {
        let BcValue::Closure(c) = value else {
            return None;
        };
        if c.arity() > 0 {
            return None;
        }
        let code = self.program.code.as_slice();
        let mut pc = peek_pc(self.decoded, c);
        if Op::from_u8(read_u8(code, &mut pc)) != Some(Op::Meta) {
            return None;
        }
        read_u32(code, &mut pc);
        let body = arg_ref(code, read_u32(code, &mut pc)).ok()?;
        let (constants, globals) = (&self.state.constants, self.state.globals);
        resolve_ref(view, constants, c.env(), globals, body).ok()
    }

    /// Follow `OP_ATOM` alias closures to the value they name (at most a
    /// bounded number of hops; a longer chain is returned where it stops).
    /// An updatable alias (a thunk) is followed only if `through_thunks`:
    /// the caller must then accept the target only if it is evaluated or
    /// memoises itself (an existing cell), since otherwise storing the
    /// target would bypass the thunk's memoisation.
    fn follow_aliases(
        &self,
        view: MutatorHeapView<'_>,
        mut value: BcValue,
        through_thunks: bool,
    ) -> Result<BcValue, ExecutionError> {
        for _ in 0..ATOM_HOP_LIMIT {
            let BcValue::Closure(c) = &value else {
                break;
            };
            if (c.update() && !through_thunks) || c.arity() > 0 {
                break;
            }
            let code = self.program.code.as_slice();
            let mut pc = peek_pc(self.decoded, c);
            if Op::from_u8(read_u8(code, &mut pc)) != Some(Op::Atom) {
                break;
            }
            let dref = read_ref(code, &mut pc)?;
            value = resolve_ref(
                view,
                &self.state.constants,
                c.env(),
                self.state.globals,
                dref,
            )?;
        }
        Ok(value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::sourcemap::Smid;
    use crate::eval::bytecode::{encode, BcClosure, BcEnvBuilder};
    use crate::eval::memory::alloc::ScopedAllocator;
    use crate::eval::memory::heap::Heap;
    use crate::eval::stg::syntax::{dsl, LambdaForm, StgSyn};
    use std::rc::Rc;

    mod cx;

    /// A machine with no intrinsics and a null emitter (self-contained
    /// programs).
    fn bare_machine(
        program: BytecodeProgram,
        root_off: CodeRef,
        global_forms: &[GlobalForm],
    ) -> BytecodeMachine<'static> {
        BytecodeMachine::new(
            program,
            root_off,
            global_forms,
            Vec::new(),
            Box::new(NullEmitter),
            0,
            false,
        )
        .unwrap()
    }

    #[test]
    fn read_ref_decodes_tags() {
        // REF_L, payload 5 ; REF_V, payload 9
        let code = [REF_L, 5, 0, 0, 0, REF_V, 9, 0, 0, 0];
        let mut pc = 0usize;
        assert_eq!(read_ref(&code, &mut pc).unwrap(), DecodedRef::Local(5));
        assert_eq!(read_ref(&code, &mut pc).unwrap(), DecodedRef::Value(9));
    }

    #[test]
    fn resolve_value_const_yields_native() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let constants = vec![Ref::V(Native::Num(serde_json::Number::from(42)))];

        let v = resolve_ref(view, &constants, root, root, DecodedRef::Value(0)).unwrap();
        match v {
            BcValue::Native(Native::Num(n)) => assert_eq!(n.as_i64(), Some(42)),
            _ => panic!("expected native num"),
        }
    }

    #[test]
    fn resolve_local_reads_env_slot() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        // A frame with one closure slot (code offset 3) over root.
        let frame = view
            .frame_from_saturation(
                view.array(&[BcValue::Closure(BcClosure::new(3, root))])
                    .unwrap(),
                root,
                Default::default(),
            )
            .unwrap();
        let v = resolve_ref(view, &[], frame, root, DecodedRef::Local(0)).unwrap();
        assert_eq!(v.as_closure().unwrap().code(), 3);
    }

    #[test]
    fn resolve_out_of_range_refs_report_bad_index() {
        // Pins the variant and index payload returned on the miss path for
        // each kind of reference.
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        match resolve_ref(view, &[], root, root, DecodedRef::Local(7)) {
            Err(ExecutionError::BadEnvironmentIndex(7)) => {}
            Err(e) => panic!("expected BadEnvironmentIndex(7), got {e:?}"),
            Ok(_) => panic!("expected BadEnvironmentIndex(7), got a value"),
        }
        match resolve_ref(view, &[], root, root, DecodedRef::Global(11)) {
            Err(ExecutionError::BadGlobalIndex(11)) => {}
            Err(e) => panic!("expected BadGlobalIndex(11), got {e:?}"),
            Ok(_) => panic!("expected BadGlobalIndex(11), got a value"),
        }
    }

    #[test]
    fn read_arg_offsets_roundtrip() {
        let (prog, root, _) = encode(&dsl::app(dsl::gref(0), vec![dsl::num(7)]), &[]);
        let mut pc = root as usize + 1; // skip Op::App
        let _flags = read_u8(&prog.code, &mut pc);
        let _callable = read_ref(&prog.code, &mut pc).unwrap();
        let offs = read_arg_offsets(&prog.code, &mut pc);
        assert_eq!(offs.len(), 1);
        assert_eq!(
            prog.code[offs[0] as usize],
            crate::eval::bytecode::Op::Atom as u8
        );
    }

    #[test]
    fn read_branch_table_roundtrip() {
        let syn = dsl::case(
            dsl::local(0),
            vec![(2, dsl::atom(dsl::num(10))), (4, dsl::atom(dsl::num(20)))],
            dsl::atom(dsl::num(30)),
        );
        let (prog, root, _) = encode(&syn, &[]);
        let mut pc = root as usize + 1; // skip Op::Case
        let _scr = read_u32(&prog.code, &mut pc);
        let (min_tag, entries) = read_branch_table(&prog.code, &mut pc);
        assert_eq!(min_tag, 2);
        assert_eq!(entries.len(), 3);
        assert!(entries[0].is_some());
        assert!(entries[1].is_none()); // gap at tag 3
        assert!(entries[2].is_some());
    }

    #[test]
    fn read_form_header_roundtrip() {
        let syn = dsl::let_(vec![dsl::thunk(dsl::atom(dsl::num(5)))], dsl::local(0));
        let (prog, root, _) = encode(&syn, &[]);
        let mut pc = root as usize + 1; // skip Op::Let
        let count = read_u32(&prog.code, &mut pc);
        assert_eq!(count, 1);
        let hdr = read_form_header(&prog.code, &mut pc);
        assert_eq!(hdr.kind, crate::eval::bytecode::FORM_THUNK);
        assert_eq!(hdr.arity, 0);
        assert!((hdr.body as usize) < prog.code.len());
    }

    /// eu-7fjiq: `target_annotation` must look *through* a leading
    /// `Let`/`LetRec` to find the thunk's leading `Ann`, on both dispatch
    /// paths — the inliner's argument-sharing `Let` (eu-gua64) compiles
    /// `Ann(App)` as `Let(..., Ann(App))`, hiding the annotation from a
    /// single-node peek.
    ///
    /// Fault injection: reverting either arm of `target_annotation` to a bare
    /// byte-offset / ordinal `Ann` check (no `Op::Let`/`Op::LetRec` handling)
    /// makes the corresponding assertion below fail (`Smid::default()`
    /// instead of the expected smid).
    #[test]
    fn target_annotation_looks_through_let_byte_dispatch() {
        let smid = Smid::from(42);
        let syn = dsl::let_(vec![], dsl::ann(smid, dsl::atom(dsl::num(9))));
        let (prog, root, _) = encode(&syn, &[]);

        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let closure = BcClosure::new(root, env);

        // Byte-dispatch path: an empty `DecodedProgram` signals `off_of` is
        // empty, so `target_annotation` peeks the raw byte stream.
        assert_eq!(
            target_annotation(&prog, &DecodedProgram::default(), &closure),
            smid,
            "byte-dispatch: a leading Let wrapping Ann(App) must not hide the smid"
        );
    }

    #[test]
    fn target_annotation_looks_through_let_predecoded() {
        let smid = Smid::from(42);
        let syn = dsl::let_(vec![], dsl::ann(smid, dsl::atom(dsl::num(9))));
        let (prog, root, global_forms) = encode(&syn, &[]);
        let decoded = decode_program(&prog, root, &global_forms).unwrap();

        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let closure = BcClosure::new(decoded.ordinal(root), env);

        assert_eq!(
            target_annotation(&prog, &decoded, &closure),
            smid,
            "pre-decode: a leading Let wrapping Ann(App) must not hide the smid"
        );
    }

    /// As above, but the `Ann` sits behind *two* stacked binding groups
    /// (`Let(LetRec(Ann(...)))`) — repeated inlining can stack more than one
    /// sharing wrapper, so the look-through must recurse rather than peek
    /// only one level deep. Covers both dispatch paths.
    #[test]
    fn target_annotation_looks_through_nested_let_letrec() {
        let smid = Smid::from(99);
        let syn = dsl::let_(
            vec![],
            dsl::letrec_(vec![], dsl::ann(smid, dsl::atom(dsl::num(1)))),
        );
        let (prog, root, global_forms) = encode(&syn, &[]);

        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        assert_eq!(
            target_annotation(
                &prog,
                &DecodedProgram::default(),
                &BcClosure::new(root, env)
            ),
            smid,
            "byte-dispatch: nested Let/LetRec wrappers must all be looked through"
        );

        let decoded = decode_program(&prog, root, &global_forms).unwrap();
        assert_eq!(
            target_annotation(&prog, &decoded, &BcClosure::new(decoded.ordinal(root), env)),
            smid,
            "pre-decode: nested Let/LetRec wrappers must all be looked through"
        );
    }

    /// A `Let` whose body genuinely carries no annotation must still fall
    /// back to `Smid::default()` on both dispatch paths — the look-through
    /// must not invent a location that was never compiled.
    #[test]
    fn target_annotation_let_without_ann_is_default() {
        let syn = dsl::let_(vec![], dsl::atom(dsl::num(9)));
        let (prog, root, global_forms) = encode(&syn, &[]);

        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        assert_eq!(
            target_annotation(
                &prog,
                &DecodedProgram::default(),
                &BcClosure::new(root, env)
            ),
            Smid::default()
        );

        let decoded = decode_program(&prog, root, &global_forms).unwrap();
        assert_eq!(
            target_annotation(&prog, &decoded, &BcClosure::new(decoded.ordinal(root), env)),
            Smid::default()
        );
    }

    use crate::eval::memory::array::Array;

    fn num(n: i64) -> Native {
        Native::Num(serde_json::Number::from(n))
    }

    #[test]
    fn return_native_branch_fallback_binds_value() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);

        let bt: Array<Option<CodeRef>> = view.array(&[]).unwrap();
        state.stack.push(BcContinuation::Branch {
            min_tag: 0,
            branch_table: bt,
            fallback: Some(7),
            environment: root,
            annotation: Default::default(),
        });
        return_native(&mut state, view, &DecodedProgram::default(), num(99)).unwrap();

        let c = state.current.as_closure().unwrap();
        assert_eq!(c.code(), 7);
        let frame = view.scoped(c.env());
        match frame.get(&view, 0).unwrap() {
            BcValue::Native(Native::Num(n)) => assert_eq!(n.as_i64(), Some(99)),
            _ => panic!("expected native slot"),
        }
    }

    /// eu-oaz72.202: a library location after the user call site must not
    /// displace it from the error-reporting fallback, though it still moves
    /// `last_annotation` (which the profiler reads).
    #[test]
    fn fallback_annotation_keeps_the_last_user_location() {
        use crate::common::sourcemap::SourceMap;
        use codespan::Span;
        let mut sm = SourceMap::new();
        let user = sm.add(0, Span::new(1u32, 3u32));
        let prelude = sm.add(1, Span::new(5u32, 9u32));
        sm.mark_resource_file(1);

        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);

        // Without a mask the fallback is `last_annotation`, unfiltered.
        state.set_annotation(user);
        state.set_annotation(prelude);
        assert_eq!(state.fallback_annotation(), prelude);

        state.user_locations = sm.user_location_mask().into_boxed_slice();
        state.set_annotation(user);
        state.set_annotation(prelude);
        state.set_annotation(Smid::default());
        assert_eq!(state.last_annotation, prelude);
        assert_eq!(state.fallback_annotation(), user);
    }

    #[test]
    fn return_native_empty_stack_terminates() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        return_native(&mut state, view, &DecodedProgram::default(), num(1)).unwrap();
        assert!(state.terminated);
    }

    #[test]
    fn return_native_branch_no_fallback_errors() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);

        let bt: Array<Option<CodeRef>> = view.array(&[]).unwrap();
        state.stack.push(BcContinuation::Branch {
            min_tag: 0,
            branch_table: bt,
            fallback: None,
            environment: root,
            annotation: Default::default(),
        });
        let err = return_native(&mut state, view, &DecodedProgram::default(), num(1));
        assert!(matches!(err, Err(ExecutionError::NoBranchForNative(..))));
    }

    /// A case with no fallback that receives a native blames its own
    /// push-time annotation, not whatever the scrutinee left live
    /// (eu-oaz72.122).
    #[test]
    fn return_native_no_branch_blames_case_annotation() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);

        let bt: Array<Option<CodeRef>> = view.array(&[]).unwrap();
        state.stack.push(BcContinuation::Branch {
            min_tag: 0,
            branch_table: bt,
            fallback: None,
            environment: root,
            annotation: Smid::from(11),
        });
        state.set_annotation(Smid::from(22));
        match return_native(&mut state, view, &DecodedProgram::default(), num(1)) {
            Err(ExecutionError::NoBranchForNative(smid, _)) => assert_eq!(smid, Smid::from(11)),
            other => panic!("expected NoBranchForNative, got {other:?}"),
        }
    }

    /// A `DeMeta` continuation restores the annotation live when it was
    /// pushed, whatever kind of value resumes it (eu-oaz72.122).
    #[test]
    fn demeta_resume_restores_push_time_annotation() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let push = |state: &mut BcMachineState| {
            state.stack.push(BcContinuation::DeMeta {
                handler: 3,
                or_else: 5,
                environment: root,
                annotation: Smid::from(11),
            });
            state.set_annotation(Smid::from(22));
        };

        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        push(&mut state);
        return_native(&mut state, view, &DecodedProgram::default(), num(1)).unwrap();
        assert_eq!(state.annotation, Smid::from(11));

        let fun_env = view
            .frame_from_saturation(view.array(&[]).unwrap(), root, Default::default())
            .unwrap();
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(0, fun_env)),
            root,
            root,
            vec![],
        );
        push(&mut state);
        return_fun(
            &mut state,
            view,
            &BytecodeProgram::default(),
            &DecodedProgram::default(),
        )
        .unwrap();
        assert_eq!(state.annotation, Smid::from(11));
    }

    #[test]
    fn return_data_branch_match_binds_field() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        // Constructor env holding one field: native 5.
        let cons_env = view
            .frame_from_saturation(
                view.array(&[BcValue::Native(num(5))]).unwrap(),
                root,
                Default::default(),
            )
            .unwrap();
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(0, cons_env)),
            root,
            root,
            vec![],
        );

        // Branch matching tag 7 → body offset 42.
        let bt: Array<Option<CodeRef>> = view.array(&[Some(42u32)]).unwrap();
        state.stack.push(BcContinuation::Branch {
            min_tag: 7,
            branch_table: bt,
            fallback: None,
            environment: root,
            annotation: Default::default(),
        });

        return_data(
            &mut state,
            view,
            &BytecodeProgram::default(),
            &DecodedProgram::default(),
            7,
            &[DecodedRef::Local(0), DecodedRef::Local(0)],
            &[],
        )
        .unwrap();

        let c = state.current.as_closure().unwrap();
        assert_eq!(c.code(), 42);
        let frame = view.scoped(c.env());
        match frame.get(&view, 0).unwrap() {
            BcValue::Native(Native::Num(n)) => assert_eq!(n.as_i64(), Some(5)),
            _ => panic!("expected field bound in branch env"),
        }
    }

    #[test]
    fn return_data_no_branch_no_fallback_errors() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(0, root)),
            root,
            root,
            vec![],
        );

        let bt: Array<Option<CodeRef>> = view.array(&[Some(1u32)]).unwrap();
        state.stack.push(BcContinuation::Branch {
            min_tag: 7,
            branch_table: bt,
            fallback: None,
            environment: root,
            annotation: Default::default(),
        });
        // Return tag 6 (no branch, no fallback).
        let err = return_data(
            &mut state,
            view,
            &BytecodeProgram::default(),
            &DecodedProgram::default(),
            6,
            &[],
            &[],
        );
        assert!(matches!(err, Err(ExecutionError::NoBranchForDataTag(..))));
    }

    #[test]
    fn return_fun_exact_application_saturates() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        let fun = BcClosure::new_annotated_lambda(10, 1, root, Default::default());
        let mut state = BcMachineState::new(BcValue::Closure(fun), root, root, vec![]);
        let arg = BcValue::Closure(BcClosure::new(55, root));
        state.stack.push(BcContinuation::ApplyTo {
            args: view.array(&[arg]).unwrap(),
            callable_meta: None,
            annotation: Default::default(),
        });

        return_fun(
            &mut state,
            view,
            &BytecodeProgram::default(),
            &DecodedProgram::default(),
        )
        .unwrap();

        let c = state.current.as_closure().unwrap();
        assert_eq!(c.code(), 10);
        let frame = view.scoped(c.env());
        assert_eq!(
            frame.get(&view, 0).unwrap().as_closure().unwrap().code(),
            55
        );
    }

    #[test]
    fn return_fun_over_application_pushes_surplus() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

        // Arity-1 function applied to 2 args → saturate with 1, push ApplyTo[1].
        let fun = BcClosure::new_annotated_lambda(10, 1, root, Default::default());
        let mut state = BcMachineState::new(BcValue::Closure(fun), root, root, vec![]);
        let a = BcValue::Closure(BcClosure::new(55, root));
        let b = BcValue::Closure(BcClosure::new(66, root));
        state.stack.push(BcContinuation::ApplyTo {
            args: view.array(&[a, b]).unwrap(),
            callable_meta: None,
            annotation: Default::default(),
        });

        return_fun(
            &mut state,
            view,
            &BytecodeProgram::default(),
            &DecodedProgram::default(),
        )
        .unwrap();

        assert_eq!(state.current.as_closure().unwrap().code(), 10);
        assert_eq!(state.stack.len(), 1);
        match &state.stack[0] {
            BcContinuation::ApplyTo { args, .. } => assert_eq!(args.len(), 1),
            _ => panic!("expected surplus ApplyTo"),
        }
    }

    use crate::eval::memory::symbol::SymbolPool;
    use crate::eval::stg::tags::DataConstructor;

    /// Drive a freshly-encoded program to termination and return the final
    /// value.
    fn run_to_end(syn: &std::rc::Rc<crate::eval::stg::syntax::StgSyn>) -> Native {
        let (prog, root, _) = encode(syn, &[]);
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let mut pool = SymbolPool::new();
        let constants = prog.prepare_constants(view, &mut pool).unwrap();
        let root_env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(root, root_env)),
            root_env,
            root_env,
            constants,
        );
        state.blackhole = prog.blackhole;
        let mut guard = 0;
        while !state.terminated && guard < 1000 {
            step(&mut state, view, &prog, &DecodedProgram::default()).unwrap();
            guard += 1;
        }
        assert!(state.terminated, "machine did not terminate");
        match state.current {
            BcValue::Native(n) => n,
            BcValue::Closure(_) => panic!("expected a native result"),
        }
    }

    #[test]
    fn run_atom_returns_native() {
        match run_to_end(&dsl::atom(dsl::num(42))) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(42)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn run_case_over_nil_matches_branch() {
        let nil_tag = DataConstructor::ListNil.tag();
        let syn = dsl::case(
            dsl::nil(),
            vec![(nil_tag, dsl::atom(dsl::num(7)))],
            dsl::atom(dsl::num(0)),
        );
        match run_to_end(&syn) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(7)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn run_let_value() {
        // let x = 5 in x
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        match run_to_end(&syn) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(5)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn run_apply_identity() {
        // let id = \x.x in id(5)
        let syn = dsl::let_(
            vec![dsl::lambda(1, dsl::local(0))],
            dsl::app(dsl::lref(0), vec![dsl::num(5)]),
        );
        match run_to_end(&syn) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(5)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn bif_arm_captures_intrinsic_and_args() {
        let syn = dsl::app_bif(3, vec![dsl::num(1), dsl::num(2)]);
        let (prog, root, _) = encode(&syn, &[]);
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let mut pool = SymbolPool::new();
        let constants = prog.prepare_constants(view, &mut pool).unwrap();
        let root_env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(
            BcValue::Closure(BcClosure::new(root, root_env)),
            root_env,
            root_env,
            constants,
        );
        handle_op(&mut state, view, &prog, &DecodedProgram::default()).unwrap();
        assert_eq!(state.pending_bif, Some(3));
        assert_eq!(state.pending_bif_args.len(), 2);
    }

    #[test]
    fn run_direct_apply_identity() {
        // let id = \x.x in id(5) via DirectApp (exact-arity fast path)
        let syn = dsl::let_(
            vec![dsl::lambda(1, dsl::local(0))],
            dsl::direct_app(Default::default(), dsl::lref(0), vec![dsl::num(5)]),
        );
        match run_to_end(&syn) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(5)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn run_partial_application() {
        // letrec k = \x y. x        -- a binary const
        //        p = k(5)           -- thunk: too few args -> PAP of arity 1
        // in p(6)                   -- saturate the PAP -> k(5, 6) -> 5
        let syn = dsl::letrec_(
            vec![
                dsl::lambda(2, dsl::local(0)),
                dsl::thunk(dsl::app(dsl::lref(0), vec![dsl::num(5)])),
            ],
            dsl::app(dsl::lref(1), vec![dsl::num(6)]),
        );
        match run_to_end(&syn) {
            Native::Num(n) => assert_eq!(n.as_i64(), Some(5)),
            _ => panic!("expected num"),
        }
    }

    #[test]
    fn machine_runs_atom_to_exit_code() {
        // A numeric top-level result becomes the process exit code.
        let (prog, root, gforms) = encode(&dsl::atom(dsl::num(0)), &[]);
        let mut m = bare_machine(prog, root, &gforms);
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(0));
    }

    #[test]
    fn machine_returns_numeric_exit_code() {
        let (prog, root, gforms) = encode(&dsl::atom(dsl::num(5)), &[]);
        let mut m = bare_machine(prog, root, &gforms);
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));
    }

    #[test]
    fn function_with_unit_body_is_not_a_success_exit() {
        // A top-level result that is a function whose body is the tag-0
        // (`Unit`) constructor is a function, not success (eu-cvntu); the
        // same body as a value is success.
        let syn = dsl::let_(vec![dsl::lambda(1, dsl::unit())], dsl::local(0));
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(1));
        let (prog, root, gforms) = encode(&dsl::unit(), &[]);
        let mut m = bare_machine(prog, root, &gforms);
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(0));
    }

    /// `let x = 5 in x` on a machine with a 1 MiB (32-block) heap limit.
    fn limited_machine() -> BytecodeMachine<'static> {
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        let (prog, root, gforms) = encode(&syn, &[]);
        BytecodeMachine::new(
            prog,
            root,
            &gforms,
            Vec::new(),
            Box::new(NullEmitter),
            1,
            false,
        )
        .unwrap()
    }

    /// Hold a full 1 MiB continuation stack off the heap, as a suspended
    /// stack: more than the 7/8 of a 1 MiB limit that may be live, and full,
    /// so `shrink_continuations` keeps it.
    fn hold_a_mib_of_stack(m: &mut BytecodeMachine<'_>) {
        let frames = (1 << 20) / std::mem::size_of::<BcContinuation>();
        let mut stack = Vec::with_capacity(frames);
        stack.resize_with(frames, || BcContinuation::CaptureEnd);
        m.state.suspended_stacks.push(stack);
    }

    #[test]
    fn run_releases_blocks_at_its_end_under_a_limit() {
        // eu-oaz72.91: the program ends before the first poll, so only the
        // collection `run` makes as it stops can release the free blocks.
        let mut m = limited_machine();
        m.heap.add_free_unswept_blocks(40);
        assert!(m.heap.policy_requires_collection());
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));
        // Released to 3/4 of the limit, less what is held off the heap.
        assert!(
            m.heap.blocks_held() <= 24,
            "{} blocks held after run",
            m.heap.blocks_held()
        );
        assert!(!m.heap.policy_requires_collection());
    }

    #[test]
    fn run_reports_heap_limit_at_its_end() {
        // eu-oaz72.91: more held than the limit allows, found only by the
        // collection `run` makes as it stops, is the heap-limit error.
        let mut m = limited_machine();
        hold_a_mib_of_stack(&mut m);
        assert!(matches!(
            m.run(Some(10_000)),
            Err(ExecutionError::HeapLimitExceeded(_, 1))
        ));
        assert!(!m.clock().is_running(), "run must stop its clock");
    }

    #[test]
    fn io_subrun_releases_blocks_at_its_end_under_a_limit() {
        // eu-oaz72.91: an io-run sub-evaluation (`drive_whnf`), which the
        // driver makes once per IO action, releases blocks as it stops.
        let mut m = limited_machine();
        m.heap.add_free_unswept_blocks(40);
        let v = m.current();
        m.evaluate_to_whnf_for_io(v).unwrap();
        assert!(
            m.heap.blocks_held() <= 24,
            "{} blocks held after the sub-evaluation",
            m.heap.blocks_held()
        );
    }

    #[test]
    fn io_subrun_reports_heap_limit_at_its_end() {
        let mut m = limited_machine();
        hold_a_mib_of_stack(&mut m);
        let v = m.current();
        assert!(matches!(
            m.evaluate_to_whnf_for_io(v),
            Err(ExecutionError::HeapLimitExceeded(_, 1))
        ));
        assert!(!m.clock().is_running(), "drive_whnf must stop its clock");
    }

    #[test]
    fn machine_survives_forced_gc() {
        // let x = 5 in x, forcing a collection after the Let allocates its
        // env frame: the machine's root set must keep the frame live.
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        m.dispatch().unwrap(); // execute the Let (allocates the env frame)
        m.gc_now(); // roots must survive
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));
    }

    #[test]
    fn bytecode_reports_machine_heap_gc_stats() {
        // The bytecode engine must expose the same Machine/Heap/GC statistics
        // the driver reports under `-S` (eu-s2oz): ticks and allocations
        // (Machine), heap blocks (Heap), and collection counts / timings (GC).
        // `let x = 5 in x` performs one heap allocation; a forced collection
        // advances the GC counters, exactly as a real run's periodic GC would.
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);

        m.dispatch().unwrap(); // execute the Let (allocates the env frame)
        m.gc_now(); // exercise the GC counters
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));

        // Machine counters — non-zero and sensible.
        assert!(m.metrics().ticks() > 0, "ticks should be non-zero");
        assert!(
            m.allocs() > 0,
            "allocs should be non-zero (the `let` binding)"
        );

        // Heap counters.
        let heap_stats = m.heap_stats();
        assert!(
            heap_stats.blocks_allocated > 0,
            "heap blocks should have been allocated"
        );

        // GC counters — a collection ran, so counts and timings advance.
        assert!(
            heap_stats.collections_count > 0,
            "a collection should have been recorded"
        );
        let total_gc = m.clock().duration(ThreadOccupation::CollectorMark)
            + m.clock().duration(ThreadOccupation::CollectorSweep);
        assert!(
            total_gc > std::time::Duration::ZERO,
            "GC mark/sweep time should have been recorded"
        );
    }

    #[test]
    fn drive_whnf_stops_clock_so_io_wait_is_excluded_from_mutator() {
        // eu-yhih: the io-run driver (`bytecode_io_run`) forces IO spec fields
        // via `evaluate_to_whnf_for_io` (→ `drive_whnf`), then blocks on a
        // subprocess wait (`run_spec`) OUTSIDE the machine before re-entering.
        // If `drive_whnf` left the clock running in the mutator segment (the
        // regression), that blocking wait would be committed to VM-Mutator on
        // the next `switch`, so an IO-dominated program's whole subprocess wait
        // would be mis-attributed to the mutator — contradicting the `-S` top
        // bar's "IO ~100%". This test asserts the invariant the bug violated:
        // the clock is stopped when each io-run sub-evaluation returns, so a
        // blocking wait before the next one is charged to no segment. It checks
        // the clock's state rather than timing a sleep, so a loaded machine
        // cannot fail it (eu-5zqwo).
        let syn = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(5)))], dsl::local(0));
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);

        // Force to WHNF via the io-run entry point (drives `drive_whnf`),
        // twice, as the driver does around a subprocess wait.
        for _ in 0..2 {
            let v = m.current();
            m.evaluate_to_whnf_for_io(v).unwrap();
            assert!(
                !m.clock().is_running(),
                "the clock is still running after an io-run sub-evaluation, so \
                 a subprocess wait before the next would be charged to \
                 VM-Mutator — drive_whnf must stop it (eu-yhih)"
            );
        }
    }

    #[test]
    fn machine_resolves_global_ref() {
        // globals = [ id = \x. x ]; root = id(7) via a G-ref.
        let globals = vec![dsl::lambda(1, dsl::local(0))];
        let root = dsl::app(dsl::gref(0), vec![dsl::num(7)]);
        let (prog, root_off, gforms) = encode(&root, &globals);
        let mut m = bare_machine(prog, root_off, &gforms);
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(7));
    }

    #[test]
    fn machine_dispatches_add_intrinsic() {
        // A bare `__ADD(2, 3)` Bif node dispatched through BcBifContext -> 5.
        use crate::common::sourcemap::SourceMap;
        use crate::eval::intrinsics;
        use crate::eval::stg::{make_standard_runtime, runtime::Runtime};

        let mut source_map = SourceMap::new();
        let runtime = make_standard_runtime(&mut source_map).expect("standard runtime");
        let intrinsics = runtime.intrinsics();
        let add = intrinsics::bif_index_of("ADD");

        let syn = dsl::app_bif(add, vec![dsl::num(2), dsl::num(3)]);
        let (prog, root, _gforms) = encode(&syn, &[]);
        let mut m =
            BytecodeMachine::new(prog, root, &[], intrinsics, Box::new(NullEmitter), 0, false)
                .unwrap();
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));
    }

    #[test]
    fn machine_dispatches_add_with_local_arg() {
        // let x = 2 in __ADD(x, 3) — exercises resolve_native's L-ref path
        // (env slot -> OP_ATOM indirection -> native) in BcBifContext.
        use crate::common::sourcemap::SourceMap;
        use crate::eval::intrinsics;
        use crate::eval::stg::{make_standard_runtime, runtime::Runtime};

        let mut source_map = SourceMap::new();
        let runtime = make_standard_runtime(&mut source_map).expect("standard runtime");
        let intrinsics = runtime.intrinsics();
        let add = intrinsics::bif_index_of("ADD");

        let syn = dsl::let_(
            vec![dsl::value(dsl::atom(dsl::num(2)))],
            dsl::app_bif(add, vec![dsl::lref(0), dsl::num(3)]),
        );
        let (prog, root, _gforms) = encode(&syn, &[]);
        let mut m =
            BytecodeMachine::new(prog, root, &[], intrinsics, Box::new(NullEmitter), 0, false)
                .unwrap();
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(5));
    }

    #[test]
    fn machine_forces_thunk_via_force_whnf() {
        // let t = __ADD(1, 2) in ForceWhnf(t) -> 3.
        // Exercises the re-entrant IntrinsicMachine::force: ForceWhnf resolves the
        // let-bound thunk (not pre-evaluated), forces it on a fresh stack, and
        // sets the result — all via BcBifContext's neutral closure ABI.
        use crate::common::sourcemap::SourceMap;
        use crate::eval::intrinsics;
        use crate::eval::stg::{
            force::ForceWhnf,
            runtime::{Runtime, StandardRuntime},
        };

        // The standard runtime, with ForceWhnf in the slot it borrows.
        let mut rt = StandardRuntime::default();
        rt.replace(Box::new(ForceWhnf));
        rt.prepare(&mut SourceMap::default());
        let intrinsics = rt.intrinsics();
        let add = intrinsics::bif_index_of("ADD");
        let force = ForceWhnf.bif_index();

        let syn = dsl::let_(
            vec![dsl::thunk(dsl::app_bif(
                add,
                vec![dsl::num(1), dsl::num(2)],
            ))],
            dsl::app_bif(force, vec![dsl::lref(0)]),
        );
        let (prog, root, _gforms) = encode(&syn, &[]);
        let mut m =
            BytecodeMachine::new(prog, root, &[], intrinsics, Box::new(NullEmitter), 0, false)
                .unwrap();
        assert_eq!(m.run(Some(10_000)).unwrap(), Some(3));
    }

    #[test]
    fn direct_app_forces_global_thunk() {
        // Regression (eu-0iba): every pre-compiled prelude global is stored as
        // an arity-0 updatable thunk (see the blob build's `LambdaForm::thunk`
        // wrapping), so `cons`/`map`/`if`/… are thunks that yield their lambda
        // when forced. A `DirectApp` to such a global with args must FORCE the
        // thunk before applying. The previous handler only forced *local*
        // thunks; a `DirectApp` to an unforced *global* thunk left
        // `state.current` unchanged and spun forever (the whole bytecode+blob
        // path hung on any recursive prelude function). With a tick limit this
        // now surfaces as a clean failure rather than a hang.
        use crate::common::sourcemap::{Smid, SourceMap};
        use crate::eval::intrinsics;
        use crate::eval::stg::{make_standard_runtime, runtime::Runtime};

        let mut source_map = SourceMap::new();
        let runtime = make_standard_runtime(&mut source_map).expect("standard runtime");
        let intrinsics = runtime.intrinsics();
        let add = intrinsics::bif_index_of("ADD");

        // Global 0: a thunk that, when forced, yields a 1-arg lambda `\x → x+1`.
        let inc = dsl::lambda(1, dsl::app_bif(add, vec![dsl::lref(0), dsl::num(1)]));
        let g_thunk = dsl::thunk(dsl::let_(vec![inc], dsl::local(0)));
        let globals = vec![g_thunk];

        // Root: `DirectApp G0(5)` — invoke the unforced global thunk with an arg.
        let root = dsl::direct_app(Smid::default(), dsl::gref(0), vec![dsl::num(5)]);
        let (prog, root_off, gforms) = encode(&root, &globals);
        let mut m = BytecodeMachine::new(
            prog,
            root_off,
            &gforms,
            intrinsics,
            Box::new(NullEmitter),
            0,
            false,
        )
        .unwrap();
        assert_eq!(m.run(Some(100_000)).unwrap(), Some(6));
    }

    #[test]
    fn global_thunk_memoised() {
        // Regression (eu-fhoo): every pre-compiled prelude global is stored in
        // the blob as an arity-0 updatable thunk in the SHARED globals frame.
        // Entering such a thunk must MEMOISE it (blackhole the slot + push an
        // `Update` targeting the globals frame) so its body runs once and the
        // result is shared by every reference — exactly as the source pipeline
        // shares prelude bindings compiled as `Ref::L` letrec-locals. Without
        // memoisation each reference recomputes the global, which on real
        // programs (day08) meant ~5.6× the allocation of the source prelude.
        //
        // Here a single global thunk (whose body performs a measurable ADD) is
        // forced `N` times via nested `seq` scrutinees (each an `Atom{G0}` that
        // routes through `enter_global`). With memoisation the body executes
        // once (~one ADD); without it, `N` times. We assert the total tick
        // count stays far below the non-memoised cost — revert-proven: removing
        // the `Global` arm from `enter_global`/`DirectApp` makes ticks blow past
        // the threshold.
        use crate::common::sourcemap::SourceMap;
        use crate::eval::intrinsics;
        use crate::eval::stg::{runtime::Runtime, runtime::StandardRuntime};

        let mut rt = StandardRuntime::default();
        rt.prepare(&mut SourceMap::default());
        let intrinsics = rt.intrinsics();
        let add = intrinsics::bif_index_of("ADD");

        // Global 0: a deliberately EXPENSIVE thunk — a chain of `K` forced
        // additions ending in `ADD(1, 2) = 3`. Re-running its body is therefore
        // clearly measurable in ticks, so the memoised/non-memoised gap is
        // dominated by body re-evaluation rather than per-reference overhead.
        const K: usize = 150;
        let mut g_body = dsl::app_bif(add, vec![dsl::num(1), dsl::num(2)]);
        for _ in 0..K {
            g_body = dsl::seq(dsl::app_bif(add, vec![dsl::num(1), dsl::num(1)]), g_body);
        }
        let g_thunk = dsl::thunk(g_body);
        let globals = vec![g_thunk];

        // Root: force G0 `N` times through nested `seq`, then return 0. With
        // memoisation G0's body runs ONCE; without it, `N` times.
        const N: usize = 4;
        let mut body = dsl::atom(dsl::num(0));
        for _ in 0..N {
            body = dsl::seq(dsl::atom(dsl::gref(0)), body);
        }
        let (prog, root_off, gforms) = encode(&body, &globals);
        let mut m = BytecodeMachine::new(
            prog,
            root_off,
            &gforms,
            intrinsics,
            Box::new(NullEmitter),
            0,
            false,
        )
        .unwrap();
        assert_eq!(m.run(Some(100_000)).unwrap(), Some(0));

        // With memoisation G0's ~450-tick body runs once (total ≈ 465 ticks);
        // without it, all N forces re-run the body (≈ N × 450 ≈ 1800 ticks for
        // N=4). The threshold sits well inside that gap, so removing the
        // `Global` arm from `enter_global` (or the `DirectApp` global-thunk
        // memoisation) makes this test fail.
        let ticks = m.metrics.ticks();
        assert!(
            ticks < 900,
            "global thunk not memoised: {ticks} ticks for {N} references \
             (expected the body to run once, not {N} times)"
        );
    }

    /// Run `root` over `globals` on the dispatch path `predecode` selects,
    /// with only `ADD` as an intrinsic, and return its exit code and ticks.
    fn run_counting_ticks(
        root: Rc<StgSyn>,
        globals: Vec<LambdaForm>,
        predecode: bool,
    ) -> (Option<u8>, u64) {
        use crate::common::sourcemap::SourceMap;
        use crate::eval::stg::{runtime::Runtime, runtime::StandardRuntime};

        let mut rt = StandardRuntime::default();
        rt.prepare(&mut SourceMap::default());
        let intrinsics = rt.intrinsics();
        with_predecode_override(predecode, || {
            let (prog, root_off, gforms) = encode(&root, &globals);
            let mut m = BytecodeMachine::new(
                prog,
                root_off,
                &gforms,
                intrinsics,
                Box::new(NullEmitter),
                0,
                false,
            )
            .unwrap();
            let exit = m.run(Some(100_000)).unwrap();
            (exit, m.metrics.ticks())
        })
    }

    /// `K` forced additions, then `tail`: a thunk body whose re-evaluation
    /// costs hundreds of ticks, so memoisation is visible in the tick count.
    fn expensive_then(tail: Rc<StgSyn>) -> Rc<StgSyn> {
        const K: usize = 150;
        let add = crate::eval::intrinsics::bif_index_of("ADD");
        let mut body = tail;
        for _ in 0..K {
            body = dsl::seq(dsl::app_bif(add, vec![dsl::num(1), dsl::num(1)]), body);
        }
        body
    }

    /// Forces `entry` `n` times through nested `seq`, then exits 0.
    fn force_n_times(n: usize, entry: impl Fn() -> Rc<StgSyn>) -> Rc<StgSyn> {
        let mut body = dsl::atom(dsl::num(0));
        for _ in 0..n {
            body = dsl::seq(entry(), body);
        }
        body
    }

    /// A `DirectApp` whose callee is an unforced global thunk memoises it,
    /// on both dispatch paths (eu-oaz72.104): the thunk's expensive body runs
    /// once, not once per call. Revert-proof: drop the `enter_slot` call in
    /// either `DirectApp` arm (leaving `state.current = callee`) and the tick
    /// count for that path passes the threshold.
    #[test]
    fn direct_app_memoises_thunk_callee() {
        let add = crate::eval::intrinsics::bif_index_of("ADD");
        let inc = dsl::lambda(1, dsl::app_bif(add, vec![dsl::lref(0), dsl::num(1)]));
        let g_thunk = dsl::thunk(dsl::let_(vec![inc], expensive_then(dsl::local(0))));
        const N: usize = 4;
        let root = force_n_times(N, || {
            dsl::direct_app(Smid::default(), dsl::gref(0), vec![dsl::num(5)])
        });
        for predecode in [false, true] {
            let (exit, ticks) = run_counting_ticks(root.clone(), vec![g_thunk.clone()], predecode);
            assert_eq!(exit, Some(0));
            assert!(
                ticks < 900,
                "DirectApp thunk callee not memoised (predecode={predecode}): \
                 {ticks} ticks for {N} calls"
            );
        }
    }

    /// `LookupLit` on an unforced thunk memoises it as it forces it, on both
    /// dispatch paths (eu-oaz72.94, eu-oaz72.104): the first lookup takes the
    /// slow path and later ones find the block. Revert-proof: drop the
    /// `enter_slot` call in either `LookupLit` slow path (leaving
    /// `state.current` the object) and the tick count for that path passes
    /// the threshold.
    #[test]
    fn lookup_lit_slow_path_memoises_object_thunk() {
        let block = dsl::letrec_(
            vec![
                dsl::value(dsl::atom(dsl::num(42))),               // 0: v
                dsl::value(dsl::pair("k", dsl::lref(0))),          // 1: pair
                dsl::value(dsl::nil()),                            // 2: nil
                dsl::value(dsl::cons(dsl::lref(1), dsl::lref(2))), // 3: [pair]
                dsl::value(dsl::block(dsl::lref(3))),              // 4: block
            ],
            dsl::atom(dsl::lref(4)),
        );
        let g_thunk = dsl::thunk(expensive_then(block));
        const N: usize = 4;
        let lookups = force_n_times(N, || {
            Rc::new(StgSyn::LookupLit {
                smid: Smid::default(),
                key: dsl::sym("k"),
                obj: dsl::gref(0),
                default: dsl::lref(0),
            })
        });
        let root = dsl::let_(vec![dsl::value(dsl::atom(dsl::num(7)))], lookups);
        for predecode in [false, true] {
            let (exit, ticks) = run_counting_ticks(root.clone(), vec![g_thunk.clone()], predecode);
            assert_eq!(exit, Some(0));
            assert!(
                ticks < 900,
                "LookupLit object thunk not memoised (predecode={predecode}): \
                 {ticks} ticks for {N} lookups"
            );
        }
    }

    /// A WHNF sub-run suspends the caller's live user annotation with its
    /// stack and restores it on exit, error or not: the sub-run neither
    /// discards it nor leaves its own in its place (eu-5qt7x). Revert-proof:
    /// drop the restore in `exit_whnf_subrun` and this test fails.
    #[test]
    fn whnf_subrun_suspends_and_restores_the_live_user_annotation() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(1)), root, root, vec![]);
        let operator = Smid::fake(1);
        let call = Smid::fake(2);
        let inside_subrun = Smid::fake(3);
        state.user_locations = vec![0b1110].into_boxed_slice();

        // The caller: an operator frame pending, then the operand call
        // annotated beneath it.
        state.stack.push(BcContinuation::Update {
            bindings: Array::default(),
            index: 0,
            annotation: operator,
        });
        state.set_annotation(call);
        assert_eq!(state.inner_user_annotation(view), call);

        for run_result in [
            Ok(()),
            Err(ExecutionError::Panic(
                Smid::default(),
                "swallowed".to_string(),
            )),
        ] {
            let saved_terminated = enter_whnf_subrun(&mut state, BcValue::Native(num(2)));
            assert_eq!(
                state.inner_user_annotation(view),
                Smid::default(),
                "the caller's annotation says nothing about the sub-run's stack"
            );
            // The sub-run annotates user code at the caller's depth.
            state.stack.push(BcContinuation::CaptureEnd);
            state.set_annotation(inside_subrun);
            let _ = exit_whnf_subrun(
                &mut state,
                run_result,
                saved_terminated,
                false,
                Some("unused"),
            );
            assert_eq!(
                state.inner_user_annotation(view),
                call,
                "the caller's live annotation is restored with its stack"
            );
        }
    }

    #[test]
    fn exit_whnf_subrun_restores_state_before_propagating_error() {
        // eu-apn7: on a sub-run error, the caller's continuation stack, current
        // value and termination flag must be restored BEFORE the error is
        // propagated, so an intrinsic that swallows the force error (e.g. debug
        // `boxed_native` `.ok()`) resumes on the intact caller stack. The buggy
        // ordering returned the error first, leaving the truncated sub-run
        // stack in place. Revert-proof: move the `run_result?` in
        // `exit_whnf_subrun` above the restores and this test fails.
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut state = BcMachineState::new(BcValue::Native(num(1)), root, root, vec![]);

        // The caller's continuation stack: a single marker continuation.
        state.stack.push(BcContinuation::Update {
            bindings: Array::default(),
            index: 7,
            annotation: Smid::default(),
        });
        state.terminated = true; // the caller's saved flag

        // Enter a sub-run for value `2`; the caller stack is suspended.
        let saved_terminated = enter_whnf_subrun(&mut state, BcValue::Native(num(2)));
        assert!(state.stack.is_empty(), "enter suspends the caller stack");
        assert!(!state.terminated, "enter clears the termination flag");

        // Simulate the sub-run leaving a truncated stack + leftover current.
        state.stack.push(BcContinuation::Update {
            bindings: Array::default(),
            index: 99,
            annotation: Smid::default(),
        });
        state.current = BcValue::Native(num(42));

        // Exit with a sub-run error.
        let err = ExecutionError::Panic(Smid::default(), "sub-run failed".to_string());
        let result = exit_whnf_subrun(
            &mut state,
            Err(err),
            saved_terminated,
            false,
            Some("unused"),
        );

        assert!(result.is_err(), "the sub-run error must still propagate");
        // …but only AFTER the caller's state was restored:
        assert_eq!(
            state.stack.len(),
            1,
            "caller stack restored, not the sub-run's"
        );
        match state.stack[0] {
            BcContinuation::Update { index, .. } => {
                assert_eq!(
                    index, 7,
                    "restored the caller's continuation, not the sub-run's"
                )
            }
            _ => panic!("wrong continuation restored"),
        }
        match &state.current {
            BcValue::Native(Native::Num(n)) => {
                assert_eq!(n.as_i64(), Some(1), "caller current restored")
            }
            _ => panic!("caller current not restored"),
        }
        assert_eq!(
            state.terminated, saved_terminated,
            "caller termination flag restored"
        );
    }

    #[test]
    fn bif_frame_roots_survive_gc_evacuation() {
        // eu-zryh: the env + `Ref::V` heap-string args of an in-flight BIF
        // dispatch live on `bif_frames`, which must be scanned + updated as GC
        // roots (using the same `scan_const`/`update_const` helpers as the
        // already-rooted `constants`/`stash`). Here an env frame and a string
        // are reachable ONLY through a bif frame; a real mark + evacuate
        // collection must keep them live and forward their pointers, and the
        // reads below must succeed — including under EU_GC_STRESS / POISON /
        // VERIFY=2. (The strong end-to-end guard against the stale-pointer
        // failure mode is the full harness run under those flags; a single
        // object cannot be reclaimed deterministically at the unit level — the
        // sibling `collect` tests skip-if-inconclusive for the same reason.)
        use crate::common::sourcemap::Smid;
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::{collect, collect_with_evacuation};
        use crate::eval::memory::string::HeapString;
        use std::iter::repeat_with;

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        let (root, env, str_ptr) = {
            let view = MutatorHeapView::new(&heap);
            let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
            // The canary string is allocated EARLY, then buried under many
            // unrooted fillers so its block fills up and becomes a `rest`
            // (evacuation candidate) block whose surrounding lines are dead.
            let str_ptr = view
                .alloc(HeapString::from_str(&view, "furnace-canary").unwrap())
                .unwrap()
                .as_ptr();
            let _fillers: Vec<_> = repeat_with(|| {
                view.alloc(
                    HeapString::from_str(&view, "filler-0123456789abcdef0123456789").unwrap(),
                )
                .unwrap()
                .as_ptr()
            })
            .take(8192)
            .collect();
            // The env frame is allocated last (in the bump area) with one
            // closure slot (code offset 3 over root).
            let env = view
                .frame_from_saturation(
                    view.array(&[BcValue::Closure(BcClosure::new(3, root))])
                        .unwrap(),
                    root,
                    Smid::default(),
                )
                .unwrap();
            (root, env, str_ptr)
        };

        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        // The ONLY live references to `env` and `str_ptr`: an active bif frame.
        state.bif_frames.push(BifFrame {
            env,
            args: vec![Ref::V(Native::Str(str_ptr))],
        });

        // Mark-in-place to settle live objects, then force evacuation of every
        // block (head, overflow and all rest blocks) so the canary — reachable
        // only via the bif frame — must be marked and forwarded to survive.
        collect(&mut state, &mut heap, &mut clock, false);
        heap.flush_unswept();
        let rest = heap.rest_block_count();
        let candidates: Vec<usize> = (0..2 + rest).collect();
        collect_with_evacuation(&mut state, &mut heap, &mut clock, &candidates, false);

        // The frame's env + string pointers must be forwarded and readable.
        let frame = state.bif_frames.last().expect("bif frame present");
        let view = MutatorHeapView::new(&heap);
        let slot = view
            .scoped(frame.env)
            .get(&view, 0)
            .expect("env slot 0 must survive GC");
        assert_eq!(
            slot.as_closure().unwrap().code(),
            3,
            "bif frame env not rooted/forwarded across evacuation"
        );
        match &frame.args[0] {
            Ref::V(Native::Str(p)) => assert_eq!(
                (*view.scoped(*p)).as_str(),
                "furnace-canary",
                "bif frame string arg not rooted across GC evacuation"
            ),
            _ => panic!("arg 0 is not a string"),
        }
    }

    /// A two-slot frame over `root` (code offsets 3 and 4) and an `Update`
    /// naming its slot 0, as `push_update` builds one (eu-x4ygj).
    fn update_fixture(heap: &Heap) -> (RefPtr<BcEnvFrame>, RefPtr<BcEnvFrame>, BcContinuation) {
        let view = MutatorHeapView::new(heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let frame = view
            .frame_from_saturation(
                view.array(&[
                    BcValue::Closure(BcClosure::new(3, root)),
                    BcValue::Closure(BcClosure::new(4, root)),
                ])
                .unwrap(),
                root,
                Smid::default(),
            )
            .unwrap();
        let (bindings, index) = view.scoped(frame).slot(&view, 0).unwrap();
        let update = BcContinuation::Update {
            bindings,
            index,
            annotation: Smid::default(),
        };
        (root, frame, update)
    }

    /// Whether `cont` is an `Update` the collector has cleared.
    fn update_cleared(cont: &BcContinuation) -> bool {
        match cont {
            BcContinuation::Update { bindings, .. } => bindings.allocated_data().is_none(),
            _ => panic!("not an Update"),
        }
    }

    #[test]
    fn update_does_not_keep_an_unreachable_slot() {
        // eu-x4ygj: an `Update` holds its slot weakly. When nothing else
        // reaches the frame holding the slot, both collectors clear the
        // `Update` (its write could never be read) instead of keeping the
        // frame, and with it everything the frame reaches, alive.
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::{
            collect_mark_in_place_for_test, collect_with_evacuation,
        };

        for evacuate in [false, true] {
            let mut heap = Heap::new();
            let mut clock = Clock::default();
            clock.switch(ThreadOccupation::Mutator);
            let (root, _frame, update) = update_fixture(&heap);
            let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
            state.stack.push(update);
            // A suspended stack is held the same way.
            let (_, _, suspended) = update_fixture(&heap);
            state.suspended_stacks.push(vec![suspended]);
            if evacuate {
                heap.flush_unswept();
                let candidates: Vec<usize> = (0..2 + heap.rest_block_count()).collect();
                collect_with_evacuation(&mut state, &mut heap, &mut clock, &candidates, false);
            } else {
                collect_mark_in_place_for_test(&mut state, &mut heap, &mut clock);
            }
            assert!(
                update_cleared(&state.stack[0]),
                "an Update kept a slot nothing else reaches (evacuate: {evacuate})"
            );
            assert!(
                update_cleared(&state.suspended_stacks[0][0]),
                "a suspended Update kept a slot nothing else reaches (evacuate: {evacuate})"
            );
            // A cleared Update writes nothing and does not fail.
            if let Some(BcContinuation::Update {
                mut bindings,
                index,
                ..
            }) = state.stack.pop()
            {
                BcContinuation::update_slot(&mut bindings, index, BcValue::Native(num(7))).unwrap();
            }
        }
    }

    #[test]
    fn update_keeps_and_forwards_a_reachable_slot() {
        // eu-x4ygj: an `Update` whose slot is reachable some other way (here,
        // a stashed closure over the frame) survives both collectors, follows
        // its backing when the collector moves it, and memoises into the slot
        // the frame reads.
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::{collect, collect_with_evacuation};

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (root, frame, update) = update_fixture(&heap);
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        state.stash.push(BcValue::Closure(BcClosure::new(5, frame)));
        state.stack.push(update);

        collect(&mut state, &mut heap, &mut clock, false);
        heap.flush_unswept();
        let candidates: Vec<usize> = (0..2 + heap.rest_block_count()).collect();
        collect_with_evacuation(&mut state, &mut heap, &mut clock, &candidates, false);

        assert!(
            !update_cleared(&state.stack[0]),
            "an Update lost a slot that is still reachable"
        );
        let Some(BcContinuation::Update {
            mut bindings,
            index,
            ..
        }) = state.stack.pop()
        else {
            panic!("the Update is gone");
        };
        BcContinuation::update_slot(&mut bindings, index, BcValue::Native(num(7))).unwrap();
        let view = MutatorHeapView::new(&heap);
        let frame = state.stash[0].as_closure().unwrap().env();
        match view.scoped(frame).get(&view, 0) {
            Some(BcValue::Native(Native::Num(n))) => assert_eq!(n.as_i64(), Some(7)),
            _ => panic!("the memoised value did not reach the frame's slot"),
        }
        match view.scoped(frame).get(&view, 1) {
            Some(BcValue::Closure(c)) => assert_eq!(c.code(), 4, "the sibling slot changed"),
            _ => panic!("the sibling slot was lost"),
        }
    }

    /// Heap containers built by [`native_containers_fixture`].
    struct NativeContainers {
        root: RefPtr<BcEnvFrame>,
        set: RefPtr<crate::eval::memory::set::HeapSet>,
        vec: RefPtr<crate::eval::memory::vec::HeapVec>,
        arr: RefPtr<crate::eval::memory::ndarray::HeapNdArray>,
    }

    /// The `i`th number element of the native-container fixtures: an
    /// `Int`, a `UInt` (above `i64::MAX`) or a `Float` in turn, so every
    /// exact-number representation is carried across a collection. All
    /// distinct.
    fn fixture_num(i: usize) -> crate::eval::memory::number::ExactNum {
        use crate::eval::memory::number::ExactNum;
        match i % 3 {
            0 => ExactNum::Int(i as i64),
            1 => ExactNum::UInt(u64::MAX - i as u64),
            _ => ExactNum::from(i as f64 + 0.5),
        }
    }

    /// Build a set, a vec and an n-d array whose storage is spread across
    /// heap blocks (string elements interleaved with unrooted fillers), with
    /// the containers reachable only through a bif frame.
    fn native_containers_fixture(heap: &Heap) -> NativeContainers {
        use crate::eval::memory::dict::Dict;
        use crate::eval::memory::ndarray::HeapNdArray;
        use crate::eval::memory::set::{HeapSet, Primitive};
        use crate::eval::memory::string::HeapString;
        use crate::eval::memory::symbol::SymbolPool;
        use crate::eval::memory::vec::HeapVec;

        let view = MutatorHeapView::new(heap);
        let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
        let mut elems = Vec::new();
        for i in 0..64 {
            let s = view
                .alloc(HeapString::from_str(&view, &format!("elem-{i:03}")).unwrap())
                .unwrap()
                .as_ptr();
            elems.push(Primitive::Str(s));
            elems.push(Primitive::Num(fixture_num(i)));
            for _ in 0..128 {
                view.alloc(HeapString::from_str(&view, "filler-0123456789abcdef").unwrap())
                    .unwrap();
            }
        }
        let vec = view
            .alloc(HeapVec::from_slice(&view, &elems).unwrap())
            .unwrap()
            .as_ptr();
        let pool = SymbolPool::new();
        let set = view
            .alloc(HeapSet::from_elements(&Dict::new(view, &pool), elems).unwrap())
            .unwrap()
            .as_ptr();
        let flat: Vec<f64> = (0..600).map(|i| i as f64).collect();
        let arr = view
            .alloc(
                HeapNdArray::from_flat(&view, &[20, 30], &flat)
                    .unwrap()
                    .unwrap(),
            )
            .unwrap()
            .as_ptr();
        NativeContainers {
            root,
            set,
            vec,
            arr,
        }
    }

    /// The address of a set's root tree node (its storage, which an
    /// evacuating collection moves).
    fn set_root_addr(
        view: &MutatorHeapView<'_>,
        set: RefPtr<crate::eval::memory::set::HeapSet>,
    ) -> usize {
        view.scoped(set).root().map_or(0, |p| p.as_ptr() as usize)
    }

    /// Assert the fixture's containers read back intact.
    fn assert_native_containers_intact(
        heap: &Heap,
        set: RefPtr<crate::eval::memory::set::HeapSet>,
        vec: RefPtr<crate::eval::memory::vec::HeapVec>,
        arr: RefPtr<crate::eval::memory::ndarray::HeapNdArray>,
    ) {
        use crate::eval::memory::set::Primitive;
        let view = MutatorHeapView::new(heap);
        let v = view.scoped(vec);
        assert_eq!(v.len(), 128);
        for i in 0..64 {
            assert_eq!(
                v.get(2 * i).unwrap().str_in(&view),
                Some(format!("elem-{i:03}").as_str()),
                "vec string element {i} lost across GC"
            );
            assert!(
                matches!(v.get(2 * i + 1), Some(Primitive::Num(n)) if n == fixture_num(i)),
                "vec number element {i} lost across GC"
            );
        }
        let s = view.scoped(set);
        assert_eq!(s.len(), 128);
        let pool = crate::eval::memory::symbol::SymbolPool::new();
        let d = crate::eval::memory::dict::Dict::new(view, &pool);
        d.check_invariants(s.root())
            .expect("set tree intact across GC");
        let mut expected: Vec<_> = (0..64).map(fixture_num).collect();
        expected.sort();
        let got: Vec<_> = s.elements(&d)[..64]
            .iter()
            .map(|e| match e {
                crate::eval::memory::dict::DictKey::Num(n) => *n,
                other => panic!("set element {other:?} should be a number"),
            })
            .collect();
        assert_eq!(got.len(), expected.len());
        for (g, e) in got.iter().zip(&expected) {
            // Same value and same representation (Int, UInt or Float).
            assert_eq!(g, e, "set number element lost across GC");
            assert_eq!(
                std::mem::discriminant(g),
                std::mem::discriminant(e),
                "set number element changed representation across GC"
            );
        }
        for (i, e) in s.elements(&d)[64..].iter().enumerate() {
            assert_eq!(
                e.str_in(&view),
                Some(format!("elem-{i:03}").as_str()),
                "set string element {i} lost across GC"
            );
        }
        let a = view.scoped(arr);
        assert_eq!(a.shape(), &[20, 30]);
        assert_eq!(a.get(&[19, 29]), Some(599.0));
        assert_eq!(a.get(&[7, 3]), Some(213.0));
    }

    #[test]
    fn native_container_storage_survives_gc_evacuation() {
        // eu-oaz72.5: set, vec and n-d array storage lives in the GC heap.
        // The containers are reachable only through a bif frame; a mark
        // collection and then an evacuation of every block must keep their
        // backing arrays and string elements live and forward every pointer.
        // With all blocks as candidates, a live string must move: an element
        // pointer left at its old address means it was not traced/updated.
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::{collect, collect_with_evacuation};
        use crate::eval::memory::set::Primitive;

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let NativeContainers {
            root,
            set,
            vec,
            arr,
        } = native_containers_fixture(&heap);
        // Backing-buffer addresses: a full evacuation must move each one.
        let old_backings = {
            let view = MutatorHeapView::new(&heap);
            [
                set_root_addr(&view, set),
                view.scoped(vec).elements().as_ptr() as usize,
                view.scoped(arr).shape().as_ptr() as usize,
                view.scoped(arr).view().as_ptr() as usize,
            ]
        };
        let old_strs: Vec<_> = {
            let view = MutatorHeapView::new(&heap);
            view.scoped(vec)
                .elements()
                .iter()
                .filter_map(|e| match e {
                    Primitive::Str(p) => Some(*p),
                    _ => None,
                })
                .collect()
        };

        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        state.bif_frames.push(BifFrame {
            env: root,
            args: vec![
                Ref::V(Native::Set(set)),
                Ref::V(Native::Vec(vec)),
                Ref::V(Native::NdArray(arr)),
            ],
        });

        // Evacuate straight away: before any collection every filled block
        // is still a `rest` block, so head + overflow + rest is every block.
        let rest = heap.rest_block_count();
        let candidates: Vec<usize> = (0..2 + rest).collect();
        collect_with_evacuation(&mut state, &mut heap, &mut clock, &candidates, false);
        // ...then a second, mark-in-place collection over the moved graph.
        collect(&mut state, &mut heap, &mut clock, false);
        heap.flush_unswept();

        let frame = state.bif_frames.last().expect("bif frame present");
        let (set, vec, arr) = match &frame.args[..] {
            [Ref::V(Native::Set(s)), Ref::V(Native::Vec(v)), Ref::V(Native::NdArray(a))] => {
                (*s, *v, *a)
            }
            _ => panic!("bif frame args changed shape"),
        };
        assert_native_containers_intact(&heap, set, vec, arr);
        let view = MutatorHeapView::new(&heap);
        let new_backings = [
            set_root_addr(&view, set),
            view.scoped(vec).elements().as_ptr() as usize,
            view.scoped(arr).shape().as_ptr() as usize,
            view.scoped(arr).view().as_ptr() as usize,
        ];
        for (i, (new, old)) in new_backings.iter().zip(old_backings.iter()).enumerate() {
            assert_ne!(
                new, old,
                "backing buffer {i} (set, vec, shape, data) was not forwarded"
            );
        }
        let moved = view
            .scoped(vec)
            .elements()
            .iter()
            .filter_map(|e| match e {
                Primitive::Str(p) => Some(*p),
                _ => None,
            })
            .zip(old_strs.iter())
            .filter(|(new, old)| new != *old)
            .count();
        assert_eq!(
            moved,
            old_strs.len(),
            "every vec string element must be forwarded by a full evacuation"
        );
    }

    #[test]
    fn native_containers_in_runtime_values_survive_gc_evacuation() {
        // eu-oaz72.5: a running program holds sets/vecs/arrays as
        // `BcValue::Native` — in env-frame slots and as `current` — which
        // are scanned by `scan_native`, not the constant-pool `scan_const`.
        // Root the containers only that way and check a full evacuation
        // forwards every backing buffer and keeps the contents intact.
        use crate::common::sourcemap::Smid;
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::{collect, collect_with_evacuation};

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let NativeContainers {
            root,
            set,
            vec,
            arr,
        } = native_containers_fixture(&heap);
        let (env, old_backings) = {
            let view = MutatorHeapView::new(&heap);
            let env = view
                .frame_from_saturation(
                    view.array(&[
                        BcValue::Native(Native::Vec(vec)),
                        BcValue::Native(Native::NdArray(arr)),
                    ])
                    .unwrap(),
                    root,
                    Smid::default(),
                )
                .unwrap();
            let old = [
                set_root_addr(&view, set),
                view.scoped(vec).elements().as_ptr() as usize,
                view.scoped(arr).view().as_ptr() as usize,
            ];
            (env, old)
        };
        let mut state = BcMachineState::new(BcValue::Native(Native::Set(set)), env, root, vec![]);

        let rest = heap.rest_block_count();
        let candidates: Vec<usize> = (0..2 + rest).collect();
        collect_with_evacuation(&mut state, &mut heap, &mut clock, &candidates, false);
        collect(&mut state, &mut heap, &mut clock, false);
        heap.flush_unswept();

        let set = match &state.current {
            BcValue::Native(Native::Set(s)) => *s,
            _ => panic!("current is no longer a set"),
        };
        let view = MutatorHeapView::new(&heap);
        let frame = view.scoped(state.globals);
        let (vec, arr) = match (frame.get(&view, 0), frame.get(&view, 1)) {
            (Some(BcValue::Native(Native::Vec(v))), Some(BcValue::Native(Native::NdArray(a)))) => {
                (v, a)
            }
            _ => panic!("env frame slots changed shape"),
        };
        let new_backings = [
            set_root_addr(&view, set),
            view.scoped(vec).elements().as_ptr() as usize,
            view.scoped(arr).view().as_ptr() as usize,
        ];
        for (i, (new, old)) in new_backings.iter().zip(old_backings.iter()).enumerate() {
            assert_ne!(
                new, old,
                "backing buffer {i} (set, vec, data) held by a runtime value was not forwarded"
            );
        }
        assert_native_containers_intact(&heap, set, vec, arr);
    }

    #[test]
    fn unreachable_native_container_storage_is_reclaimed() {
        // eu-oaz72.5: set/vec/array storage that becomes unreachable is
        // reclaimed by the collector (it used to be Rust-owned and leaked).
        // Allocate many large, unrooted sets: a collection must recycle the
        // blocks holding their backing arrays.
        use crate::eval::machine::metrics::ThreadOccupation;
        use crate::eval::memory::collect::collect;
        use crate::eval::memory::dict::Dict;
        use crate::eval::memory::set::{HeapSet, Primitive};
        use crate::eval::memory::symbol::SymbolPool;

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let root = {
            let view = MutatorHeapView::new(&heap);
            let root = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();
            let elems: Vec<Primitive> = (0..1000).map(|i| Primitive::Num(fixture_num(i))).collect();
            let pool = SymbolPool::new();
            let d = Dict::new(view, &pool);
            for _ in 0..200 {
                view.alloc(HeapSet::from_elements(&d, elems.clone()).unwrap())
                    .unwrap();
            }
            root
        };
        let before = heap.stats();
        assert!(
            before.blocks_allocated >= 90,
            "fixture should fill ~100 blocks, got {}",
            before.blocks_allocated
        );
        let mut state = BcMachineState::new(BcValue::Native(num(0)), root, root, vec![]);
        collect(&mut state, &mut heap, &mut clock, false);
        heap.flush_unswept();
        let after = heap.stats();
        assert!(
            after.recycled * 10 >= before.blocks_allocated * 9,
            "unreachable set storage not reclaimed: {} of {} blocks recycled",
            after.recycled,
            before.blocks_allocated
        );
    }

    /// eu-fgl0, eu-awt2c: a capture starts and ends in the list it is given, so
    /// that of a force sub-run leaves nothing pending for the run around it.
    #[test]
    fn step_captures_starts_and_ends_a_capture() {
        let (prog, root, gforms) = encode(&dsl::atom(dsl::num(0)), &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let mut captures = Vec::new();

        m.state.pending_capture_start = Some("text".to_string());
        assert_eq!(step_captures(&mut m.state, &mut captures).unwrap(), None);
        assert!(m.state.pending_capture_start.is_none());
        assert_eq!(captures.len(), 1);

        m.state.capture_end_pending = true;
        let text = step_captures(&mut m.state, &mut captures).unwrap();
        assert_eq!(text, Some(String::new()));
        assert!(!m.state.capture_end_pending);
        assert!(captures.is_empty());

        // An end with no capture under way is an error, not a panic.
        m.state.capture_end_pending = true;
        assert!(step_captures(&mut m.state, &mut captures).is_err());
    }

    /// eu-oaz72.37: a profiled force sub-run (`BcBifContext::force` →
    /// `drive_to_whnf`) keeps the forcing intrinsic's own allocations on its
    /// call site, both before and after the force, charges the forced
    /// thunk's work to the thunk, and a folded-stack sample taken inside the
    /// force keeps the suspended caller's frames.
    ///
    /// Fault injection: removing the `profile_enter_force` call in
    /// `drive_to_whnf` fails the pre-force assertion (the intrinsic's
    /// allocations and bytes move to the thunk); removing `exit_force` fails
    /// the post-force assertion (the intrinsic's later work lands on the
    /// thunk's annotation); moving `Profiler::enter_force`'s byte charge to
    /// the thunk fails the byte assertions (eu-oaz72.146); sampling
    /// `stack_trace_capped` instead of `profile_trace` in `profile_tick`
    /// fails the folded-stack assertion.
    #[test]
    fn profiled_force_attributes_intrinsic_and_thunk_separately() {
        let intrinsic_site = Smid::fake(7001);
        let thunk_site = Smid::fake(7002);
        let caller_site = Smid::fake(7003);

        // The thunk: an annotated `let` allocating two closures, returning
        // a number.
        let syn = dsl::ann(
            thunk_site,
            dsl::let_(
                vec![
                    dsl::thunk(dsl::atom(dsl::num(5))),
                    dsl::thunk(dsl::atom(dsl::num(6))),
                ],
                dsl::atom(dsl::num(1)),
            ),
        );
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let thunk = m.state.current;
        m.state.current = BcValue::Native(num(0));
        m.enable_profiler(true);
        let bytes_start = m.heap.bytes_allocated();

        // A caller frame suspended under the force.
        let args = MutatorHeapView::new(&m.heap).array(&[]).unwrap();
        m.state.stack.push(BcContinuation::ApplyTo {
            args,
            callable_meta: None,
            annotation: caller_site,
        });

        // The intrinsic, dispatched at `intrinsic_site`, allocates before
        // forcing.
        m.state.annotation = intrinsic_site;
        m.state.allocs += 7;
        intrinsic_alloc(&m, "the intrinsic's allocation before the force");
        let bytes_before_force = m.heap.bytes_allocated();
        if let Some(p) = m.state.profiler.as_deref_mut() {
            // The first record inside the force takes a folded sample.
            p.set_ticks(crate::eval::bytecode::profile::FOLDED_SAMPLE_INTERVAL - 1);
        }
        {
            let AbiClosure::Byte(v) = force_in(&mut m, thunk).unwrap();
            assert!(matches!(v, BcValue::Native(_)), "thunk forced to WHNF");
        }
        let bytes_after_force = m.heap.bytes_allocated();

        // Back in the intrinsic: it allocates more, then its dispatch ends.
        m.state.allocs += 3;
        intrinsic_alloc(&m, "the intrinsic's allocation after the force");
        let bytes_end = m.heap.bytes_allocated();
        profile_tick(&mut m.state, &m.heap);

        let p = m.profiler().unwrap();
        let at = |s: Smid| p.locations().get(&s).copied().unwrap_or_default();
        let intrinsic = at(intrinsic_site);
        let thunk_counts = at(thunk_site);
        assert_eq!(
            intrinsic.allocs,
            10,
            "the intrinsic's allocations before and after the force stay on its site: {:?}",
            p.locations()
        );
        assert_eq!(
            intrinsic.ticks,
            1,
            "the intrinsic's own dispatch is charged to its site: {:?}",
            p.locations()
        );
        assert_eq!(
            thunk_counts.allocs,
            2,
            "the forced thunk's let is charged to the thunk: {:?}",
            p.locations()
        );
        assert!(thunk_counts.ticks >= 1, "the thunk's dispatches are ticked");
        assert!(
            bytes_after_force > bytes_before_force,
            "the thunk's let allocates on the heap"
        );
        assert_eq!(
            intrinsic.bytes,
            (bytes_before_force - bytes_start) + (bytes_end - bytes_after_force),
            "the intrinsic's bytes before and after the force stay on its site: {:?}",
            p.locations()
        );
        assert_eq!(
            thunk_counts.bytes,
            bytes_after_force - bytes_before_force,
            "the forced thunk's bytes are charged to the thunk: {:?}",
            p.locations()
        );

        let folded = p.folded_samples().unwrap();
        assert!(
            folded
                .keys()
                .any(|trace| trace.first() == Some(&thunk_site) && trace.contains(&caller_site)),
            "a sample inside the force keeps the suspended caller frame: {folded:?}"
        );
    }

    /// Allocate a string on `m`'s heap, standing in for an intrinsic's own
    /// allocation, so the profiler sees real bytes.
    fn intrinsic_alloc(m: &BytecodeMachine<'static>, text: &str) {
        let view = MutatorHeapView::new(&m.heap);
        view.alloc(HeapString::from_str(&view, text).unwrap())
            .unwrap();
    }

    /// Force `thunk` as an intrinsic would (`BcBifContext::force`).
    fn force_in(
        m: &mut BytecodeMachine<'static>,
        thunk: BcValue,
    ) -> Result<AbiClosure, ExecutionError> {
        with_ctx(m, |ctx, _| ctx.force(AbiClosure::Byte(thunk)))
    }

    /// Run `f` on an intrinsic's view of `m` (`BcBifContext`).
    fn with_ctx<R>(
        m: &mut BytecodeMachine<'static>,
        f: impl FnOnce(&mut BcBifContext<'_, '_>, MutatorHeapView<'_>) -> R,
    ) -> R {
        // SAFETY: as in the machine's own intrinsic dispatch, the view only
        // reads through the heap the context also holds.
        let view = unsafe { MutatorHeapView::from_raw_heap(&m.heap as *const Heap) };
        let mut ctx = BcBifContext {
            state: &mut m.state,
            program: &m.program,
            symbol_pool: &mut m.symbol_pool,
            rcache: &mut m.rcache,
            test_mode: m.test_mode,
            heap: &mut m.heap,
            intrinsics: &m.intrinsics,
            metrics: &mut m.metrics,
            clock: &mut m.clock,
            dump_heap: m.dump_heap,
            predecode: m.predecode,
            decoded: &m.decoded,
        };
        f(&mut ctx, view)
    }

    /// Force field `idx` of `cell` as an intrinsic would
    /// (`BcBifContext::force_field`).
    fn force_field_in(
        m: &mut BytecodeMachine<'static>,
        cell: &AbiClosure,
        idx: usize,
    ) -> Result<Option<AbiClosure>, ExecutionError> {
        with_ctx(m, |ctx, view| ctx.force_field(view, cell, idx))
    }

    /// A WHNF cons cell `[h]` whose head names an update thunk with body
    /// `head` in the cell's own frame: `let h = <thunk>, t = [] in h : t`.
    fn cons_over_thunk(
        head: std::rc::Rc<crate::eval::stg::syntax::StgSyn>,
    ) -> (BytecodeMachine<'static>, AbiClosure) {
        let syn = dsl::let_(
            vec![dsl::thunk(head), dsl::value(dsl::nil())],
            dsl::cons(dsl::lref(0), dsl::lref(1)),
        );
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let root = m.state.current;
        m.state.current = BcValue::Native(num(0));
        let cell = force_in(&mut m, root).unwrap();
        (m, cell)
    }

    /// The value currently in the slot field `idx` of `cell` names.
    fn field_slot(m: &BytecodeMachine<'static>, cell: &AbiClosure, idx: usize) -> BcValue {
        let view = MutatorHeapView::new(&m.heap);
        let (_, env, offsets) = decode_cons(&m.program, &m.decoded, &cell_closure(cell))
            .map(|(t, o)| (t, cell_closure(cell).env(), o))
            .unwrap();
        let dref = arg_ref(m.program.code.as_slice(), offsets[idx]).unwrap();
        resolve_ref(view, &m.state.constants, env, m.state.globals, dref).unwrap()
    }

    /// Whether `v` is an update thunk not yet entered.
    fn is_thunk(v: &BcValue) -> bool {
        matches!(v, BcValue::Closure(c) if c.update())
    }

    fn cell_closure(cell: &AbiClosure) -> BcClosure {
        match cell {
            AbiClosure::Byte(BcValue::Closure(c)) => *c,
            AbiClosure::Byte(BcValue::Native(_)) => panic!("not a closure"),
        }
    }

    /// eu-14ya9: forcing a data field through the intrinsic ABI memoises it
    /// in the slot the field names, as ordinary evaluation does, so the next
    /// reader of the cell does not evaluate the thunk again.
    ///
    /// Fault injection: making `force_field` resolve the field and call
    /// `force` (the old `data_field` + `force` pattern) fails this test: the
    /// slot still holds the update thunk.
    #[test]
    fn force_field_memoises_the_slot() {
        let (mut m, cell) = cons_over_thunk(dsl::atom(dsl::num(5)));
        assert!(
            is_thunk(&field_slot(&m, &cell, 0)),
            "the head starts as an update thunk"
        );
        let head = force_field_in(&mut m, &cell, 0).unwrap().unwrap();
        assert_eq!(
            with_ctx(&mut m, |ctx, view| ctx.value_native(view, &head)),
            Some(num(5)),
            "the forced field is the thunk's value"
        );
        assert!(
            matches!(field_slot(&m, &cell, 0), BcValue::Native(n) if n == num(5)),
            "the slot holds the memoised value"
        );
    }

    /// `e` without the traces around it: every sub-run error comes back
    /// `Traced`, so the outer variant says nothing.
    fn untraced(e: &ExecutionError) -> &ExecutionError {
        match e {
            ExecutionError::Traced(inner, _) => untraced(inner),
            e => e,
        }
    }

    /// eu-14ya9, eu-oaz72.89: a field force that fails leaves its error in the
    /// slot, so if an intrinsic swallows it the next reader gets the same
    /// error, not a spurious cycle, and the thunk is not evaluated again.
    ///
    /// Fault injection: putting the thunk back in `run_to_whnf_updating`
    /// whatever the error fails this test, and so does making `fail_updates`
    /// return at once.
    #[test]
    fn failed_force_field_keeps_the_error() {
        // Applying a number fails.
        let (mut m, cell) = cons_over_thunk(dsl::app(dsl::num(3), vec![dsl::num(1)]));
        assert!(is_thunk(&field_slot(&m, &cell, 0)));
        for read in ["first", "second"] {
            let Err(e) = force_field_in(&mut m, &cell, 0) else {
                panic!("the {read} read fails")
            };
            assert!(
                matches!(untraced(&e), ExecutionError::NotCallable(..)),
                "{read} read: {e:?}"
            );
            assert!(!is_thunk(&field_slot(&m, &cell, 0)), "after {read} read");
            assert!(m.state.stash.is_empty(), "the stash is balanced");
        }
        assert_eq!(m.state.failures.len(), 1, "the thunk failed once");
    }

    /// eu-14ya9: a field force that fails with an error that is not kept, as
    /// none may be swallowed, puts the thunk back in its slot, rather than
    /// leave it black-holed.
    ///
    /// Fault injection: deleting the restore in `run_to_whnf_updating`
    /// fails this test: the slot is left holding the black hole.
    #[test]
    fn unkept_error_restores_the_thunk() {
        // There is no such slot: a fault in the code, not in the program.
        let (mut m, cell) = cons_over_thunk(dsl::app(dsl::lref(99), vec![dsl::num(1)]));
        let BcValue::Closure(before) = field_slot(&m, &cell, 0) else {
            panic!("the head starts as a closure")
        };
        assert!(before.update());
        let Err(e) = force_field_in(&mut m, &cell, 0) else {
            panic!("the read fails")
        };
        assert!(!e.is_program_error(), "{e:?}");
        let BcValue::Closure(after) = field_slot(&m, &cell, 0) else {
            panic!("the slot holds a closure")
        };
        assert_eq!(after.code(), before.code(), "the thunk is back in its slot");
        assert!(after.update());
        assert!(m.state.stash.is_empty(), "the stash is balanced");
    }

    /// eu-14ya9: after a failed force of a field whose thunk evaluates to a
    /// metadata value whose body fails, reading the field again reports the
    /// same error, not a spurious cycle on the body's black hole.
    ///
    /// The field's slot has its metadata value by then, and it is the body's
    /// that keeps the error.
    ///
    /// Fault injection: making `fail_updates` return `true` at once fails this
    /// test: the second read reports a black hole.
    #[test]
    fn failed_metadata_body_reads_the_same_error_again() {
        let head = dsl::let_(
            vec![dsl::thunk(dsl::app(dsl::num(3), vec![dsl::num(1)]))],
            dsl::with_meta(dsl::num(9), dsl::lref(0)),
        );
        let (mut m, cell) = cons_over_thunk(head);
        let Err(first) = force_field_in(&mut m, &cell, 0) else {
            panic!("the first read fails")
        };
        let Err(second) = force_field_in(&mut m, &cell, 0) else {
            panic!("the second read fails")
        };
        let (first, second) = (untraced(&first), untraced(&second));
        assert!(
            matches!(first, ExecutionError::NotCallable(..)),
            "first read: {first:?}"
        );
        assert_eq!(
            std::mem::discriminant(second),
            std::mem::discriminant(first),
            "first read: {first:?}; second read: {second:?}"
        );
    }

    /// eu-14ya9: LIST.NTH's walk (`list::nth_cell`) memoises the tails it
    /// forces, so the next reader of the list does not evaluate them again.
    ///
    /// Fault injection: making `nth_cell` read the tail with `data_field`
    /// and force it with `force` (the walk before the fix) fails this test:
    /// the tail slot still holds the thunk.
    #[test]
    fn list_nth_walk_memoises_the_spine() {
        // [10 | <thunk: [20]>]
        let tail = dsl::let_(
            vec![dsl::value(dsl::nil())],
            dsl::cons(dsl::num(20), dsl::lref(0)),
        );
        let syn = dsl::let_(
            vec![dsl::thunk(tail)],
            dsl::cons(dsl::num(10), dsl::lref(0)),
        );
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let root = m.state.current;
        m.state.current = BcValue::Native(num(0));
        let cell = force_in(&mut m, root).unwrap();
        assert!(
            is_thunk(&field_slot(&m, &cell, 1)),
            "the tail starts unevaluated"
        );
        let second = with_ctx(&mut m, |ctx, view| {
            crate::eval::stg::list::nth_cell(ctx, view, cell.clone(), 1, Smid::fake(7030))
        })
        .unwrap();
        assert_eq!(
            with_ctx(&mut m, |ctx, view| ctx
                .data_field(view, &second, 0)
                .and_then(|h| ctx.value_native(view, &h))),
            Some(num(20))
        );
        assert!(
            !is_thunk(&field_slot(&m, &cell, 1)),
            "the tail slot holds the evaluated cell"
        );
    }

    /// eu-oaz72.146: an intrinsic dispatched with no valid annotation is
    /// charged, through the force, to the location its dispatch falls back
    /// to (the last valid annotation), not to the forced thunk.
    ///
    /// Fault injection: dropping the `resume` set by `Profiler::exit_force`
    /// (the post-force record then falls back to the thunk's annotation)
    /// fails this test.
    #[test]
    fn profiled_force_with_invalid_annotation_charges_the_fallback_site() {
        let intrinsic_site = Smid::fake(7011);
        let thunk_site = Smid::fake(7012);
        let syn = dsl::ann(
            thunk_site,
            dsl::let_(
                vec![dsl::thunk(dsl::atom(dsl::num(5)))],
                dsl::atom(dsl::num(1)),
            ),
        );
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let thunk = m.state.current;
        m.state.current = BcValue::Native(num(0));
        m.enable_profiler(false);
        let bytes_start = m.heap.bytes_allocated();

        m.state.annotation = Smid::default();
        m.state.last_annotation = intrinsic_site;
        m.state.allocs += 4;
        intrinsic_alloc(&m, "before");
        let bytes_before_force = m.heap.bytes_allocated();
        force_in(&mut m, thunk).unwrap();
        let bytes_after_force = m.heap.bytes_allocated();
        m.state.allocs += 5;
        intrinsic_alloc(&m, "after");
        let bytes_end = m.heap.bytes_allocated();
        profile_tick(&mut m.state, &m.heap);

        let p = m.profiler().unwrap();
        let at = |s: Smid| p.locations().get(&s).copied().unwrap_or_default();
        let intrinsic = at(intrinsic_site);
        assert_eq!(intrinsic.allocs, 9, "{:?}", p.locations());
        assert_eq!(intrinsic.ticks, 1, "{:?}", p.locations());
        assert_eq!(
            intrinsic.bytes,
            (bytes_before_force - bytes_start) + (bytes_end - bytes_after_force),
            "{:?}",
            p.locations()
        );
        assert_eq!(at(thunk_site).allocs, 1, "{:?}", p.locations());
        assert!(
            !p.locations().contains_key(&Smid::default()),
            "nothing is charged to an invalid location: {:?}",
            p.locations()
        );
    }

    /// eu-oaz72.146: a force sub-run profiles every dispatch it counts,
    /// including one that fails, as the top-level loops do.
    ///
    /// Fault injection: moving the `?` in `drive_to_whnf_loop` back above
    /// `profile_tick` fails this test (one tick short).
    #[test]
    fn profiled_force_ticks_a_failing_dispatch() {
        let thunk_site = Smid::fake(7021);
        // Applying a number fails.
        let syn = dsl::ann(thunk_site, dsl::app(dsl::num(3), vec![dsl::num(1)]));
        let (prog, root, gforms) = encode(&syn, &[]);
        let mut m = bare_machine(prog, root, &gforms);
        let thunk = m.state.current;
        m.state.current = BcValue::Native(num(0));
        m.state.annotation = Smid::fake(7020);
        m.enable_profiler(false);
        let ticks_before = m.metrics.ticks();
        assert!(force_in(&mut m, thunk).is_err(), "the forced code fails");
        let dispatched = m.metrics.ticks() - ticks_before;
        assert!(dispatched >= 1);
        assert_eq!(
            m.profiler().unwrap().ticks(),
            dispatched,
            "every dispatch of the sub-run is profiled, the failing one too"
        );
    }

    /// A machine over a program holding the bodies the eu-xr446 tests need,
    /// with the code ref of each: `OP_ATOM L0` (the body of `λ{1} L0`) and a
    /// `Meta(L1, L0)` node.
    fn xr446_fixture() -> (BytecodeMachine<'static>, CodeRef, CodeRef) {
        let syn = dsl::let_(
            vec![
                dsl::lambda(1, dsl::local(0)),
                dsl::thunk(dsl::with_meta(dsl::lref(1), dsl::lref(0))),
            ],
            dsl::local(0),
        );
        let (prog, root, globals) = encode(&syn, &[]);
        let mut pc = root as usize + 1; // skip Op::Let
        let count = read_u32(&prog.code, &mut pc);
        assert_eq!(count, 2);
        let l0 = read_form_header(&prog.code, &mut pc).body;
        let meta = read_form_header(&prog.code, &mut pc).body;
        let m = bare_machine(prog, root, &globals);
        // A closure's code is a predecode ordinal, not a byte offset.
        let [l0, meta] = [l0, meta].map(|off| peek_code_ref(&m.decoded, off));
        (m, l0, meta)
    }

    /// `value_symbol` does not follow a function's `OP_ATOM` body as an
    /// indirection (eu-xr446): `λ{1} L0` over an env whose slot 0 holds a
    /// symbol is a function, not that symbol.
    #[test]
    fn value_symbol_does_not_follow_a_function_body() {
        let (mut m, l0, _) = xr446_fixture();
        let sym = m.intern_symbol("not-the-argument");
        let view = MutatorHeapView::new(&m.heap);
        let env = view
            .frame_from_values(
                [BcValue::Native(Native::Sym(sym))].into_iter(),
                1,
                m.state.root_env,
                Smid::default(),
            )
            .unwrap();
        let f = BcValue::Closure(BcClosure::new_annotated_lambda(l0, 1, env, Smid::default()));
        assert_eq!(
            value_symbol(&m.program, &m.decoded, &m.state, view, f),
            None
        );
        // The same body as a thunk is an indirection, and is followed.
        let thunk = BcValue::Closure(BcClosure::new(l0, env));
        assert_eq!(
            value_symbol(&m.program, &m.decoded, &m.state, view, thunk),
            Some(sym)
        );
    }

    /// `peel_io_spec` and `peel_io_spec_tag` do not follow a function's
    /// `OP_ATOM` body (eu-xr446). The function `λ{1} L0` sits over an env
    /// whose slot 0 holds a `Meta(L1, L0)` spec and slot 1 an `io-shell`
    /// symbol, so following the body would find a tagged spec.
    #[test]
    fn peel_io_spec_does_not_follow_a_function_body() {
        let (mut m, l0, meta) = xr446_fixture();
        let tag = m.intern_symbol("io-shell");
        let (f, thunk) = {
            let view = MutatorHeapView::new(&m.heap);
            let spec = BcValue::Closure(BcClosure::new(meta, m.state.root_env));
            let env = view
                .frame_from_values(
                    [spec, BcValue::Native(Native::Sym(tag))].into_iter(),
                    2,
                    m.state.root_env,
                    Smid::default(),
                )
                .unwrap();
            (
                BcValue::Closure(BcClosure::new_annotated_lambda(l0, 1, env, Smid::default())),
                BcValue::Closure(BcClosure::new(l0, env)),
            )
        };
        assert_eq!(m.peel_io_spec_tag(f.clone()), None);
        match m.peel_io_spec(f) {
            BcValue::Closure(c) => {
                assert_eq!(c.code(), l0);
                assert_eq!(c.arity(), 1);
            }
            BcValue::Native(_) => panic!("expected the function back"),
        }
        // The same body as a thunk is an indirection to the tagged spec.
        assert_eq!(
            m.peel_io_spec_tag(thunk.clone()),
            Some("io-shell".to_string())
        );
        match m.peel_io_spec(thunk) {
            BcValue::Closure(c) => assert_eq!(c.code(), meta),
            BcValue::Native(_) => panic!("expected the spec body"),
        }
    }

    /// eu-sqt2u: a chain of `len` `OP_ATOM L0` thunks over `base`: each
    /// thunk's env slot 0 holds the next, the last's holds `base`. Following
    /// the head to `base` takes `len` indirections.
    fn atom_chain(m: &BytecodeMachine<'static>, l0: CodeRef, base: BcValue, len: usize) -> BcValue {
        let view = MutatorHeapView::new(&m.heap);
        let mut current = base;
        for _ in 0..len {
            let env = view
                .frame_from_values([current].into_iter(), 1, m.state.root_env, Smid::default())
                .unwrap();
            current = BcValue::Closure(BcClosure::new(l0, env));
        }
        current
    }

    /// The longest chain a walker follows to its end, one at the cap, and
    /// one long enough that walking it by recursion overflows the stack.
    const BELOW_CAP: usize = ATOM_HOP_LIMIT - 1;
    const LONG_CHAIN: usize = 100_000;

    /// eu-sqt2u: `value_symbol` follows `OP_ATOM` indirections iteratively,
    /// at most `ATOM_HOP_LIMIT` steps, as the IO spec peelers do: a chain
    /// below the cap reaches its symbol, one at the cap or beyond is `None`,
    /// and a very long one returns rather than exhausting the stack.
    ///
    /// Fault injection: restoring the recursive walk fails this test (the
    /// capped chain resolves, and the long one overflows the stack).
    #[test]
    fn value_symbol_walk_is_bounded() {
        let (mut m, l0, _) = xr446_fixture();
        let sym = BcValue::Native(Native::Sym(m.intern_symbol("deep")));
        let id = m.intern_symbol("deep");
        let view = MutatorHeapView::new(&m.heap);
        let walk = |len| {
            let v = atom_chain(&m, l0, sym.clone(), len);
            value_symbol(&m.program, &m.decoded, &m.state, view, v)
        };
        assert_eq!(walk(BELOW_CAP), Some(id));
        assert_eq!(walk(ATOM_HOP_LIMIT), None);
        assert_eq!(walk(LONG_CHAIN), None);
    }

    /// eu-sqt2u: `whnf_scalar_string` (`scalar_string_inner`) is bounded the
    /// same way: a chain below the cap renders, one at the cap or beyond has
    /// no scalar rendering, and a very long one returns.
    ///
    /// Fault injection: restoring the recursive walk fails this test.
    #[test]
    fn scalar_string_walk_is_bounded() {
        let (m, l0, _) = xr446_fixture();
        let five = BcValue::Native(Native::Num(Number::from(5)));
        let walk = |len| m.whnf_scalar_string(&atom_chain(&m, l0, five.clone(), len));
        assert_eq!(walk(BELOW_CAP), Some("5".to_string()));
        assert_eq!(walk(ATOM_HOP_LIMIT), None);
        assert_eq!(walk(LONG_CHAIN), None);
    }

    /// eu-sqt2u: `native_from_value` is bounded the same way: a chain below
    /// the cap reaches its native, one at the cap or beyond is not a value
    /// ("an atom", as `describe_non_scalar` reports it), and a very long one
    /// returns an error rather than exhausting the stack.
    ///
    /// Fault injection: restoring the recursive walk fails this test.
    #[test]
    fn native_from_value_walk_is_bounded() {
        let (mut m, l0, _) = xr446_fixture();
        let five = BcValue::Native(Native::Num(Number::from(5)));
        let chains = [BELOW_CAP, ATOM_HOP_LIMIT, LONG_CHAIN]
            .map(|len| atom_chain(&m, l0, five.clone(), len));
        let ctx = BcBifContext {
            state: &mut m.state,
            program: &m.program,
            symbol_pool: &mut m.symbol_pool,
            rcache: &mut m.rcache,
            test_mode: m.test_mode,
            heap: &mut m.heap,
            intrinsics: &m.intrinsics,
            metrics: &mut m.metrics,
            clock: &mut m.clock,
            dump_heap: m.dump_heap,
            predecode: m.predecode,
            decoded: &m.decoded,
        };
        let view = MutatorHeapView::new(ctx.heap);
        let [below, at, long] = chains.map(|v| ctx.native_from_value(view, v));
        match below {
            Ok(Native::Num(n)) => assert_eq!(n.as_i64(), Some(5)),
            other => panic!("expected the number, got {other:?}"),
        }
        for result in [at, long] {
            match result {
                Err(ExecutionError::NotValue(_, what)) => assert_eq!(what, "an atom"),
                other => panic!("expected NotValue(an atom), got {other:?}"),
            }
        }
    }

    /// eu-4verz: an intrinsic index above 255 survives every layer that
    /// stores or encodes one — STG, the blob's postcard arena, the bytecode
    /// stream, and each reader of that stream (byte dispatch, pre-decode and
    /// `free_slots`) — for both `Bif` and `FusedPrimop`.
    ///
    /// A unit test rather than a harness test: no `.eu` program can reach an
    /// index above 255 until the catalogue has more than 256 entries.
    ///
    /// Fault injection: truncating the index to a byte in the encoder, in any
    /// one of the three stream readers, or in the arena's reconstruction
    /// fails this test.
    mod wide_intrinsic_index {
        use super::*;
        use crate::eval::bytecode::predecode::decode_program;
        use crate::eval::memory::symbol::SymbolPool;
        use crate::eval::stg::arena;
        use crate::eval::stg::syntax::StgSyn;
        use std::rc::Rc;

        /// Above the old `u8` range; both bytes non-zero; the top of `u16`.
        const WIDE: [IntrinsicIndex; 3] = [256, 0x1234, IntrinsicIndex::MAX];

        /// `Bif(idx, [1, L3])`: the local is read by `free_slots`.
        fn bif(idx: IntrinsicIndex) -> Rc<StgSyn> {
            dsl::app_bif(idx, vec![dsl::num(1), dsl::lref(3)])
        }

        /// `FusedPrimop(idx, 1, L2)`.
        fn fused(idx: IntrinsicIndex) -> Rc<StgSyn> {
            Rc::new(StgSyn::FusedPrimop {
                primop_id: idx,
                left: dsl::num(1),
                right: dsl::lref(2),
                inner: bif(idx),
            })
        }

        /// STG -> arena -> postcard bytes -> arena -> STG is the identity.
        fn assert_blob_round_trip(syn: &Rc<StgSyn>) {
            let flat = arena::flatten(syn);
            let bytes = postcard::to_allocvec(&flat).unwrap();
            let back: arena::StgArena = postcard::from_bytes(&bytes).unwrap();
            assert_eq!(back, flat);
            assert_eq!(&back.reconstruct(0).unwrap(), syn);
        }

        /// Step `syn`'s root once through the byte-dispatch and the
        /// pre-decoded handler, returning each resulting state, and check
        /// that `free_slots` reads the root's operands (`expected_free`).
        fn step_both(syn: &Rc<StgSyn>, expected_free: usize) -> [BcMachineState; 2] {
            let (prog, root, gforms) = encode(syn, &[]);
            let heap = Heap::new();
            let view = MutatorHeapView::new(&heap);
            let mut pool = SymbolPool::new();
            let root_env = view.alloc(BcEnvFrame::default()).unwrap().as_ptr();

            let constants = prog.prepare_constants(view, &mut pool).unwrap();
            let mut byte = BcMachineState::new(
                BcValue::Closure(BcClosure::new(root, root_env)),
                root_env,
                root_env,
                constants,
            );
            handle_op(&mut byte, view, &prog, &DecodedProgram::default()).unwrap();

            let decoded = decode_program(&prog, root, &gforms).unwrap();
            let constants = prog.prepare_constants(view, &mut pool).unwrap();
            let mut pre = BcMachineState::new(
                BcValue::Closure(BcClosure::new(decoded.root, root_env)),
                root_env,
                root_env,
                constants,
            );
            handle_op_predecoded(&mut pre, view, &prog, &decoded).unwrap();

            let mut m = bare_machine(prog, root, &gforms);
            let ctx = BcBifContext {
                state: &mut m.state,
                program: &m.program,
                symbol_pool: &mut m.symbol_pool,
                rcache: &mut m.rcache,
                test_mode: m.test_mode,
                heap: &mut m.heap,
                intrinsics: &m.intrinsics,
                metrics: &mut m.metrics,
                clock: &mut m.clock,
                dump_heap: m.dump_heap,
                predecode: m.predecode,
                decoded: &m.decoded,
            };
            let free = ctx
                .free_slots(root as usize)
                .expect("free_slots reads the node");
            assert_eq!(free.as_slice(), &[expected_free]);

            [byte, pre]
        }

        #[test]
        fn bif_index_above_255_round_trips() {
            for idx in WIDE {
                let syn = bif(idx);
                assert_blob_round_trip(&syn);
                for state in step_both(&syn, 3) {
                    assert_eq!(state.pending_bif, Some(idx));
                    assert_eq!(state.pending_bif_args.len(), 2);
                }
            }
        }

        #[test]
        fn fused_primop_index_above_255_round_trips() {
            for idx in WIDE {
                let syn = fused(idx);
                assert_blob_round_trip(&syn);
                for state in step_both(&syn, 2) {
                    match state.stack.last() {
                        Some(BcContinuation::FusedPrimopLeft { primop_id, .. }) => {
                            assert_eq!(*primop_id, idx)
                        }
                        _ => panic!("expected a FusedPrimopLeft continuation"),
                    }
                }
            }
        }
    }

    /// eu-oaz72.157: fixtures for the `memo_cell` / `detach` tests: a
    /// machine whose program has the standard constructor templates, and the
    /// code of `thunk ✳0` (an updatable `Atom` thunk naming slot 0).
    mod memo_cell_detach {
        use super::*;

        fn fixture() -> (BytecodeMachine<'static>, CodeRef) {
            let (m, atom, _) = fixture_with_seq();
            (m, atom)
        }

        /// [`fixture`], plus the code of `thunk (seq ✳0 ✳0)`: an
        /// unevaluated thunk reading slot 0 that is not an alias, so
        /// `follow_aliases` stops at it.
        fn fixture_with_seq() -> (BytecodeMachine<'static>, CodeRef, CodeRef) {
            let syn = dsl::let_(
                vec![
                    dsl::thunk(dsl::local(0)),
                    dsl::thunk(dsl::seq(dsl::local(0), dsl::local(0))),
                ],
                dsl::local(0),
            );
            let (prog, root, globals) = encode(&syn, &[]);
            let mut pc = root as usize + 1; // skip Op::Let
            assert_eq!(read_u32(&prog.code, &mut pc), 2);
            let atom_body = read_form_header(&prog.code, &mut pc).body;
            let seq_body = read_form_header(&prog.code, &mut pc).body;
            let m = bare_machine(prog, root, &globals);
            let atom = peek_code_ref(&m.decoded, atom_body);
            let seq = peek_code_ref(&m.decoded, seq_body);
            (m, atom, seq)
        }

        fn ctx<'a>(m: &'a mut BytecodeMachine<'static>) -> BcBifContext<'a, 'static> {
            BcBifContext {
                state: &mut m.state,
                program: &m.program,
                symbol_pool: &mut m.symbol_pool,
                rcache: &mut m.rcache,
                test_mode: m.test_mode,
                heap: &mut m.heap,
                intrinsics: &m.intrinsics,
                metrics: &mut m.metrics,
                clock: &mut m.clock,
                dump_heap: m.dump_heap,
                predecode: m.predecode,
                decoded: &m.decoded,
            }
        }

        /// A list of `len` cons cells, each over a fresh (non-root) frame,
        /// ending in the nullary nil over the root env.
        fn list(m: &BytecodeMachine<'static>, len: usize) -> BcValue {
            let mut tail = m.build_data(DataConstructor::ListNil.tag(), &[]).unwrap();
            for i in 0..len {
                let head = BcValue::Native(Native::Num(Number::from(i as i64)));
                tail = m
                    .build_data(DataConstructor::ListCons.tag(), &[head, tail])
                    .unwrap();
            }
            tail
        }

        /// The env frame a closure value closes over.
        fn env_of(v: &BcValue) -> RefPtr<BcEnvFrame> {
            match v {
                BcValue::Closure(c) => c.env(),
                BcValue::Native(_) => panic!("expected a closure"),
            }
        }

        /// A thunk of `code` (`thunk ✳0` or `thunk (seq ✳0 ✳0)`) over a
        /// frame whose slot 0 holds `value`.
        fn atom_thunk(m: &BytecodeMachine<'static>, atom: CodeRef, value: BcValue) -> BcValue {
            let view = MutatorHeapView::new(&m.heap);
            let env = view
                .frame_from_values([value].into_iter(), 1, m.state.root_env, Smid::default())
                .unwrap();
            BcValue::Closure(BcClosure::close(&InfoTagged::thunk(atom), env))
        }

        /// Item 3: `detach` rebuilds a value of exactly `DETACH_BUDGET`
        /// constructors (the nil over the root env is kept, not counted)
        /// and refuses one more.
        ///
        /// Fault injection: an off-by-one in the budget check (`<= 1`
        /// instead of `== 0`), or no check, fails this test.
        #[test]
        fn detach_budget_boundary() {
            let (mut m, _) = fixture();
            let at = list(&m, DETACH_BUDGET);
            let over = list(&m, DETACH_BUDGET + 1);
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);
            let detached = ctx
                .detach(view, at.clone(), &mut DetachState::new())
                .unwrap()
                .expect("a value of exactly the budget is rebuilt");
            assert!(
                env_of(&detached) != env_of(&at),
                "rebuilt, not returned as it is"
            );
            let refused = ctx.detach(view, over, &mut DetachState::new()).unwrap();
            assert!(
                refused.is_none(),
                "one constructor over the budget is refused"
            );
        }

        /// A pair `[t, 1]` whose head `t` is `thunk (seq ✳0 ✳0)` over a
        /// frame holding 5: an evaluated constructor with an unevaluated
        /// field, which `plan_share` shares through a trimmed cell.
        fn pair_with_thunk(m: &BytecodeMachine<'static>, seq: CodeRef) -> BcValue {
            let t = atom_thunk(m, seq, BcValue::Native(Native::Num(Number::from(5))));
            let one = BcValue::Native(Native::Num(Number::from(1)));
            let nil = m.build_data(DataConstructor::ListNil.tag(), &[]).unwrap();
            let tail = m
                .build_data(DataConstructor::ListCons.tag(), &[one, nil])
                .unwrap();
            m.build_data(DataConstructor::ListCons.tag(), &[t, tail])
                .unwrap()
        }

        /// `[x, y]` for two values.
        fn two(m: &BytecodeMachine<'static>, x: BcValue, y: BcValue) -> BcValue {
            let nil = m.build_data(DataConstructor::ListNil.tag(), &[]).unwrap();
            let tail = m
                .build_data(DataConstructor::ListCons.tag(), &[y, nil])
                .unwrap();
            m.build_data(DataConstructor::ListCons.tag(), &[x, tail])
                .unwrap()
        }

        /// Slot 0 of a closure value's frame.
        fn slot0(view: MutatorHeapView<'_>, v: &BcValue) -> BcValue {
            view.scoped(env_of(v)).get(&view, 0).unwrap()
        }

        /// The address the next allocation gets, found by allocating a
        /// one-slot frame.
        fn next_alloc(view: MutatorHeapView<'_>, root: RefPtr<BcEnvFrame>) -> usize {
            let one = BcValue::Native(Native::Num(Number::from(1)));
            view.frame_from_value(one, root, Smid::default())
                .unwrap()
                .as_ptr() as usize
        }

        /// Item 1: a value that reaches one constructor twice (`[p, p]`,
        /// `p` with an unevaluated field) is rebuilt with one copy of `p`,
        /// shared by both elements, and `p`'s thunk is shared through one
        /// cell. It used to be copied once per visit, and the second visit
        /// found the field already replaced by the first visit's cell and
        /// refused the whole value.
        ///
        /// Fault injection: with the `cons_memo` lookup in `plan_detach`
        /// removed, `detach` still succeeds (the slot memo supplies one
        /// cell) but builds two copies of `p`, and the sharing assertion
        /// fails. On master's code `detach` refuses (`None`).
        #[test]
        fn detach_keeps_sharing() {
            let (mut m, _, seq) = fixture_with_seq();
            let p = pair_with_thunk(&m, seq);
            let v = two(&m, p.clone(), p.clone());
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);
            let detached = ctx
                .detach(view, v.clone(), &mut DetachState::new())
                .unwrap()
                .expect("a value sharing a part is rebuilt");
            let AbiClosure::Byte(first) = ctx
                .data_field(view, &AbiClosure::Byte(detached.clone()), 0)
                .unwrap();
            let AbiClosure::Byte(rest) = ctx
                .data_field(view, &AbiClosure::Byte(detached), 1)
                .unwrap();
            let AbiClosure::Byte(second) =
                ctx.data_field(view, &AbiClosure::Byte(rest), 0).unwrap();
            assert!(env_of(&first) != env_of(&p), "the part is rebuilt");
            assert!(
                env_of(&first) == env_of(&second),
                "both elements name one rebuilt part"
            );
            // The thunk field was shared through one cell, written back into
            // the original pair's slot and stored in the copy.
            let BcValue::Closure(cell) = slot0(view, &first) else {
                panic!("expected a cell");
            };
            assert_eq!(cell.code(), ctx.program.cell_template);
            let BcValue::Closure(orig) = slot0(view, &p) else {
                panic!("expected a cell");
            };
            assert!(
                orig.code() == cell.code() && orig.env() == cell.env(),
                "the original slot and the copy share one cell"
            );
        }

        /// Item 1, for a slot: two different constructors whose tails name
        /// one slot through different frames (`a` over `[1]` and `b` over
        /// `[2]`, both with parent `E = [t]`, `t` unevaluated) share one
        /// cell for `t`, written back into `E[0]`, so `t` is evaluated once.
        /// The slot is named `(A, 1)` from `a` and `(B, 1)` from `b`: only
        /// a key on the slot itself (its backing array and physical index)
        /// sees that they are the same.
        ///
        /// Fault injection: with the `slot_memo` lookup in `plan_share`
        /// removed, or keyed on `(frame, index)`, the two copies get two
        /// cells and this test fails.
        #[test]
        fn detach_shares_one_slot_through_two_frames() {
            let (mut m, _, seq) = fixture_with_seq();
            let t = atom_thunk(&m, seq, BcValue::Native(Native::Num(Number::from(5))));
            let cons = m.program.templates[DataConstructor::ListCons.tag() as usize];
            let (a, b, e) = {
                let view = MutatorHeapView::new(&m.heap);
                let root = m.state.root_env;
                let e = view
                    .frame_from_values([t].into_iter(), 1, root, Smid::default())
                    .unwrap();
                let over = |n: i64| {
                    let head = BcValue::Native(Native::Num(Number::from(n)));
                    let env = view
                        .frame_from_values([head].into_iter(), 1, e, Smid::default())
                        .unwrap();
                    BcValue::Closure(BcClosure::new(cons, env))
                };
                (over(1), over(2), e)
            };
            let v = two(&m, a, b);
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);
            let detached = ctx
                .detach(view, v, &mut DetachState::new())
                .unwrap()
                .expect("two constructors sharing a slot are rebuilt");
            let field = |v: &BcValue, i: usize| {
                let AbiClosure::Byte(f) = ctx
                    .data_field(view, &AbiClosure::Byte(v.clone()), i)
                    .unwrap();
                f
            };
            let a2 = field(&detached, 0);
            let b2 = field(&field(&detached, 1), 0);
            let (BcValue::Closure(ta), BcValue::Closure(tb)) = (field(&a2, 1), field(&b2, 1))
            else {
                panic!("expected cells");
            };
            assert_eq!(ta.code(), ctx.program.cell_template);
            assert!(ta.env() == tb.env(), "one cell for the shared slot");
            let BcValue::Closure(written) = view.scoped(e).get(&view, 0).unwrap() else {
                panic!("expected a cell");
            };
            assert!(
                written.env() == ta.env(),
                "the cell is written back into E[0]"
            );
        }

        /// Item 1, for a slot reached again while its cell is being planned:
        /// `E = [t]`, where `t` reads `c`, an evaluated `Cons(1, E[0])` that
        /// holds `t` itself. The stored value names `E[0]` twice more, from
        /// `Cons(2, E[0])` and `Cons(3, E[0])`. Both get one cell, the one
        /// written back into `E[0]` (which `c` reads), so `t` is evaluated
        /// once.
        ///
        /// Fault injection: with the `active_slots` check in `plan_share`
        /// removed, planning `t`'s environment plans a second cell for
        /// `E[0]`, the two stored tails name different cells, and this test
        /// fails.
        #[test]
        fn detach_shares_a_slot_its_own_thunk_reaches() {
            let (mut m, _, seq) = fixture_with_seq();
            let cons = m.program.templates[DataConstructor::ListCons.tag() as usize];
            let (a, b, e) = {
                let view = MutatorHeapView::new(&m.heap);
                let root = m.state.root_env;
                let num = |n: i64| BcValue::Native(Native::Num(Number::from(n)));
                let e = view
                    .frame_from_values([num(0)].into_iter(), 1, root, Smid::default())
                    .unwrap();
                let over = |n: i64| {
                    let env = view
                        .frame_from_values([num(n)].into_iter(), 1, e, Smid::default())
                        .unwrap();
                    BcValue::Closure(BcClosure::new(cons, env))
                };
                // `t` reads `c`, and `c`'s tail is `E[0]`, which is `t`.
                let t = atom_thunk(&m, seq, over(1));
                view.scoped(e).update(&view, 0, t).unwrap();
                (over(2), over(3), e)
            };
            let v = two(&m, a, b);
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);
            let detached = ctx
                .detach(view, v, &mut DetachState::new())
                .unwrap()
                .expect("constructors sharing a self-reaching slot are rebuilt");
            let field = |v: &BcValue, i: usize| {
                let AbiClosure::Byte(f) = ctx
                    .data_field(view, &AbiClosure::Byte(v.clone()), i)
                    .unwrap();
                f
            };
            let a2 = field(&detached, 0);
            let b2 = field(&field(&detached, 1), 0);
            let (BcValue::Closure(ta), BcValue::Closure(tb)) = (field(&a2, 1), field(&b2, 1))
            else {
                panic!("expected cells");
            };
            assert_eq!(ta.code(), ctx.program.cell_template);
            assert!(ta.env() == tb.env(), "one cell for the shared slot");
            let BcValue::Closure(written) = view.scoped(e).get(&view, 0).unwrap() else {
                panic!("expected a cell");
            };
            assert!(
                written.env() == ta.env(),
                "the cell is written back into E[0]"
            );
        }

        /// Item 2: a value refused after part of it was planned allocates
        /// nothing and writes nothing. `[p, xs]`, with `xs` one constructor
        /// over the budget: `p` (and its thunk's trimmed cell) is planned
        /// first, then `xs` exhausts the budget. The refusal leaves `p`'s
        /// thunk slot as it was, and the next allocation lands where it
        /// would have with no detach at all.
        ///
        /// Fault injection: building each constructor as soon as its fields
        /// are planned (allocating before the refusal), or writing the
        /// cell back during the walk, fails this test.
        #[test]
        fn refused_detach_allocates_and_writes_nothing() {
            let (mut m, _, seq) = fixture_with_seq();
            let p = pair_with_thunk(&m, seq);
            let xs = list(&m, DETACH_BUDGET);
            let v = two(&m, p.clone(), xs);
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);
            let root = ctx.state.root_env;
            let thunk_before = slot0(view, &p);

            // The gap between two allocations with nothing between them...
            let a = next_alloc(view, root);
            let b = next_alloc(view, root);
            let gap = a.abs_diff(b);
            // ...is the gap across a refused detach.
            let c = next_alloc(view, root);
            let refused = ctx.detach(view, v, &mut DetachState::new()).unwrap();
            let d = next_alloc(view, root);
            assert!(refused.is_none(), "one constructor over the budget");
            assert_eq!(c.abs_diff(d), gap, "a refused detach allocated");

            let (BcValue::Closure(before), BcValue::Closure(after)) =
                (thunk_before, slot0(view, &p))
            else {
                panic!("expected closures");
            };
            assert!(
                before.code() == after.code() && before.env() == after.env(),
                "a refused detach wrote a cell into the original slot"
            );
        }

        /// Item 4: `memo_cell` looks through an updatable `Atom` thunk at
        /// its top level, as `plan_detach` does: an alias of a native stores the
        /// native, and an alias of evaluated data stores the data rebuilt,
        /// rather than a cell that keeps the alias's frame alive.
        ///
        /// Fault injection: `follow_aliases(.., false)` at the top of
        /// `memo_cell` fails this test (both values come back as cells).
        #[test]
        fn memo_cell_looks_through_atom_thunks() {
            let (mut m, atom) = fixture();
            let five = BcValue::Native(Native::Num(Number::from(5)));
            let of_native = atom_thunk(&m, atom, five);
            let data = list(&m, 2);
            let of_data = atom_thunk(&m, atom, data.clone());
            let ctx = ctx(&mut m);
            let view = MutatorHeapView::new(ctx.heap);

            match ctx.memo_cell(view, AbiClosure::Byte(of_native)).unwrap() {
                AbiClosure::Byte(BcValue::Native(Native::Num(n))) => {
                    assert_eq!(n.as_i64(), Some(5))
                }
                AbiClosure::Byte(_) => panic!("expected the native 5, got a closure"),
            }

            let stored = ctx.memo_cell(view, AbiClosure::Byte(of_data)).unwrap();
            assert_eq!(
                ctx.data_tag(view, &stored),
                Some(DataConstructor::ListCons.tag()),
                "an alias of evaluated data stores the data, not a cell"
            );
            let AbiClosure::Byte(stored) = stored;
            assert!(
                env_of(&stored) != env_of(&data),
                "rebuilt over fresh frames"
            );
        }
    }
}
