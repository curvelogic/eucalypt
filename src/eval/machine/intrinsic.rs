//! Intrinsic traits

use std::rc::Rc;

use lru::LruCache;
use regex::Regex;

use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        bytecode::BcValue,
        emit::Emitter,
        error::ExecutionError,
        intrinsics::{self, TableRow},
        machine::cx::{Args, Cx, Root},
        memory::{
            infotable::InfoTable,
            mutator::MutatorHeapView,
            symbol::SymbolPool,
            syntax::{Native, Ref},
        },
        stg::{
            syntax::{dsl, StgSyn},
            tags::Tag,
        },
    },
};

/// A closure handle passed across the intrinsic ABI (BV1 §5.5).
///
/// A named wrapper (rather than a bare type alias for `BcValue`) since
/// nothing outside this module and `bytecode::machine` looks inside it.
#[derive(Clone)]
pub enum AbiClosure {
    /// A bytecode runtime value — a closure or a bare native (a resolved ref
    /// may be either, hence `BcValue` rather than a closure; BV1 REFINEMENT A).
    Byte(BcValue),
}

impl AbiClosure {
    /// Unwrap the bytecode value.
    pub fn expect_byte(self) -> BcValue {
        match self {
            AbiClosure::Byte(v) => v,
        }
    }

    /// The closure's arity (0 for a saturated/value closure).
    pub fn arity(&self) -> u8 {
        match self {
            AbiClosure::Byte(BcValue::Closure(c)) => c.arity(),
            AbiClosure::Byte(BcValue::Native(_)) => 0,
        }
    }

    /// The closure's own source annotation (eu-oaz72.121): where the value
    /// was written, as opposed to the machine's current register. Invalid
    /// for a bare native or an unannotated closure.
    pub fn annotation(&self) -> Smid {
        match self {
            AbiClosure::Byte(BcValue::Closure(c)) => c.annotation(),
            AbiClosure::Byte(BcValue::Native(_)) => Smid::default(),
        }
    }
}

/// Machine interface exposed to intrinsic implementations
pub trait IntrinsicMachine {
    /// Access the regex cache
    fn rcache(&mut self) -> &mut LruCache<String, Regex>;

    /// Read-only access to the symbol pool
    fn symbol_pool(&self) -> &SymbolPool;

    /// Mutable access to the symbol pool for interning new symbols
    fn symbol_pool_mut(&mut self) -> &mut SymbolPool;

    /// Current source annotation for error reporting
    fn annotation(&self) -> Smid;

    // ── Code-type-neutral primitives (BV1 §5.5) ─────────────────────
    //
    // These express argument resolution and result construction without
    // naming the code type, so intrinsics do not depend on the engine's
    // runtime value representation.

    /// Resolve a ref to a native value, looking through atom indirections.
    fn resolve_native(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<Native, ExecutionError>;

    /// Set the machine result to a native value (scalar return).
    fn return_native(
        &mut self,
        view: MutatorHeapView<'_>,
        native: Native,
    ) -> Result<(), ExecutionError>;

    /// Set the machine result to the unit value.
    fn return_unit(&mut self, view: MutatorHeapView<'_>) -> Result<(), ExecutionError>;

    /// Set the machine result to a `BoxedNumber` data value.
    fn return_boxed_num(
        &mut self,
        view: MutatorHeapView<'_>,
        n: Number,
    ) -> Result<(), ExecutionError>;

    /// Set the machine result to a boolean, reusing the global TRUE/FALSE
    /// closures rather than allocating a fresh data cell.
    fn return_bool(&mut self, view: MutatorHeapView<'_>, b: bool) -> Result<(), ExecutionError>;

    // ── Neutral closure operations (BV1 §5.5, Increment C) ──────────

    /// Resolve a ref to a closure handle (following the resolve rules:
    /// locals/globals looked up, `V` wrapped in an atom closure).
    fn resolve_closure(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Resolve a ref to a closure that must be callable (errors on `V`).
    fn resolve_callable_closure(
        &self,
        view: MutatorHeapView<'_>,
        arg: &Ref,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Set the machine result to a previously-resolved closure handle.
    fn set_result(&mut self, closure: AbiClosure) -> Result<(), ExecutionError>;

    /// Tail-call the global at `global_idx` applied to `arg_refs` (resolved in
    /// the current environment), replacing the machine's closure with that
    /// application. Used by intrinsics that delegate to another global (e.g.
    /// `RENDER_TO_STRING` → `RENDER_DOC`) without runtime code synthesis on the
    /// bytecode path.
    fn tail_apply_global(
        &mut self,
        view: MutatorHeapView<'_>,
        global_idx: usize,
        arg_refs: &[Ref],
    ) -> Result<(), ExecutionError>;

    /// Force a closure handle to WHNF.
    ///
    /// The handle is already resolved, so there is no environment slot to
    /// write the result back to: forcing a thunk this way does not memoise
    /// it, and the next reader of the slot it came from evaluates it again.
    /// To force a field of a data value — a list spine above all — use
    /// [`IntrinsicMachine::force_field`], which does memoise (eu-14ya9).
    fn force(&mut self, closure: AbiClosure) -> Result<AbiClosure, ExecutionError>;

    /// Force the `idx`-th field of a (WHNF) data-constructor closure to WHNF
    /// and return it, memoising the result in the slot the field names, as
    /// ordinary evaluation does when it enters that slot. `Ok(None)` if
    /// `closure` is not a constructor or `idx` is out of range.
    ///
    /// Use this rather than [`IntrinsicMachine::data_field`] followed by
    /// [`IntrinsicMachine::force`] whenever an intrinsic walks a lazy
    /// structure: an unmemoised cell is evaluated again by the next reader,
    /// which is wasted work for a pure list and wrong for a single-pass
    /// source such as a streaming import (eu-14ya9). `closure` is not used
    /// once the force starts, so it need not be rooted across it.
    fn force_field(
        &mut self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Result<Option<AbiClosure>, ExecutionError>;

    /// Force what is at `place` to WHNF, memoising the result there, and return
    /// it. An IO action is a value like any other here, and is not performed;
    /// [`IntrinsicMachine::force`] and [`IntrinsicMachine::force_field`] raise
    /// an error for one that has been given its world. `Ok(None)` if there is
    /// no such field.
    fn force_any(
        &mut self,
        view: MutatorHeapView<'_>,
        place: Place<'_>,
    ) -> Result<Option<AbiClosure>, ExecutionError>;

    /// The data-constructor tag of a (WHNF) closure handle, if it is a
    /// data constructor; `None` otherwise.
    fn data_tag(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> Option<Tag>;

    /// The value that a closure stands for, when it only names another or adds
    /// metadata to it, which is left out.
    /// Nothing is evaluated.
    fn named_value(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> AbiClosure;

    /// Whether evaluating a closure only builds a data value, as evaluating a
    /// block literal does: that cannot fail, nor go on for ever.
    fn only_builds_data(&self, closure: &AbiClosure) -> bool;

    /// Where the source gives the value of a block pair, if that is known.
    fn written_at(&self, pair: &AbiClosure) -> Smid;

    /// Whether a (WHNF) closure is an IO action that nothing has performed: a
    /// function of the world alone that gives an IO constructor.
    fn is_unperformed_io(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> bool;

    /// The `idx`-th field of a data-constructor closure, resolved within
    /// the closure's environment; `None` if not a constructor / out of range.
    fn data_field(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Option<AbiClosure>;

    /// The `idx`-th field of a data-constructor closure read as a native
    /// value (used by native-list iteration).
    fn field_native(
        &self,
        view: MutatorHeapView<'_>,
        closure: &AbiClosure,
        idx: usize,
    ) -> Option<Native>;

    /// The native payload of a WHNF value: a bare native (an `Atom`) or a
    /// boxed scalar's field-0 payload (a `Cons`, e.g. `BoxedNumber`). `None`
    /// for a non-scalar (block/list) or a non-value. Used by native-list
    /// collectors and set construction.
    fn value_native(&self, view: MutatorHeapView<'_>, closure: &AbiClosure) -> Option<Native>;

    // ── Neutral value/data construction (spec §5.5) ─────────────────
    // These build values engine-agnostically, so list/data-returning
    // intrinsics need no runtime code synthesis on the bytecode path.

    /// Wrap a native as a (WHNF) value closure handle.
    fn native_value(
        &self,
        view: MutatorHeapView<'_>,
        native: Native,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Build a data-constructor value of `tag` over `fields`, returned as a
    /// value handle (does not set the machine result).
    fn data_value(
        &self,
        view: MutatorHeapView<'_>,
        tag: Tag,
        fields: &[AbiClosure],
    ) -> Result<AbiClosure, ExecutionError>;

    /// Wrap a body value with metadata, returned as a (WHNF) `Meta` value
    /// handle (does not set the machine result).
    ///
    /// Used when rebuilding a metadata-annotated data value (e.g. a YAML
    /// `!tag`-carrying scalar produced by `parse-as`) directly through the
    /// neutral ABI.
    fn meta_value(
        &self,
        view: MutatorHeapView<'_>,
        meta: AbiClosure,
        body: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Set the machine result to a cons-list of the given value handles.
    fn return_closure_list(
        &mut self,
        view: MutatorHeapView<'_>,
        items: Vec<AbiClosure>,
    ) -> Result<(), ExecutionError>;

    // ── Fixed-shape thunk construction (spec §5.5, arena analysis) ──────
    // Two intrinsics build lazy application thunks as *stored values* (not
    // tail calls); the bytecode engine pre-encodes one template each and
    // allocates only a GC-heap env frame over that template.

    /// Build a lazy unary application `f(a)` as a stored (updatable) value
    /// handle. Used by the process-parallelism driver to build the per-element
    /// `f(xs[i])` thunk it then forces (engine-neutrally) in each worker or on
    /// the sequential-fallback path.
    fn apply1_thunk(
        &self,
        view: MutatorHeapView<'_>,
        f: AbiClosure,
        a: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Build a lazy binary application `f(a0, a1)` as a stored (updatable)
    /// value handle. Used by `MERGEWITH` to combine colliding block values.
    fn apply2_thunk(
        &self,
        view: MutatorHeapView<'_>,
        f: AbiClosure,
        a0: AbiClosure,
        a1: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Build an updatable tail thunk that re-enters the intrinsic `bif_index`
    /// applied to `handle` when forced. Used by `PRODUCER_NEXT` to make the
    /// lazy cons-cell tail; the `Update` continuation memoises it so the
    /// producer advances at most once per list position.
    fn bif_tail_thunk(
        &self,
        view: MutatorHeapView<'_>,
        bif_index: intrinsics::IntrinsicIndex,
        handle: u64,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Wrap a value for storage in a dict (eu-oaz72.21, design note §5).
    ///
    /// A value already in WHNF — a native, a data constructor, or a closure
    /// of non-zero arity — is returned unchanged, except that a data
    /// constructor whose fields are all evaluated (natives or, recursively,
    /// such constructors, up to a small size budget) is rebuilt over fresh
    /// frames so it does not keep alive the frame it was built in
    /// (eu-oaz72.70). Any other closure (a thunk,
    /// updatable or not) is placed, with its update flag set, in slot 0 of a
    /// fresh one-slot env frame, and a closure of the fixed `Atom(L0)` cell
    /// template over that frame is returned. Entering the cell black-holes
    /// the slot and pushes `Update`, so the value is computed at most once
    /// for every dict that shares the cell. Never forces anything.
    fn memo_cell(
        &self,
        view: MutatorHeapView<'_>,
        value: AbiClosure,
    ) -> Result<AbiClosure, ExecutionError>;

    /// Request an emitter capture for the given format.
    ///
    /// Sets a pending flag that `step()` reads to push a format-specific
    /// capture emitter. All subsequent emit BIF output goes to the capture
    /// buffer until `CaptureEnd` fires.
    fn start_capture(&mut self, format: &str) -> Result<(), ExecutionError>;

    /// Push a `CaptureEnd` continuation onto the STG stack.
    fn push_capture_end(&mut self, view: MutatorHeapView<'_>) -> Result<(), ExecutionError>;

    /// Take the latest capture result string (set by `step()` after a
    /// `CaptureEnd` continuation fires).
    fn take_capture_result(&mut self) -> Result<String, ExecutionError>;

    // ── What `Cx` is built on ───────────────────────────────────────
    //
    // A `Raw` built-in does not call these. It holds nothing across a
    // `force()`, and nothing collects when it allocates. One that has to hold
    // something is made `Rooted`, and uses `Cx` (`machine/cx.rs`).

    /// The number of slots in use in the root set.
    fn root_len(&self) -> usize;

    /// Put `root` in a new slot, and give the slot's place.
    fn root_push(&mut self, root: Root) -> usize;

    /// What the slot at `idx` holds, as the last collection left it.
    fn root_get(&self, idx: usize) -> Root;

    /// Put `root` in the slot at `idx`.
    fn root_set(&mut self, idx: usize, root: Root);

    /// Let go of every slot from `len` upwards.
    fn root_truncate(&mut self, len: usize);

    /// Collect if a collection is due, holding the heap to its limit as the
    /// machine does between built-ins, and notice an interrupt.
    ///
    /// Cheap when little has been allocated since the last call. With
    /// `EU_GC_INTRINSIC_COLLECT=N` set, every Nth call collects.
    fn alloc_poll(&mut self) -> Result<(), ExecutionError>;

    /// Tell the heap that this process has just been forked from another
    /// ([`Heap::forked`](crate::eval::memory::heap::Heap::forked)).
    fn forked(&mut self);

    /// Argument `i` of the running built-in, as the last collection left it.
    fn arg(&self, i: usize) -> Result<Ref, ExecutionError>;

    /// Metadata discarded by the most recent [`Self::force`], if any.
    ///
    /// A `Meta` value reaching the top of a sub-evaluation with nothing to
    /// consume it is *stripped*: the machine continues with the body and the
    /// metadata is gone (`return_meta`). That is right for evaluation —
    /// metadata is transparent — but it means an intrinsic that forces a
    /// value cannot see the metadata the value carried, and one that copies
    /// values (the PP serialiser) would silently drop it.
    ///
    /// The machine records the stripped metadata here and clears it at the
    /// start of each `force`, so an intrinsic can recover it immediately
    /// afterwards. Taking it clears it.
    fn take_stripped_meta(&mut self) -> Option<AbiClosure>;

    /// Whether the machine is running in test mode.
    ///
    /// In test mode, `__EXPECT` failures return `false` instead of
    /// panicking, allowing test harnesses to collect results.
    fn test_mode(&self) -> bool;

    /// Record a diagnostic message (e.g. an `EXPECT FAILED` report from
    /// `__EXPECT`) for the driver to flush to the active stderr sink once
    /// the run completes.
    ///
    /// Intrinsics must not `eprintln!` diagnostics directly: that bypasses
    /// the `Box<dyn Write>` stderr capture the test harness installs via
    /// `Executor::capture_output`, so the diagnostic never reaches
    /// `evidence.yaml` and can't gate a test's verdict (eu-ntwg.2).
    fn record_diagnostic(&mut self, msg: String);

    /// How many diagnostic messages have been recorded.
    fn diagnostic_count(&self) -> usize;

    /// Drop the diagnostic messages recorded since there were `from`.
    fn forget_diagnostics(&mut self, from: usize);

    /// Whether `smid` is in a file the user wrote, not in the prelude.
    fn is_user_location(&self, smid: Smid) -> bool;

    /// How many evaluations are waiting on the one now running, each on the
    /// native stack.
    fn evaluation_depth(&self) -> usize;

    /// Record a value that the output leaves out, for the driver to decide
    /// whether to warn about it. The same one is recorded once.
    fn record_omission(&mut self, omission: Omission);
}

/// Where to find something to evaluate, for [`IntrinsicMachine::force_any`].
pub enum Place<'a> {
    /// An argument of the intrinsic running
    Arg(usize),
    /// A field of an evaluated data value
    Field(&'a AbiClosure, usize),
    /// Nowhere in particular: the result is not written back
    Value(AbiClosure),
}

/// A field that the output leaves out because no format can hold its value.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Omission {
    pub key: String,
    /// Where the field's value is written, if that is known
    pub smid: Smid,
    pub value: OmittedValue,
}

/// What an [`Omission`] left out.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum OmittedValue {
    Function,
    /// An IO action that nothing performed
    IoAction,
}

/// All intrinsics have an STG syntax wrapper
///
/// Its name, type, strict arguments and wrapper are in its row of the table
/// in `eval/intrinsics.rs`.
pub trait StgIntrinsic: TableRow + Sync {
    /// The name of the intrinsic
    fn name(&self) -> &'static str {
        self.info().name()
    }

    /// Whether the compiler should inline the wrapper
    fn inlinable(&self) -> bool {
        true
    }

    /// The catalogue index as stored in STG and bytecode (`Bif` and
    /// `FusedPrimop` operands).
    fn bif_index(&self) -> intrinsics::IntrinsicIndex {
        intrinsics::bif_index(self.index())
    }

    /// Type and arity information for the intrinsic
    fn info(&self) -> &'static intrinsics::Intrinsic {
        intrinsics::intrinsic(self.index())
    }

    /// An intrinsic has mutable access to the machine
    ///
    /// A call to an intrinsic may assume that its strict arguments are
    /// already evaluated (by the corresponding global wrapper) but must
    /// take care of updating the machine's closure and stack as
    /// appropriate to constitute a return.
    ///
    /// This is the body of a built-in the table marks `Raw`. Nothing is
    /// collected while it runs, except when it forces a value. One marked
    /// `Rooted` implements [`Rooted`] instead.
    fn execute(
        &self,
        _machine: &mut dyn IntrinsicMachine,
        _heap: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        panic!("{} is STG-only", self.name());
    }

    /// A Ref to this global
    fn gref(&self) -> crate::eval::stg::syntax::Ref {
        dsl::gref(self.index())
    }
}

/// The body of a built-in the table marks `Rooted`. A collection may run
/// whenever it allocates, and [`Cx`] keeps what it holds safe.
pub trait Rooted: StgIntrinsic {
    /// As [`StgIntrinsic::execute`], with the heap and the arguments reached
    /// through `cx`.
    fn run<'f>(
        &self,
        cx: &mut Cx<'f, '_>,
        emitter: &mut dyn Emitter,
        args: Args,
    ) -> Result<(), ExecutionError>;
}

pub trait Const: StgIntrinsic {
    fn global(&self) -> Rc<StgSyn> {
        dsl::global(self.index())
    }
}

pub trait CallGlobal0: StgIntrinsic {
    fn global(&self) -> Rc<StgSyn> {
        dsl::app(self.gref(), vec![])
    }
}

pub trait CallGlobal1: StgIntrinsic {
    fn global(&self, x: crate::eval::stg::syntax::Ref) -> Rc<StgSyn> {
        dsl::app(self.gref(), vec![x])
    }
}

pub trait CallGlobal2: StgIntrinsic {
    fn global(
        &self,
        x: crate::eval::stg::syntax::Ref,
        y: crate::eval::stg::syntax::Ref,
    ) -> Rc<StgSyn> {
        dsl::app(self.gref(), vec![x, y])
    }
}

pub trait CallGlobal3: StgIntrinsic {
    fn global(
        &self,
        x: crate::eval::stg::syntax::Ref,
        y: crate::eval::stg::syntax::Ref,
        z: crate::eval::stg::syntax::Ref,
    ) -> Rc<StgSyn> {
        dsl::app(self.gref(), vec![x, y, z])
    }
}

pub trait CallGlobal4: StgIntrinsic {
    fn global(
        &self,
        x: crate::eval::stg::syntax::Ref,
        y: crate::eval::stg::syntax::Ref,
        z: crate::eval::stg::syntax::Ref,
        w: crate::eval::stg::syntax::Ref,
    ) -> Rc<StgSyn> {
        dsl::app(self.gref(), vec![x, y, z, w])
    }
}

pub trait CallGlobal7: StgIntrinsic {
    fn global(&self, xs: [crate::eval::stg::syntax::Ref; 7]) -> Rc<StgSyn> {
        dsl::app(self.gref(), xs.to_vec())
    }
}
