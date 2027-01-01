//! Bytecode continuations (spec §6.2).
//!
//! Code pointers are `CodeRef` instruction ordinals, so the GC impl has none to
//! scan: branch bodies, fallbacks, handlers and seq bodies are inert `u32`s.
//! Only heap values — env frames, `ApplyTo`/`LookupLitForce` closures, and the
//! `Array` backings — are traced. The exception is `Update`'s `Array` backing,
//! which is held weakly: it is not traced, only forwarded, and an `Update`
//! whose backing nothing else reached is cleared through
//! `GcScannable::process_weak` (eu-x4ygj).

use crate::common::sourcemap::Smid;
use crate::eval::error::ExecutionError;
use crate::eval::memory::{
    alloc::StgObject,
    array::Array,
    collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
    symbol::SymbolId,
    syntax::RefPtr,
};
use crate::eval::stg::tags::Tag;

use super::{BcClosure, BcEnvFrame, BcValue, CodeRef};

/// Continuations recorded on the bytecode machine's stack.
#[derive(Clone)]
pub enum BcContinuation {
    /// Expect a data constructor and match to a branch (or native to fallback).
    ///
    /// It names the Case's densified branch table by `(start, len)` into the
    /// **off-heap, immutable** `DecodedProgram::branches` pool (design §1.2),
    /// so a `Case` allocates nothing and the only GC pointer to scan is
    /// `environment`. The branch for a tag is
    /// `branches[branch_start + (tag - min_tag)]`.
    Branch {
        /// Lowest tag in the branch run.
        min_tag: Tag,
        /// Start index into `DecodedProgram::branches`.
        branch_start: u32,
        /// Number of entries in this Case's branch run.
        branch_len: u16,
        /// Fallback body ordinal, or `NO_BRANCH` for none.
        fallback: CodeRef,
        /// Environment of the case statement.
        environment: RefPtr<BcEnvFrame>,
        /// Source annotation at the point the case was pushed.
        annotation: Smid,
    },
    /// Memoise a thunk's value into the slot it was entered from.
    ///
    /// The slot is named by the bindings array that holds it (a handle
    /// sharing the frame's backing) and its physical index, not by the
    /// frame, and the collector holds it **weakly** (eu-x4ygj): `scan`
    /// marks nothing, and `release_unreachable_slot`, run once marking is
    /// done, clears an `Update` whose backing nothing else reached. Holding
    /// the frame kept its parent chain and its other slots (an unevaluated
    /// sibling over the same frame, the cell a case branch took apart) alive
    /// for as long as the thunk ran, so a thunk walking a long list retained
    /// every cell it passed. A slot no live value can reach can never be
    /// read, so dropping the write to it is unobservable. A cleared `Update`
    /// has an empty `bindings` and writes nothing ([`Self::update_slot`]).
    Update {
        /// The bindings holding the slot, or empty once cleared.
        bindings: Array<BcValue>,
        /// The slot's physical index in `bindings`.
        index: usize,
        /// Source annotation at the point the thunk was forced (the call
        /// site / force site), not the thunk's definition site, so error
        /// traces anchor on the user's call site rather than a definition
        /// site (eu-1tkk.7.18). Where the force site has no valid
        /// annotation, the annotation of the frame the thunk was entered
        /// from, resolved when the `Update` is pushed (`stack_trace` read
        /// it from the frame before eu-x4ygj).
        annotation: Smid,
    },
    /// Once callable is evaluated, apply to args.
    ApplyTo {
        args: Array<BcValue>,
        /// The metadata met on the way to the callable: a chain of frames
        /// with one layer each, the innermost first (a pointer keeps
        /// continuations small). A function has no use for it; a block,
        /// whose application is a merge, gets it back as the right operand.
        callable_meta: Option<RefPtr<BcEnvFrame>>,
        annotation: Smid,
    },
    /// Catch metadata and pass it (with body) to handler.
    DeMeta {
        /// Handler code offset (receives metadata and body as bound args).
        handler: CodeRef,
        /// or_else code offset (receives the body as a bound arg).
        or_else: CodeRef,
        /// Environment of handlers.
        environment: RefPtr<BcEnvFrame>,
        /// Source annotation live when the continuation was pushed,
        /// restored when it resumes (eu-oaz72.122).
        annotation: Smid,
    },
    /// Force-and-discard: once the scrutinee reaches WHNF, enter `body` in
    /// the original environment.
    SeqBind {
        /// Body code offset to enter after forcing the scrutinee.
        body: CodeRef,
        /// Environment for the body (same as the Seq's environment).
        environment: RefPtr<BcEnvFrame>,
        /// Source annotation at the seq site.
        annotation: Smid,
    },
    /// After forcing an unevaluated block object to WHNF, perform the
    /// deferred literal-key lookup.
    LookupLitForce {
        /// Pre-resolved interned symbol to look up.
        key: SymbolId,
        /// Source annotation at the lookup site.
        smid: Smid,
        /// Pre-resolved default closure (returned when key is absent).
        default_closure: BcClosure,
        /// Source annotation live when the continuation was pushed,
        /// restored when it resumes (eu-oaz72.122).
        annotation: Smid,
    },
    /// Marks the end of an emitter capture.
    CaptureEnd,
    /// Fused primop (eu-9mvh, lever a): waiting for the first operand of a
    /// `FusedPrimop` to reach WHNF.
    FusedPrimopLeft {
        /// Intrinsic index to dispatch once both operands are resolved.
        primop_id: crate::eval::intrinsics::IntrinsicIndex,
        /// Pre-emitted `Op::Atom` offset for the second operand.
        right: CodeRef,
        /// Environment the fused-primop site itself runs in.
        environment: RefPtr<BcEnvFrame>,
        /// Source annotation at the fused-primop site.
        annotation: Smid,
    },
    /// Fused primop: first operand resolved (forced to WHNF, and unboxed if
    /// it was a boxed native — see `resolve_fused_operand`); waiting for the
    /// second.
    FusedPrimopRight {
        primop_id: crate::eval::intrinsics::IntrinsicIndex,
        /// The first operand's resolved value.
        left: BcValue,
        environment: RefPtr<BcEnvFrame>,
        annotation: Smid,
    },
}

impl StgObject for BcContinuation {}

#[deny(clippy::wildcard_enum_match_arm)]
impl GcScannable for BcContinuation {
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        match self {
            BcContinuation::Update {
                bindings: _,
                index: _,
                annotation: _,
            } => {
                // Weak: the slot's backing is kept only if something else
                // reaches it; `release_unreachable_slot` clears it otherwise
                // (eu-x4ygj).
            }
            BcContinuation::Branch {
                min_tag: _,
                branch_start: _,
                branch_len: _,
                fallback: _,
                environment,
                annotation: _,
            } => {
                // The branch run lives in the off-heap `branches` pool; the
                // `(start, len)`/`fallback`/`min_tag` fields are inert scalars.
                // Only the case environment is a GC pointer.
                if marker.mark(*environment) {
                    out.push(ScanPtr::from_non_null(scope, *environment));
                }
            }
            BcContinuation::ApplyTo {
                args,
                callable_meta,
                annotation: _,
            } => {
                if marker.scan_backing(args, scope, out) {
                    for arg in args.iter() {
                        out.push(ScanPtr::new(scope, arg));
                    }
                }
                if let Some(frame) = callable_meta {
                    if marker.mark(*frame) {
                        out.push(ScanPtr::from_non_null(scope, *frame));
                    }
                }
            }
            BcContinuation::DeMeta {
                handler: _,
                or_else: _,
                environment,
                annotation: _,
            } => {
                // `handler`/`or_else` are inert `CodeRef`s — not traced.
                if marker.mark(*environment) {
                    out.push(ScanPtr::from_non_null(scope, *environment));
                }
            }
            BcContinuation::SeqBind {
                body: _,
                environment,
                annotation: _,
            } => {
                // `body` is an inert `CodeRef` — not traced.
                if marker.mark(*environment) {
                    out.push(ScanPtr::from_non_null(scope, *environment));
                }
            }
            BcContinuation::LookupLitForce {
                key: _,
                smid: _,
                default_closure,
                annotation: _,
            } => {
                default_closure.scan(scope, marker, out);
            }
            BcContinuation::CaptureEnd => {
                // No heap pointers to scan.
            }
            BcContinuation::FusedPrimopLeft {
                primop_id: _,
                right: _,
                environment,
                annotation: _,
            } => {
                if marker.mark(*environment) {
                    out.push(ScanPtr::from_non_null(scope, *environment));
                }
            }
            BcContinuation::FusedPrimopRight {
                primop_id: _,
                left,
                environment,
                annotation: _,
            } => {
                if marker.mark(*environment) {
                    out.push(ScanPtr::from_non_null(scope, *environment));
                }
                // `left` is an embedded BcValue (Native may carry a heap
                // pointer; Closure carries an env pointer) — not
                // independently heap-allocated, so `ScanPtr::new` (not
                // `from_non_null`), mirroring `ApplyTo`'s per-arg scanning.
                out.push(ScanPtr::new(scope, left));
            }
        }
    }

    fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
        match self {
            BcContinuation::Update {
                bindings,
                index: _,
                annotation: _,
            } => {
                // A live slot's backing may have been evacuated; a cleared
                // one has no backing and is left alone.
                heap.update_backing(bindings);
            }
            BcContinuation::Branch {
                min_tag: _,
                branch_start: _,
                branch_len: _,
                fallback: _,
                environment,
                annotation: _,
            } => {
                // Only the environment can be forwarded; the pool indices,
                // fallback ordinal and min_tag are inert.
                if let Some(new) = heap.forwarded_to(*environment) {
                    *environment = new;
                }
            }
            BcContinuation::ApplyTo {
                args,
                callable_meta,
                annotation: _,
            } => {
                heap.update_backing(args);
                for closure in args.iter_mut() {
                    closure.scan_and_update(heap);
                }
                if let Some(new) = callable_meta.and_then(|frame| heap.forwarded_to(frame)) {
                    *callable_meta = Some(new);
                }
            }
            BcContinuation::DeMeta {
                handler: _,
                or_else: _,
                environment,
                annotation: _,
            } => {
                if let Some(new) = heap.forwarded_to(*environment) {
                    *environment = new;
                }
            }
            BcContinuation::SeqBind {
                body: _,
                environment,
                annotation: _,
            } => {
                if let Some(new) = heap.forwarded_to(*environment) {
                    *environment = new;
                }
            }
            BcContinuation::LookupLitForce {
                key: _,
                smid: _,
                default_closure,
                annotation: _,
            } => {
                default_closure.scan_and_update(heap);
            }
            BcContinuation::CaptureEnd => {}
            BcContinuation::FusedPrimopLeft {
                primop_id: _,
                right: _,
                environment,
                annotation: _,
            } => {
                if let Some(new) = heap.forwarded_to(*environment) {
                    *environment = new;
                }
            }
            BcContinuation::FusedPrimopRight {
                primop_id: _,
                left,
                environment,
                annotation: _,
            } => {
                if let Some(new) = heap.forwarded_to(*environment) {
                    *environment = new;
                }
                left.scan_and_update(heap);
            }
        }
    }
}

impl BcContinuation {
    /// Write `value` into the slot an `Update` names, unless the collector
    /// cleared it (no live value could read the slot).
    pub fn update_slot(
        bindings: &mut Array<BcValue>,
        index: usize,
        value: BcValue,
    ) -> Result<(), ExecutionError> {
        if bindings.allocated_data().is_none() {
            return Ok(());
        }
        bindings.set(index, value)
    }

    /// The weak half of an `Update`'s collection (eu-x4ygj): once marking
    /// is complete, clear an `Update` whose slot's backing was not marked.
    /// Nothing live can reach that slot, so its write can never be read,
    /// and leaving the handle in place would make it dangle once the
    /// backing is swept. Every other continuation is unaffected.
    pub fn release_unreachable_slot(&mut self, heap: &CollectorHeapView<'_>) {
        if let BcContinuation::Update { bindings, .. } = self {
            if let Some(backing) = bindings.allocated_data() {
                if !heap.is_marked(backing) {
                    *bindings = Array::default();
                }
            }
        }
    }
}
