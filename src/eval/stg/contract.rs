//! The `CONTRACT_FAIL` intrinsic — raises a structural-contract violation.
//!
//! `lib/contract.eu`'s `ensure` renders each violation to a line and calls
//! `__CONTRACT_FAIL(headline, lines)`.
//!
//! The marshalling boundary between the eucalypt report and the Rust error
//! variant is deliberately **strings** (SV3 design §7.3, which `git show
//! 0.16.4:docs/superpowers/specs/2026-07-26-sv3-structural-contracts-design.md`
//! shows): the report's
//! *presentation* then lives in eucalypt, where it is readable, testable by
//! harness test, and changeable without touching Rust, and the Rust side
//! stays a dumb carrier. Nothing structured is lost — the structured report
//! is exactly what `validate` returns, and a caller who wants structure
//! calls `validate` instead of `ensure`.

use crate::eval::intrinsics::CustomWrapper;
use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::ExecutionError,
        machine::intrinsic::{CallGlobal1, CallGlobal2, IntrinsicMachine, StgIntrinsic},
        memory::{mutator::MutatorHeapView, syntax::Ref},
    },
};

use super::{
    force::SeqStrList,
    support::{call, str_arg, str_list_arg},
    syntax::{
        dsl::{force, lambda, local, lref, unbox_str},
        LambdaForm,
    },
};

/// `CONTRACT_FAIL(headline, lines)`
///
/// Always raises `ExecutionError::ContractViolation`.
pub struct ContractFail;

impl CustomWrapper for ContractFail {
    /// Force and unbox both arguments before entering `execute`.
    ///
    /// `SeqStrList` walks and unboxes the list spine — the established
    /// pattern for an intrinsic taking a list of strings (`string::Join`).
    /// The headline is then **unboxed and forced**: a box is a non-strict
    /// data structure that can hold a thunk, so unboxing alone does not
    /// satisfy a strict intrinsic — see the note in `stg::wrap`, whose
    /// generated wrappers do exactly the same unbox-then-force pair. The
    /// headline is built by string interpolation, which is a suspended
    /// intrinsic call, so skipping that force fails on any computed value
    /// (and silently works for a string literal).
    ///
    /// Each `force`/`unbox` adds one environment layer, so with
    /// `[headline lines]` bound the innermost body sees
    /// `[forced] [unboxed] [seqlines] [headline lines]`.
    ///
    /// A plain `lambda`, deliberately, not `annotated_lambda`: an annotated
    /// wrapper overwrites the machine's transient annotation with a synthetic
    /// Smid, and the `ensure` call site in the user's own file is precisely
    /// what this error wants to blame.
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2, // [headline lines]
            force(
                SeqStrList.global(lref(1)),
                // [seqlines] [headline lines]
                unbox_str(
                    local(1),
                    // [unboxed] [seqlines] [headline lines]
                    force(
                        local(0),
                        // [forced] [unboxed] [seqlines] [headline lines]
                        call::bif::contract_fail(lref(0), lref(2)),
                    ),
                ),
            ),
        )
    }
}

impl StgIntrinsic for ContractFail {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let headline = str_arg(machine, view, &args[0])?;
        let violations = str_list_arg(machine, view, args[1].clone())?;
        // Deliberately `Smid::default()` rather than `machine.annotation()`.
        //
        // The wrapper has just forced the headline, which is a string built
        // by interpolation inside `lib/contract.eu` and `lib/reflect.eu`, so
        // by the time `execute` runs the machine's transient annotation
        // points at a string literal in a library — a location the user
        // cannot act on.
        //
        // Leaving the Smid empty hands the choice to `to_diagnostic`'s trace
        // search, which looks for the nearest user-file frame — the `ensure`
        // call site, which is what SV3 §9.1 asks this error to blame.
        //
        // That search only reaches the right frame because eu-8a49h is fixed
        // (#1080): `mark_resource_file` used to fire only for
        // `Locator::Resource`, while `{ import: "contract.eu" }` yields
        // `Locator::Fs` and `read_fs_input` served the baked-in resource
        // *text* with the locator unchanged, so the library was never marked
        // and `is_user_file` reported true for it. `load_source` now marks a
        // file it served from a baked-in resource, and §9.1 is met in both
        // prelude modes — asserted by the primary-label anchor in
        // `tests/harness/errors/201_contract_violation.eu.expect`.
        //
        // `machine.annotation()` in fact also lands on the `ensure` call site
        // for the fixture above, so this choice is no longer *demonstrably*
        // load-bearing; it is kept because the empty Smid is the conservative
        // option — it cannot promote a library string literal — and because
        // the annotation's value here is an accident of what the wrapper
        // forced last.
        Err(ExecutionError::ContractViolation(
            Smid::default(),
            Box::new((headline, violations)),
        ))
    }
}

impl CallGlobal2 for ContractFail {}
