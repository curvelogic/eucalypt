//! IO monad intrinsics: IO_RETURN, IO_BIND, IO_ACTION
//!
//! These intrinsics are STG-only — their wrappers construct IO data
//! constructors directly without a BIF call. They are the primitive
//! building blocks for the IO monad and are called from the eucalypt
//! `io` prelude.

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::machine::intrinsic::{CallGlobal2, CallGlobal3, StgIntrinsic};

use super::{
    syntax::{
        dsl::{data, lambda, lref},
        LambdaForm,
    },
    tags::DataConstructor,
};

/// IO_RETURN(world, value) → IoReturn(world, value)
///
/// Wraps a pure value in the IO monad. The world token is threaded
/// through unchanged.
pub struct IoReturn;

impl CustomWrapper for IoReturn {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2, // [world value]
            data(DataConstructor::IoReturn.tag(), vec![lref(1), lref(0)]),
        )
    }
}

impl StgIntrinsic for IoReturn {}

impl CallGlobal2 for IoReturn {}

/// IO_BIND(world, action, continuation) → IoBind(world, action, continuation)
///
/// Sequences two IO actions: evaluates `action` then passes its result
/// to `continuation`. The io-run driver interprets the resulting IoBind
/// constructor.
pub struct IoBind;

impl CustomWrapper for IoBind {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            3, // [world action continuation]
            data(
                DataConstructor::IoBind.tag(),
                vec![lref(2), lref(1), lref(0)],
            ),
        )
    }
}

impl StgIntrinsic for IoBind {}

impl CallGlobal3 for IoBind {}

/// IO_ACTION(world, spec_block) → IoAction(world, spec_block)
///
/// Constructs a primitive IO action from a spec block. The spec block
/// must carry a recognised tag (e.g. `:io-shell`, `:io-exec`) for the
/// io-run driver to dispatch on.
pub struct IoAction;

impl CustomWrapper for IoAction {
    fn custom_wrapper(&self) -> LambdaForm {
        // Parameters: [spec_block=lref(0), world=lref(1)]
        //
        // The spec_block arrives as an unevaluated thunk (LetRec closure)
        // when called from the io.shell / io.exec prelude functions.
        // ReadSpecBlock navigates the thunk structure directly on the heap
        // to extract the action spec without requiring machine evaluation.
        lambda(
            2, // [spec_block=lref(0), world=lref(1)]
            data(DataConstructor::IoAction.tag(), vec![lref(1), lref(0)]),
        )
    }
}

impl StgIntrinsic for IoAction {}

impl CallGlobal2 for IoAction {}
