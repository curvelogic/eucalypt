//! The NULL built-in for exporting null

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::machine::intrinsic::{Const, StgIntrinsic};

use super::syntax::{
    dsl::{unit, value},
    LambdaForm,
};

/// A constant for NULL
pub struct Null;

impl CustomWrapper for Null {
    fn custom_wrapper(&self) -> LambdaForm {
        value(unit())
    }
}

impl StgIntrinsic for Null {}

impl Const for Null {}
