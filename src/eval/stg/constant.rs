//! Common definitions of frequent constants

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::machine::intrinsic::{Const, StgIntrinsic};

use super::{
    syntax::{
        dsl::{block, data, let_, lref, value},
        LambdaForm,
    },
    tags::DataConstructor,
};

/// K[] - empty list
pub struct KEmptyList;

impl CustomWrapper for KEmptyList {
    fn custom_wrapper(&self) -> LambdaForm {
        value(data(DataConstructor::ListNil.tag(), vec![]))
    }
}

impl StgIntrinsic for KEmptyList {}

impl Const for KEmptyList {}

/// K{} - empty block
pub struct KEmptyBlock;

impl CustomWrapper for KEmptyBlock {
    fn custom_wrapper(&self) -> LambdaForm {
        value(let_(
            vec![value(data(DataConstructor::ListNil.tag(), vec![]))],
            block(lref(0)),
        ))
    }
}

impl StgIntrinsic for KEmptyBlock {}

impl Const for KEmptyBlock {}
