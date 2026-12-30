//! Platform constants exposed to eucalypt as intrinsics.

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::machine::intrinsic::{Const, StgIntrinsic};

use super::syntax::{
    dsl::{box_str, value},
    LambdaForm,
};

/// __OS — compile-time OS constant (linux, macos, windows, etc.)
pub struct Os;

impl CustomWrapper for Os {
    fn custom_wrapper(&self) -> LambdaForm {
        value(box_str(std::env::consts::OS))
    }
}

impl StgIntrinsic for Os {}

impl Const for Os {}

/// __ARCH — compile-time CPU architecture constant (x86_64, aarch64, etc.)
pub struct Arch;

impl CustomWrapper for Arch {
    fn custom_wrapper(&self) -> LambdaForm {
        value(box_str(std::env::consts::ARCH))
    }
}

impl StgIntrinsic for Arch {}

impl Const for Arch {}
