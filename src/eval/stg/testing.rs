#![cfg(test)]
//! Test support
//!
//! Builds a [`BytecodeMachine`] from synthetic STG syntax for unit tests
//! across the `stg::*` intrinsic modules.

use std::rc::Rc;

use crate::{
    common::sourcemap::SourceMap,
    eval::{
        bytecode::{encode, BytecodeMachine},
        emit::CapturingEmitter,
        machine::intrinsic::StgIntrinsic,
        memory::mutator::{Mutator, MutatorHeapView},
    },
};

use super::{
    runtime::{self, Runtime},
    syntax::StgSyn,
};

/// The standard runtime, with a blank source map
pub fn runtime() -> Box<dyn Runtime> {
    let mut rt = runtime::StandardRuntime::default();
    rt.prepare(&mut SourceMap::default());
    Box::new(rt)
}

/// The standard runtime, with `imp` in place of the implementation in its
/// row of the table
pub fn runtime_with(imp: Box<dyn StgIntrinsic>) -> Box<dyn Runtime> {
    let mut rt = runtime::StandardRuntime::default();
    rt.replace(imp);
    rt.prepare(&mut SourceMap::default());
    Box::new(rt)
}

/// Create a bytecode machine for standard unit tests, equipped with the
/// specified runtime. `syntax` is encoded fresh against `runtime`'s globals
/// (no prelude blob — these are self-contained synthetic programs).
pub fn machine(runtime: &dyn Runtime, syntax: Rc<StgSyn>) -> BytecodeMachine<'_> {
    let globals = runtime.globals();
    let (prog, root, gforms) = encode(&syntax, &globals);
    BytecodeMachine::new(
        prog,
        root,
        &gforms,
        runtime.intrinsics(),
        Box::new(CapturingEmitter::default()),
        2, // heap_limit_mib
        false,
    )
    .expect("build bytecode machine for test")
}

impl<F> Mutator for F
where
    F: Fn(&MutatorHeapView),
{
    type Input = ();
    type Output = ();

    fn run(
        &self,
        view: &crate::eval::memory::mutator::MutatorHeapView,
        _input: Self::Input,
    ) -> Result<Self::Output, crate::eval::error::ExecutionError> {
        self(view);
        Ok(())
    }
}
