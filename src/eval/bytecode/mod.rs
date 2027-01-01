//! Native flat-bytecode execution engine (BV1), the sole execution engine
//! (eu-oufc).
//!
//! "Spec §n" in this module and in `eval::machine` cites the BV1 design, which
//! was deleted once built. Read it with
//! `git show 0.16.4:docs/superpowers/specs/2026-07-01-bv1-bytecode-vm-design.md`.

/// A code reference: a byte offset into a `BytecodeProgram.code` buffer as
/// encoded, and an instruction ordinal in the [`DecodedProgram`] that runs.
/// Unlike a heap pointer, a `CodeRef` never moves, so it carries zero GC
/// cost — closures holding one need no `scan_and_update` code fixup.
pub type CodeRef = u32;

mod opcode;
pub use opcode::*;

mod program;
pub use program::*;

mod closed;

mod encode;
pub use encode::*;

mod closure;
pub use closure::*;

mod cont;
pub use cont::*;

mod env_builder;
pub use env_builder::*;

mod predecode;
pub use predecode::*;

mod machine;
pub use machine::*;

mod profile;
pub use profile::*;

#[cfg(test)]
mod program_tests;
