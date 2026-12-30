//! STG machine
//!
//! Shared infrastructure (environments, intrinsic ABI, metrics, crash
//! diagnostics, the SIGINT flag) used by the bytecode engine
//! (`crate::eval::bytecode`), the sole execution engine.

pub mod crash;
pub mod cx;
pub mod env;
pub mod interrupt;
pub mod intrinsic;
pub mod metrics;
