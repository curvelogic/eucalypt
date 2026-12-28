//! The SIGINT interrupt flag, set by the signal handler in `bin/eu.rs` and
//! read by the bytecode engine's run loop.

use std::sync::atomic::{AtomicBool, Ordering};

/// Set by the SIGINT handler. The run loop checks it every 500 steps,
/// alongside the GC check.
static INTERRUPTED: AtomicBool = AtomicBool::new(false);

/// Check whether an interrupt has been requested.
pub fn interrupted() -> bool {
    INTERRUPTED.load(Ordering::Relaxed)
}

/// Set the interrupt flag (called from the signal handler).
pub fn set_interrupted() {
    INTERRUPTED.store(true, Ordering::Relaxed);
}
