//! GC-root frames for handles an intrinsic must hold across `force()`.
//!
//! `force()` runs the machine and the machine collects mid-run. An
//! `AbiClosure` sitting on the Rust stack is invisible to the collector — it
//! is neither the current closure nor on the continuation stack — so
//! evacuation moves the object behind it and leaves the handle dangling. The
//! rule the rest of the tree follows is "no handle is held across a force"
//! (`src/eval/stg/list.rs`); where that is impossible, the machine's root set
//! is used instead (`src/driver/bytecode_io_run.rs`).
//!
//! The parallel driver and value serialiser genuinely must accumulate handles
//! across forces — mapping N elements means holding N results — so they use
//! [`IntrinsicMachine::gc_root_push`] and read every handle back from the root
//! set after each force. [`with_roots`] scopes the pushes so the frame is
//! released on every exit path, errors included.
//!
//! They also keep handles rooted across runs of allocations (building the
//! result list, rebuilding a value from the codec) and mark the points
//! between them with [`IntrinsicMachine::gc_alloc_safepoint`]. Allocation
//! does not collect today, but relying on that would tie this code to the
//! allocator's collection policy (eu-gd3d2); `EU_GC_SAFEPOINT_COLLECT=1`
//! collects at each safepoint so a test can show nothing there depends on it.

use crate::eval::{error::ExecutionError, machine::intrinsic::IntrinsicMachine};

/// Run `body` with a fresh root frame, truncating the machine's root set back
/// to its entry length afterwards — on the error path too.
///
/// Nesting is safe: `force()` pushes and pops its own entries, and inner
/// frames restore the length they found, so indices handed out by an outer
/// frame stay valid.
pub fn with_roots<T>(
    machine: &mut dyn IntrinsicMachine,
    body: impl FnOnce(&mut dyn IntrinsicMachine) -> Result<T, ExecutionError>,
) -> Result<T, ExecutionError> {
    let base = machine.gc_root_len();
    let result = body(&mut *machine);
    machine.gc_root_truncate(base);
    result
}
