//! A stack overflow prints crash diagnostics (eu-lmij5).
//!
//! The crash handler was installed without `SA_ONSTACK`, so on a stack
//! overflow the kernel had nowhere to push its frame and the process died of
//! SIGSEGV with nothing on stderr.
//!
//! No harness test can check this, because a crash would take the harness
//! down with it. Most tests here run this test binary again as a child that
//! installs the real handler and crashes in a chosen way; the last runs `eu`
//! on a program that overflows its stack.

#![cfg(any(target_os = "linux", target_os = "macos"))]

mod common;

use common::run_with_deadline;
use eucalypt::eval::machine::crash;
use std::hint::black_box;
use std::os::unix::process::ExitStatusExt;
use std::process::Command;
use std::time::Duration;

const MODE: &str = "EU_CRASH_HANDLER_TEST_MODE";
const CAUSE: &str = "Cause: stack overflow";

/// Recurse until the stack runs out.
fn overflow(depth: u64) -> u64 {
    let frame = black_box([depth; 64]);
    if black_box(depth) == u64::MAX {
        return 0;
    }
    overflow(depth + 1) + black_box(frame)[0]
}

/// The child: does nothing unless a test below started it.
#[test]
fn crash_child() {
    let Ok(mode) = std::env::var(MODE) else {
        return;
    };
    crash::install_crash_handler();
    std::thread::Builder::new()
        .stack_size(1024 * 1024)
        .spawn(move || {
            crash::record_stack_guard();
            match mode.as_str() {
                "overflow" => {
                    black_box(overflow(0));
                }
                // SAFETY: none: the point is to fault, away from the stack.
                "wild-read" => unsafe {
                    black_box(std::ptr::read_volatile(black_box(16 as *const u8)));
                },
                other => panic!("unknown mode {other}"),
            }
        })
        .unwrap()
        .join()
        .unwrap();
}

fn crash_in_child(mode: &str) -> String {
    let output = Command::new(std::env::current_exe().unwrap())
        .args(["--exact", "crash_child", "--nocapture"])
        .env(MODE, mode)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    let signal = output.status.signal();
    assert!(
        matches!(signal, Some(libc::SIGSEGV | libc::SIGBUS)),
        "expected {mode} to die of SIGSEGV or SIGBUS, got {:?}:\n{stderr}",
        output.status
    );
    stderr
}

#[test]
fn stack_overflow_prints_diagnostics_and_names_the_cause() {
    let stderr = crash_in_child("overflow");
    assert!(
        stderr.contains("=== EUCALYPT CRASH DIAGNOSTICS ==="),
        "{stderr}"
    );
    assert!(stderr.contains(CAUSE), "{stderr}");
    assert!(stderr.contains("=== END CRASH DIAGNOSTICS ==="), "{stderr}");
}

#[test]
fn another_fault_is_not_called_a_stack_overflow() {
    let stderr = crash_in_child("wild-read");
    assert!(stderr.contains("Faulting address: 0x10\n"), "{stderr}");
    assert!(!stderr.contains(CAUSE), "{stderr}");
    assert!(stderr.contains("=== END CRASH DIAGNOSTICS ==="), "{stderr}");
}

/// `eu` records its evaluation thread's stack, so it names the cause too.
///
/// The program renders a list nested too deeply for the EDN exporter, which is
/// itself a defect (eu-92f0m.10). If this fails because `eu` no longer crashes
/// on it, use another program that does.
#[test]
fn eu_names_a_stack_overflow() {
    let path = std::env::temp_dir().join(format!("eu-crash-handler-{}.eu", std::process::id()));
    // A debug build takes more stack for each level, and longer to build it.
    let levels = if cfg!(debug_assertions) {
        200_000
    } else {
        1_000_000
    };
    let program =
        format!("nest(n, acc): (n = 0) then(acc, nest(n - 1, [acc]))\nr: nest({levels}, 1)\n");
    std::fs::write(&path, program).unwrap();
    let mut eu = Command::new(env!("CARGO_BIN_EXE_eu"));
    eu.args(["-x", "edn"]).arg(&path);
    let output = run_with_deadline(eu, Duration::from_secs(120));
    std::fs::remove_file(&path).unwrap();
    let output = output.expect("eu neither crashed nor finished within 120 s");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains(CAUSE),
        "expected a stack overflow report, got {:?}:\n{stderr}",
        output.status
    );
}
