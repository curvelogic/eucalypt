//! A stack overflow prints crash diagnostics (eu-lmij5).
//!
//! The crash handler was installed without `SA_ONSTACK`, so on a stack
//! overflow the kernel had nowhere to push its frame and the process died of
//! SIGSEGV with nothing on stderr.
//!
//! No harness test can check this, because a crash would take the harness
//! down with it. Most tests here run this test binary again as a child that
//! installs the real handler and crashes in a chosen way; the last ones crash
//! `eu` itself.

#![cfg(any(target_os = "linux", target_os = "macos"))]

mod common;

use common::run_with_deadline;
use eucalypt::eval::machine::crash;
use std::hint::black_box;
use std::os::unix::process::ExitStatusExt;
use std::process::{Command, Stdio};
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
            let _stack_guard = crash::record_stack_guard();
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

/// A crash during evaluation reports the state of the VM and the collector
/// (eu-92f0m.8: nothing recorded either, so no report ever showed them).
///
/// The program never finishes and `eu` has no fault to provoke in it, so the
/// signal is sent.
fn crash_while_evaluating(stress: bool) -> String {
    let name = format!("eu-crash-state-{}-{stress}.eu", std::process::id());
    let path = std::env::temp_dir().join(name);
    std::fs::write(&path, "spin(n): spin(([n] count) + n)\nr: spin(1)\n").unwrap();
    // How soon it collects depends on the build and the machine, so wait for
    // longer until a report shows that it has.
    let mut report = String::new();
    for seconds in [2, 4, 8, 16, 32] {
        let mut eu = Command::new(env!("CARGO_BIN_EXE_eu"));
        eu.arg(&path).stdout(Stdio::null()).stderr(Stdio::piped());
        if stress {
            eu.env("EU_GC_STRESS", "1");
        } else {
            eu.env_remove("EU_GC_STRESS");
        }
        let child = eu.spawn().unwrap();
        std::thread::sleep(Duration::from_secs(seconds));
        // SAFETY: only sends a signal, to a child not yet waited for.
        unsafe { libc::kill(child.id() as libc::pid_t, libc::SIGSEGV) };
        let output = child.wait_with_output().unwrap();
        report = String::from_utf8_lossy(&output.stderr).into_owned();
        assert_eq!(output.status.signal(), Some(libc::SIGSEGV), "{report}");
        if report.contains("gc end") {
            break;
        }
    }
    std::fs::remove_file(&path).unwrap();
    report
}

/// The number after `label` where it first appears in `report`.
fn reported(report: &str, label: &str) -> u64 {
    let (_, rest) = report
        .split_once(label)
        .unwrap_or_else(|| panic!("no {label:?} in:\n{report}"));
    let digits: String = rest.chars().take_while(char::is_ascii_digit).collect();
    digits
        .parse()
        .unwrap_or_else(|_| panic!("no number after {label:?} in:\n{report}"))
}

fn assert_vm_state_reported(report: &str) {
    for label in [
        "ticks: ",
        "allocs: ",
        "max stack: ",
        "collections: ",
        "  blocks: ",
        "peak blocks: ",
        "[tick ",
        "gc marked, live objects: ",
        "gc end, blocks: ",
    ] {
        assert!(reported(report, label) > 0, "{label}: {report}");
    }
}

#[test]
fn a_crash_report_shows_vm_and_gc_state() {
    let report = crash_while_evaluating(false);
    assert_vm_state_reported(&report);
    assert_eq!(reported(&report, "gc start, blocks to evacuate: "), 0);
}

#[test]
fn a_crash_report_shows_evacuating_collections() {
    let report = crash_while_evaluating(true);
    assert_vm_state_reported(&report);
    assert!(
        report
            .lines()
            .filter(|l| l.contains("gc start"))
            .any(|l| reported(l, "blocks to evacuate: ") > 0),
        "{report}"
    );
}
