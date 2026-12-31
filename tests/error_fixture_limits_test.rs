//! The error-fixture runner bounds every fixture's run (eu-xwg1y).
//!
//! A fixture that diverges used to run until the machine ran out of
//! memory. Each run is now killed at a deadline and given a heap limit,
//! and hitting either fails the fixture with a message naming the
//! fixture and the limit. These tests run deliberately divergent
//! fixtures, one in each direction, under small limits.

use eucalypt::common::depth::MAX_EXPECTATION_DEPTH;
use eucalypt::driver::options::EucalyptOptions;
use eucalypt::driver::tester::{self, ErrorTestLimits};
use eucalypt::syntax::input::Input;
use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::sync::mpsc;
use std::time::Duration;

/// A fixture that never finishes and never grows: a tail call that
/// loops for ever in constant space. The `n < 0` test forces `n` on each
/// step, so no chain of unforced `n + 1` thunks builds up; it runs under
/// a 16 MiB heap limit without hitting it. Before it starts it writes
/// `stuck here` to stderr, which the deadline failure should quote.
const SPINS: &str = "f(n): (n < 0) then(0, f(n + 1))\nx: f(\"stuck here\" dbg{} str.len)\n";

/// A fixture whose memory grows far past the 64 MiB heap limit the
/// tests below give it: each pending `1 + _` is held until a recursion a
/// million deep bottoms out. It does finish, so with the heap limit not
/// applied it ends with exit 0 rather than running away, and the
/// assertions on the message fail without the deadline playing any part.
const GROWS: &str = "f(n): (n = 0) then(0, 1 + f(n - 1))\nx: f(1000000)\n";

/// What either runaway's sidecar claims: the runaway would satisfy it
/// if it ended with exit 1, so only the limits can fail it.
const SIDECAR: &str = "exit: 1\nno-location: a runaway fixture raises no error of its own\n";

/// A sidecar for a fixture whose purpose is the heap-limit error, with a
/// regex that does not contain the literal text of the message.
const EXPECTS_HEAP_ERROR: &str =
    "exit: 1\nstderr: heap\\s+limit\\s+exceeded\nno-location: the heap-limit error has no source location\n";

/// The deadlines tried, in turn, for the fixture that never finishes.
/// The test needs the run to reach its `stuck here` write before the
/// deadline fires: under a second unloaded for a debug `eu` (it compiles
/// the prelude from source), but a single 3 s deadline failed
/// repeatedly under a parallel `cargo test` with CPU burners
/// (eu-5zqwo). Every run must end at its deadline; a run that ends
/// before the write is retried under the next, longer deadline, so an
/// unloaded machine takes 3 s and only a loaded one waits longer.
const SPIN_DEADLINES: [Duration; 4] = [
    Duration::from_secs(3),
    Duration::from_secs(10),
    Duration::from_secs(30),
    Duration::from_secs(90),
];

/// The deadline for the fixture that grows. The heap limit stops it in
/// about 1 s unloaded, but the 20 s this used to be ran out first under a
/// parallel `cargo test` with CPU burners (eu-5zqwo). [`GROWS`] finishes
/// on its own and either way a missing heap limit fails the message
/// assertions, so a generous deadline costs nothing.
const GROWTH_DEADLINE: Duration = Duration::from_secs(300);

/// How long a test waits for the runner before declaring it unbounded:
/// well past both deadlines used here, so it is reached only when the
/// deadline is not enforced.
const RUNNER_BOUND: Duration = Duration::from_secs(600);

fn fixture(dir: &Path, name: &str, source: &str, sidecar: &str) -> PathBuf {
    let path = dir.join(name);
    std::fs::write(&path, source).expect("write fixture");
    std::fs::write(dir.join(format!("{name}.expect")), sidecar).expect("write sidecar");
    path
}

/// The runner's verdict on `source` with `sidecar` under `limits`.
/// Which limit ended a run is read from the verdict's message, not from
/// how long the run took, so a loaded machine cannot change the outcome
/// (eu-5zqwo). Panics if the runner itself does not return within
/// [`RUNNER_BOUND`] (only when a limit is not enforced; the `eu` child
/// is then left running until it is reaped with the test process's
/// job).
fn verdict(source: &str, sidecar: &str, limits: ErrorTestLimits) -> Result<(), String> {
    let dir = tempfile::tempdir().expect("temp dir");
    let path = fixture(dir.path(), "runaway.eu", source, sidecar);
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path.to_string_lossy()).unwrap()])
        .with_lib_path(vec![dir.path().to_path_buf()])
        .build();
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let eu = Path::new(env!("CARGO_BIN_EXE_eu"));
        let _ = tx.send(tester::error_fixture_verdict(eu, &opt, &path, &limits));
    });
    let result = rx
        .recv_timeout(RUNNER_BOUND)
        .unwrap_or_else(|_| {
            panic!("the error-fixture runner did not return within {RUNNER_BOUND:?}")
        })
        .expect("the fixture could be run");
    drop(dir);
    result
}

#[test]
fn a_fixture_that_never_finishes_fails_at_the_deadline() {
    for deadline in SPIN_DEADLINES {
        let limits = ErrorTestLimits {
            deadline,
            // Small, so the test shows the deadline (not the heap limit)
            // ends a run that never grows.
            heap_limit_mib: 16,
        };
        let result = verdict(SPINS, SIDECAR, limits);
        let reason = result.expect_err("a runaway fixture passed");
        assert!(
            reason.contains("runaway fixture runaway.eu")
                && reason.contains(&format!(
                    "did not finish within the error-fixture deadline of {} s",
                    deadline.as_secs()
                )),
            "unexpected failure message: {reason}"
        );
        // A run killed before its write has no stderr to quote.
        if reason.contains("its last stderr:") && reason.contains("stuck here") {
            return;
        }
    }
    panic!("no run reached its `stuck here` write within {SPIN_DEADLINES:?}");
}

#[test]
fn a_fixture_that_grows_without_bound_fails_at_the_heap_limit() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        // With the heap limit not applied, the fixture finishes with exit
        // 0 instead, and the assertion on the message below fails.
        deadline: GROWTH_DEADLINE,
    };
    let result = verdict(GROWS, SIDECAR, limits);
    let reason = result.expect_err("a runaway fixture passed");
    assert!(
        reason.contains("runaway fixture runaway.eu")
            && reason.contains("exceeded the error-fixture heap limit of 64 MiB"),
        "unexpected failure message: {reason}"
    );
}

/// A fixture whose sidecar's own regex matches the heap-limit error is
/// testing that error, so hitting the limit is its pass, not a runaway.
#[test]
fn a_fixture_that_expects_the_heap_limit_error_passes() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        deadline: GROWTH_DEADLINE,
    };
    let result = verdict(GROWS, EXPECTS_HEAP_ERROR, limits);
    assert_eq!(result, Ok(()));
}

/// Running out of heap is never the error that `//=!` expects, even where any
/// error will do: it stops the run (eu-oaz72.89).
#[test]
fn the_heap_limit_error_is_not_an_expected_error() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        deadline: GROWTH_DEADLINE,
    };
    let expecting = GROWS.replace("f(1000000)", "f(1000000) //=! \"\"");
    assert_ne!(expecting, GROWS);
    assert_eq!(verdict(&expecting, EXPECTS_HEAP_ERROR, limits), Ok(()));
}

/// Each `//=!` that needs another takes native stack, so there is a limit on
/// how many may wait: short of it they work, and past it is an error that none
/// of them takes for the one expected, not a crash (eu-oaz72.89).
#[test]
fn nested_error_expectations_have_a_limit() {
    let limits = || ErrorTestLimits {
        heap_limit_mib: 2048,
        deadline: GROWTH_DEADLINE,
    };
    let nested = |n: usize| {
        format!(
            "g(n): if(n = 0, true, [g(n - 1), panic(\"end\")] //=! \"end\")\n\
             x: if(g({n}), panic(\"reached\"), 0)\n"
        )
    };
    let expects = |message: &str| {
        format!("exit: 1\nstderr: \"{message}\"\nno-location: the test is of the message\n")
    };
    let deep = MAX_EXPECTATION_DEPTH;
    assert_eq!(
        verdict(&nested(deep - 10), &expects("panic: reached"), limits()),
        Ok(())
    );
    let too_deep = expects("'//=!' is nested too deeply");
    assert_eq!(verdict(&nested(deep + 10), &too_deep, limits()), Ok(()));
    assert_eq!(verdict(&nested(deep * 20), &too_deep, limits()), Ok(()));
}

/// A sidecar whose `stderr:` regex expects some other error does not
/// exempt a fixture that hits the heap limit: it is still a runaway.
#[test]
fn a_sidecar_expecting_another_error_does_not_exempt_a_runaway() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        deadline: GROWTH_DEADLINE,
    };
    let sidecar = "exit: 1\nstderr: division by zero\nno-location: expects another error\n";
    let result = verdict(GROWS, sidecar, limits);
    let reason = result.expect_err("a runaway fixture passed");
    assert!(
        reason.contains("exceeded the error-fixture heap limit of 64 MiB"),
        "unexpected failure message: {reason}"
    );
}

/// A sidecar regex that does not compile is reported as such, even when
/// the run also hit the heap limit.
#[test]
fn an_invalid_sidecar_regex_is_reported_as_invalid() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        deadline: GROWTH_DEADLINE,
    };
    let sidecar = "exit: 1\nstderr: heap limit (\nno-location: an invalid regex\n";
    let result = verdict(GROWS, sidecar, limits);
    let reason = result.expect_err("an invalid sidecar regex passed");
    assert!(
        reason.contains("invalid stderr regex pattern"),
        "unexpected failure message: {reason}"
    );
}

/// The limits every error fixture in `tests/harness/errors/` runs under.
/// They were set with wide headroom over the slowest and largest
/// fixture (under 2 s and 50 MiB, debug build, source prelude); changing
/// them should be a deliberate act.
#[test]
fn the_default_limits_are_generous_but_finite() {
    assert_eq!(
        ErrorTestLimits::default(),
        ErrorTestLimits {
            deadline: Duration::from_secs(120),
            heap_limit_mib: 1024,
        }
    );
}

/// An `eu` that a signal kills has crashed, not reported an error, so it
/// fails its fixture even where the sidecar expects a failing exit code.
#[cfg(unix)]
#[test]
fn an_eu_killed_by_a_signal_fails_the_fixture() {
    use std::os::unix::fs::PermissionsExt;

    let dir = tempfile::tempdir().expect("temp dir");
    let path = fixture(dir.path(), "crash.eu", "x: 1\n", SIDECAR);
    let eu = dir.path().join("crashing-eu");
    std::fs::write(&eu, "#!/bin/sh\necho last words >&2\nkill -KILL $$\n").expect("write script");
    std::fs::set_permissions(&eu, std::fs::Permissions::from_mode(0o755)).expect("chmod");
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path.to_string_lossy()).unwrap()])
        .build();
    let reason = tester::error_fixture_verdict(&eu, &opt, &path, &ErrorTestLimits::default())
        .expect("the fixture could be run")
        .expect_err("a crash passed");
    assert!(
        reason.contains("eu did not exit but was killed") && reason.contains("last words"),
        "unexpected failure message: {reason}"
    );
}
