//! The error-fixture runner bounds every fixture's run (eu-xwg1y).
//!
//! A fixture that diverges used to run until the machine ran out of
//! memory. Each run is now killed at a deadline and given a heap limit,
//! and hitting either fails the fixture with a message naming the
//! fixture and the limit. These tests run deliberately divergent
//! fixtures, one in each direction, under small limits.

use eucalypt::driver::options::EucalyptOptions;
use eucalypt::driver::tester::{self, ErrorTestLimits};
use eucalypt::syntax::input::Input;
use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// A fixture that never finishes and never grows: a tail call that
/// loops for ever in constant space.
const SPINS: &str = "f(n): f(n + 1)\nx: f(0)\n";

/// A fixture whose memory grows without bound: each pending `1 + _`
/// is held until a recursion that never ends returns.
const GROWS: &str = "f(n): 1 + f(n + 1)\nx: f(0)\n";

/// What either fixture's sidecar claims: the runaway would satisfy it
/// if it ended with exit 1, so only the limits can fail it.
const SIDECAR: &str = "exit: 1\nno-location: a runaway fixture raises no error of its own\n";

/// How long a test waits for the runner before declaring it unbounded:
/// well past both limits used here, so it is reached only when a limit
/// is not enforced.
const RUNNER_BOUND: Duration = Duration::from_secs(90);

fn fixture(dir: &Path, name: &str, source: &str) -> PathBuf {
    let path = dir.join(name);
    std::fs::write(&path, source).expect("write fixture");
    std::fs::write(dir.join(format!("{name}.expect")), SIDECAR).expect("write sidecar");
    path
}

/// The runner's verdict on `source` under `limits`, and how long it
/// took. Panics if the runner itself does not return within
/// [`RUNNER_BOUND`].
fn verdict(source: &str, limits: ErrorTestLimits) -> (Result<(), String>, Duration) {
    let dir = tempfile::tempdir().expect("temp dir");
    let path = fixture(dir.path(), "runaway.eu", source);
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path.to_string_lossy()).unwrap()])
        .with_lib_path(vec![dir.path().to_path_buf()])
        .build();
    let (tx, rx) = mpsc::channel();
    let start = Instant::now();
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
    (result, start.elapsed())
}

#[test]
fn a_fixture_that_never_finishes_fails_at_the_deadline() {
    let limits = ErrorTestLimits {
        deadline: Duration::from_secs(3),
        ..ErrorTestLimits::default()
    };
    let (result, took) = verdict(SPINS, limits);
    let reason = result.expect_err("a runaway fixture passed");
    assert!(
        reason.contains("runaway fixture runaway.eu")
            && reason.contains("did not finish within the error-fixture deadline of 3 s"),
        "unexpected failure message: {reason}"
    );
    assert!(took < Duration::from_secs(30), "took {took:?}");
}

#[test]
fn a_fixture_that_grows_without_bound_fails_at_the_heap_limit() {
    let limits = ErrorTestLimits {
        heap_limit_mib: 64,
        // Short enough that, with the heap limit not applied, the fixture
        // is killed at the deadline before it can grow large, and the
        // assertion on the message below fails.
        deadline: Duration::from_secs(20),
    };
    let (result, took) = verdict(GROWS, limits);
    let reason = result.expect_err("a runaway fixture passed");
    assert!(
        reason.contains("runaway fixture runaway.eu")
            && reason.contains("exceeded the error-fixture heap limit of 64 MiB"),
        "unexpected failure message: {reason}"
    );
    assert!(took < Duration::from_secs(20), "took {took:?}");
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
