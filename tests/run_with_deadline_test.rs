//! Tests for the shared `run_with_deadline` helper (eu-oaz72.60).
//!
//! No `.eu` program can reach this layer, so it is gated by these unit
//! tests rather than a harness test.

mod common;
use common::{run_with_deadline, run_with_deadline_and_grace, DRAIN_GRACE};
use std::process::Command;
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// How long a test waits for `run_with_deadline` to return before taking
/// it to be waiting for a process to end. The processes these tests
/// start run for ten minutes, so only waiting for one is slower than
/// this, and a loaded machine returning seconds late is far inside it
/// (eu-5zqwo).
const RETURN_BOUND: Duration = Duration::from_secs(120);

/// Run `f` on a thread, panicking if it has not returned within
/// [`RETURN_BOUND`].
fn returns_within_bound<T: Send + 'static>(
    what: &str,
    f: impl FnOnce() -> T + Send + 'static,
) -> T {
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let _ = tx.send(f());
    });
    rx.recv_timeout(RETURN_BOUND)
        .unwrap_or_else(|_| panic!("{what}: still waiting after {RETURN_BOUND:?}"))
}

/// `f`'s result and how long it took. Timed on the thread that runs it,
/// so time a loaded machine takes to start that thread is not counted
/// towards a lower bound a broken helper might then meet.
fn timed<T>(f: impl FnOnce() -> T) -> (T, Duration) {
    let start = Instant::now();
    let out = f();
    (out, start.elapsed())
}

#[cfg(unix)]
fn sh(script: &str) -> Command {
    let mut c = Command::new("sh");
    c.args(["-c", script]);
    c
}

#[cfg(windows)]
fn sh(script: &str) -> Command {
    let mut c = Command::new("cmd");
    c.args(["/C", script]);
    c
}

/// A file whose existence keeps a long-lived grandchild running.
/// Dropping it deletes the file, and the grandchild sees that and exits
/// within about a second, so no test leaves one behind for long, even a
/// test that panics. A grandchild is a process `run_with_deadline` never
/// kills, since it kills only the direct child.
struct KeepAlive {
    _dir: tempfile::TempDir,
    path: String,
}

impl KeepAlive {
    fn new() -> Self {
        let dir = tempfile::tempdir().expect("temp dir");
        let file = dir.path().join("keep-alive");
        std::fs::write(&file, "").expect("write keep-alive file");
        let path = file.to_string_lossy().into_owned();
        // The Windows script names the file unquoted.
        #[cfg(windows)]
        assert!(!path.contains(' '), "temp path {path} contains a space");
        KeepAlive { _dir: dir, path }
    }
}

/// A command printing `hi` whose output pipes are inherited by a
/// grandchild that outlives the command itself: by ten minutes, or until
/// `keep_alive` is dropped.
fn leaves_grandchild(keep_alive: &KeepAlive) -> Command {
    let path = &keep_alive.path;
    #[cfg(unix)]
    return sh(&format!(
        "(i=0; while [ $i -lt 600 ] && [ -e '{path}' ]; do sleep 1; i=$((i+1)); done) & echo hi"
    ));
    // The carets pass `&`, `>`, `(` and `)` through to the inner `cmd`.
    #[cfg(windows)]
    return sh(&format!(
        "start /B cmd /C for /L %i in (1,1,600) do @^(if not exist {path} exit^) ^& ping -n 2 127.0.0.1 ^>nul & echo hi"
    ));
}

/// A command printing `hi`, then running for ten minutes unless killed.
/// Killing it ends it within a couple of seconds: on Unix `exec` makes the
/// `sleep` the killed process itself, and on Windows the loop of short
/// `ping`s stops when the `cmd` running it is killed.
fn print_then_sleep() -> Command {
    #[cfg(unix)]
    return sh("echo hi; exec sleep 600");
    #[cfg(windows)]
    return sh("echo hi & for /L %i in (1,1,300) do @ping -n 3 127.0.0.1 >nul");
}

#[test]
fn returns_output_of_a_normal_child() {
    let out = run_with_deadline(sh("echo hi"), Duration::from_secs(20)).expect("timed out");
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("hi"));
}

#[test]
fn drains_more_than_a_pipe_buffer() {
    #[cfg(unix)]
    let cmd = sh("head -c 300000 /dev/zero");
    #[cfg(windows)]
    let cmd = sh("for /L %i in (1,1,20000) do @echo xxxxxxxxxxxxxxxxxxxx");
    let out = run_with_deadline(cmd, Duration::from_secs(30)).expect("timed out");
    assert!(out.stdout.len() >= 200_000);
}

#[test]
fn child_running_past_deadline_returns_none_at_deadline() {
    let out = returns_within_bound("a child running past the deadline", || {
        run_with_deadline(print_then_sleep(), Duration::from_secs(1))
    });
    assert!(out.is_none());
}

#[test]
fn grandchild_holding_pipes_returns_at_deadline() {
    let keep_alive = KeepAlive::new();
    let cmd = leaves_grandchild(&keep_alive);
    let (out, elapsed) = returns_within_bound("blocked on grandchild-held pipes", move || {
        timed(|| run_with_deadline(cmd, Duration::from_secs(2)))
    });
    let out = out.expect("the child itself exited well before the deadline");
    // The child exits at once, so only a grandchild still holding the pipes
    // keeps the drain from seeing EOF until the deadline: without this the
    // test would pass on a platform where no grandchild was spawned.
    assert!(
        elapsed >= Duration::from_millis(1500),
        "returned after {elapsed:?}: no grandchild held the pipes open"
    );
    assert!(out.status.success());
    assert!(String::from_utf8_lossy(&out.stdout).contains("hi"));
}

/// eu-oaz72.186: a child that exits before the deadline leaves output
/// still to come (here from a grandchild sharing its pipes). The drain runs
/// on for a grace period after the exit, so the late output is collected
/// rather than cut off at the deadline.
#[cfg(unix)]
#[test]
fn output_after_an_exit_near_the_deadline_is_collected() {
    // The child exits at once, 5 s before the deadline; the late output
    // comes at 10 s, after the deadline but 50 s inside the grace. Every
    // margin is seconds wide, so a loaded machine cannot move an event
    // across one (eu-5zqwo).
    let cmd = sh("(sleep 10; echo late) &");
    let out = run_with_deadline_and_grace(cmd, Duration::from_secs(5), Duration::from_secs(60))
        .expect("the child itself exited before the deadline");
    assert!(out.status.success());
    assert!(
        String::from_utf8_lossy(&out.stdout).contains("late"),
        "output written inside the drain grace was lost"
    );
}

/// The deadline for the default-grace test: shorter than [`DRAIN_GRACE`],
/// so only the grace can keep the drain running past it, yet long enough
/// for a loaded machine to start the child and see it exit before it.
const GRACE_TEST_DEADLINE: Duration = Duration::from_millis(1500);

/// `run_with_deadline` drains for [`DRAIN_GRACE`] after the child exits,
/// even past the deadline. The child exits at once, well before
/// [`GRACE_TEST_DEADLINE`], and a grandchild holds the pipes open for ten
/// minutes, so the drain ends only when the grace does: not before `DRAIN_GRACE`
/// (no load can make it return early), and not by waiting for the
/// grandchild.
#[test]
fn the_default_drain_grace_runs_past_the_deadline() {
    let keep_alive = KeepAlive::new();
    let cmd = leaves_grandchild(&keep_alive);
    let (out, elapsed) = returns_within_bound("draining past the default grace", move || {
        timed(|| run_with_deadline(cmd, GRACE_TEST_DEADLINE))
    });
    let out = out.expect("the child itself exited before the deadline");
    assert!(GRACE_TEST_DEADLINE < DRAIN_GRACE);
    assert!(
        elapsed >= DRAIN_GRACE,
        "returned after {elapsed:?}, inside the {DRAIN_GRACE:?} drain grace"
    );
    assert!(String::from_utf8_lossy(&out.stdout).contains("hi"));
}
