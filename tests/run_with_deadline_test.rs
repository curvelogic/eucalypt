//! Tests for the shared `run_with_deadline` helper (eu-oaz72.60).
//!
//! No `.eu` program can reach this layer, so it is gated by these unit
//! tests rather than a harness test.

mod common;
use common::{run_with_deadline, run_with_deadline_and_grace};
use std::process::Command;
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// How long a test waits for `run_with_deadline` to return before taking
/// it to be waiting for a process to end. The processes these tests
/// start run for ten minutes, so only waiting for one is slower than
/// this, and a loaded machine returning seconds late is far inside it
/// (eu-5zqwo).
const RETURN_BOUND: Duration = Duration::from_secs(120);

/// How long the long-lived processes below run.
#[cfg(windows)]
const LONG_PING: &str = "600";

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

/// A command printing `hi` whose output pipes are inherited by a
/// grandchild that outlives the command itself by ten minutes. On Unix
/// it also prints the grandchild's process id, so the test can end it.
fn leaves_grandchild() -> Command {
    #[cfg(unix)]
    return sh("sleep 600 & echo hi $!");
    #[cfg(windows)]
    return sh(&format!("start /B ping -n {LONG_PING} 127.0.0.1 & echo hi"));
}

#[cfg(unix)]
fn print_then_sleep() -> Command {
    sh("echo hi; exec sleep 600")
}

#[cfg(windows)]
fn print_then_sleep() -> Command {
    sh(&format!("echo hi & ping -n {LONG_PING} 127.0.0.1"))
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
    let start = Instant::now();
    let out = returns_within_bound("blocked on grandchild-held pipes", || {
        run_with_deadline(leaves_grandchild(), Duration::from_secs(2))
    })
    .expect("the child itself exited well before the deadline");
    let elapsed = start.elapsed();
    #[cfg(unix)]
    if let Some(pid) = String::from_utf8_lossy(&out.stdout)
        .split_whitespace()
        .nth(1)
    {
        let _ = Command::new("kill").arg(pid).status();
    }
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
