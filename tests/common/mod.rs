//! Helpers shared by integration tests that spawn the `eu` binary.

use std::io::Read;
use std::process::{Child, Command, Output, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// How long [`BoundedOutput::bounded_output`] waits. A correct run takes
/// seconds at most, so this only turns a hang into a failure; a test for
/// which time is the property calls [`run_with_deadline`] itself.
pub const HANG_DEADLINE: Duration = Duration::from_secs(600);

/// `Command::output` for tests: bounded, so a child that never finishes
/// fails its test instead of hanging the suite.
pub trait BoundedOutput {
    /// Run to completion with no stdin, collecting stdout and stderr.
    /// Panics, naming the command, if it cannot be started or is still
    /// running after [`HANG_DEADLINE`].
    fn bounded_output(&mut self) -> Output;
}

impl BoundedOutput for Command {
    fn bounded_output(&mut self) -> Output {
        self.stdin(Stdio::null());
        run_and_drain(self, HANG_DEADLINE, DRAIN_GRACE)
            .unwrap_or_else(|| panic!("still running after {}s: {self:?}", HANG_DEADLINE.as_secs()))
    }
}

/// How long the drain may run on after the child exits, even past the
/// deadline, so output the child wrote just before exiting is collected
/// rather than cut short. A grandchild holding the pipes open still
/// costs at most this much beyond the deadline.
pub const DRAIN_GRACE: Duration = Duration::from_secs(2);

/// Stream a pipe's bytes to `tx` in chunks until EOF or error.
fn drain<R: Read + Send + 'static>(pipe: Option<R>, tx: mpsc::Sender<Vec<u8>>) {
    std::thread::spawn(move || {
        if let Some(p) = pipe {
            forward(p, &tx);
        }
    });
}

/// Read `pipe` to EOF, sending each chunk to `tx`. A read interrupted by
/// a signal (`ErrorKind::Interrupted`) is retried, not taken for EOF; any
/// other error ends the stream.
fn forward<R: Read>(mut pipe: R, tx: &mpsc::Sender<Vec<u8>>) {
    let mut chunk = [0u8; 8192];
    loop {
        match pipe.read(&mut chunk) {
            Ok(0) => break,
            Ok(n) => {
                if tx.send(chunk[..n].to_vec()).is_err() {
                    break;
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
            Err(_) => break,
        }
    }
}

/// When collection stops: at the deadline, but never sooner than
/// `grace` after `exited` (when the child was seen to exit).
fn drain_until(end: Instant, exited: Instant, grace: Duration) -> Instant {
    end.max(exited + grace)
}

/// Collect chunks from `rx` into `buf` until the sender side closes
/// (EOF) or `until` passes. Returns whether EOF was reached.
fn collect(rx: &mpsc::Receiver<Vec<u8>>, buf: &mut Vec<u8>, until: Instant) -> bool {
    loop {
        let left = until.saturating_duration_since(Instant::now());
        match rx.recv_timeout(left) {
            Ok(chunk) => buf.extend_from_slice(&chunk),
            Err(mpsc::RecvTimeoutError::Disconnected) => return true,
            Err(mpsc::RecvTimeoutError::Timeout) => return false,
        }
    }
}

fn kill_and_reap(child: &mut Child) {
    let _ = child.kill();
    let _ = child.wait();
}

/// Run `cmd`, killing it and returning `None` if it doesn't complete
/// within `deadline`.
///
/// Some fixtures are not designed to terminate under plain evaluation
/// (e.g. `092_self_assign_arg_pos_ok.eu`, a deliberate infinite lazy
/// fixpoint used only to verify the checker doesn't flag it), so a
/// bounded wait is required rather than `Command::output()`'s
/// indefinite block.
///
/// Both pipes are drained while waiting, so a chatty child cannot block
/// on a full pipe. The drain is also bounded by `deadline`: a
/// grandchild that inherits the pipes and outlives the child keeps them
/// open, so EOF may never arrive. Past the deadline (or [`DRAIN_GRACE`]
/// after the child's exit, if that is later, so a child exiting just
/// before the deadline still has its output collected) the helper stops
/// waiting for it and returns whatever output it has collected (the
/// blocked reader threads are left detached until the grandchild
/// exits). Only the direct child is killed on timeout.
pub fn run_with_deadline(cmd: Command, deadline: Duration) -> Option<Output> {
    run_with_deadline_and_grace(cmd, deadline, DRAIN_GRACE)
}

/// [`run_with_deadline`] with a drain grace of `grace` rather than
/// [`DRAIN_GRACE`], so a test of the grace can leave wide margins on
/// either side of it.
pub fn run_with_deadline_and_grace(
    mut cmd: Command,
    deadline: Duration,
    grace: Duration,
) -> Option<Output> {
    run_and_drain(&mut cmd, deadline, grace)
}

/// The body of [`run_with_deadline_and_grace`], on a borrowed command.
fn run_and_drain(cmd: &mut Command, deadline: Duration, grace: Duration) -> Option<Output> {
    use wait_timeout::ChildExt;

    let end = Instant::now() + deadline;
    let mut child = cmd
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn child");

    let (out_tx, out_rx) = mpsc::channel();
    let (err_tx, err_rx) = mpsc::channel();
    drain(child.stdout.take(), out_tx);
    drain(child.stderr.take(), err_tx);

    let status = match child.wait_timeout(deadline).expect("wait_timeout failed") {
        Some(status) => status,
        None => {
            kill_and_reap(&mut child);
            return None;
        }
    };
    let until = drain_until(end, Instant::now(), grace);
    let mut stdout = Vec::new();
    let mut stderr = Vec::new();
    collect(&out_rx, &mut stdout, until);
    collect(&err_rx, &mut stderr, until);
    Some(Output {
        status,
        stdout,
        stderr,
    })
}

// This runs in each integration-test crate that includes this module (it
// needs the private `forward`; making that public would leave it unused,
// and so warned, in the other crates). It takes microseconds. The drain
// grace is gated end to end in `run_with_deadline_test.rs`.
#[cfg(test)]
mod tests {
    use super::*;
    use std::io;

    /// A reader that is interrupted by a signal once, then yields `hi`.
    struct InterruptedOnce(u8);

    impl Read for InterruptedOnce {
        fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
            self.0 += 1;
            match self.0 {
                1 => Err(io::ErrorKind::Interrupted.into()),
                2 => {
                    buf[..2].copy_from_slice(b"hi");
                    Ok(2)
                }
                _ => Ok(0),
            }
        }
    }

    /// Both entry points, which not every crate including this module
    /// calls, collect a child's output and status.
    #[test]
    fn a_child_that_finishes_gives_its_output() {
        let list = || {
            let mut cmd = Command::new(std::env::current_exe().expect("this test binary"));
            cmd.arg("--list");
            cmd
        };
        let waited = run_with_deadline(list(), HANG_DEADLINE).expect("it finishes");
        for output in [waited, list().bounded_output()] {
            assert!(output.status.success());
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(
                stdout.contains("a_child_that_finishes_gives_its_output: test"),
                "{stdout}"
            );
        }
    }

    #[test]
    fn forward_retries_an_interrupted_read() {
        let (tx, rx) = mpsc::channel();
        forward(InterruptedOnce(0), &tx);
        drop(tx);
        let got: Vec<u8> = rx.iter().flatten().collect();
        assert_eq!(got, b"hi");
    }
}
