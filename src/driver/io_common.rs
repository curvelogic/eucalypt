//! Representation-agnostic IO action execution.
//!
//! The shell / exec side of the IO monad driver: the action spec extracted
//! from an `IoAction` spec block, its execution (`sh -c` / direct binary with
//! stdin + timeout), the command result, and the driver error type. These are
//! shared verbatim by both the HeapSyn io-run driver (`driver::io_run`) and
//! the bytecode io-run driver (`driver::bytecode_io_run`) — only the heap
//! navigation that *builds* an `ActionSpec` and consumes a `CommandResult`
//! differs between the two engines.

use std::{
    collections::HashMap,
    io::{Read, Write as IoWrite},
    process::{Child, Command, ExitStatus, Stdio},
    sync::mpsc,
    thread,
    time::{Duration, Instant},
};

use crate::common::sourcemap::Smid;
use crate::eval::error::ExecutionError;

// ─── Public error type ────────────────────────────────────────────────────────

/// Error from running the IO monad interpret loop.
#[derive(Debug, thiserror::Error)]
pub enum IoRunError {
    #[error("io.fail: {0}")]
    Fail(String),
    #[error("IO operations are not permitted; use the --allow-io (-I) flag to enable")]
    IoNotAllowed(Smid),
    #[error("io.shell-with: command timed out after {0} seconds")]
    Timeout(Smid, u64),
    #[error("io.shell-with: command execution error: {0}")]
    CommandError(Smid, String),
    /// Boxed to keep the error variant size small (ExecutionError is large).
    #[error("STG machine error: {0}")]
    MachineError(Box<ExecutionError>),
}

impl From<ExecutionError> for IoRunError {
    fn from(e: ExecutionError) -> Self {
        IoRunError::MachineError(Box::new(e))
    }
}

// ─── Command result ───────────────────────────────────────────────────────────

/// The outcome of a shell command execution.
#[derive(Debug)]
pub struct CommandResult {
    pub stdout: String,
    pub stderr: String,
    pub exit_code: i64,
}

// ─── Action spec (extracted from an IoAction spec block) ─────────────────────

/// A parsed IO action, ready to execute. Built by each engine's driver from
/// the evaluated spec block, then run by [`run_spec`].
#[derive(Debug)]
pub enum ActionSpec {
    Shell {
        cmd: String,
        stdin: Option<String>,
        timeout_secs: u64,
    },
    Exec {
        cmd: String,
        args: Vec<String>,
        stdin: Option<String>,
        timeout_secs: u64,
    },
}

/// An evaluated field of a spec block.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SpecField {
    /// The text of a scalar; `null` is the empty string.
    Text(String),
    /// The text of each element of a list.
    List(Vec<String>),
}

/// The seconds in `text`, if it is a whole number of them. A number that was
/// calculated may be in floating-point form, such as `10.0`.
fn whole_seconds(text: &str) -> Option<u64> {
    text.parse::<u64>().ok().or_else(|| {
        let seconds = text.parse::<f64>().ok()?;
        let in_range = (0.0..u64::MAX as f64).contains(&seconds);
        (in_range && seconds.fract() == 0.0).then_some(seconds as u64)
    })
}

// ─── Action-spec policy (shared by both engine drivers) ──────────────────────

/// Resolve an [`ActionSpec`] (or an io-fail) from the statically-recovered meta
/// tag and the evaluated spec-block field set.
///
/// This is the single, representation-agnostic IO-action policy shared by the
/// HeapSyn ([`crate::driver::io_run`]) and bytecode
/// ([`crate::driver::bytecode_io_run`]) drivers. Each driver navigates its own
/// heap representation to (a) recover the spec block's meta tag — `io-shell` /
/// `io-exec` / `io-fail` — when it is statically visible, and (b) evaluate each
/// field to a [`SpecField`]; it then hands both to this function, which owns
/// all the actual *policy*:
///
/// - `timeout` defaults to 30 seconds when absent or `null`, and is an error
///   when it is not a whole number of seconds;
/// - `stdin` is dropped when empty or `null`;
/// - a list given as `timeout`, `stdin` or `cmd` is an error;
/// - the action is chosen by the meta **tag** when present, falling back to
///   field inference only when the tag is genuinely unavailable (App-thunk spec
///   blocks — `io.shell-with` / `io.exec-with` — whose `Meta` wrapper is
///   stripped during forcing). Both engines therefore dispatch identically;
/// - a missing `cmd` is a hard error; an `io-fail` becomes `IoRunError::Fail`.
///
/// Keeping this here guarantees the two engines cannot drift (they previously
/// hand-rolled subtly different copies of this logic).
pub fn action_spec_from_fields(
    tag: Option<&str>,
    fields: &HashMap<String, SpecField>,
    call_smid: Smid,
) -> Result<ActionSpec, IoRunError> {
    // Prefer the meta tag; fall back to field inference only when unavailable.
    let resolved = tag.map(str::to_string).or_else(|| infer_action_tag(fields));

    // The text of a scalar field that is not `null` or empty.
    let text = |field: &str, what: &str| match fields.get(field) {
        Some(SpecField::Text(s)) if !s.is_empty() => Ok(Some(s.as_str())),
        Some(SpecField::List(_)) => {
            let action = match resolved.as_deref() {
                Some("io-exec") => "io.exec",
                Some("io-shell") => "io.shell",
                _ => "io",
            };
            Err(IoRunError::from(ExecutionError::IoSpecNotScalar(
                call_smid,
                Box::new((action.to_string(), what.to_string(), "a list".to_string())),
            )))
        }
        _ => Ok(None),
    };
    text("cmd", "the command")?;
    let timeout_secs = match text("timeout", "'timeout'")? {
        None => 30,
        Some(s) => whole_seconds(s).ok_or_else(|| {
            IoRunError::from(ExecutionError::IoFail(
                call_smid,
                format!("'timeout' must be a whole number of seconds, found {s}"),
            ))
        })?,
    };
    let stdin = text("stdin", "'stdin'")?.map(str::to_string);

    match resolved.as_deref() {
        Some("io-exec") => {
            let cmd = require_cmd(fields, "io.exec", call_smid)?;
            let args = match fields.get("args") {
                Some(SpecField::List(args)) => args.clone(),
                Some(SpecField::Text(arg)) if !arg.is_empty() => vec![arg.clone()],
                _ => vec![],
            };
            Ok(ActionSpec::Exec {
                cmd,
                args,
                stdin,
                timeout_secs,
            })
        }
        Some("io-shell") => {
            let cmd = require_cmd(fields, "io.shell", call_smid)?;
            Ok(ActionSpec::Shell {
                cmd,
                stdin,
                timeout_secs,
            })
        }
        Some("io-fail") => {
            let message = match fields.get("message") {
                Some(SpecField::Text(message)) => message.clone(),
                Some(SpecField::List(parts)) if !parts.is_empty() => parts.join(", "),
                _ => "io.fail".to_string(),
            };
            Err(IoRunError::Fail(message))
        }
        _ => Err(IoRunError::MachineError(Box::new(ExecutionError::IoFail(
            call_smid,
            "unknown IO action spec: no io-shell/io-exec/io-fail tag and no \
             cmd/args/message field"
                .to_string(),
        )))),
    }
}

/// Field-based action inference — the shared fallback for App-thunk spec blocks
/// whose meta tag was stripped during forcing: `args` ⇒ exec, `cmd` ⇒ shell,
/// `message` ⇒ fail.
fn infer_action_tag(fields: &HashMap<String, SpecField>) -> Option<String> {
    if fields.contains_key("args") {
        Some("io-exec".to_string())
    } else if fields.contains_key("cmd") {
        Some("io-shell".to_string())
    } else if fields.contains_key("message") {
        Some("io-fail".to_string())
    } else {
        None
    }
}

/// Read the required `cmd` field, erroring with an action-qualified message.
fn require_cmd(
    fields: &HashMap<String, SpecField>,
    action: &str,
    call_smid: Smid,
) -> Result<String, IoRunError> {
    match fields.get("cmd") {
        Some(SpecField::Text(cmd)) => Ok(cmd.clone()),
        _ => Err(IoRunError::from(ExecutionError::IoFail(
            call_smid,
            format!("{action}: 'cmd' field is required in the action spec"),
        ))),
    }
}

// ─── Shell execution ──────────────────────────────────────────────────────────

/// Execute a shell command via the platform shell.
///
/// On Unix, uses `sh -c`. On Windows, uses `pwsh -NoProfile -Command`
/// (PowerShell Core). Shell command strings are inherently
/// platform-specific.
fn execute_shell(
    cmd: &str,
    stdin_data: Option<&str>,
    timeout_secs: u64,
    output_limit: Option<usize>,
    call_smid: Smid,
) -> Result<CommandResult, IoRunError> {
    let command = if cfg!(windows) {
        let mut c = Command::new("pwsh");
        c.args(["-NoProfile", "-Command", cmd]);
        c
    } else {
        let mut c = Command::new("sh");
        c.args(["-c", cmd]);
        c
    };
    run_command(command, stdin_data, timeout_secs, output_limit, call_smid)
}

/// Execute a binary directly.
fn execute_exec(
    cmd: &str,
    args: &[String],
    stdin_data: Option<&str>,
    timeout_secs: u64,
    output_limit: Option<usize>,
    call_smid: Smid,
) -> Result<CommandResult, IoRunError> {
    let mut command = Command::new(cmd);
    command.args(args);
    run_command(command, stdin_data, timeout_secs, output_limit, call_smid)
}

/// Core helper: spawn the command, optionally write stdin, and wait for it to
/// finish.
///
/// The timeout counts from the start of the command. A command that passes it,
/// or `output_limit`, is killed before the error is returned, so nothing it had
/// still to do happens later. Only the command itself is killed: a process it
/// left running in the background is not.
fn run_command(
    mut command: Command,
    stdin_data: Option<&str>,
    timeout_secs: u64,
    output_limit: Option<usize>,
    call_smid: Smid,
) -> Result<CommandResult, IoRunError> {
    command
        .stdin(if stdin_data.is_some() {
            Stdio::piped()
        } else {
            Stdio::null()
        })
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());

    let mut child = match command.spawn() {
        Ok(child) => child,
        Err(e) => {
            // Spawn failure (e.g. binary not found) returns a result block
            // rather than a hard error, matching shell conventions.
            let exit_code = match e.kind() {
                std::io::ErrorKind::NotFound => 127,
                std::io::ErrorKind::PermissionDenied => 126,
                _ => -1,
            };
            return Ok(CommandResult {
                stdout: String::new(),
                stderr: e.to_string(),
                exit_code,
            });
        }
    };

    let deadline = Instant::now().checked_add(Duration::from_secs(timeout_secs));

    // Both output pipes are drained, and stdin written, on threads of their
    // own: a command may fill one pipe while it waits on another.
    if let (Some(input), Some(mut pipe)) = (stdin_data, child.stdin.take()) {
        let input = input.as_bytes().to_vec();
        thread::spawn(move || {
            // A command need not read its input, so a closed pipe is no error.
            let _ = pipe.write_all(&input);
        });
    }
    let (tx, rx) = mpsc::channel();
    let stdout = child
        .stdout
        .take()
        .map(|p| Box::new(p) as Box<dyn Read + Send>);
    let stderr = child
        .stderr
        .take()
        .map(|p| Box::new(p) as Box<dyn Read + Send>);
    for (stream, pipe) in [stdout, stderr].into_iter().enumerate() {
        let tx = tx.clone();
        thread::spawn(move || {
            let _ = tx.send((stream, read_output(pipe, output_limit)));
        });
    }

    let outcome = collect_output(&mut child, &rx, deadline);
    if !matches!(outcome, Ok(Finished { .. })) {
        // It may have finished by now; either way it is not running after this.
        let _ = child.kill();
        let _ = child.wait();
    }
    match outcome {
        Ok(Finished {
            status,
            output: [stdout, stderr],
        }) => Ok(CommandResult {
            stdout: into_text(stdout),
            stderr: into_text(stderr),
            exit_code: status.code().unwrap_or(-1) as i64,
        }),
        Err(Interrupted::TimedOut) => Err(IoRunError::Timeout(call_smid, timeout_secs)),
        Err(Interrupted::TooMuchOutput(limit)) => Err(IoRunError::CommandError(
            call_smid,
            format!(
                "the command's output is over the heap limit of {} MiB \
                 (raise --heap-limit-mib, or use 0 for no limit)",
                limit >> 20
            ),
        )),
        Err(Interrupted::Failed(e)) => Err(IoRunError::CommandError(call_smid, e.to_string())),
    }
}

/// A command that ran to its end, with its stdout and stderr.
struct Finished {
    status: ExitStatus,
    output: [Vec<u8>; 2],
}

/// Why a command was given up before its end.
enum Interrupted {
    TimedOut,
    /// It wrote more than this many bytes to one stream.
    TooMuchOutput(usize),
    Failed(std::io::Error),
}

/// Read an output stream to its end, or until it passes `limit` bytes.
fn read_output(
    pipe: Option<Box<dyn Read + Send>>,
    limit: Option<usize>,
) -> Result<Vec<u8>, Interrupted> {
    let mut bytes = Vec::new();
    let Some(pipe) = pipe else {
        return Ok(bytes);
    };
    let most = limit.map_or(u64::MAX, |limit| (limit as u64).saturating_add(1));
    pipe.take(most)
        .read_to_end(&mut bytes)
        .map_err(Interrupted::Failed)?;
    match limit {
        Some(limit) if bytes.len() > limit => Err(Interrupted::TooMuchOutput(limit)),
        _ => Ok(bytes),
    }
}

/// Wait for the end of both output streams, sent on `rx` by number, and then
/// for the exit of `child`, up to `deadline`.
fn collect_output(
    child: &mut Child,
    rx: &mpsc::Receiver<(usize, Result<Vec<u8>, Interrupted>)>,
    deadline: Option<Instant>,
) -> Result<Finished, Interrupted> {
    let time_left = || match deadline {
        Some(deadline) => deadline.saturating_duration_since(Instant::now()),
        None => Duration::MAX,
    };
    let mut output = [Vec::new(), Vec::new()];
    for _ in 0..output.len() {
        let (stream, bytes) = rx
            .recv_timeout(time_left())
            .map_err(|_| Interrupted::TimedOut)?;
        output[stream] = bytes?;
    }
    // A command normally exits as it closes its output, so the first pauses
    // are short.
    let mut pause = Duration::from_micros(50);
    loop {
        if let Some(status) = child.try_wait().map_err(Interrupted::Failed)? {
            return Ok(Finished { status, output });
        }
        let left = time_left();
        if left.is_zero() {
            return Err(Interrupted::TimedOut);
        }
        thread::sleep(pause.min(left));
        pause = (pause * 2).min(Duration::from_millis(10));
    }
}

/// The text of a command's output, without a copy when it is valid UTF-8.
fn into_text(bytes: Vec<u8>) -> String {
    String::from_utf8(bytes).unwrap_or_else(|e| String::from_utf8_lossy(e.as_bytes()).into_owned())
}

/// Whether IO tracing is enabled (cached from `EU_IO_TRACE` env var).
static IO_TRACE: std::sync::LazyLock<bool> =
    std::sync::LazyLock::new(|| std::env::var("EU_IO_TRACE").is_ok());

/// Dispatch an `ActionSpec` to the appropriate executor. The command is stopped
/// if either of its output streams passes `output_limit` bytes.
pub fn run_spec(
    spec: &ActionSpec,
    output_limit: Option<usize>,
    call_smid: Smid,
) -> Result<CommandResult, IoRunError> {
    if *IO_TRACE {
        match spec {
            ActionSpec::Shell { cmd, stdin, .. } => {
                eprintln!(
                    "IO TRACE: shell {cmd:?}{}",
                    if stdin.is_some() { " (with stdin)" } else { "" }
                );
            }
            ActionSpec::Exec {
                cmd, args, stdin, ..
            } => {
                eprintln!(
                    "IO TRACE: exec {cmd:?} {args:?}{}",
                    if stdin.is_some() { " (with stdin)" } else { "" }
                );
            }
        }
    }
    let result = match spec {
        ActionSpec::Shell {
            cmd,
            stdin,
            timeout_secs,
        } => execute_shell(
            cmd,
            stdin.as_deref(),
            *timeout_secs,
            output_limit,
            call_smid,
        ),
        ActionSpec::Exec {
            cmd,
            args,
            stdin,
            timeout_secs,
        } => execute_exec(
            cmd,
            args,
            stdin.as_deref(),
            *timeout_secs,
            output_limit,
            call_smid,
        ),
    };
    if *IO_TRACE {
        match &result {
            Ok(r) => eprintln!("IO TRACE: → exit {}", r.exit_code),
            Err(e) => eprintln!("IO TRACE: → error: {e}"),
        }
    }
    result
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    fn shell(
        cmd: &str,
        stdin: Option<&str>,
        timeout_secs: u64,
        output_limit: Option<usize>,
    ) -> Result<CommandResult, IoRunError> {
        let spec = ActionSpec::Shell {
            cmd: cmd.to_string(),
            stdin: stdin.map(str::to_string),
            timeout_secs,
        };
        run_spec(&spec, output_limit, Smid::default())
    }

    fn exec_spec(fields: &[(&str, SpecField)]) -> Result<ActionSpec, IoRunError> {
        let fields = fields
            .iter()
            .map(|(k, v)| (k.to_string(), v.clone()))
            .collect();
        action_spec_from_fields(Some("io-exec"), &fields, Smid::default())
    }

    fn text(s: &str) -> SpecField {
        SpecField::Text(s.to_string())
    }

    #[test]
    fn a_command_that_times_out_does_nothing_more() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("later");
        let cmd = format!("sleep 2; touch '{}'", file.display());
        assert!(matches!(
            shell(&cmd, None, 1, None),
            Err(IoRunError::Timeout(_, 1))
        ));
        thread::sleep(Duration::from_secs(2));
        assert!(!file.exists());
    }

    #[test]
    fn the_timeout_covers_writing_stdin() {
        let input = "x".repeat(1 << 20);
        let start = Instant::now();
        assert!(matches!(
            shell("sleep 5", Some(&input), 1, None),
            Err(IoRunError::Timeout(_, 1))
        ));
        assert!(start.elapsed() < Duration::from_secs(4));
    }

    #[test]
    fn a_command_may_leave_its_input_unread() {
        let input = "x".repeat(1 << 20);
        let result = shell("exit 3", Some(&input), 30, None).unwrap();
        assert_eq!(result.exit_code, 3);
    }

    #[test]
    fn a_command_may_write_as_it_reads() {
        let input = "x".repeat(1 << 20);
        let result = shell("cat; echo done >&2", Some(&input), 30, None).unwrap();
        assert_eq!(result.stdout, input);
        assert_eq!(result.stderr, "done\n");
    }

    #[test]
    fn output_is_read_up_to_the_limit() {
        let at_limit = shell("head -c 1000 /dev/zero", None, 30, Some(1000)).unwrap();
        assert_eq!(at_limit.stdout.len(), 1000);
        // `yes` never ends, so this returns only if the command is stopped.
        for endless in ["yes", "yes >&2"] {
            match shell(endless, None, 30, Some(1 << 20)) {
                Err(IoRunError::CommandError(_, message)) => {
                    assert!(
                        message.contains("over the heap limit of 1 MiB"),
                        "{message}"
                    )
                }
                other => panic!("expected an error, got {other:?}"),
            }
        }
    }

    #[test]
    fn arguments_are_kept_as_given() {
        let args: Vec<String> = ["", "a b", ""].map(str::to_string).to_vec();
        let spec = exec_spec(&[("cmd", text("c")), ("args", SpecField::List(args.clone()))]);
        match spec.unwrap() {
            ActionSpec::Exec { args: given, .. } => assert_eq!(given, args),
            other => panic!("expected exec, got {other:?}"),
        }
    }

    #[test]
    fn stdin_may_be_the_text_null() {
        for (given, expected) in [("null", Some("null")), ("", None)] {
            match exec_spec(&[("cmd", text("c")), ("stdin", text(given))]).unwrap() {
                ActionSpec::Exec { stdin, .. } => assert_eq!(stdin.as_deref(), expected),
                other => panic!("expected exec, got {other:?}"),
            }
        }
    }

    #[test]
    fn a_timeout_is_a_whole_number_of_seconds() {
        for (given, expected) in [
            ("5", Some(5)),
            ("", Some(30)),
            ("10.0", Some(10)),
            ("0", Some(0)),
            ("1.5", None),
            ("-1", None),
            ("inf", None),
            ("NaN", None),
            ("1e30", None),
            ("soon", None),
        ] {
            let spec = exec_spec(&[("cmd", text("c")), ("timeout", text(given))]);
            let timeout = spec.ok().map(|spec| match spec {
                ActionSpec::Exec { timeout_secs, .. } => timeout_secs,
                other => panic!("expected exec, got {other:?}"),
            });
            assert_eq!(timeout, expected, "timeout: {given}");
        }
    }

    #[test]
    fn a_list_is_no_command_stdin_or_timeout() {
        for field in ["cmd", "stdin", "timeout"] {
            for list in [vec![], vec!["5".to_string()]] {
                let mut fields = vec![("cmd", text("c")), ("args", SpecField::List(vec![]))];
                fields.retain(|(name, _)| *name != field);
                fields.push((field, SpecField::List(list)));
                let error = exec_spec(&fields).expect_err(field).to_string();
                assert!(error.contains("found a list"), "{field}: {error}");
            }
        }
    }
}
