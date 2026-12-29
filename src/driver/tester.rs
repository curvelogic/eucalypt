//! Running test scripts
use crate::common::pipe::{ignore_broken_pipe, is_broken_pipe};
use crate::core::analyse::testplan::{ErrorExpectation, TestPlan};
use crate::core::target::Target;
use crate::driver::error::EucalyptError;
use crate::driver::eval;
use crate::driver::options::EucalyptOptions;
use crate::driver::prepare;
use crate::driver::source::SourceLoader;
use crate::syntax::input::{Input, Locator};
use std::collections::{HashMap, HashSet};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};
use std::{fmt, fs};
use uuid::Uuid;
use webbrowser;

use super::statistics::{Statistics, Timings};

/// Main entry point for `eu test` - analyse for test plan, execute and report
///
/// Every input is tested, in the order given: a directory contributes
/// each test file in it, a file contributes itself. With no inputs the
/// current directory is tested. A file reached more than once (named
/// twice, named and also inside a directory given, or reached through a
/// symbolic link) is tested once, at its first position, unless it is
/// read in a different format each time (`yaml@x.txt json@x.txt`), when
/// each format is a test of its own. A file is tested at its canonical
/// path, so one reached through a symbolic link is tested as the file it
/// links to: imports, the result directory and the format implied by its
/// extension all follow the link's target. All plans run as one suite
/// with one report, and the exit code is non-zero if any test fails.
pub fn test(opt: &EucalyptOptions) -> Result<i32, EucalyptError> {
    let cwd = Input::from(Locator::Fs(PathBuf::from(".")));
    let inputs = if opt.explicit_inputs().is_empty() {
        vec![cwd]
    } else {
        opt.explicit_inputs().to_vec()
    };
    let run_id = Uuid::new_v4().hyphenated().to_string();

    let mut progress = Progress::default();
    let mut searched = vec![];
    // Each test file with the format to read it in and the options to
    // analyse it under, in order.
    let mut files: Vec<(PathBuf, String, EucalyptOptions)> = vec![];
    for input in inputs {
        let path = resolve_input(opt, &input)?;
        searched.push(path.display().to_string());
        if path.is_dir() {
            files.extend(directory_files(opt, &path, &mut progress)?);
        } else {
            // Analyse each file on its own, not over the merged core of
            // every input.
            let format = input.format().to_string();
            files.push((path, format, opt.clone().with_explicit_inputs(vec![input])));
        }
    }

    // Paths are canonical, so a file reached twice compares equal.
    let mut seen = HashSet::new();
    files.retain(|(path, format, _)| seen.insert((path.clone(), format.clone())));

    let mut plans = vec![];
    let mut unreadable = false;
    for (path, format, file_opts) in &files {
        match load_plan(file_opts, &run_id, path)? {
            Some(plan) => plans.push(plan.with_input_format(format)),
            None => {
                let name = path.file_name().unwrap_or_default().to_string_lossy();
                writeln!(progress, "{name}...{NOT_RUN}")?;
                unreadable = true;
            }
        }
    }

    if plans.is_empty() {
        if unreadable {
            return Ok(1);
        }
        return Err(EucalyptError::NoTestsFound(searched.join(", ")));
    }

    disambiguate_titles(&mut plans);
    let exit = run_plans(opt, plans.as_slice(), &mut progress)?;
    Ok(if unreadable { exit.max(1) } else { exit })
}

/// Give plans that would share a title (`x.eu` and `x.yaml`, both titled
/// `x`) titles of their own: the file's name, with the format it is read
/// in where that is not the one its extension implies, or, where that is
/// still shared (`a/x.eu` and `b/x.eu`), the file's path with that
/// format. A title set in the file's metadata is left alone.
fn disambiguate_titles(plans: &mut [TestPlan]) {
    let shared = |plans: &[TestPlan]| {
        let mut counts: HashMap<String, usize> = HashMap::new();
        for plan in plans {
            *counts.entry(plan.title().clone()).or_default() += 1;
        }
        plans
            .iter()
            .map(|p| p.has_default_title() && counts[p.title()] > 1)
            .collect::<Vec<_>>()
    };
    let flags = shared(plans);
    for (plan, shared) in plans.iter_mut().zip(flags) {
        if shared {
            let title = plan.qualified_file_name();
            plan.set_title(title);
        }
    }
    let flags = shared(plans);
    for (plan, shared) in plans.iter_mut().zip(flags) {
        if shared {
            let title = plan.qualified_path();
            plan.set_title(title);
        }
    }
}

/// Run error tests, each an `eu` run of a fixture checked against its
/// `.expect` sidecar, using the `eu` binary at `eu_binary`.
///
/// Error tests bypass the normal metadata analysis since the test
/// file itself may have deliberate parse errors. A fixture without an
/// `.expect` sidecar fails, as does a sidecar that neither pins the
/// primary label's location (`location:`) nor says why it does not
/// (`no-location:`).
///
/// Every input is run as its own error test, in order (the current
/// directory if there are none); the exit code is non-zero if any
/// fails. An input that cannot be run at all (a missing file, an
/// unreadable sidecar) fails too, and the inputs after it still run.
/// Called from `harness_test.rs`, which passes `CARGO_BIN_EXE_eu`.
pub fn error_test_with_binary(
    eu_binary: &Path,
    opt: &EucalyptOptions,
) -> Result<i32, EucalyptError> {
    error_test_with_binary_and_limits(eu_binary, opt, &ErrorTestLimits::default())
}

/// The bounds every error-fixture run is held to (eu-xwg1y).
///
/// A fixture that diverges would otherwise run until the machine runs
/// out of memory. Each run is killed at `deadline`, and runs under
/// `eu --heap-limit-mib heap_limit_mib`; hitting either fails the
/// fixture with a message naming the limit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ErrorTestLimits {
    /// Wall-clock time a fixture's `eu` run may take before it is killed
    pub deadline: Duration,
    /// The managed heap limit the fixture's `eu` run is given, in MiB
    pub heap_limit_mib: usize,
}

impl Default for ErrorTestLimits {
    /// 120 s and 1024 MiB. Every existing error fixture, run serially
    /// from a debug build on the source prelude, finished in under 2 s
    /// with a peak resident size under 50 MiB when these were set, so
    /// they leave wide headroom for slow and loaded CI runners while a
    /// runaway still fails in about two minutes at most.
    fn default() -> Self {
        ErrorTestLimits {
            deadline: Duration::from_secs(120),
            heap_limit_mib: 1024,
        }
    }
}

/// [`error_test_with_binary`] under explicit [`ErrorTestLimits`].
pub fn error_test_with_binary_and_limits(
    eu_binary: &Path,
    opt: &EucalyptOptions,
    limits: &ErrorTestLimits,
) -> Result<i32, EucalyptError> {
    let cwd = Input::from(Locator::Fs(PathBuf::from(".")));
    let inputs = if opt.explicit_inputs().is_empty() {
        vec![cwd]
    } else {
        opt.explicit_inputs().to_vec()
    };
    let mut exit = 0;
    for input in &inputs {
        match single_error_test(eu_binary, opt, input, limits) {
            Ok(0) => {}
            Ok(_) => exit = 1,
            Err(e) => {
                ignore_broken_pipe(writeln!(std::io::stdout(), "{input}...FAIL: {e}"))?;
                exit = 1;
            }
        }
    }
    Ok(exit)
}

/// Run one input as an error test against its `.expect` sidecar,
/// reporting PASS or FAIL on stdout.
fn single_error_test(
    eu_binary: &Path,
    opt: &EucalyptOptions,
    input: &Input,
    limits: &ErrorTestLimits,
) -> Result<i32, EucalyptError> {
    let path = resolve_input(opt, input)?;
    match error_fixture_verdict(eu_binary, opt, &path, limits)? {
        Ok(()) => {
            ignore_broken_pipe(writeln!(std::io::stdout(), "{}...PASS", path.display()))?;
            Ok(0)
        }
        Err(reason) => {
            ignore_broken_pipe(writeln!(
                std::io::stdout(),
                "{}...FAIL: {reason}",
                path.display()
            ))?;
            Ok(1)
        }
    }
}

/// Run the error fixture at `path` under `limits` and check it against
/// its `.expect` sidecar: `Ok(Ok(()))` is a pass, `Ok(Err(reason))` a
/// failure, and `Err` a fixture that could not be run at all.
pub fn error_fixture_verdict(
    eu_binary: &Path,
    opt: &EucalyptOptions,
    path: &Path,
    limits: &ErrorTestLimits,
) -> Result<Result<(), String>, EucalyptError> {
    let expectation = match ErrorExpectation::load(path) {
        Ok(Some(exp)) => exp,
        Ok(None) => {
            // An error fixture without a sidecar used to pass here without
            // running at all, so its test could never fail (eu-oxtcq M4).
            return Ok(Err("no .expect sidecar, so nothing is asserted".to_string()));
        }
        Err(e) => {
            return Err(EucalyptError::FileCouldNotBeRead(
                "failed to load .expect sidecar".to_string(),
                Some(e.to_string()),
            ));
        }
    };

    // Build command: eu run --heap-limit-mib <n> -L <lib> <file>
    let mut cmd = std::process::Command::new(eu_binary);
    cmd.arg("run");
    cmd.arg("--heap-limit-mib")
        .arg(limits.heap_limit_mib.to_string());
    for lib_dir in opt.lib_path() {
        cmd.arg("-L").arg(lib_dir);
    }
    if opt.allow_io() {
        cmd.arg("--allow-io");
    }
    cmd.arg(path);
    if let Some(target) = opt.target() {
        cmd.arg("-t").arg(target);
    }
    if let Some(format) = opt.export_type() {
        cmd.arg("-x").arg(format);
    }

    let run = run_bounded(cmd, limits.deadline).map_err(|e| {
        EucalyptError::FileCouldNotBeRead(
            format!("failed to execute {}: {e}", eu_binary.display()),
            Some(e.to_string()),
        )
    })?;

    let fixture = path
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    let verdict = match run {
        BoundedRun::TimedOut { stderr } => Err(format!(
            "runaway fixture {fixture}: did not finish within the error-fixture \
             deadline of {} s, so it was killed{}",
            limits.deadline.as_secs_f64(),
            stderr_tail(&stderr)
        )),
        BoundedRun::Killed { status, stderr } => Err(format!(
            "fixture {fixture}: eu did not exit but was killed ({status}){}",
            stderr_tail(&stderr)
        )),
        BoundedRun::Exited { code, stderr } => {
            if hit_heap_limit_unexpectedly(&expectation, &stderr) {
                Err(format!(
                    "runaway fixture {fixture}: exceeded the error-fixture heap \
                     limit of {} MiB (eu --heap-limit-mib {})",
                    limits.heap_limit_mib, limits.heap_limit_mib
                ))
            } else {
                expectation
                    .validate(code, &stderr)
                    .and_then(|()| expectation.validate_location(&fixture, &stderr))
            }
        }
    };
    Ok(verdict)
}

/// The text `eu` reports when a run outgrows `--heap-limit-mib`
/// (`ExecutionError::HeapLimitExceeded`).
const HEAP_LIMIT_EXCEEDED: &str = "heap limit exceeded";

/// How many of the last stderr lines a deadline failure quotes, to show
/// where the runaway was when it was killed.
const STDERR_TAIL_LINES: usize = 10;

/// `text` with ANSI colour codes removed.
fn strip_ansi(text: &str) -> std::borrow::Cow<'_, str> {
    static ANSI: std::sync::OnceLock<regex::Regex> = std::sync::OnceLock::new();
    ANSI.get_or_init(|| regex::Regex::new("\x1b\\[[0-9;]*m").expect("valid ANSI regex"))
        .replace_all(text, "")
}

/// Whether the run hit the heap limit without the sidecar expecting it.
///
/// A runaway that hits the limit exits 1, which could satisfy a sidecar
/// on its own, so hitting the limit fails the fixture unless the
/// sidecar's own `stderr:` regex matches the heap-limit line `eu`
/// printed: then the heap-limit error is the one the fixture tests. A
/// sidecar regex that does not compile is left to
/// [`ErrorExpectation::validate`], which reports it as such.
fn hit_heap_limit_unexpectedly(expectation: &ErrorExpectation, stderr: &str) -> bool {
    let plain = strip_ansi(stderr);
    let Some(line) = plain.lines().find(|l| l.contains(HEAP_LIMIT_EXCEEDED)) else {
        return false;
    };
    match expectation.stderr_pattern().map(regex::Regex::new) {
        None => true,
        Some(Ok(re)) => !re.is_match(line),
        Some(Err(_)) => false,
    }
}

/// The last few non-blank lines of `stderr`, as a suffix for a failure
/// message, or nothing when there are none.
fn stderr_tail(stderr: &str) -> String {
    let plain = strip_ansi(stderr);
    let lines: Vec<&str> = plain.lines().filter(|l| !l.trim().is_empty()).collect();
    if lines.is_empty() {
        return String::new();
    }
    let tail = &lines[lines.len().saturating_sub(STDERR_TAIL_LINES)..];
    format!("; its last stderr:\n{}", tail.join("\n"))
}

/// How long stderr may still be collected after the child has exited or
/// been killed: output written just before exit is kept, while a
/// grandchild that inherited the pipe and outlives the child costs at
/// most this much.
const STDERR_GRACE: Duration = Duration::from_secs(2);

/// The most stderr kept from one fixture run; the rest is drained and
/// dropped, so a fixture that floods stderr cannot exhaust memory here.
const STDERR_CAP: usize = 16 * 1024 * 1024;

/// How an error-fixture run ended.
enum BoundedRun {
    /// The child exited with this code and wrote this to stderr
    Exited { code: i32, stderr: String },
    /// A signal ended the child (a crash, say), so it has no exit code: it
    /// reported no error, whatever the sidecar expects
    Killed {
        status: std::process::ExitStatus,
        stderr: String,
    },
    /// The child was still running at the deadline and was killed,
    /// having written this to stderr by then
    TimedOut { stderr: String },
}

/// Run `cmd` with stdout discarded and stderr captured, killing it if it
/// has not exited by `deadline`.
///
/// Only the `eu` child is killed. A process it started through
/// `io.shell` or `io.exec` (fixtures run with `--allow-io`) is not, and
/// may keep the stderr pipe open; the run still ends at the deadline,
/// since stderr is only read until then (or [`STDERR_GRACE`] after the
/// child exits), and such a process lasts only as long as the command
/// the fixture gave it. Killing the whole process group would need
/// platform-specific unsafe code, which a bounded run does not require.
fn run_bounded(mut cmd: std::process::Command, deadline: Duration) -> std::io::Result<BoundedRun> {
    use std::io::Read;
    use std::process::Stdio;
    use std::sync::mpsc;

    let start = Instant::now();
    let mut child = cmd
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()?;

    let (tx, rx) = mpsc::channel::<Vec<u8>>();
    if let Some(mut pipe) = child.stderr.take() {
        std::thread::spawn(move || {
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
        });
    }

    let mut stderr = Vec::new();
    let keep = |chunk: Vec<u8>, stderr: &mut Vec<u8>| {
        let room = STDERR_CAP.saturating_sub(stderr.len());
        stderr.extend_from_slice(&chunk[..chunk.len().min(room)]);
    };

    // Drain stderr while waiting, so a chatty child cannot block on a
    // full pipe, and check for exit between chunks.
    let status = loop {
        if let Some(status) = child.try_wait()? {
            break Some(status);
        }
        let left = deadline.saturating_sub(start.elapsed());
        if left.is_zero() {
            let _ = child.kill();
            let _ = child.wait();
            break None;
        }
        match rx.recv_timeout(left.min(Duration::from_millis(50))) {
            Ok(chunk) => keep(chunk, &mut stderr),
            Err(mpsc::RecvTimeoutError::Timeout) => {}
            // stderr closed: the child is exiting, so wait on it, but
            // only as long as the deadline allows.
            Err(mpsc::RecvTimeoutError::Disconnected) => {
                std::thread::sleep(Duration::from_millis(5));
            }
        }
    };

    // Whether the child exited or was killed, collect what it wrote up
    // to EOF, or for at most the grace period.
    let until = Instant::now() + STDERR_GRACE;
    loop {
        let left = until.saturating_duration_since(Instant::now());
        match rx.recv_timeout(left) {
            Ok(chunk) => keep(chunk, &mut stderr),
            Err(_) => break,
        }
    }
    let stderr = String::from_utf8_lossy(&stderr).into_owned();

    Ok(match status {
        Some(status) => match status.code() {
            Some(code) => BoundedRun::Exited { code, stderr },
            None => BoundedRun::Killed { status, stderr },
        },
        None => BoundedRun::TimedOut { stderr },
    })
}

/// `eu test`'s progress lines on stdout, which outlive a closed pipe.
///
/// When the reader of our output has gone (`eu test … | head`), the
/// remaining progress lines have nowhere to go, but the suite must still
/// run to completion and the exit code must still report its true verdict:
/// a failing suite exits non-zero whether or not anyone is reading. So a
/// broken pipe is dropped here rather than propagated, and remembered, so
/// that nothing further is written and `--open-browser` does not open a
/// report for a reader that has gone. Any other write failure (a full
/// disk) is still an error.
#[derive(Default)]
pub struct Progress {
    closed: bool,
}

impl Progress {
    /// Write to stdout unless its reader has gone; `write!` and
    /// `writeln!` call this.
    pub fn write_fmt(&mut self, args: fmt::Arguments<'_>) -> std::io::Result<()> {
        if self.closed {
            return Ok(());
        }
        match std::io::stdout().write_fmt(args) {
            Err(e) if is_broken_pipe(&e) => {
                self.closed = true;
                Ok(())
            }
            other => other,
        }
    }

    /// Whether stdout's reader has gone.
    pub fn closed(&self) -> bool {
        self.closed
    }
}

/// Resolve an input to a path, to determine whether it is a single
/// test file or a directory suite.
///
/// The path is looked up in each library directory in turn and the
/// first that holds it wins; a directory that does not hold it is
/// skipped.
pub fn resolve_input(opt: &EucalyptOptions, input: &Input) -> Result<PathBuf, EucalyptError> {
    if let Locator::Fs(path) = input.locator() {
        for libdir in opt.lib_path() {
            if let Ok(filename) = libdir.join(path).canonicalize() {
                return Ok(filename);
            }
        }
        Err(EucalyptError::FileCouldNotBeRead(
            path.to_string_lossy().to_string(),
            None,
        ))
    } else {
        Err(EucalyptError::FileCouldNotBeRead(format!("{input}"), None))
    }
}

/// The verdict on a file with a mistake that stops it from being run.
const NOT_RUN: &str = "FAIL (not run: it has an error)";

/// Load the test subject file to analyse and extract a test plan
///
/// `None` if there is a mistake in the file, which is then reported: the other
/// files of the suite can still be tested.
fn load_plan(
    opt: &EucalyptOptions,
    run_id: &str,
    filename: &Path,
) -> Result<Option<TestPlan>, EucalyptError> {
    let mut timings = Timings::default();

    let mut analysis_lib_path = opt.lib_path().to_vec();
    analysis_lib_path.push(
        filename
            .parent()
            .expect("test file should have a parent directory")
            .to_path_buf(),
    );

    let mut loader = SourceLoader::new(analysis_lib_path);

    // desugar to parse out targets and docstrings
    match prepare::prepare(opt, &mut loader, &mut timings) {
        Err(e @ EucalyptError::Core(_)) => {
            let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
            loader.diagnose_to_stderr(&diag);
            return Ok(None);
        }
        other => other?,
    };

    // analyse into test plan
    let test_plan = TestPlan::analyse(run_id, filename, loader.core())?;
    Ok(Some(test_plan))
}

/// Run the specified plans and generate report
///
/// Progress goes to `stdout` rather than through `print!`, which panics
/// on a closed pipe (`eu test … | head`).
pub fn run_plans(
    opt: &EucalyptOptions,
    tests: &[TestPlan],
    stdout: &mut Progress,
) -> Result<i32, EucalyptError> {
    let tester = InProcessTester {};
    let mut exit: i32 = 0;

    // What is run, and so what the report covers.
    let mut ran: Vec<TestPlan> = vec![];

    for test in tests {
        let mut lib_path = opt.lib_path().to_vec();
        lib_path.push(test.test_directory().to_path_buf());

        let input = Input::new(
            Locator::Fs(test.file().to_path_buf()),
            None,
            test.input_format(),
        );
        // `-o` names the report, not the output of the test runs.
        let test_opts = opt
            .clone()
            .with_explicit_inputs(vec![input.clone()])
            .with_lib_path(lib_path.clone())
            .without_output();

        // Skip tests that require --allow-io when it has not been granted.
        // Failing here would incorrectly penalise CI environments that do
        // not enable shell execution by default.
        if test.requires_io() && !opt.allow_io() {
            if parses(&input, &lib_path)? {
                writeln!(stdout, "{}...SKIP (requires --allow-io)", test.title())?;
            } else {
                writeln!(stdout, "{}...{NOT_RUN}", test.title())?;
                exit = 1;
            }
            continue;
        }
        let test = &if opt.allow_io() {
            test.clone()
        } else {
            let (test, skipped) = test.clone().without_io_targets();
            if !skipped.is_empty() && !parses(&input, &lib_path)? {
                writeln!(stdout, "{}...{NOT_RUN}", test.title())?;
                exit = 1;
                continue;
            }
            for target in &skipped {
                writeln!(
                    stdout,
                    "{} (target `{}`)...SKIP (requires --allow-io)",
                    test.title(),
                    target.name()
                )?;
            }
            test
        };
        // A target whose checks never run fails in the report too, so the file
        // is in it even if every target that would run is skipped.
        if !test.targets().is_empty() || !test.unrun_checked_targets().is_empty() {
            test.prepare_directory()?;

            write!(stdout, "{}...", test.title())?;

            let mut execution_opts = test_opts.clone();
            if !test.is_error_test() {
                execution_opts = execution_opts.with_test_mode();
            }
            let result = tester
                .run(test, &execution_opts)
                .and_then(|()| tester.validate(test));
            match result {
                // A mistake in one file, already shown, does not stop the others.
                Err(EucalyptError::Core(_) | EucalyptError::Parser(_)) => {
                    writeln!(stdout, "{NOT_RUN}")?;
                    exit = 1;
                    continue;
                }
                other => other?,
            }
            ran.push(test.clone());
            let summary = tester.summary(test)?.to_string();
            write!(stdout, "{summary}")?;

            if !summary.starts_with("PASS") {
                exit = 1;
            }
        }

        // A target whose checks never run would pass silently: fail it.
        for target in test.unrun_checked_targets() {
            writeln!(
                stdout,
                "{}...FAIL (target `{}` has checks but never runs: name it `test-…` or give it `verify`)",
                test.title(),
                target.name()
            )?;
            exit = 1;
        }
    }

    if ran.is_empty() && !tests.is_empty() {
        if exit == 0 {
            writeln!(stdout, "Every test was skipped, so there is no report")?;
        }
        return Ok(exit);
    }

    let report = tester.report(&ran, opt.output().map(PathBuf::as_path))?;
    // A relative `-o` is reported as the absolute path it names.
    let report = std::path::absolute(&report).unwrap_or(report);
    writeln!(stdout, "Report generated at {}", report.to_string_lossy())?;

    if opt.open_browser() && !stdout.closed() {
        let _ = report.to_str().and_then(|s| webbrowser::open(s).ok());
    }

    Ok(exit)
}

/// Whether `input`, and every file it imports, parses. A run finds that for
/// itself, but the plan is made without what is wrong, so a test that is
/// skipped must look. What is wrong was shown when the plan was made.
fn parses(input: &Input, lib_path: &[PathBuf]) -> Result<bool, EucalyptError> {
    let mut loader = SourceLoader::new(lib_path.to_vec());
    loader.load(input)?;
    Ok(loader.drain_parse_errors().is_empty())
}

/// Discover all test files in a directory, in name order, each with the
/// options to analyse it under
fn directory_files(
    opt: &EucalyptOptions,
    dir: &Path,
    progress: &mut Progress,
) -> Result<Vec<(PathBuf, String, EucalyptOptions)>, EucalyptError> {
    writeln!(progress, "Gathering tests in {}", dir.display())?;
    let mut tests: Vec<_> = fs::read_dir(dir)?
        .filter_map(Result::ok)
        .filter(|f| {
            matches!(
                f.path().extension().and_then(|s| s.to_str()),
                Some("eu") | Some("yaml") | Some("json") | Some("toml") | Some("edn")
            )
        })
        // Canonical, as an input named on the command line is, so a file
        // reached through a symbolic link is recognised as the same file.
        .map(|f| fs::canonicalize(f.path()).unwrap_or_else(|_| f.path()))
        .collect();

    tests.sort();

    Ok(tests
        .into_iter()
        .map(|t| {
            let input = Input::from(Locator::from(t.as_path()));
            let format = input.format().to_string();
            let file_opts = opt.clone().with_explicit_inputs(vec![input]).build();
            (t, format, file_opts)
        })
        .collect())
}

/// A test result
#[derive(Debug)]
pub struct TestResult<'t> {
    /// Target used
    pub target: &'t Target,
    /// Format used
    pub format: String,
    /// Exit code (zero success - None incomplete)
    pub exit_code: Option<u8>,
    /// Captured stdout
    pub stdout: String,
    /// Captured stderr
    pub stderr: String,
    /// Execution statistics
    pub statistics: Statistics,
}

impl fmt::Display for TestResult<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "Target: {}", self.target.name())?;
        writeln!(f, "Format: {}", self.format)?;
        writeln!(
            f,
            "Exit: {}",
            match self.exit_code {
                Some(n) => format!("{n}"),
                None => "incomplete".to_string(),
            }
        )?;
        writeln!(f, "--STDOUT--\n{}", self.stdout)?;
        writeln!(f, "--STDERR--\n{}", self.stderr)
    }
}

/// A tester runs all the planned tests, gathers output and reports
pub trait Tester {
    /// Run all the tests in the plan and create an evidence.yaml output
    fn run(&self, plan: &TestPlan, opt: &EucalyptOptions) -> Result<(), EucalyptError>;

    /// Process the evidence to create a result.yaml output
    fn validate(&self, plan: &TestPlan) -> Result<(), EucalyptError>;

    /// Read the result summary (PASS/FAIL) from the result.yaml output
    fn summary(&self, plan: &TestPlan) -> Result<String, EucalyptError>;

    /// Aggregate result.yamls and generate output report, at `output`
    /// if given
    fn report(&self, plan: &[TestPlan], output: Option<&Path>) -> Result<PathBuf, EucalyptError>;
}

pub struct InProcessTester {}

/// Quote a string for embedding in eu source code.
///
/// Escapes double quotes and curly braces (which would otherwise
/// trigger string interpolation).
fn quote<T: AsRef<str>>(text: T) -> String {
    let escaped = text
        .as_ref()
        .replace('{', "{{")
        .replace('}', "}}")
        .replace('\"', "\\\"");
    format!("\"{escaped}\"")
}

/// Convert stats to a core expression for output
fn stats_to_eu(stats: &Statistics) -> String {
    format!(
        "{{ ticks: {} allocs: {} max-stack: {} }}",
        stats.ticks(),
        stats.allocs(),
        stats.max_stack()
    )
}

impl InProcessTester {
    /// Takes plan and test output and creates an evidence.yaml
    ///
    /// The evidence does not as yet constitute a pass or a fail as
    /// assertions might have been specified which validate the
    /// outputs recorded in evidence.yaml - e.g. the stderr or stdout.
    fn create_evidence_yaml(
        &self,
        plan: &TestPlan,
        results: Vec<TestResult<'_>>,
    ) -> Result<(), EucalyptError> {
        let mut inputs = vec![];
        let mut evidence_script = Vec::new();

        writeln!(&mut evidence_script, "title: {}", quote(plan.title()))?;
        writeln!(
            &mut evidence_script,
            "filename: {}",
            quote(plan.file().to_string_lossy())
        )?;
        writeln!(&mut evidence_script, "tests: {{")?;
        for result in results {
            let target_name = if result.target.name().is_empty() {
                "default"
            } else {
                result.target.name()
            };

            let format = result.format;
            // The tests output parsed as the output format end
            // embedded for testing expectations against
            let output = Input::new(
                Locator::Literal(result.stdout.clone()),
                Some(format!("{}-{}-result", target_name, format)),
                format.clone(),
            );
            // Literal stdout
            let stdout = Input::new(
                Locator::Literal(result.stdout.clone()),
                Some(format!("{}-{}-stdout-text", target_name, format)),
                "text",
            );
            // Literal stderr
            let stderr = Input::new(
                Locator::Literal(result.stderr),
                Some(format!("{}-{}-stderr-text", target_name, format)),
                "text",
            );

            let mut expectations: Vec<String> = result
                .target
                .validations()
                .iter()
                .map(|v| format!("{{ name: \"{v}\" function-key: \"{v}\" }}"))
                .collect();

            if expectations.is_empty() {
                if result.target.is_benchmark() {
                    // Bench targets without explicit validations are
                    // report-only: use an expectation that always passes
                    // so they don't affect the overall pass/fail summary.
                    expectations
                        .push("{ name: \"bench\" function-key: \"bench-expectation\"}".to_string());
                } else {
                    expectations.push(
                        "{ name: \"default\" function-key: \"default-expectation\"}".to_string(),
                    );
                }
            }

            let benchmark_field = if result.target.is_benchmark() {
                "\n    benchmark: true"
            } else {
                ""
            };

            let test_template = format!(
                r#"
  '{}-{}': {{
    exit: {}
    stdout: '{}'
    stderr: '{}'
    result: {}
    expectations: [{}]
    stats: {}{benchmark_field}
  }}"#,
                target_name,
                format,
                result.exit_code.unwrap_or(1),
                stdout.name().as_ref().expect("stdout temp file has a name"),
                stderr.name().as_ref().expect("stderr temp file has a name"),
                if result.exit_code.is_some() {
                    format!(
                        "'{}'",
                        output.name().as_ref().expect("output temp file has a name")
                    )
                } else {
                    "{ RESULT: :FAIL }".to_string()
                },
                expectations.join(","),
                stats_to_eu(&result.statistics)
            );

            // Gather all the outputs together
            inputs.push(stdout);
            inputs.push(stderr);
            if result.exit_code.is_some() {
                inputs.push(output);
            }

            writeln!(&mut evidence_script, "{test_template}")?;
        }
        // A target whose checks never run fails the file: record it as a
        // failed test, so the HTML report and the summary say so too.
        for target in plan.unrun_checked_targets() {
            let name = target.name();
            let message = Input::new(
                Locator::Literal(format!(
                    "target `{name}` has checks but never runs: name it `test-…` or give it `verify`"
                )),
                Some(format!("{name}-unrun-message-text")),
                "text",
            );
            writeln!(
                &mut evidence_script,
                r#"
  '{name}-unrun': {{
    exit: 1
    stdout: []
    stderr: '{}'
    result: {{ RESULT: :FAIL }}
    expectations: [{{ name: "default" function-key: "default-expectation"}}]
    stats: {}
  }}"#,
                message.name().as_ref().expect("message has a name"),
                stats_to_eu(&Statistics::default())
            )?;
            inputs.push(message);
        }
        writeln!(&mut evidence_script, "}}\n")?;

        let evidence_script_text = std::str::from_utf8(&evidence_script)
            .expect("evidence script should be valid UTF-8")
            .to_string();
        let evidence_input = Input::new(Locator::Literal(evidence_script_text), None, "eu");
        inputs.push(evidence_input);

        let evidence_file = plan.evidence_file_name();
        let evidence_opts = EucalyptOptions::default()
            .with_explicit_inputs(inputs)
            .with_output(evidence_file)
            .build();
        let mut loader = SourceLoader::new(vec![]);
        prepare::prepare(&evidence_opts, &mut loader, &mut Timings::default())?;
        eval::run(&evidence_opts, loader)?;

        Ok(())
    }
}

impl InProcessTester {
    /// The path on which the test subject finds its imports.
    fn lib_path(plan: &TestPlan) -> Vec<PathBuf> {
        vec![plan
            .file()
            .parent()
            .expect("test plan file should have a parent directory")
            .to_path_buf()]
    }

    /// What `lib/test.eu` needs to judge the evidence: the evidence itself,
    /// the test subject, which may define validators, the names of the tests
    /// that `tests_that_check_exit` finds, and the library.
    ///
    /// Error tests are handled separately (`validate_error_test`), so a
    /// subject that does not load is a test failure.
    fn verification_inputs(plan: &TestPlan, exit_checked: &[String]) -> Vec<Input> {
        vec![
            Input::new(
                Locator::Fs(plan.evidence_file_name()),
                Some("evidence".to_string()),
                "yaml",
            ),
            Input::new(
                Locator::Fs(plan.file().to_path_buf()),
                Some("subject".to_string()),
                plan.input_format(),
            ),
            Input::new(
                Locator::Literal(serde_json::json!(exit_checked).to_string()),
                Some("exit-checked".to_string()),
                "json",
            ),
            Input::from(Locator::Resource("test".to_string())),
        ]
    }

    /// Evaluate `opts` and return what is written to stdout.
    fn evaluate(opts: &EucalyptOptions, lib_path: Vec<PathBuf>) -> Result<String, EucalyptError> {
        let mut loader = SourceLoader::new(lib_path);
        prepare::prepare(opts, &mut loader, &mut Timings::default())?;

        let mut outbuf = Vec::new();
        let mut errbuf = Vec::new();
        {
            let mut executor = eval::Executor::from(loader);
            executor.capture_output(Box::new(&mut outbuf), Box::new(&mut errbuf));
            executor
                .execute(opts, &mut Statistics::default(), "text".to_string())
                .map_err(|e| EucalyptError::Execution(Box::new(e)))?;
        }
        Ok(String::from_utf8(outbuf).expect("validation output should be valid UTF-8"))
    }

    /// The tests that stopped with an error and have a validator that reads
    /// `exit`, and so accounts for it.
    ///
    /// Each is found by judging the test's evidence with an `exit` that is
    /// an error to read. The rest of the evidence is as the run left it, so
    /// the validators do what they do when the test is judged, up to there.
    fn tests_that_check_exit(&self, plan: &TestPlan) -> Result<Vec<String>, EucalyptError> {
        let evaluate = |expression: String| {
            let opts = EucalyptOptions::default()
                .with_explicit_inputs(Self::verification_inputs(plan, &[]))
                .with_lib_path(Self::lib_path(plan))
                .with_export_type("text".to_string())
                .with_evaluand(expression)
                .build();
            Self::evaluate(&opts, Self::lib_path(plan))
        };

        // Nearly every test completes: don't evaluate anything for those.
        let evidence = fs::read_to_string(plan.evidence_file_name())?;
        let stopped = |line: &str| {
            line.trim()
                .strip_prefix("exit: ")
                .is_some_and(|code| code != "0")
        };
        if !evidence.lines().any(stopped) {
            return Ok(vec![]);
        }

        let stopped = evaluate("verification.stopped-tests".to_string())?;
        let mut names = vec![];
        for test in stopped.lines() {
            match evaluate(format!("verification.passes-unread-exit?({})", quote(test))) {
                Ok(_) => {}
                Err(EucalyptError::Execution(_)) => names.push(test.to_string()),
                Err(e) => return Err(e),
            }
        }
        Ok(names)
    }

    /// Validate an error test by checking exit code and stderr against
    /// the `.expect` sidecar expectations.
    ///
    /// Reads the evidence.yaml to extract actual exit code and stderr,
    /// then writes a result YAML with overall PASS/FAIL.
    fn validate_error_test(&self, plan: &TestPlan) -> Result<(), EucalyptError> {
        let expectation = plan
            .error_expectation()
            .expect("validate_error_test called on non-error test");

        // Read the evidence YAML to get actual exit code and stderr
        let evidence_text = fs::read_to_string(plan.evidence_file_name())?;
        let (actual_exit, actual_stderr) = Self::extract_error_evidence(&evidence_text);

        let (overall, reason) = match expectation.validate(actual_exit, &actual_stderr) {
            Ok(()) => ("PASS".to_string(), String::new()),
            Err(reason) => ("FAIL".to_string(), reason),
        };

        // Write a result YAML compatible with the summary reader and
        // report generator. The report generator (lib/test.eu) expects
        // each test entry to have stdout, stderr, validation, and stats
        // keys.
        let escaped_reason = reason
            .replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n");
        let escaped_stderr = actual_stderr
            .replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n");
        let result_yaml = format!(
            r#"overall: {overall}
title: {title}
tests:
  error-test:
    exit: {actual_exit}
    stdout: []
    stderr:
      - "{escaped_stderr}"
    stats:
      ticks: 0
      allocs: 0
      max-stack: 0
    validation:
      - name: error-expectation
        result: {overall}
        reason: "{escaped_reason}"
"#,
            title = plan.title(),
        );
        fs::write(plan.result_file_name(), result_yaml)?;

        Ok(())
    }

    /// Print benchmark stats to stderr for a benchmark target.
    fn report_bench_stats(target_name: &str, format: &str, stats: &Statistics) {
        eprintln!("\nBENCH {target_name} ({format})");
        eprintln!("  ticks:     {:>10}", stats.ticks());
        eprintln!("  allocs:    {:>10}", stats.allocs());
        eprintln!("  max-stack: {:>10}", stats.max_stack());
    }

    /// Extract exit code and stderr from evidence YAML text.
    ///
    /// The evidence format has a `tests` block with entries like:
    /// ```yaml
    /// tests:
    ///   default-yaml:
    ///     exit: 1
    ///     stderr: ...
    /// ```
    /// We extract the first test entry's exit and stderr values.
    fn extract_error_evidence(evidence_text: &str) -> (i32, String) {
        let mut exit_code = 1i32;
        let mut stderr_lines = Vec::new();
        let mut in_stderr = false;

        for line in evidence_text.lines() {
            let trimmed = line.trim();

            // Look for "exit: N" lines
            if let Some(val) = trimmed.strip_prefix("exit:") {
                if let Ok(code) = val.trim().parse::<i32>() {
                    exit_code = code;
                }
            }

            // stderr in evidence.yaml is stored as a list of strings
            if trimmed == "stderr:" {
                in_stderr = true;
                continue;
            }

            if in_stderr {
                if let Some(item) = trimmed.strip_prefix("- ") {
                    // Strip surrounding double quotes and unescape YAML
                    // double-quoted string escape sequences so that the
                    // extracted text matches the original stderr content.
                    let item = if let Some(inner) =
                        item.strip_prefix('"').and_then(|v| v.strip_suffix('"'))
                    {
                        Self::unescape_yaml_dq_string(inner)
                    } else if let Some(inner) =
                        item.strip_prefix('\'').and_then(|v| v.strip_suffix('\''))
                    {
                        inner.to_string()
                    } else {
                        item.to_string()
                    };
                    stderr_lines.push(item);
                } else if !trimmed.starts_with('-') {
                    in_stderr = false;
                }
            }
        }

        (exit_code, stderr_lines.join("\n"))
    }

    /// Unescape YAML double-quoted string escape sequences.
    ///
    /// Handles the common sequences produced by the eucalypt YAML exporter:
    /// `\\` → `\`, `\"` → `"`, `\n` → newline, `\t` → tab,
    /// `\uXXXX` → UTF-8 character.
    fn unescape_yaml_dq_string(s: &str) -> String {
        let mut result = String::with_capacity(s.len());
        let mut chars = s.chars().peekable();
        while let Some(ch) = chars.next() {
            if ch != '\\' {
                result.push(ch);
                continue;
            }
            match chars.next() {
                Some('"') => result.push('"'),
                Some('\\') => result.push('\\'),
                Some('n') => result.push('\n'),
                Some('r') => result.push('\r'),
                Some('t') => result.push('\t'),
                Some('u') => {
                    // \uXXXX — collect 4 hex digits
                    let hex: String = (0..4).filter_map(|_| chars.next()).collect();
                    if let Ok(code_point) = u32::from_str_radix(&hex, 16) {
                        if let Some(c) = char::from_u32(code_point) {
                            result.push(c);
                        } else {
                            result.push_str("\\u");
                            result.push_str(&hex);
                        }
                    } else {
                        result.push_str("\\u");
                        result.push_str(&hex);
                    }
                }
                Some(other) => {
                    result.push('\\');
                    result.push(other);
                }
                None => result.push('\\'),
            }
        }
        result
    }
}

impl Tester for InProcessTester {
    /// Invoke the engine for each target / format / invocation and
    /// capture outputs in evidence.yaml
    fn run(&self, plan: &TestPlan, opt: &EucalyptOptions) -> Result<(), EucalyptError> {
        let mut results = vec![];
        // The eval-path type check covers the whole file, so it runs once
        // per plan, not once per target and format: its rendered warnings
        // and findings are kept here and given to every run. `Err` records
        // a `--strict` failure, with the warnings that caused it.
        type PlanCheck = Result<(Vec<u8>, crate::driver::warning_link::TypeWarningLinks), Vec<u8>>;
        let mut plan_check: Option<PlanCheck> = None;

        for (t, fs) in plan.targets() {
            for f in fs {
                let test_opts = opt
                    .clone()
                    .for_test(t.name().to_string(), f.to_string())
                    .build();

                let mut loader = SourceLoader::new(test_opts.lib_path().to_vec());

                // Load the prelude blob so the test runner exercises the
                // same code path as the default `eu` binary.  Without this,
                // blob-specific bugs (e.g. missing monad specs) are invisible
                // to the test suite.  EU_SOURCE_PRELUDE=1 still bypasses
                // the blob (see maybe_load_prelude_blob).
                if let Some(blob) = eval::maybe_load_prelude_blob(&test_opts) {
                    loader.set_prelude_blob(blob)?;
                }

                let mut statistics = Statistics::default();

                // For error tests, catch preparation failures gracefully
                // since the error itself is what we're testing
                let prep_result =
                    prepare::prepare(&test_opts, &mut loader, statistics.timings_mut());

                if let Err(e) = prep_result {
                    if plan.is_error_test() {
                        // Use None for exit_code so that create_evidence_yaml does
                        // not attempt to parse the empty stdout as YAML output.
                        // extract_error_evidence uses unwrap_or(1) so the exit
                        // code recorded in the evidence is still 1.
                        results.push(TestResult {
                            target: t,
                            format: f.to_string(),
                            exit_code: None,
                            stdout: String::new(),
                            stderr: format!("{e}"),
                            statistics,
                        });
                        continue;
                    }
                    // Show where the mistake is while the source map is here.
                    // The parse errors were shown when the plan was made.
                    if matches!(e, EucalyptError::Core(_)) {
                        let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
                        loader.diagnose_to_stderr(&diag);
                    }
                    return Err(e);
                }

                // Type-check exactly as `eu` does before evaluating (the
                // same shared dispatch, blob-core or source checker), with
                // the warnings going to this target's captured stderr and
                // the argument-level findings to the executor. Without this
                // the in-process harness never ran the eval-path checker at
                // all (eu-8ke8a).
                let check = plan_check.get_or_insert_with(|| {
                    let mut rendered = Vec::new();
                    match crate::driver::check::eval_path_type_check(
                        &test_opts,
                        &loader,
                        &mut codespan_reporting::term::termcolor::NoColor::new(&mut rendered),
                    ) {
                        crate::driver::check::EvalPathCheck::Proceed(findings) => {
                            Ok((rendered, findings))
                        }
                        crate::driver::check::EvalPathCheck::StrictFailure => Err(rendered),
                    }
                });
                let (rendered, findings) = match check {
                    Ok(passed) => passed,
                    Err(warnings) => {
                        results.push(TestResult {
                            target: t,
                            format: f.to_string(),
                            exit_code: None,
                            stdout: String::new(),
                            stderr: String::from_utf8_lossy(warnings).into_owned(),
                            statistics,
                        });
                        continue;
                    }
                };
                let mut errbuf = rendered.clone();
                let type_findings = findings.clone();

                // Resolve type aliases inside TypeData primitives using
                // the pre-pruning aliases collected during prepare().
                {
                    let resolved = loader.resolved_typedata();
                    if !resolved.is_empty() {
                        let core_expr = loader.core().expr.clone();
                        match crate::core::typecheck::resolve_typedata::resolve_typedata_aliases(
                            &core_expr, resolved,
                        ) {
                            Ok(resolved) => loader.set_core_expr(resolved),
                            Err(e) if plan.is_error_test() => {
                                results.push(TestResult {
                                    target: t,
                                    format: f.to_string(),
                                    exit_code: None,
                                    stdout: String::new(),
                                    stderr: format!("{e}"),
                                    statistics,
                                });
                                continue;
                            }
                            Err(e) => return Err(e.into()),
                        }
                    }
                }

                let mut outbuf = Vec::new();

                let exit_code = {
                    let out = Box::new(&mut outbuf);
                    let err = Box::new(&mut errbuf);
                    let blob = loader.take_prelude_blob();
                    let mut executor = eval::Executor::from(loader);
                    executor.set_prelude_blob(blob);
                    executor.set_type_findings(type_findings);
                    executor.capture_output(out, err);
                    executor.execute(&test_opts, &mut statistics, f.clone())
                };

                let result = TestResult {
                    target: t,
                    format: f.to_string(),
                    exit_code: exit_code.unwrap_or(None),
                    stdout: std::str::from_utf8(outbuf.as_slice())
                        .expect("stdout should be valid UTF-8")
                        .to_string(),
                    stderr: std::str::from_utf8(errbuf.as_slice())
                        .expect("stderr should be valid UTF-8")
                        .to_string(),
                    statistics,
                };

                if t.is_benchmark() {
                    Self::report_bench_stats(t.name(), f, &result.statistics);
                }

                results.push(result);
            }
        }

        self.create_evidence_yaml(plan, results)
    }

    /// Validates the evidence.yaml which was written during the run stage
    /// and writes the results file.
    fn validate(&self, plan: &TestPlan) -> Result<(), EucalyptError> {
        if plan.is_error_test() {
            return self.validate_error_test(plan);
        }

        let inputs = Self::verification_inputs(plan, &self.tests_that_check_exit(plan)?);
        let lib_path = Self::lib_path(plan);
        let validate_opts = EucalyptOptions::default()
            .with_explicit_inputs(inputs)
            .with_lib_path(lib_path.clone())
            .with_export_type("yaml".to_string())
            .with_target(Some("verify".to_string()))
            .with_output(plan.result_file_name())
            .build();
        let mut check_loader = SourceLoader::new(lib_path);

        prepare::prepare(&validate_opts, &mut check_loader, &mut Timings::default())?;
        eval::run(&validate_opts, check_loader)?;
        Ok(())
    }

    /// Read the result YAML to return a PASS / FAIL summary for
    /// stdout reporting
    fn summary(&self, plan: &TestPlan) -> Result<String, EucalyptError> {
        // Then finally, one more to check for success
        let report_input = Input::from(Locator::Fs(plan.result_file_name()));
        let check_opts = EucalyptOptions::default()
            .with_explicit_inputs(vec![report_input])
            .with_export_type("text".to_string())
            .with_evaluand("overall")
            .build();
        Self::evaluate(&check_opts, vec![])
    }

    /// Generate a combined HTML test report for all specified tests
    ///
    /// The report and the combined `results.yaml` go in the tests'
    /// result directory when every test file is in one directory, and
    /// otherwise in the current directory's `.result/<run id>/`. An
    /// `output` path, from `eu test -o`, places the HTML report instead.
    ///
    /// Return path to generated report
    fn report(&self, plans: &[TestPlan], output: Option<&Path>) -> Result<PathBuf, EucalyptError> {
        let first = plans
            .first()
            .ok_or_else(|| EucalyptError::NoTestsFound(String::new()))?;
        let test_dir = if plans
            .iter()
            .all(|p| p.test_directory() == first.test_directory())
        {
            first.result_directory()
        } else {
            std::env::current_dir()?
                .join(".result")
                .join(first.run_id())
        };
        fs::create_dir_all(&test_dir)?;

        // first combine all the result.yamls into one
        let inputs: Vec<Input> = plans
            .iter()
            .map(|p| Input::from(Locator::from(p.result_file_name().as_path())))
            .collect();
        let mut result_file = test_dir.clone();
        result_file.push("results.yaml");
        let result_opts = EucalyptOptions::default()
            .with_explicit_inputs(inputs)
            .with_collect_as(Some("results".to_string()))
            .with_output(result_file.clone())
            .build();
        let mut loader = SourceLoader::new(vec![]);
        prepare::prepare(&result_opts, &mut loader, &mut Timings::default())?;
        eval::run(&result_opts, loader)?;

        // then process using test.eu:generate-report
        let report_file = match output {
            Some(path) => path.to_path_buf(),
            None => test_dir.join("report.html"),
        };
        let report_opts = EucalyptOptions::default()
            .with_explicit_inputs(vec![
                Input::new(Locator::Fs(result_file), None, "yaml"),
                Input::from(Locator::Resource("test".to_string())),
            ])
            .with_target(Some("generate-report".to_string()))
            .with_output(report_file.clone())
            .build();

        let mut loader = SourceLoader::new(vec![]);
        prepare::prepare(&report_opts, &mut loader, &mut Timings::default())?;
        eval::run(&report_opts, loader)?;

        Ok(report_file)
    }
}
