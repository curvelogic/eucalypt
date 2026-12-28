//! What `eu` does with its output file and with a standard error it cannot
//! write to (eu-xind0.5).
//!
//! These drive the real binary, as the error harness cannot pass `-o` or
//! choose where standard error goes.

use std::process::{Command, Output};
use std::time::Duration;

mod common;
use common::run_with_deadline;

/// Run `eu` with `args` in `dir`.
fn eu(dir: &std::path::Path, args: &[&str]) -> Output {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_eu"));
    cmd.args(args).current_dir(dir);
    run_with_deadline(cmd, Duration::from_secs(120)).expect("eu finishes")
}

/// A directory holding a program that works, one that fails while it renders,
/// and an output file from an earlier run.
fn scratch() -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("temp dir");
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write("good.eu", "a: 1\n");
    write("bad.eu", "a: 1\nb: a + :x\n");
    write("syntax.eu", "a: (\n");
    write("out.yaml", "kept: true\n");
    dir
}

#[test]
fn a_failed_run_leaves_the_output_file_as_it_was() {
    let dir = scratch();
    let out = || std::fs::read_to_string(dir.path().join("out.yaml")).unwrap();
    for (format, input) in [
        ("yaml", "missing.eu"),
        ("yaml", "syntax.eu"),
        ("yaml", "bad.eu"),
        ("text", "bad.eu"),
        ("no-such-format", "good.eu"),
    ] {
        let output = eu(dir.path(), &["-x", format, "-o", "out.yaml", input]);
        assert_eq!(output.status.code(), Some(1), "{input}: {output:?}");
        assert_eq!(out(), "kept: true\n", "{format} {input}");
    }
    let output = eu(dir.path(), &["-o", "new.yaml", "bad.eu"]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(!dir.path().join("new.yaml").exists());
    let output = eu(dir.path(), &["-o", "out.yaml", "good.eu"]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(out(), "---\na: 1\n");
}

/// What is at the path when a run fails may have been put there since it began.
#[test]
fn a_failed_run_does_not_remove_a_file_it_did_not_write() {
    let dir = scratch();
    let program = "{ :io r: io.shell(\"echo kept >> late.txt\") }.(r.stdout + 1)\n";
    std::fs::write(dir.path().join("late.eu"), program).unwrap();
    let output = eu(dir.path(), &["-I", "-o", "late.txt", "late.eu"]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    let late = std::fs::read_to_string(dir.path().join("late.txt"));
    // Windows ends the line in its own way.
    assert_eq!(late.expect("the file is kept").trim_end(), "kept");
}

/// The null device is neither made nor removed.
#[test]
fn the_null_device_may_be_the_output_file() {
    let dir = scratch();
    let device = if cfg!(windows) { "NUL" } else { "/dev/null" };
    let output = eu(dir.path(), &["-o", device, "good.eu"]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
}

#[test]
fn an_output_file_that_cannot_be_written_is_named() {
    let dir = scratch();
    let program = "{ :io r: io.shell(\"echo ran >> ran.txt\") }.(r.stdout)\n";
    std::fs::write(dir.path().join("io.eu"), program).unwrap();
    let args = ["-I", "-x", "text", "io.eu", "-o"];
    let output = eu(
        dir.path(),
        &[&args[..], &["no-such-directory/out"]].concat(),
    );
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("no-such-directory/out"), "{stderr}");
    // It is found before the program does anything.
    let ran = dir.path().join("ran.txt");
    assert!(!ran.exists());
    let output = eu(dir.path(), &[&args[..], &["out.txt"]].concat());
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert!(ran.exists());
}

/// `eu -o /dev/stdout … | head` ends quietly, as `eu … | head` does.
#[cfg(target_os = "linux")]
#[test]
fn an_output_file_that_is_a_closed_pipe_is_no_error() {
    let dir = scratch();
    // More than a pipe holds, so that `eu` is still writing when it closes.
    let big = format!("a: \"{}\"\n", "x".repeat(1 << 20));
    std::fs::write(dir.path().join("big.eu"), big).unwrap();
    let mut child = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["-o", "/dev/stdout", "big.eu"])
        .current_dir(dir.path())
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("run eu");
    let mut first = [0; 4];
    std::io::Read::read_exact(&mut child.stdout.take().unwrap(), &mut first).unwrap();
    let output = child.wait_with_output().unwrap();
    assert_eq!(output.status.code(), Some(0), "{output:?}");
}

/// `/dev/full` refuses every write, as a full disk or a closed pipe does.
#[cfg(target_os = "linux")]
#[test]
fn an_unwritable_standard_error_does_not_change_the_exit_code() {
    let dir = scratch();
    let exit = |args: &[&str]| {
        let full = std::fs::OpenOptions::new()
            .write(true)
            .open("/dev/full")
            .expect("open /dev/full");
        Command::new(env!("CARGO_BIN_EXE_eu"))
            .args(args)
            .current_dir(dir.path())
            .stdin(std::process::Stdio::null())
            .stderr(full)
            .output()
            .expect("run eu")
            .status
            .code()
    };
    assert_eq!(exit(&["-S", "good.eu"]), Some(0));
    assert_eq!(exit(&["bad.eu"]), Some(1));
    assert_eq!(exit(&["syntax.eu"]), Some(1));
    assert_eq!(exit(&["--error-format", "json", "bad.eu"]), Some(1));
    assert_eq!(exit(&["--error-format", "json", "syntax.eu"]), Some(1));
    assert_eq!(exit(&["error", "no-such-code"]), Some(1));
}

#[test]
fn a_subcommand_may_follow_options() {
    let dir = scratch();
    let output = eu(dir.path(), &["-Qj", "run", "good.eu"]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "{\n  \"a\": 1\n}\n"
    );
}

/// The type checker loads a program's inputs a second time, so it must see
/// what the first reading of standard input found.
#[test]
fn standard_input_is_read_once_for_every_use() {
    let dir = scratch();
    let (output, _) = eu_with_input(dir.path(), &["-j", "edn@-"], b"[1 2]", true);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
}

/// Run `eu` with `input` piped to it, and leave the pipe open until `eu` has
/// finished unless `close`. The second value is whether it finished in time.
fn eu_with_input(
    dir: &std::path::Path,
    args: &[&str],
    input: &[u8],
    close: bool,
) -> (Output, bool) {
    use std::io::Write;
    let mut child = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(args)
        .current_dir(dir)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("run eu");
    let mut stdin = child.stdin.take();
    stdin.as_mut().unwrap().write_all(input).unwrap();
    if close {
        stdin = None;
    }
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    let mut in_time = true;
    while child.try_wait().unwrap().is_none() {
        if std::time::Instant::now() > deadline {
            in_time = false;
            child.kill().unwrap();
            break;
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    drop(stdin);
    (child.wait_with_output().unwrap(), in_time)
}

/// The type checker opens a stream too, and must take nothing from it.
#[test]
fn a_stream_of_standard_input_is_left_for_the_program() {
    let dir = scratch();
    let program = "{ import: \"lines=text-stream@-\" }\nn: lines count\n";
    std::fs::write(dir.path().join("stream.eu"), program).unwrap();
    // More than any one buffer holds.
    let input = "a line of text\n".repeat(3000);
    let run = |args: &[&str]| eu_with_input(dir.path(), args, input.as_bytes(), true).0;
    let output = run(&["-j", "stream.eu"]);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "{\n  \"n\": 3000\n}\n",
        "{output:?}"
    );
    for command in ["check", "list-targets"] {
        let (output, in_time) = eu_with_input(dir.path(), &[command, "stream.eu"], b"", false);
        assert!(in_time, "eu {command} waited for standard input");
        assert_eq!(output.status.code(), Some(0), "{output:?}");
    }
}

/// Written here because the editor grammars, which CI runs over every `.eu`
/// file in the repository, do not take a byte-order mark.
#[test]
fn a_program_may_begin_with_a_byte_order_mark() {
    let dir = scratch();
    std::fs::write(dir.path().join("marked.eu"), "\u{feff}a: 1\n").unwrap();
    let output = eu(dir.path(), &["marked.eu"]);
    assert_eq!(String::from_utf8_lossy(&output.stdout), "---\na: 1\n");
}
