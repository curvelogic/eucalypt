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
    let output = eu(dir.path(), &["-o", "out.yaml", "good.eu"]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(out(), "---\na: 1\n");
}

#[test]
fn an_output_file_that_cannot_be_written_is_named() {
    let dir = scratch();
    let output = eu(dir.path(), &["-o", "no-such-directory/out.yaml", "good.eu"]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("no-such-directory/out.yaml"), "{stderr}");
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
    use std::io::Write;
    let dir = scratch();
    let mut child = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["-j", "edn@-"])
        .current_dir(dir.path())
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("run eu");
    child.stdin.take().unwrap().write_all(b"[1 2]").unwrap();
    let output = child.wait_with_output().unwrap();
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
}
