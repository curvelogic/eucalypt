//! `--statistics-file` must not fail silently (eu-oaz72.208).
//!
//! A statistics file the user asked for that cannot be written used to be
//! reported on stderr while `eu` still exited 0, so scripts that rely on the
//! file found out only later, when it was missing. The write happens in the
//! binary's exit path, so these tests drive the real binary: the error
//! harness runs `eu run -L <lib> <file>` and has no way to pass the flag.

use std::process::Command;
use std::time::Duration;

mod common;
use common::run_with_deadline;

fn eu() -> Command {
    Command::new(env!("CARGO_BIN_EXE_eu"))
}

/// A path whose parent directory does not exist, so the write must fail.
fn unwritable_path(dir: &std::path::Path) -> std::path::PathBuf {
    dir.join("no-such-directory").join("stats.json")
}

fn scratch_dir(name: &str) -> std::path::PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "eu-statistics-file-test-{}-{name}",
        std::process::id()
    ));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).expect("create scratch directory");
    dir
}

#[test]
fn unwritable_statistics_file_exits_non_zero_naming_the_path() {
    let dir = scratch_dir("unwritable");
    let path = unwritable_path(&dir);
    let mut cmd = eu();
    cmd.arg("--statistics-file")
        .arg(&path)
        .args(["-e", "1 + 1"]);
    let out = run_with_deadline(cmd, Duration::from_secs(60)).expect("eu did not finish");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);

    // The evaluation itself succeeded and was rendered…
    assert!(
        stdout.lines().any(|l| l.trim() == "2"),
        "stdout: {stdout}\nstderr: {stderr}"
    );
    // …but the write the user asked for failed, so the run is a failure.
    assert_eq!(
        out.status.code(),
        Some(2),
        "expected exit 2 for an unwritable statistics file\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("could not write statistics file")
            && stderr.contains(&path.display().to_string()),
        "stderr must name the statistics file path {}\nstderr: {stderr}",
        path.display()
    );
    assert!(!path.exists());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn unwritable_statistics_file_keeps_a_failing_runs_exit_code() {
    let dir = scratch_dir("failing-run");
    let path = unwritable_path(&dir);
    let mut cmd = eu();
    cmd.arg("--statistics-file")
        .arg(&path)
        .args(["-e", "head([])"]);
    let out = run_with_deadline(cmd, Duration::from_secs(60)).expect("eu did not finish");
    let stderr = String::from_utf8_lossy(&out.stderr);

    assert_eq!(
        out.status.code(),
        Some(1),
        "a failing run keeps its own exit code\nstderr: {stderr}"
    );
    assert!(
        stderr.contains("could not write statistics file"),
        "stderr: {stderr}"
    );
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn writable_statistics_file_is_written_and_exits_zero() {
    let dir = scratch_dir("writable");
    let path = dir.join("stats.json");
    let mut cmd = eu();
    cmd.arg("--statistics-file")
        .arg(&path)
        .args(["-e", "1 + 1"]);
    let out = run_with_deadline(cmd, Duration::from_secs(60)).expect("eu did not finish");
    let stderr = String::from_utf8_lossy(&out.stderr);

    assert!(out.status.success(), "stderr: {stderr}");
    let json = std::fs::read_to_string(&path).expect("statistics file was not written");
    serde_json::from_str::<serde_json::Value>(&json).expect("statistics file is not JSON");
    let _ = std::fs::remove_dir_all(&dir);
}
