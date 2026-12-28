//! `requires-io: true` makes `eu test` skip what needs `--allow-io` when it is
//! not given (eu-xind0.5). It is a matter of the command line, which no `.eu`
//! program can reach, so these tests drive the real binary.

mod common;

use common::BoundedOutput;
use std::process::Command;

/// A test that fails unless its command is run, and one that needs no IO.
const TARGET: &str = r#"` { target: :test-io requires-io: true }
io-one: { :io r: io.shell("echo hi") }.(
  if(r.stdout str.matches?("hi.*"), { RESULT: :PASS }, { RESULT: :FAIL }))
"#;
const PURE: &str = "` { target: :test-pure }\npure: { RESULT: :PASS }\n";

/// The exit code and stdout of `eu test` with `options` on a file of `source`.
fn eu_test(source: &str, options: &[&str]) -> (Option<i32>, String) {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("t.eu"), source).expect("write fixture");
    let output = Command::new(env!("CARGO_BIN_EXE_eu"))
        .current_dir(dir.path())
        .arg("test")
        .args(options)
        .arg("t.eu")
        .bounded_output();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).to_string(),
    )
}

#[test]
fn only_the_targets_that_require_io_are_skipped() {
    let (code, stdout) = eu_test(&format!("{TARGET}{PURE}"), &[]);
    assert_eq!(code, Some(0), "{stdout}");
    assert!(
        stdout.contains("t (target `test-io`)...SKIP (requires --allow-io)"),
        "{stdout}"
    );
    assert!(stdout.contains("t...PASS"), "{stdout}");
}

#[test]
fn a_failure_beside_a_skipped_target_still_fails() {
    let failing = PURE.replace(":PASS", ":FAIL");
    let (code, stdout) = eu_test(&format!("{TARGET}{failing}"), &[]);
    assert_eq!(code, Some(1), "{stdout}");
    assert!(stdout.contains("t...FAIL"), "{stdout}");
}

#[test]
fn a_file_with_every_target_skipped_passes_without_a_report() {
    let (code, stdout) = eu_test(TARGET, &[]);
    assert_eq!(code, Some(0), "{stdout}");
    assert!(stdout.contains("Every test was skipped"), "{stdout}");
    assert!(!stdout.contains("PASS"), "{stdout}");
}

#[test]
fn a_file_that_requires_io_is_skipped_whole() {
    let source = format!("{{ title: \"T\" requires-io: true }}\n{PURE}");
    let (code, stdout) = eu_test(&source, &[]);
    assert_eq!(code, Some(0), "{stdout}");
    assert!(
        stdout.contains("T...SKIP (requires --allow-io)"),
        "{stdout}"
    );
    assert!(!stdout.contains("PASS"), "{stdout}");
}

#[test]
#[cfg(unix)]
fn nothing_is_skipped_when_io_is_allowed() {
    let (code, stdout) = eu_test(&format!("{TARGET}{PURE}"), &["-I"]);
    assert_eq!(code, Some(0), "{stdout}");
    assert!(!stdout.contains("SKIP"), "{stdout}");
    assert!(stdout.contains("t...PASS"), "{stdout}");
}

#[test]
fn requires_io_false_skips_nothing() {
    let source = format!(
        "{{ requires-io: false }}\n{}",
        PURE.replace(":test-pure", ":test-pure requires-io: false")
    );
    let (code, stdout) = eu_test(&source, &[]);
    assert_eq!(code, Some(0), "{stdout}");
    assert!(stdout.contains("t...PASS"), "{stdout}");
}
