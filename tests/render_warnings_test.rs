//! The warnings for fields that output leaves out: an IO action that nothing
//! performed, and an `!eu` value that is a function (eu-xind0.5).
//!
//! These drive the real binary, as the runs succeed and the error harness
//! holds only failures.

use std::process::{Command, Output};
use std::time::Duration;

mod common;
use common::run_with_deadline;

/// Run `eu` with `args` in a directory that holds `name`, a file of `text`.
fn eu(name: &str, text: &str, args: &[&str]) -> Output {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join(name), text).unwrap();
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_eu"));
    cmd.args(args)
        .arg(name)
        .env("NO_COLOR", "1")
        .current_dir(dir.path());
    run_with_deadline(cmd, Duration::from_secs(120)).expect("eu finishes")
}

/// The output of a run that succeeds, and each warning with its place.
fn rendered(name: &str, text: &str, args: &[&str]) -> (String, Vec<(String, String)>) {
    let output = eu(name, text, args);
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(output.status.success(), "{stderr}");
    let mut warnings = Vec::new();
    for line in stderr.lines() {
        if let Some(message) = line.strip_prefix("warning: ") {
            warnings.push((message.to_string(), String::new()));
        } else if let Some((_, place)) = line.split_once("┌─ ") {
            warnings.last_mut().expect("a warning").1 = place.to_string();
        }
    }
    let stdout = String::from_utf8(output.stdout).unwrap();
    (stdout.replace("\r\n", "\n"), warnings)
}

fn unperformed(key: &str, place: &str) -> (String, String) {
    (
        format!("the IO action '{key}' was not performed, so the output leaves it out"),
        place.to_string(),
    )
}

fn function(key: &str, place: &str) -> (String, String) {
    (
        format!("the '!eu' value '{key}' is a function, so the output leaves it out"),
        place.to_string(),
    )
}

#[test]
fn an_unperformed_io_action_is_reported_where_it_is_written() {
    let program = r#"a: 1
command: io.shell("echo hello")
` "Documentation"
pure: io.return(3)
block: { bound: { :io r: io.return(1) }.(r) b: 2 }
failure: io.fail("no")
chained: io.bind(io.return(1), io.return)
"#;
    let (stdout, warnings) = rendered("f.eu", program, &["-x", "json"]);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&stdout).unwrap(),
        serde_json::json!({"a": 1, "block": {"b": 2}})
    );
    assert_eq!(
        warnings,
        [
            unperformed("command", "f.eu:2:10"),
            unperformed("pure", "f.eu:4:1"),
            unperformed("bound", "f.eu:5:17"),
            unperformed("failure", "f.eu:6:10"),
            unperformed("chained", "f.eu:7:10"),
        ]
    );
}

#[test]
fn a_block_rendered_twice_gives_one_warning() {
    let program = "a: { x: io.return(1) y: 1 }\nb: a\nc: a { z: 2 }\nd: render-as(:json, a)\n";
    let (_, warnings) = rendered("f.eu", program, &[]);
    assert_eq!(warnings, [unperformed("x", "f.eu:1:9")]);
}

#[test]
fn what_an_author_means_to_leave_out_gives_no_warning() {
    let program = r#"f(x): x
` "Documentation"
g: + 1
h: io.shell
` :suppress
hidden: io.return(1)
` { export: :suppress }
also-hidden: { x: io.return(1) }
a: 1
"#;
    let (stdout, warnings) = rendered("f.eu", program, &[]);
    assert_eq!(stdout, "---\na: 1\n");
    assert_eq!(warnings, []);
}

#[test]
fn an_action_that_the_program_gives_is_performed() {
    let program = "{ :io r: io.return({ a: 1 b: io.return(2) }) }.(r)\n";
    let (stdout, warnings) = rendered("f.eu", program, &[]);
    assert_eq!(stdout, "---\na: 1\n");
    assert_eq!(warnings, [unperformed("b", "f.eu:1:30")]);
}

#[test]
fn an_eu_value_that_is_a_function_is_reported() {
    let yaml = r#"n: 1
inc: !eu "(_ + n)"
nested:
  same: !eu inc
  applied: !eu inc(3)
  defined: !eu::fn (a) a
hidden: !eu::suppress
  f: !eu inc
base: &base
  g: !eu inc
merged:
  <<: *base
  z: 1
act: !eu io.return(3)
"#;
    let (stdout, warnings) = rendered("f.yaml", yaml, &["-x", "json"]);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&stdout).unwrap(),
        serde_json::json!({"n": 1, "nested": {"applied": 4}, "base": {}, "merged": {"z": 1}})
    );
    assert_eq!(
        warnings,
        [
            function("inc", "f.yaml:2:10"),
            function("same", "f.yaml:4:13"),
            function("g", "f.yaml:10:10"),
            unperformed("act", "f.yaml:14:10"),
        ]
    );
}

#[test]
fn the_json_form_has_the_key_and_the_place() {
    let output = eu(
        "f.eu",
        "a: 1\nx: io.return(1)\n",
        &["--error-format", "json"],
    );
    assert!(output.status.success());
    let stderr = String::from_utf8(output.stderr).unwrap();
    let warning: serde_json::Value = serde_json::from_str(stderr.trim()).expect("one line");
    assert_eq!(warning["level"], "warning");
    assert_eq!(warning["primary"]["line"], 2);
    assert_eq!(warning["primary"]["column"], 4);
    assert_eq!(
        warning["message"],
        "the IO action 'x' was not performed, so the output leaves it out"
    );
}
