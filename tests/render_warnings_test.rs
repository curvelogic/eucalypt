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

/// The output of a run that succeeds, and each warning of a field left out,
/// with its place.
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
    warnings.retain(|(message, _)| message.ends_with("the output leaves it out"));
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
            unperformed("pure", "f.eu:4:7"),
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

/// The outermost layer of metadata with an `export` decides, as it does for a
/// value that can be written out (eu-xind0.25).
#[test]
fn every_layer_of_metadata_can_leave_a_field_out() {
    let program = r#"` "Documentation"
hidden: io.return(1) // { export: :suppress }
shown: io.return(1) // { export: :suppress } // { export: :normal } // { x: 1 }
symbol: io.return(1) // { export: :suppress } // :other
a: 1
"#;
    let (stdout, warnings) = rendered("f.eu", program, &[]);
    assert_eq!(stdout, "---\na: 1\n");
    assert_eq!(
        warnings,
        [
            unperformed("shown", "f.eu:3:8"),
            unperformed("symbol", "f.eu:4:9")
        ]
    );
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

#[test]
fn metadata_of_a_field_left_out_is_not_evaluated() {
    // A function's metadata played no part in the output, so a mistake in it
    // did not stop the run.
    for metadata in [
        r#"{ export: "suppress" }"#,
        "{ export: 3 }",
        "{ export: cfg.vis }",
        "cfg.vis",
        "{ doc: cfg.vis }",
        "(cfg << cfg.vis)",
    ] {
        for value in ["max(3)", "io.return(1)"] {
            let program = format!("cfg: {{ b: 1 }}\n` {metadata}\nf: {value}\na: 1\n");
            let (stdout, _) = rendered("f.eu", &program, &[]);
            assert_eq!(stdout, "---\ncfg:\n  b: 1\na: 1\n", "{program}");
        }
    }
}

#[test]
fn an_action_with_metadata_is_reported() {
    let program = r#"v: io.return(1) // { t: "t" }
` "doc"
base: io.return(2)
` "doc2"
z: base
three: base // { t: 1 } // { u: 2 }
symbol: io.return(3) // :note
text: io.return(4) // "note"
` { export: "suppress" }
not-a-symbol: io.return(5)
"#;
    let (stdout, warnings) = rendered("f.eu", program, &[]);
    assert_eq!(stdout, "---\n{}\n");
    assert_eq!(
        warnings,
        [
            unperformed("v", "f.eu:1:4"),
            unperformed("base", "f.eu:3:7"),
            unperformed("z", "f.eu:5:4"),
            unperformed("three", "f.eu:6:8"),
            unperformed("symbol", "f.eu:7:9"),
            unperformed("text", "f.eu:8:7"),
            unperformed("not-a-symbol", "f.eu:10:15"),
        ]
    );
}

#[test]
fn metadata_that_is_written_out_and_exports_nothing_gives_a_warning() {
    for metadata in [
        "[1, 2]",
        "[]",
        "[[:a, 1]]",
        "true",
        "null",
        "3",
        "1.5",
        ":export",
        "\"text\"",
        "{}",
        "{ export: { a: 1 } }",
        "{ export: [:suppress] }",
        "{ export: null }",
        "{ export: true }",
        "{ export: \"suppress\" }",
        "{ a: { export: :suppress } }",
        "named",
        // Metadata of the metadata has no effect on the output.
        "documented",
        "hidden",
        // A function is not metadata that means anything.
        "f",
        "{ export: f }",
        "identity",
    ] {
        let program = format!(
            "named: {{ t: 1 }}\n` \"doc\"\ndocumented: {{ t: 1 }}\n` :suppress\nhidden: [1]\nf(y): y\n\
             x: io.return(1) // {metadata}\n"
        );
        let (_, warnings) = rendered("f.eu", &program, &[]);
        assert_eq!(warnings, [unperformed("x", "f.eu:7:4")], "{metadata}");
    }
}

#[test]
fn suppression_in_any_metadata_is_respected() {
    let program = r#"` :suppress
base: io.return(1)
` "doc"
alias: base
v: io.return(2) // { export: :suppress }
w: io.return(3) // { export: :suppress } // { t: 1 }
` { doc: "d" export: :internal }
i: io.return(4)
hide: :suppress
x: io.return(5) // { export: hide }
computed: io.return(6) // ({ t: 1 } << { export: hide })
` "doc"
documented: { export: :suppress }
y: io.return(7) // documented
z: io.return(8) // { export: named }
` "doc"
named: :suppress
"#;
    let (stdout, warnings) = rendered("f.eu", program, &["-x", "json"]);
    assert_eq!(
        stdout.split_whitespace().collect::<String>(),
        r#"{"hide":"suppress","documented":{"export":"suppress"},"named":"suppress"}"#
    );
    assert_eq!(warnings, []);
}

#[test]
fn an_eu_function_that_refers_to_no_other_key_is_reported() {
    let yaml = r#"add: !eu "(_ + 1)"
id: !eu identity
partial: !eu max(3)
builtin: !eu str.of
nested: { add: !eu "(_ + 1)", composed: !eu "+ 1 ; * 2" }
list:
  - item: !eu identity
used: !eu add(1)
"#;
    let (stdout, warnings) = rendered("f.yaml", yaml, &["-x", "json"]);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&stdout).unwrap(),
        serde_json::json!({"nested": {}, "list": [{}], "used": 2})
    );
    assert_eq!(
        warnings,
        [
            function("add", "f.yaml:1:10"),
            function("id", "f.yaml:2:9"),
            function("partial", "f.yaml:3:14"),
            function("builtin", "f.yaml:4:14"),
            function("add", "f.yaml:5:20"),
            function("composed", "f.yaml:5:45"),
            function("item", "f.yaml:7:15"),
        ]
    );
}

#[test]
fn a_deep_merge_keeps_the_places_of_fields_from_one_side() {
    let yaml = r#"y:
  b: { f: !eu "max(3)", a: !eu io.return(1), k: 1 }
z:
  b: { g: !eu identity, k: 2 }
m: !eu y << z
n: !eu "y << z << { b: { z: 1 } }"
"#;
    let (stdout, warnings) = rendered("f.yaml", yaml, &["-x", "json"]);
    assert_eq!(
        serde_json::from_str::<serde_json::Value>(&stdout).unwrap(),
        serde_json::json!({
            "y": {"b": {"k": 1}},
            "z": {"b": {"k": 2}},
            "m": {"b": {"k": 2}},
            "n": {"b": {"k": 2, "z": 1}},
        })
    );
    assert_eq!(
        warnings,
        [
            function("f", "f.yaml:2:15"),
            unperformed("a", "f.yaml:2:32"),
            function("g", "f.yaml:4:15"),
        ]
    );
}

#[test]
fn a_field_that_a_deep_merge_combines_has_no_place() {
    let program = "l: { x: io.return(1) }\nr: { x: io.return(2) }\nm: l << r\n";
    let (_, warnings) = rendered("f.eu", program, &["-e", "m"]);
    assert_eq!(warnings, [unperformed("x", "")]);
}
