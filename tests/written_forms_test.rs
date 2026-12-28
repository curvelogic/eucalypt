//! What `eu` writes that the harness cannot check from inside a program
//! (eu-xind0.5): core dumps that read back, and the order of keys in its own
//! JSON and in streamed records.

use std::process::{Command, Output};
use std::time::Duration;

mod common;
use common::run_with_deadline;

fn eu(dir: &std::path::Path, args: &[&str]) -> Output {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_eu"));
    cmd.args(args).current_dir(dir);
    run_with_deadline(cmd, Duration::from_secs(120)).expect("eu finishes")
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

/// Names that need quotes, that inner scopes reuse, or that hide the
/// prelude's; strings with every kind of escape; and most forms of core.
const PROGRAM: &str = r#"
x: 3
f(a, b): a + b * x
'odd key': "q{{\n}}{x}"
b: { x: 4, y: x f(1) }
true: 5
c: c"it's \"q\"\n"
l: [1, -2, 1.5, :'a b', t"2024-01-01T00:00:00+02:00", null, false]
g: l take(2) map(_ + 1)
h({p q}, [r : s]): p + q + r + (s count)
i: h({ p: 1 q: 2 }, [3, 4, 5])
"#;

#[test]
fn an_embedded_core_dump_reads_back() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("program.eu"), PROGRAM).unwrap();
    let direct = eu(dir.path(), &["-x", "json", "program.eu"]);
    assert_eq!(direct.status.code(), Some(0), "{direct:?}");

    for phase in ["desugared", "cooked", "split", "inlined", "pruned"] {
        let args = ["--source-prelude", "dump", phase, "--embed", "program.eu"];
        let dump = eu(dir.path(), &args);
        assert_eq!(dump.status.code(), Some(0), "{phase}");
        std::fs::write(dir.path().join("dump.eu"), &dump.stdout).unwrap();
        // The dump holds the prelude, as it was compiled from source, so this
        // needs none
        let read = eu(dir.path(), &["-Q", "-x", "json", "dump.eu"]);
        let stderr = String::from_utf8_lossy(&read.stderr);
        assert_eq!(
            read.status.code(),
            Some(0),
            "{phase}: {}",
            stderr.lines().next().unwrap_or_default()
        );
        assert_eq!(stdout(&read), stdout(&direct), "{phase}");
    }
}

#[test]
fn embed_is_refused_for_what_it_cannot_write() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("program.eu"), "x: 1\n").unwrap();
    for phase in ["ast", "stg", "runtime", "demands", "reflatten"] {
        let dump = eu(dir.path(), &["dump", phase, "--embed", "program.eu"]);
        assert_eq!(dump.status.code(), Some(2), "{phase}");
        assert_eq!(stdout(&dump), "", "{phase}");
        let stderr = String::from_utf8_lossy(&dump.stderr);
        assert!(
            stderr.contains("--embed is not supported yet for"),
            "{stderr}"
        );
    }
}

/// Fail unless the keys of every object in `json` are in order.
fn assert_sorted(json: &serde_json::Value) {
    match json {
        serde_json::Value::Object(entries) => {
            let keys: Vec<&String> = entries.keys().collect();
            assert!(keys.is_sorted(), "{keys:?}");
            entries.values().for_each(assert_sorted);
        }
        serde_json::Value::Array(items) => items.iter().for_each(assert_sorted),
        _ => {}
    }
}

#[test]
fn the_keys_of_eus_own_json_are_sorted() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("bad.eu"), "a: 1 + :x\n").unwrap();
    let args = [
        "--error-format",
        "json",
        "--statistics-file",
        "stats.json",
        "bad.eu",
    ];
    let output = eu(dir.path(), &args);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let lines: Vec<serde_json::Value> = stderr
        .lines()
        .map(|line| serde_json::from_str(line).expect("a line of JSON"))
        .collect();
    assert!(!lines.is_empty(), "{output:?}");
    lines.iter().for_each(assert_sorted);

    let statistics = std::fs::read_to_string(dir.path().join("stats.json")).unwrap();
    assert_sorted(&serde_json::from_str(&statistics).expect("JSON"));
}

#[test]
fn a_streamed_record_keeps_the_order_of_its_keys() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(dir.path().join("r.jsonl"), "{\"z\":1,\"a\":2}\n").unwrap();
    std::fs::write(dir.path().join("r.csv"), "z,a\n1,2\n").unwrap();
    for (input, value) in [("jsonl-stream@r.jsonl", "1"), ("csv-stream@r.csv", "'1'")] {
        let output = eu(dir.path(), &["-e", "r head", &format!("r={input}")]);
        let text = stdout(&output).replace('"', "'");
        assert!(text.starts_with(&format!("---\nz: {value}\na: ")), "{text}");
    }
}
