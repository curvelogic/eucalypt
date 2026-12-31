mod common;
#[path = "common/json_error.rs"]
mod json_error;

use common::BoundedOutput;
use json_error::last_json_error;
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

/// Per-call counter so concurrent `run_json` calls (cargo runs tests in this
/// file as threads within one process, so `std::process::id()` alone is
/// shared) each get their own temp directory.
static CASE_COUNTER: AtomicUsize = AtomicUsize::new(0);

/// Run `src` with `--error-format json` and any `extra` arguments.
fn run_case(src: &str, extra: &[&str]) -> std::process::Output {
    let n = CASE_COUNTER.fetch_add(1, Ordering::Relaxed);
    let dir = std::env::temp_dir().join(format!("eu-diag-{}-{n}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("case.eu");
    std::fs::write(&path, src).unwrap();
    Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["--error-format", "json", "--heap-limit-mib", "2048"])
        .args(extra)
        .arg(&path)
        .bounded_output()
}

/// Every line `eu` wrote to stderr, each of which must be a JSON object, as
/// its `(level, message, primary line)`.
fn diagnostics(out: &std::process::Output) -> Vec<(String, String, Option<u64>)> {
    let stderr = String::from_utf8_lossy(&out.stderr);
    stderr
        .lines()
        .map(|line| {
            let v: serde_json::Value = serde_json::from_str(line)
                .unwrap_or_else(|e| panic!("not a JSON line ({e}): {line:?}\nstderr={stderr}"));
            (
                v["level"].as_str().expect("level").to_string(),
                v["message"].as_str().expect("message").to_string(),
                v["primary"]["line"].as_u64(),
            )
        })
        .collect()
}

fn run_json(src: &str) -> serde_json::Value {
    let out = run_case(src, &[]);
    // JSON diagnostic may land on stdout or stderr depending on wiring; check
    // both, taking the LAST JSON error from each (see
    // `last_json_error`).
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    last_json_error(&[&stderr])
        .or_else(|| last_json_error(&[&stdout]))
        .unwrap_or_else(|| panic!("no JSON diagnostic parsed\nstdout={stdout}\nstderr={stderr}"))
}

#[test]
fn json_error_carries_user_location_for_direct_type_error() {
    // Direct user-site type error: JSON must locate it in the user file, not lose the location.
    let v = run_json("a: \"3\"\nresult: a + 1\n");
    let primary = &v["primary"];
    assert_eq!(
        primary["in_user_file"],
        serde_json::json!(true),
        "primary must be in the user file, got {v}"
    );
    assert_eq!(primary["line"], serde_json::json!(2));
}

#[test]
fn type_error_carries_a_stable_code() {
    let v = run_json("a: \"3\"\nresult: a + 1\n");
    assert_eq!(
        v["code"],
        serde_json::json!("EU-EVAL-TYPE"),
        "type mismatch must carry the stable EU-EVAL-TYPE code, got {v}"
    );
}

/// Two arguments the checker flags, on lines 3 and 4, and nothing else.
const TWO_WARNINGS: &str = "` { type: \"number -> number\" }\nf(x): 1\na: f(\"p\")\nb: f(\"q\")\n";

#[test]
fn each_type_warning_is_a_json_line_before_the_error() {
    let out = run_case(&format!("{TWO_WARNINGS}c: panic(\"stop\")\n"), &[]);
    let found = diagnostics(&out);
    let levels: Vec<&str> = found.iter().map(|d| d.0.as_str()).collect();
    assert_eq!(levels, ["warning", "warning", "error"], "{found:?}");
    let lines: Vec<Option<u64>> = found.iter().map(|d| d.2).collect();
    assert_eq!(lines, [Some(3), Some(4), Some(5)], "{found:?}");
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn type_warnings_are_json_lines_when_the_run_succeeds() {
    let out = run_case(TWO_WARNINGS, &[]);
    let found = diagnostics(&out);
    assert_eq!(found.len(), 2, "{found:?}");
    assert!(found.iter().all(|d| d.0 == "warning"), "{found:?}");
    assert_eq!(out.status.code(), Some(0));
    assert_eq!(String::from_utf8_lossy(&out.stdout), "---\na: 1\nb: 1\n");
}

#[test]
fn type_warnings_are_json_lines_when_strict_stops_the_run() {
    let out = run_case(TWO_WARNINGS, &["--strict"]);
    let found = diagnostics(&out);
    assert_eq!(found.len(), 2, "{found:?}");
    assert!(found.iter().all(|d| d.0 == "warning"), "{found:?}");
    assert_eq!(out.status.code(), Some(1));
    assert!(out.stdout.is_empty());
}

#[test]
fn errors_before_evaluation_are_json_lines() {
    // A syntax error in each of two files, reported by two routes: the
    // second while the inputs load, then the first by `eu` itself.
    let dir = tempfile::tempdir().expect("temp dir");
    for name in ["one.eu", "two.eu"] {
        std::fs::write(dir.path().join(name), "a: )\n").expect("write case");
    }
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["--error-format", "json", "one.eu", "two.eu"])
        .current_dir(dir.path())
        .bounded_output();
    let found = diagnostics(&out);
    assert_eq!(found.len(), 2, "{found:?}");
    assert!(found.iter().all(|d| d.0 == "error"), "{found:?}");
    assert_eq!(out.status.code(), Some(1));

    // An error in the core, found after parsing.
    let found = diagnostics(&run_case("a: no-such-name\n", &[]));
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].0, "error");
    assert_eq!(found[0].2, Some(1));

    // One with no location: a file that is not there.
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["--error-format", "json", "no-such-file.eu"])
        .bounded_output();
    let found = diagnostics(&out);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].0, "error");
    assert_eq!(found[0].2, None);
}

#[test]
fn a_failed_expectation_is_one_json_line() {
    for (value, op) in [("1 + 1", "//=> 3"), ("1 + 1", "//= 3"), ("1 = 2", "//!")] {
        let found = diagnostics(&run_case(&format!("x: ({value}) {op}\n"), &[]));
        assert_eq!(found.len(), 1, "{op}: {found:?}");
        assert_eq!(found[0].0, "error", "{op}");
        assert_eq!(found[0].2, Some(1), "{op}");
    }
}

#[test]
fn files_that_cannot_be_written_are_reported_as_json_lines() {
    let dir = tempfile::tempdir().expect("temp dir");
    let path = dir.path().join("missing").join("out");
    let path = path.to_str().expect("UTF-8 path");

    let out = run_case("a: 1\n", &["--statistics-file", path]);
    let found = diagnostics(&out);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].0, "error");
    assert!(found[0].1.contains("statistics file"), "{found:?}");
    assert_eq!(out.status.code(), Some(2));

    // `--profile` prints the report asked for, so only its last line is a
    // diagnostic.
    let out = run_case("a: 1\n", &["--profile", "--profile-folded", path]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    let last = stderr.lines().last().expect("a warning");
    let v: serde_json::Value =
        serde_json::from_str(last).unwrap_or_else(|e| panic!("not a JSON line ({e}): {last:?}"));
    assert_eq!(v["level"], "warning");
    assert!(v["message"].as_str().unwrap().contains("folded stacks"));
}

#[test]
fn error_command_prints_catalogue_entry() {
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["error", "EU-EVAL-TYPE"])
        .bounded_output();
    assert!(
        out.status.success(),
        "eu error EU-EVAL-TYPE should exit 0, stderr={}",
        String::from_utf8_lossy(&out.stderr)
    );
    let stdout = String::from_utf8_lossy(&out.stdout).to_lowercase();
    assert!(
        stdout.contains("type"),
        "catalogue entry should mention 'type', got: {stdout}"
    );
}

#[test]
fn error_command_ignores_case() {
    let run = |code: &str| {
        Command::new(env!("CARGO_BIN_EXE_eu"))
            .args(["error", code])
            .bounded_output()
    };
    let lower = run("eu-eval-type");
    assert!(lower.status.success(), "{lower:?}");
    assert_eq!(lower.stdout, run("EU-EVAL-TYPE").stdout);
}

/// Most errors have no code, so an unknown one is answered with those there are.
#[test]
fn error_command_lists_the_codes_for_an_unknown_one() {
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["error", "EU-NOT-A-CODE"])
        .bounded_output();
    assert_eq!(out.status.code(), Some(1));
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("'EU-NOT-A-CODE'"), "{stderr}");
    assert!(stderr.contains("EU-RENDER-SHAPE"), "{stderr}");
}

/// A working directory that has gone keeps its hints in the JSON form.
#[cfg(target_os = "linux")]
#[test]
fn a_missing_working_directory_is_a_json_line_with_its_hints() {
    let dir = tempfile::tempdir().expect("temp dir");
    let gone = dir.path().join("gone");
    std::fs::create_dir(&gone).expect("create directory");
    let out = Command::new("sh")
        .args([
            "-c",
            "cd \"$1\" && rmdir \"$1\" && exec \"$2\" --error-format json -e '1 + 1'",
            "sh",
        ])
        .arg(&gone)
        .arg(env!("CARGO_BIN_EXE_eu"))
        .bounded_output();
    let found = diagnostics(&out);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].0, "warning");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(stderr.matches("\"help: ").count(), 2, "{stderr}");
    assert_eq!(out.status.code(), Some(0), "{stderr}");
}
