//! Running one-expression programs for the tests of diagnostic notes.

use super::common::BoundedOutput;
use std::process::Command;

/// How one expression's run ended.
pub struct Run {
    pub code: i32,
    pub stdout: String,
    /// The notes of every diagnostic printed.
    pub notes: Vec<String>,
}

/// Run `x: <expr>` after `prelude`, with `args` added to `eu`'s.
pub fn run(prelude: &str, args: &[&str], expr: &str) -> Run {
    let dir = tempfile::tempdir().expect("temporary directory");
    let file = dir.path().join("note.eu");
    std::fs::write(&file, format!("{prelude}x: {expr}\n")).expect("write program");
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["--heap-limit-mib", "1024", "--error-format", "json"])
        .args(args)
        .arg(&file)
        .bounded_output();
    let notes = String::from_utf8_lossy(&out.stderr)
        .lines()
        .filter_map(|l| serde_json::from_str::<serde_json::Value>(l).ok())
        .filter_map(|v| v.get("notes").and_then(|n| n.as_array()).cloned())
        .flatten()
        .filter_map(|n| n.as_str().map(str::to_string))
        .collect();
    Run {
        // A signal leaves no code, and must not pass for a failing one.
        code: out
            .status
            .code()
            .unwrap_or_else(|| panic!("`{expr}`: eu was killed ({})", out.status)),
        stdout: String::from_utf8_lossy(&out.stdout).to_string(),
        notes,
    }
}

/// `expr`, run as `run`, failed and its notes include exactly `note`.
pub fn assert_note(expr: &str, run: &Run, note: &str) {
    assert_ne!(run.code, 0, "`{expr}` should fail");
    assert!(
        run.notes.iter().any(|n| n == note),
        "`{expr}`: expected the note\n  {note}\ngot notes: {:#?}",
        run.notes
    );
}

/// `expr`, run as `run`, failed and none of its notes contains `phrase`.
pub fn assert_no_note(expr: &str, run: &Run, phrase: &str) {
    assert_ne!(run.code, 0, "`{expr}` should fail");
    assert!(
        !run.notes.iter().any(|n| n.contains(phrase)),
        "`{expr}`: expected no note with '{phrase}', got notes: {:#?}",
        run.notes
    );
}
