//! The documentation's lists of things the code defines are complete, and
//! `docs/llms.txt` and `docs/llms-full.txt` are up to date.

mod common;

use common::BoundedOutput;
use regex::Regex;
use std::collections::BTreeSet;
use std::path::Path;
use std::process::Command;

fn read(path: &str) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR")).join(path);
    std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

/// The first group of each match, in order. No match at all means that the
/// text has changed its form, so it is a failure.
fn captures(pattern: &str, text: &str) -> Vec<String> {
    let found: Vec<String> = Regex::new(pattern)
        .unwrap()
        .captures_iter(text)
        .map(|c| c[1].to_string())
        .collect();
    assert!(!found.is_empty(), "nothing matches {pattern}");
    found
}

fn sorted(names: Vec<String>) -> BTreeSet<String> {
    names.into_iter().collect()
}

/// To update the files: `scripts/generate-llms-full.sh`.
#[cfg(unix)]
#[test]
fn llms_files_are_up_to_date() {
    let dir = tempfile::tempdir().unwrap();
    let out = Command::new("bash")
        .arg("scripts/generate-llms-full.sh")
        .arg(dir.path())
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .bounded_output();
    assert!(out.status.success(), "{out:?}");
    for name in ["llms.txt", "llms-full.txt"] {
        let generated = std::fs::read_to_string(dir.path().join(name)).unwrap();
        let committed = read(&format!("docs/{name}"));
        // Not `assert_eq!`, which would print both files
        let differs = generated
            .lines()
            .zip(committed.lines())
            .find(|(a, b)| a != b);
        assert!(
            generated == committed,
            "docs/{name} is out of date: run scripts/generate-llms-full.sh\n{differs:?}"
        );
    }
}

#[test]
fn every_export_format_is_documented() {
    let code = captures(
        r#"(?m)^        "(\w+)" => Some\(Box::new"#,
        &read("src/export/mod.rs"),
    );
    let page = captures(
        r"(?m)^\| \w+ \| `-x (\w+)`",
        &read("docs/reference/export-formats.md"),
    );
    assert_eq!(sorted(page), sorted(code));
}

/// The table has the phases in the order of `eu dump --help`.
#[test]
fn every_dump_phase_is_documented() {
    let out = Command::new(env!("CARGO_BIN_EXE_eu"))
        .args(["dump", "--help"])
        .bounded_output();
    let help = String::from_utf8(out.stdout).unwrap();
    let code = captures(r"(?m)^ +- (\w+): ", &help);
    let page = captures(
        r"(?m)^\| `eu dump (\w+) <file>`",
        &read("docs/development/debugging.md"),
    );
    assert_eq!(page, code);
}

/// Every `EU_…` variable the code names, but those of its own tests.
#[test]
fn every_environment_variable_is_documented() {
    fn visit(dir: &Path, text: &mut String) {
        for entry in std::fs::read_dir(dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                visit(&path, text);
            } else if path.extension().is_some_and(|e| e == "rs") {
                text.push_str(&std::fs::read_to_string(&path).unwrap());
            }
        }
    }
    let mut source = String::new();
    visit(
        &Path::new(env!("CARGO_MANIFEST_DIR")).join("src"),
        &mut source,
    );
    let mut code = sorted(captures(r#""(EU_[A-Z_]+)""#, &source));
    code.retain(|name| !name.starts_with("EU_TEST_"));
    let page = captures(
        r"(?m)^#### `(EU_[A-Z_]+)=",
        &read("docs/development/debugging.md"),
    );
    assert_eq!(sorted(page), code);
}
