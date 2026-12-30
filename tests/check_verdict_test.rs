//! What `eu check`, and the type check of a run, report and exit with: every
//! file named is checked in full, and one that is not checked never passes.

mod common;

use common::{run_with_deadline, HANG_DEADLINE};
use std::path::Path;
use std::process::{Command, Output, Stdio};

/// Two declarations nothing uses, each with a type error.
const BAD: &str = "` { type: s\"number\" }\nf: \"a\"\n\n` { type: s\"string\" }\ng: 1\n";
const GOOD: &str = "x: 1\n";

/// A directory holding `files`, given as name and text.
fn dir_of(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("tempdir");
    for (name, text) in files {
        std::fs::write(dir.path().join(name), text).expect("write");
    }
    dir
}

fn eu(dir: &Path, args: &[&str]) -> (Output, String) {
    eu_reading(dir, args, None)
}

fn eu_reading(dir: &Path, args: &[&str], stdin: Option<&str>) -> (Output, String) {
    let stdin = match stdin {
        Some(name) => std::fs::File::open(dir.join(name)).expect("open").into(),
        None => Stdio::null(),
    };
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_eu"));
    cmd.args(args).current_dir(dir).stdin(stdin);
    // Not `bounded_output`, which would replace stdin.
    let output = run_with_deadline(cmd, HANG_DEADLINE).expect("eu finishes");
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    (output, stderr)
}

/// Run `eu` with `args`, which must exit with `code` and write each of
/// `expected` to stderr exactly once.
fn assert_reports(dir: &Path, args: &[&str], code: i32, expected: &[&str]) {
    let (output, stderr) = eu(dir, args);
    assert_eq!(output.status.code(), Some(code), "{args:?}\n{stderr}");
    for text in expected {
        assert_eq!(
            stderr.matches(text).count(),
            1,
            "{args:?}: {text}\n{stderr}"
        );
    }
    if expected.is_empty() {
        assert_eq!(stderr, "", "{args:?}");
    }
}

/// An error that stops the check of one file hides no error in it or the
/// others, nor a type warning in the first.
#[test]
fn an_error_in_one_file_does_not_hide_the_others() {
    let mixed = "` { type: \"[number\" }\nb: 1\nc: _0 + _\n";
    let dir = dir_of(&[
        ("m1.eu", "a: 1\na: 2\n"),
        ("m2.eu", "b: 1\nb: 2\n"),
        ("mixed.eu", mixed),
        ("bad.eu", BAD),
    ]);
    let mixed_errors = [
        "mixed anaphora",
        "mixed.eu:3:9",
        "mixed.eu:1:11: error: invalid type annotation on 'b'",
    ];
    assert_reports(dir.path(), &["check", "mixed.eu"], 1, &mixed_errors);
    let mut all = vec!["m1.eu:2:1", "m2.eu:2:1", "bad.eu:2:1", "bad.eu:5:1"];
    all.extend(mixed_errors);
    let names = ["check", "bad.eu", "m1.eu", "m2.eu", "mixed.eu"];
    assert_reports(dir.path(), &names, 1, &all);
}

/// Without the names of the file at fault, a type warning about a file after it
/// could be wrong. A syntax error is not repeated.
#[test]
fn an_error_in_one_file_gives_no_false_warning_about_another() {
    let dir = dir_of(&[
        ("own-head.eu", "head(x): x + 1\na: 1\na: 2\n"),
        ("use.eu", "r: head(3)\n"),
        ("unparsed.eu", "x: (1\n"),
    ]);
    let args = ["check", "own-head.eu", "use.eu", "unparsed.eu"];
    let expected = ["own-head.eu:3:1", "unparsed.eu:1:4"];
    assert_reports(dir.path(), &args, 1, &expected);
    let (_, stderr) = eu(dir.path(), &args);
    assert!(!stderr.contains("use.eu"), "{stderr}");
}

/// Two files that import one with a mistake in it give the mistake once.
#[test]
fn an_error_in_a_shared_import_is_shown_once() {
    let user = "{ import: \"m1.eu\" }\nx: a\n";
    let dir = dir_of(&[("m1.eu", "a: 1\na: 2\n"), ("u1.eu", user), ("u2.eu", user)]);
    assert_reports(dir.path(), &["check", "u1.eu", "u2.eu"], 1, &["m1.eu:2:1"]);
}

#[test]
fn every_file_named_is_checked_in_full() {
    let dir = dir_of(&[("bad.eu", BAD), ("good.eu", GOOD)]);
    let found = ["bad.eu:2:1", "bad.eu:5:1"];
    for files in [["bad.eu", "good.eu"], ["good.eu", "bad.eu"]] {
        let strict = ["check", "--strict", files[0], files[1]];
        assert_reports(dir.path(), &strict, 1, &found);
        assert_reports(dir.path(), &["check", files[0], files[1]], 0, &found);
    }
}

/// As in a run, a file sees the declarations of those before it.
#[test]
fn files_named_together_see_each_other() {
    let dir = dir_of(&[
        (
            "defs.eu",
            "` { type: s\"string → string\" }\nup(s): s str.to-upper\n",
        ),
        ("use.eu", "a: up(1)\n"),
    ]);
    let args = ["check", "--strict", "defs.eu", "use.eu"];
    assert_reports(dir.path(), &args, 1, &["use.eu:1:7"]);
}

/// The user's own imports are checked in full, though the importing file uses
/// none of the declarations at fault, and however many files import them.
#[test]
fn imported_files_are_checked_in_full() {
    let dir = dir_of(&[
        ("bad.eu", BAD),
        ("plain.eu", "{ import: \"bad.eu\" }\nx: 1\n"),
        ("named.eu", "{ import: \"d=bad.eu\" }\ny: d.g\n"),
        ("indirect.eu", "{ import: \"plain.eu\" }\nz: 1\n"),
    ]);
    let found = ["bad.eu:2:1", "bad.eu:5:1"];
    for files in [
        &["plain.eu"][..],
        &["named.eu"],
        &["indirect.eu"],
        &["bad.eu", "plain.eu", "named.eu", "indirect.eu"],
    ] {
        let args = [&["check", "--strict"], files].concat();
        assert_reports(dir.path(), &args, 1, &found);
    }
}

/// A file that cannot be checked fails the check, `--strict` or not.
#[test]
fn a_file_not_checked_fails() {
    let dir = dir_of(&[
        ("good.eu", GOOD),
        ("unparsed.eu", "x: (1\n"),
        ("imports-unparsed.eu", "{ import: \"unparsed.eu\" }\ny: 1\n"),
        ("imports-missing.eu", "{ import: \"missing.eu\" }\ny: 1\n"),
    ]);
    for (file, error) in [
        ("missing.eu", "could not check"),
        ("imports-missing.eu", "could not check"),
        ("unparsed.eu", "unparsed.eu:1:4"),
        ("imports-unparsed.eu", "unparsed.eu:1:4"),
    ] {
        for args in [
            &["check", file][..],
            &["check", "--strict", file],
            &["check", file, "good.eu"],
        ] {
            assert_reports(dir.path(), args, 1, &[error]);
        }
    }
}

/// An annotation that is not a type is an error, reported once, whether or not
/// the type checker reaches it.
#[test]
fn a_malformed_annotation_is_reported_once() {
    let dir = dir_of(&[("a.eu", "` { type: \"number →\" }\nx: 1\n")]);
    let expected = ["invalid type annotation"];
    assert_reports(dir.path(), &["check", "a.eu"], 1, &expected);
}

/// So is one in a file imported.
#[test]
fn a_malformed_annotation_in_an_import_fails() {
    let dir = dir_of(&[
        ("a.eu", "` { type: \"number →\" }\nx: 1\n"),
        ("use.eu", "{ import: \"a.eu\" }\ny: 1\n"),
    ]);
    let expected = ["invalid type annotation"];
    assert_reports(dir.path(), &["check", "use.eu"], 1, &expected);
}

/// One is reported though another file named cannot be read.
#[test]
fn a_malformed_annotation_is_reported_beside_a_missing_file() {
    let dir = dir_of(&[("a.eu", "` { type: \"number →\" }\nx: 1\n")]);
    let expected = [
        "could not check",
        "a.eu:1:11: error: invalid type annotation",
    ];
    let args = ["check", "a.eu", "missing.eu"];
    assert_reports(dir.path(), &args, 1, &expected);
}

/// A declaration kept from importers is checked, though it is in no output.
#[test]
fn an_internal_declaration_is_checked() {
    let internal = "` { export: :internal type: s\"number\" }";
    let unit = format!("{internal}\nhelper: \"a\"\n\nx: 1\n");
    let nested = format!("b: {{ {internal}\n helper: \"a\"\n x: 1 }}\n");
    let dir = dir_of(&[
        ("unit.eu", &unit),
        ("nested.eu", &nested),
        ("use.eu", "{ import: \"d=unit.eu\" }\ny: 1\n"),
    ]);
    for (file, place) in [
        ("unit.eu", "unit.eu:2:1"),
        ("nested.eu", "nested.eu:2:2"),
        ("use.eu", "unit.eu:2:1"),
    ] {
        assert_reports(dir.path(), &["check", "--strict", file], 1, &[place]);
    }
}

/// A prelude named after the files that use it supplies their names, in a
/// check as in a run.
#[test]
fn a_prelude_named_last_is_seen_by_the_files_before_it() {
    let dir = dir_of(&[("n.eu", "` { type: s\"string\" }\nn: [1, 2] count\n")]);
    for command in [&["check", "--strict"][..], &["--strict"]] {
        let args = [command, &["n.eu", "resource:prelude"]].concat();
        assert_reports(dir.path(), &args, 1, &["n.eu:2:1"]);
    }
}

/// Two files of one name and one text are two files; one file reached by two
/// paths is one.
#[test]
fn files_are_told_apart_by_their_paths() {
    let dir = dir_of(&[]);
    for (path, text) in [
        ("a/same.eu", BAD),
        ("b/same.eu", BAD),
        ("a/use.eu", "{ import: \"same.eu\" }\nx: 1\n"),
    ] {
        let path = dir.path().join(path);
        std::fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        std::fs::write(path, text).expect("write");
    }
    let args = ["check", "a/same.eu", "b/same.eu"];
    let found = [
        "a/same.eu:2:1",
        "a/same.eu:5:1",
        "b/same.eu:2:1",
        "b/same.eu:5:1",
    ];
    assert_reports(dir.path(), &args, 0, &found);
    let args = ["check", "a/same.eu", "a/use.eu"];
    assert_reports(dir.path(), &args, 0, &["same.eu:2:1", "same.eu:5:1"]);
}

/// Data files named are read as data.
#[test]
fn a_data_file_is_not_parsed_as_eucalypt() {
    let dir = dir_of(&[("d.json", "{\"a\": [1, 2]}"), ("use.eu", "n: a count\n")]);
    let args = ["check", "--strict", "d.json", "use.eu"];
    assert_reports(dir.path(), &args, 0, &[]);
}

/// Hiding the warnings of a run does not change what `--strict` decides.
#[test]
fn suppressing_warnings_keeps_the_strict_verdict() {
    let dir = dir_of(&[("bad.eu", BAD), ("good.eu", GOOD)]);
    let hide = "--suppress-type-warnings";

    let (output, stderr) = eu(dir.path(), &["--strict", hide, "bad.eu"]);
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    assert!(output.stdout.is_empty(), "{output:?}");
    assert!(stderr.contains("2 type warning(s) hidden by"), "{stderr}");
    assert!(!stderr.contains("bad.eu"), "{stderr}");

    assert_reports(dir.path(), &["--strict", hide, "good.eu"], 0, &[]);
    assert_reports(dir.path(), &[hide, "bad.eu"], 0, &[]);
}

/// Standard input holds what it holds: the check does not take a list in it
/// for a block.
#[test]
fn standard_input_is_checked_as_what_was_read() {
    let dir = dir_of(&[("list.json", "[{\"n\": 1}, {\"n\": 2}]")]);
    let args = ["--strict", "in=json@-", "-e", "in map(lookup(:n))"];
    let (output, stderr) = eu_reading(dir.path(), &args, Some("list.json"));
    assert_eq!(output.status.code(), Some(0), "{stderr}");
    assert_eq!(stderr, "");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "---\n- 1\n- 2\n");
}

/// A file imported from a directory given with `-L` is found, and data named on
/// the command line is read as data.
#[test]
fn the_library_path_is_searched_and_data_is_data() {
    let dir = dir_of(&[
        ("main.eu", "{ import: \"helper.eu\" }\nx: helper\n"),
        ("d.json", "{\"a\": [1, 2]}"),
    ]);
    std::fs::create_dir(dir.path().join("lib")).expect("create");
    std::fs::write(dir.path().join("lib/helper.eu"), "helper: 1\n").expect("write");
    assert_reports(dir.path(), &["check", "main.eu"], 1, &["helper.eu"]);
    assert_reports(dir.path(), &["check", "-L", "lib", "main.eu"], 0, &[]);
    assert_reports(dir.path(), &["check", "d.json"], 0, &[]);
}
