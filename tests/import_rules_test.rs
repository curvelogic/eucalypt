//! Which file an import names, where the working directory matters, and what
//! `eu -e` reads (eu-xind0.5). The rest is in
//! `tests/harness/358_import_rules.eu`.

mod common;

use common::{run_with_deadline, HANG_DEADLINE};
use std::fs;
use std::path::Path;
use std::process::{Command, Output, Stdio};

/// Write `files` in a new directory.
fn project(files: &[(&str, &[u8])]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("create a directory");
    for (path, text) in files {
        let path = dir.path().join(path);
        fs::create_dir_all(path.parent().expect("a file has a directory")).expect("create it");
        fs::write(path, text).expect("write a file");
    }
    dir
}

/// Run `eu` in `dir`, with the text of the file `stdin` in it as standard
/// input, or with none.
fn eu(dir: &Path, args: &[&str], stdin: Option<&str>) -> Output {
    let stdin = match stdin {
        Some(name) => Stdio::from(fs::File::open(dir.join(name)).expect("open the input")),
        None => Stdio::null(),
    };
    let mut command = Command::new(env!("CARGO_BIN_EXE_eu"));
    command.args(args).current_dir(dir).stdin(stdin);
    run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang")
}

#[track_caller]
fn assert_prints(output: &Output, expected: &str) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    let stdout = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
    assert_eq!(stdout.trim(), expected, "{stderr}");
}

#[track_caller]
fn assert_fails(output: &Output, code: i32, expected: &str) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(code), "{stderr}");
    assert!(stderr.contains(expected), "{stderr}");
}

#[test]
fn an_import_is_looked_for_beside_its_file_then_here_then_on_the_library_path() {
    let main: &[u8] = b"{ import: \"h.eu\" }\nr: which";
    let run = ["-L", "lib", "a/main.eu", "-e", "r", "-x", "text"];
    let dir = project(&[
        ("a/main.eu", main),
        ("a/h.eu", b"which: \"beside\""),
        ("h.eu", b"which: \"here\""),
        ("lib/h.eu", b"which: \"library\""),
    ]);
    assert_prints(&eu(dir.path(), &run, None), "beside");
    fs::remove_file(dir.path().join("a/h.eu")).unwrap();
    assert_prints(&eu(dir.path(), &run, None), "here");
    fs::remove_file(dir.path().join("h.eu")).unwrap();
    assert_prints(&eu(dir.path(), &run, None), "library");
}

/// The importer's own directory is the only one that is not on the library
/// path: not that of the file that imports the importer.
#[test]
fn an_import_is_not_looked_for_beside_an_outer_importer() {
    let dir = project(&[
        ("a/main.eu", b"{ import: \"sub/inner.eu\" }\nr: 1"),
        ("a/sub/inner.eu", b"{ import: \"h.eu\" }"),
        ("a/h.eu", b"which: 1"),
    ]);
    let output = eu(dir.path(), &["a/main.eu"], None);
    assert_fails(&output, 1, "could not read 'h.eu'");
}

/// A name already given to one file must not reach it when it is given again
/// and means another.
#[test]
fn a_file_named_as_an_input_is_not_one_imported_under_that_name() {
    let dir = project(&[
        ("lib/main.eu", b"{ import: \"h.eu\" }\na: which"),
        ("lib/h.eu", b"which: \"library\""),
        ("h.eu", b"which: \"here\""),
    ]);
    let run = [
        "-L",
        "lib",
        "main.eu",
        "h.eu",
        "-e",
        "[a, which]",
        "-x",
        "json",
    ];
    let output = eu(dir.path(), &run, None);
    assert_prints(&output, "[\n  \"library\",\n  \"here\"\n]");
}

#[test]
fn a_cycle_through_parent_directories_is_an_error() {
    let dir = project(&[
        ("a/x.eu", b"{ import: \"../b/y.eu\" }\nx: 1"),
        ("b/y.eu", b"{ import: \"../a/x.eu\" }\ny: 1"),
    ]);
    assert_fails(&eu(dir.path(), &["a/x.eu"], None), 1, "detected cycle");
}

/// Two files of one name are told apart in messages.
#[test]
fn an_error_in_an_import_names_its_path() {
    let dir = project(&[
        (
            "main.eu",
            b"{ import: [\"a=a/h.eu\", \"b=b/m.eu\"] }\nr: b.v",
        ),
        ("a/h.eu", b"v: 1"),
        ("b/m.eu", b"{ import: \"h.eu\" }\nv: w"),
        ("b/h.eu", b"w: 1 + :x"),
    ]);
    let output = eu(dir.path(), &["main.eu"], None);
    let name = format!("{}:1:", Path::new("b").join("h.eu").display());
    assert_fails(&output, 1, &name);
}

/// The first file found is the one meant, whether or not it can be read.
#[test]
fn an_import_that_cannot_be_read_says_why() {
    let dir = project(&[
        ("main.eu", b"{ import: \"h.eu\" }\nr: which"),
        ("h.eu", b"which: \"\xff\""),
        ("lib/h.eu", b"which: 1"),
    ]);
    let output = eu(dir.path(), &["-L", "lib", "main.eu"], None);
    assert_fails(&output, 1, "could not read 'h.eu': invalid utf-8");
    let output = eu(dir.path(), &["lib"], None);
    assert_fails(&output, 1, "could not read 'lib': it is a directory");
}

#[test]
fn an_expression_reads_piped_input_when_no_input_is_named() {
    let dir = project(&[
        ("in.json", b"{\"a\": 3}"),
        ("blank", b" \n"),
        ("b.eu", b"b: 5"),
    ]);
    let dir = dir.path();
    assert_prints(
        &eu(dir, &["-x", "text", "-e", "a + 1"], Some("in.json")),
        "4",
    );
    // Nothing piped is not an input that fails to parse.
    assert_prints(&eu(dir, &["-x", "text", "-e", "1 + 1"], None), "2");
    assert_prints(&eu(dir, &["-x", "text", "-e", "1 + 1"], Some("blank")), "2");
    // A named input is the only one read.
    assert_prints(
        &eu(dir, &["b.eu", "-x", "text", "-e", "b"], Some("in.json")),
        "5",
    );
    let output = eu(dir, &["b.eu", "-e", "a"], Some("in.json"));
    assert_fails(&output, 1, "unresolved variable 'a'");
}

#[test]
fn an_expression_that_imports_standard_input_is_its_only_reader() {
    // As YAML, which the input would be read as by default, this is an error.
    let dir = project(&[("log", b"a: b: c\n\"\n")]);
    for import in ["s=text-stream@-", "s=text@-"] {
        let expression = format!("{{ {{ import: \"{import}\" }} n: s count }}.n");
        let output = eu(dir.path(), &["-x", "text", "-e", &expression], Some("log"));
        assert_prints(&output, "2");
    }
}

#[test]
fn an_input_may_also_be_imported_under_a_name() {
    let dir = project(&[
        ("lib/a.eu", b"{ import: \"b=b.eu\" }\na: b.v"),
        ("lib/b.eu", b"v: 1"),
        ("lib/c.eu", b"{ import: \"b.eu\" }\nc: v"),
    ]);
    let dir = dir.path();
    let output = eu(dir, &["lib/b.eu", "lib/a.eu"], None);
    assert_prints(&output, "---\na: 1");
    let output = eu(dir, &["lib/a.eu", "lib/b.eu"], None);
    assert_prints(&output, "---\nv: 1");
    let output = eu(dir, &["x=lib/b.eu", "lib/c.eu"], None);
    assert_prints(&output, "---\nc: 1");
    let output = eu(dir, &["check", "lib/a.eu", "lib/b.eu"], None);
    assert!(output.status.success(), "{output:?}");
}

#[test]
fn a_target_and_an_expression_together_are_an_error() {
    let dir = project(&[("t.eu", b"` { target: :t }\nx: 1")]);
    let output = eu(dir.path(), &["t.eu", "-t", "t", "-e", "x"], None);
    assert_fails(&output, 2, "cannot be used with");
}
