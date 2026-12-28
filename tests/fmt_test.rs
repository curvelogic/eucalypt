//! `eu fmt` over the repository's own `.eu` files, and its command line

mod common;

use common::BoundedOutput;
use eucalypt::syntax::export::format::{format_source, FormatterConfig};
use eucalypt::syntax::rowan::kind::SyntaxKind;
use eucalypt::syntax::rowan::parse_unit;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

/// Every `.eu` file under `dir`
fn eu_files(dir: &Path, found: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            eu_files(&path, found);
        } else if path.extension().is_some_and(|e| e == "eu") {
            found.push(path);
        }
    }
}

/// The tokens of `source` but for whitespace, comments and the commas between
/// declarations (which are optional), and its comments.
fn tokens(source: &str) -> (Vec<(SyntaxKind, String)>, Vec<String>) {
    let mut code = Vec::new();
    let mut comments = Vec::new();
    let tree = parse_unit(source).syntax_node();
    for token in tree
        .descendants_with_tokens()
        .filter_map(|e| e.into_token())
    {
        let between_declarations = || {
            matches!(
                token.parent().map(|p| p.kind()),
                Some(SyntaxKind::UNIT | SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK)
            )
        };
        match token.kind() {
            SyntaxKind::WHITESPACE => {}
            SyntaxKind::COMMENT => comments.push(token.text().trim_end().to_string()),
            SyntaxKind::COMMA if between_declarations() => {}
            kind => code.push((kind, token.text().to_string())),
        }
    }
    (code, comments)
}

/// eu-xind0.2: formatting any file of ours keeps its tokens and comments, and
/// a second run changes nothing. Checked here on the tokens themselves, not
/// by relying on the check the formatter makes of its own result.
#[test]
fn formatting_keeps_every_token_and_comment() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    eu_files(&root.join("tests/harness"), &mut files);
    eu_files(&root.join("lib"), &mut files);

    let mut formatted = 0;
    let mut faults = Vec::new();
    for path in &files {
        let source = std::fs::read_to_string(path).unwrap();
        // Some error fixtures are there because they do not parse
        if !parse_unit(&source).errors().is_empty() {
            continue;
        }
        formatted += 1;
        for reformat in [false, true] {
            let config = FormatterConfig::new(80, 2, reformat);
            let mut fault = |what: &str| {
                faults.push(format!("{}, reformat {reformat}: {what}", path.display()))
            };
            let once = match format_source(&source, &config) {
                Ok(once) => once,
                Err(e) => {
                    fault(&format!("{e:?}"));
                    continue;
                }
            };
            if tokens(&source) != tokens(&once) {
                fault("tokens or comments changed");
            }
            if format_source(&once, &config).as_ref() != Ok(&once) {
                fault("a second run changes it again");
            }
        }
    }
    assert!(faults.is_empty(), "{}", faults.join("\n"));
    assert!(formatted > 400, "only {formatted} files were formatted");
}

/// Run `eu fmt <args>` in `dir` with `stdin`; the exit code, stdout and stderr
fn eu_fmt(dir: &Path, args: &[&str], stdin: &str) -> (Option<i32>, String, String) {
    let mut child = Command::new(env!("CARGO_BIN_EXE_eu"))
        .arg("fmt")
        .args(args)
        .current_dir(dir)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn eu");
    // An error can end `eu` before it reads its input
    let _ = child.stdin.take().unwrap().write_all(stdin.as_bytes());
    let output = child.wait_with_output().unwrap();
    (
        output.status.code(),
        String::from_utf8(output.stdout).unwrap(),
        String::from_utf8(output.stderr).unwrap(),
    )
}

/// A directory with a formatted, an unformatted and an unparseable file
fn three_files() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [
        ("good.eu", "a: 1\n"),
        ("untidy.eu", "a: 1  \n"),
        ("broken.eu", "a: 1\nb:\n"),
    ] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

/// eu-xind0.2: a program that depends on what `--reformat` used to break
/// passes, and so does the same program reformatted.
#[test]
fn a_reformatted_program_gives_the_same_result() {
    let name = "355_fmt_keeps_meaning.eu";
    let source = std::fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("tests/harness")
            .join(name),
    )
    .unwrap();
    let config = FormatterConfig::new(80, 2, true);
    let dir = tempfile::tempdir().unwrap();
    for (copy, text) in [
        ("original.eu", source.clone()),
        ("reformatted.eu", format_source(&source, &config).unwrap()),
        // Laid out as differently as the width allows
        (
            "narrow.eu",
            format_source(&source, &FormatterConfig::new(20, 4, true)).unwrap(),
        ),
    ] {
        std::fs::write(dir.path().join(copy), text).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_eu"))
            .args(["-t", "test-fmt-keeps-meaning", "-j", copy])
            .current_dir(dir.path())
            .bounded_output();
        let stdout = String::from_utf8(output.stdout).unwrap();
        let stderr = String::from_utf8(output.stderr).unwrap();
        assert!(
            output.status.success() && stdout.contains(r#""RESULT": "PASS""#),
            "{copy}: {stdout}{stderr}"
        );
    }
}

#[test]
fn a_parse_error_is_shown_with_its_place() {
    let dir = three_files();
    for (args, stdin, place) in [
        (&["broken.eu"][..], "", "broken.eu:2:3"),
        (&["--reformat", "broken.eu"], "", "broken.eu:2:3"),
        (&["--write", "broken.eu"], "", "broken.eu:2:3"),
        (&[], "b:\n", "<stdin>:1:3"),
    ] {
        let (code, stdout, stderr) = eu_fmt(dir.path(), args, stdin);
        assert_eq!((code, stdout.as_str()), (Some(2), ""), "{args:?}: {stderr}");
        assert!(
            stderr.contains("error: empty expression where a value was expected")
                && stderr.contains(place),
            "{args:?}: {stderr}"
        );
        assert!(!stderr.contains("EmptyExpression"), "{args:?}: {stderr}");
    }
    let broken = std::fs::read_to_string(dir.path().join("broken.eu")).unwrap();
    assert_eq!(broken, "a: 1\nb:\n");
}

#[test]
fn check_tells_an_unformatted_file_from_an_error() {
    let dir = three_files();
    for (files, expected) in [
        (&["good.eu"][..], 0),
        (&["untidy.eu"], 1),
        (&["broken.eu"], 2),
        (&["missing.eu"], 2),
        // The worst decides, in whatever order
        (&["broken.eu", "untidy.eu", "good.eu"], 2),
        (&["good.eu", "untidy.eu", "good.eu"], 1),
    ] {
        let args = [&["--check"], files].concat();
        let (code, _, stderr) = eu_fmt(dir.path(), &args, "");
        assert_eq!(code, Some(expected), "{files:?}: {stderr}");
    }
    for (stdin, expected) in [("a: 1\n", 0), ("a: 1  \n", 1), ("a:\n", 2)] {
        let (code, _, stderr) = eu_fmt(dir.path(), &["--check"], stdin);
        assert_eq!(code, Some(expected), "{stdin:?}: {stderr}");
    }
}

#[test]
fn write_changes_files_and_refuses_standard_input() {
    let dir = three_files();
    let read = |name: &str| std::fs::read_to_string(dir.path().join(name)).unwrap();

    // The file beside standard input is still written
    let (code, stdout, stderr) = eu_fmt(dir.path(), &["--write", "-", "untidy.eu"], "a: 1  \n");
    assert_eq!((code, stdout.as_str()), (Some(2), ""), "{stderr}");
    assert!(stderr.contains("--write needs a file"), "{stderr}");
    assert_eq!(read("untidy.eu"), "a: 1\n");

    let (code, stdout, stderr) = eu_fmt(dir.path(), &["--write"], "a: 1  \n");
    assert_eq!((code, stdout.as_str()), (Some(2), ""), "{stderr}");
    assert!(stderr.contains("--write needs a file"), "{stderr}");

    // `--check` writes nothing, so it may stand beside `--write`
    let (code, _, stderr) = eu_fmt(dir.path(), &["--write", "--check"], "a: 1\n");
    assert_eq!(code, Some(0), "{stderr}");
}
