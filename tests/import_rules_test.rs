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
fn an_expression_leaves_standard_input_to_a_file_that_imports_it() {
    let dir = project(&[
        ("lines.eu", b"{ import: \"s=text-stream@-\" }\nn: s count"),
        ("outer.eu", b"{ import: \"lines.eu\" }\nm: n"),
        ("in", b"not: [yaml\n: at all\n"),
    ]);
    for (file, name) in [("lines.eu", "n"), ("outer.eu", "m")] {
        let expression = format!("{{ {{ import: \"{file}\" }} r: {name} }}.r");
        let output = eu(dir.path(), &["-e", &expression, "-x", "text"], Some("in"));
        assert_prints(&output, "2");
    }
}

/// `eu main.eu -x text -e r` in a project of `files`, of which `rows` holds
/// three lines. The same when another file imports `main.eu`.
#[track_caller]
fn assert_r(files: &[(&str, &[u8])], expected: &str) {
    let mut files = files.to_vec();
    files.push(("rows", b"{\"a\":1}\n{\"a\":2}\n{\"a\":3}\n"));
    files.push(("importer.eu", b"{ import: \"main.eu\" }\ns: r"));
    let dir = project(&files);
    let output = eu(dir.path(), &["main.eu", "-x", "text", "-e", "r"], None);
    assert_prints(&output, expected);
    let output = eu(dir.path(), &["importer.eu", "-x", "text", "-e", "s"], None);
    assert_prints(&output, expected);
}

/// Run `eu` in `dir`, with the file `piped` in it as a pipe that can be read at
/// `/dev/fd/7`, and nothing on standard input.
#[cfg(unix)]
fn eu_with_pipe(dir: &Path, args: &[&str], piped: &str) -> Output {
    let script = r#"piped=$1; shift; cat "$piped" | { exec 7<&0 </dev/null; exec "$@"; }"#;
    let mut command = Command::new("sh");
    command
        .args(["-c", script, "sh", piped, env!("CARGO_BIN_EXE_eu")])
        .args(args)
        .current_dir(dir);
    run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang")
}

#[cfg(unix)]
#[test]
fn an_expression_can_import_a_pipe() {
    let dir = project(&[
        ("rows", b"k: 1\n"),
        ("data.eu", b"{ import: \"yaml@/dev/fd/7\" }\nr: k"),
    ]);
    for (import, value) in [
        ("yaml@/dev/fd/7", "k"),
        ("eu@/dev/fd/7", "k"),
        ("s=text@/dev/fd/7", "s count"),
        ("s=text-stream@/dev/fd/7", "s count"),
        ("data.eu", "r"),
    ] {
        let expression = format!("{{ {{ import: \"{import}\" }} v: {value} }}.v");
        let output = eu_with_pipe(dir.path(), &["-x", "text", "-e", &expression], "rows");
        assert_prints(&output, "1");
    }
}

#[cfg(unix)]
#[test]
fn an_expression_leaves_standard_input_to_an_import_that_names_its_path() {
    let dir = project(&[
        ("in", b"a: 1\nb: 2\n"),
        (
            "path.eu",
            b"{ import: \"s=text-stream@/dev/stdin\" }\nn: s count",
        ),
    ]);
    // Standard input is a pipe, and is also at `/dev/fd/7`.
    let script = r#"cat in | { exec 7<&0; exec "$0" -x text -e "$1"; }"#;
    for (import, value) in [
        ("s=text-stream@/dev/stdin", "s count"),
        ("s=text-stream@/dev/fd/0", "s count"),
        ("s=text-stream@/dev/fd/7", "s count"),
        ("s=yaml@/dev/stdin", "s.b"),
        ("path.eu", "n"),
    ] {
        let expression = format!("{{ {{ import: \"{import}\" }} v: {value} }}.v");
        let mut command = Command::new("sh");
        command
            .args(["-c", script, env!("CARGO_BIN_EXE_eu"), &expression])
            .current_dir(dir.path());
        let output = run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang");
        assert_prints(&output, "2");
    }
}

/// On macOS `/dev/fd/7` shares its position in the file with standard input.
#[cfg(unix)]
#[test]
fn an_expression_leaves_a_redirected_file_to_an_import_of_its_descriptor() {
    let dir = project(&[("in", b"a: 1\nb: 2\n")]);
    let script = r#"exec 7<&0; exec "$0" -x text -e "$1""#;
    let expression = "{ { import: \"s=yaml@/dev/fd/7\" } v: s.b }.v";
    let mut command = Command::new("sh");
    command
        .args(["-c", script, env!("CARGO_BIN_EXE_eu"), expression])
        .current_dir(dir.path())
        .stdin(fs::File::open(dir.path().join("in")).expect("open the input"));
    let output = run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang");
    assert_prints(&output, "2");
}

/// The two are opened apart, so each has a position of its own.
#[cfg(unix)]
#[test]
fn an_expression_reads_a_redirected_file_as_well_as_an_import_of_it() {
    let dir = project(&[("in", b"a: 1\n")]);
    let script = r#"exec "$0" -x text -e "$1" <in 7<in"#;
    let expression = "{ { import: \"s=yaml@/dev/fd/7\" } v: a + s.a }.v";
    let mut command = Command::new("sh");
    command
        .args(["-c", script, env!("CARGO_BIN_EXE_eu"), expression])
        .current_dir(dir.path());
    let output = run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang");
    assert_prints(&output, "2");
}

#[cfg(unix)]
#[test]
fn an_expression_reads_standard_input_as_well_as_another_pipe() {
    let dir = project(&[("in", b"a: 1\n"), ("other", b"b: 2\n")]);
    let script = r#"cat other | { exec 7<&0; cat in | exec "$0" -x text -e "$1"; }"#;
    let expression = "{ { import: \"s=yaml@/dev/fd/7\" } v: a + s.b }.v";
    let mut command = Command::new("sh");
    command
        .args(["-c", script, env!("CARGO_BIN_EXE_eu"), expression])
        .current_dir(dir.path());
    let output = run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang");
    assert_prints(&output, "3");
}

#[cfg(unix)]
#[test]
fn an_expression_leaves_standard_input_to_source_from_a_pipe() {
    let dir = project(&[
        ("in", b"a: 1\nb: 2\n"),
        ("piped.eu", b"{ import: \"s=text-stream@-\" }\nn: s count"),
    ]);
    let script = r#"cat piped.eu | { exec 7<&0; cat in | exec "$0" -x text -e "$1"; }"#;
    let expression = "{ { import: \"eu@/dev/fd/7\" } v: n }.v";
    let mut command = Command::new("sh");
    command
        .args(["-c", script, env!("CARGO_BIN_EXE_eu"), expression])
        .current_dir(dir.path());
    let output = run_with_deadline(command, HANG_DEADLINE).expect("eu does not hang");
    assert_prints(&output, "2");
}

#[cfg(unix)]
#[test]
fn a_pipe_cannot_be_read_as_two_streams() {
    let dir = project(&[
        ("rows", b"{\"a\":1}\n{\"a\":2}\n"),
        (
            "main.eu",
            b"` { import: \"a=text-stream@/dev/fd/7\" }\nx: a count
` { import: \"b=jsonl-stream@/dev/fd/7\" }\ny: b count",
        ),
    ]);
    let output = eu_with_pipe(dir.path(), &["main.eu"], "rows");
    assert_fails(&output, 1, "is imported as a stream more than once");
}

#[test]
fn a_file_can_be_read_as_two_kinds_of_stream() {
    let main = b"{ import: [\"a=text-stream@rows\", \"b=jsonl-stream@rows\"] }
r: [a count, b count] map(str.of) str.join-on(\" \")";
    assert_r(&[("main.eu", main)], "3 3");
}

#[test]
fn a_stream_in_scope_can_be_imported_again() {
    let two_names = b"{ import: [\"a=jsonl-stream@rows\", \"b=jsonl-stream@rows\"] }
r: [a count, b count] map(str.of) str.join-on(\" \")";
    assert_r(&[("main.eu", two_names)], "3 3");

    let x: &[u8] = b"{ import: \"rows=jsonl-stream@rows\" }\nx: rows count";
    let after = b"{ import: [\"x.eu\", \"rows=jsonl-stream@rows\"] }\nr: [x, rows count] map(str.of) str.join-on(\" \")";
    assert_r(&[("main.eu", after), ("x.eu", x)], "3 3");
    let before = b"{ import: [\"rows=jsonl-stream@rows\", \"x.eu\"] }\nr: [x, rows count] map(str.of) str.join-on(\" \")";
    assert_r(&[("main.eu", before), ("x.eu", x)], "3 3");
}

#[test]
fn standard_input_in_scope_can_be_imported_again() {
    let dir = project(&[
        ("x.eu", b"{ import: \"s=text-stream@-\" }\nx: s count"),
        (
            "main.eu",
            b"{ import: [\"x.eu\", \"t=text-stream@-\"] }\nr: [x, t count] map(str.of) str.join-on(\" \")",
        ),
        ("in", b"1\n2\n"),
    ]);
    let output = eu(
        dir.path(),
        &["main.eu", "-e", "r", "-x", "text"],
        Some("in"),
    );
    assert_prints(&output, "2 2");
}

#[test]
fn declarations_that_import_one_stream_each_have_all_of_it() {
    let streams = b"` { import: \"s=jsonl-stream@rows\" }\na: s count
` { import: \"s=jsonl-stream@rows\" }\nb: s count\nr: \"{a} {b}\"";
    assert_r(&[("main.eu", streams)], "3 3");

    let library: &[u8] = b"{ import: \"s=csv-stream@rows\" }\nn: s count";
    let through = b"` { import: \"l.eu\" }\na: n\n` { import: \"l.eu\" }\nb: n\nr: \"{a} {b}\"";
    assert_r(&[("main.eu", through), ("l.eu", library)], "2 2");
}

/// Each file imports the two before it, and half of them bind one
/// name.
#[test]
fn a_chain_of_imports_that_bind_one_name_loads_each_file_once() {
    let last = 40;
    let mut files = vec![
        ("f1.eu".to_string(), "version: 1\nv1: version".to_string()),
        ("f2.eu".to_string(), "version: 2\nv2: version".to_string()),
    ];
    for i in 3..=last {
        let (a, b) = (i - 1, i - 2);
        // Odd files bind the name for their importers, even ones pass it on.
        let own = if i % 2 == 1 {
            format!("version: {i}")
        } else {
            String::new()
        };
        files.push((
            format!("f{i}.eu"),
            format!("{{ import: [\"f{a}.eu\", \"f{b}.eu\"] }}\nv{i}: version\n{own}"),
        ));
    }
    let files: Vec<_> = files
        .iter()
        .map(|(name, text)| (name.as_str(), text.as_bytes()))
        .collect();
    let dir = project(&files);
    // The last import of f40 is f38, whose last is f36, and so on to f2.
    let expression = "\"{v40} {v39}\"";
    let output = eu(
        dir.path(),
        &["f40.eu", "-x", "text", "-e", expression],
        None,
    );
    assert_prints(&output, "2 39");
}

/// What a name brings with it, besides its value, comes back as well.
#[test]
fn a_file_imported_again_has_its_own_operators_and_monads() {
    let first = "` { precedence: 90 associates: :left }
(x +++ y): x * 10 + y
a-bind(v, f): f(\"first {v}\")
a-return(v): v
⟦{}⟧: { :monad bind: a-bind return: a-return }";
    let second = "` { precedence: 10 associates: :right }
(x +++ y): 0
b-bind(v, f): f(\"second {v}\")
b-return(v): v
⟦{}⟧: { :monad bind: b-bind return: b-return }";
    let user = "{ import: \"first.eu\" }
n: 1 + 2 +++ 3
m: ⟦ a: \"monad\" ⟧.a";
    let main = "{ import: [\"first.eu\", \"second.eu\", \"user.eu\"] }\nr: \"{n} {m}\"";
    let files: [(&str, &[u8]); 4] = [
        ("main.eu", main.as_bytes()),
        ("first.eu", first.as_bytes()),
        ("second.eu", second.as_bytes()),
        ("user.eu", user.as_bytes()),
    ];
    assert_r(&files, "24 first monad");
}

/// `a.eu` is in scope as `l` where `b.eu` imports it as `l`, and `b.eu` is
/// itself being imported as `l`.
#[test]
fn a_name_given_to_an_import_is_not_what_that_import_calls_another_by_it() {
    let files: [(&str, &[u8]); 3] = [
        ("a.eu", b"v: 1"),
        ("b.eu", b"{ import: \"l=a.eu\" }\nw: l.v"),
        ("main.eu", b"{ import: [\"l=a.eu\", \"l=b.eu\"] }\nr: l.w"),
    ];
    assert_r(&files, "1");
}

#[test]
fn data_imported_again_has_its_own_keys() {
    let files: [(&str, &[u8]); 4] = [
        ("a.yaml", b"k: 1"),
        ("b.yaml", b"k: 2"),
        ("c.eu", b"{ import: \"a.yaml\" }\nc: k"),
        (
            "main.eu",
            b"{ import: [\"a.yaml\", \"b.yaml\", \"c.eu\"] }\nr: \"{c} {k}\"",
        ),
    ];
    assert_r(&files, "1 1");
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

#[test]
fn the_keys_of_a_data_file_are_names() {
    let dir = project(&[
        ("c.toml", b"[database]\nport = 1\n"),
        ("c.edn", b"{:database {:port 1}}"),
        ("c.json", b"{\"database\": {\"port\": 1}}"),
        ("from_toml.eu", b"{ import: \"c.toml\" }\nr: database.port"),
        ("from_edn.eu", b"{ import: \"c.edn\" }\nr: database.port"),
    ]);
    for (input, expression) in [
        ("c.toml", "database.port"),
        ("c.edn", "database.port"),
        ("c.json", "database.port"),
        ("c=c.toml", "c.database.port"),
        ("from_toml.eu", "r"),
        ("from_edn.eu", "r"),
    ] {
        let args = [input, "-e", expression, "-x", "text"];
        assert_prints(&eu(dir.path(), &args, None), "1");
    }
}

/// Several inputs are one program, so a bracket pair is as visible in those
/// after its own as any other name.
#[test]
fn a_bracket_pair_reaches_the_inputs_after_its_own() {
    let dir = project(&[
        // for lists, with the functions of the monad in place or elsewhere
        (
            "list.eu",
            "⟦{}⟧: { :monad bind(m, f): m mapcat(f)  return(v): [v] }".as_bytes(),
        ),
        (
            "named-functions.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n⟦{}⟧: { :monad bind: lb  return: lr }".as_bytes(),
        ),
        ("imports-it.eu", b"{ import: \"named-functions.eu\" }\na: 1"),
        // for a value as it is
        (
            "identity.eu",
            "ib(m, f): f(m)\nir(v): v\n⟦{}⟧: { :monad bind: ib  return: ir }".as_bytes(),
        ),
        ("function.eu", "⟦x⟧: x count".as_bytes()),
        // what hides none of the above from the next input
        ("as-name.eu", b"{ import: \"n=list.eu\" }\na: 1"),
        (
            "nested.eu",
            "n: { ⟦{}⟧: { :monad bind(m, f): f(m)  return(v): v }  q: ⟦ x: 1 ⟧.x }".as_bytes(),
        ),
        (
            "nested-function.eu",
            "n: { ⟦x⟧: x count  q: ⟦ 7 8 ⟧ }".as_bytes(),
        ),
        ("declaration.eu", b"` { import: \"function.eu\" }\na: 1"),
        (
            "taken-apart.eu",
            b"` { import: \"function.eu\" }\n[a, b]: [1, 2]",
        ),
    ]);
    let block = "⟦ x: [1, 2] ⟧.(x count) str.of";
    let list = "⟦ x: [1, 2] ⟧.(x + 1) map(str.of) str.join-on(\",\")";
    let call = "⟦ 5 6 7 ⟧";
    for (inputs, expression, expected) in [
        (&["list.eu"][..], list, "2,3"),
        (&["named-functions.eu"], list, "2,3"),
        (&["imports-it.eu"], list, "2,3"),
        // The last to declare it is the one that counts.
        (&["named-functions.eu", "identity.eu"], block, "2"),
        (&["identity.eu", "list.eu"], list, "2,3"),
        (&["list.eu", "function.eu"], call, "3"),
        (&["function.eu", "list.eu"], list, "2,3"),
        // One that is not in scope does not count.
        (&["function.eu", "n=list.eu"], call, "3"),
        (&["function.eu", "as-name.eu"], call, "3"),
        (&["function.eu", "nested.eu"], call, "3"),
        (&["named-functions.eu", "nested.eu"], list, "2,3"),
        (&["list.eu", "nested-function.eu"], list, "2,3"),
        (&["list.eu", "nested-function.eu"], "n.q", "2"),
        (&["list.eu", "declaration.eu"], list, "2,3"),
        (&["list.eu", "taken-apart.eu"], list, "2,3"),
        // An input that is given again is the last to declare it.
        (
            &["named-functions.eu", "identity.eu", "named-functions.eu"],
            list,
            "2,3",
        ),
        (&["list.eu", "function.eu", "list.eu"], list, "2,3"),
    ] {
        let args = [inputs, &["-e", expression, "-x", "text"]].concat();
        eprintln!("{args:?}");
        assert_prints(&eu(dir.path(), &args, None), expected);
    }
}

/// An input's own bracket pair is the one that it uses, also before the
/// declaration.
#[test]
fn an_input_uses_its_own_bracket_pair_over_an_earlier_one() {
    let dir = project(&[
        (
            "list.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n⟦{}⟧: { :monad bind: lb  return: lr }".as_bytes(),
        ),
        (
            "monad.eu",
            "r: ⟦ x: [5] ⟧.(x count)\n⟦{}⟧: { :monad bind(m, f): f(m)  return(v): v }".as_bytes(),
        ),
        (
            "elsewhere.eu",
            "m: { bind(m, f): f(m)  return(v): v }\nr: ⟦ x: [5] ⟧.(x count)\n\
             ⟦{}⟧: { :monad namespace: m }"
                .as_bytes(),
        ),
        ("function.eu", "r: ⟦ 5 6 ⟧\n⟦x⟧: x count".as_bytes()),
        (
            "in-parentheses.eu",
            "r: ⟦ x: [5] ⟧.(x count)\n⟦{}⟧: ({ (:monad) bind(m, f): f(m)  return(v): v })"
                .as_bytes(),
        ),
        (
            "elsewhere-in-parentheses.eu",
            "m: { bind(m, f): f(m)  return(v): v }\nr: ⟦ x: [5] ⟧.(x count)\n\
             ⟦{}⟧: { :monad namespace: (m) }"
                .as_bytes(),
        ),
        // after the dot of the block that declares it
        (
            "after-dot.eu",
            "r: { ⟦{}⟧: { :monad bind(m, f): f(m)  return(v): v }  a: [5] }.(⟦ x: a ⟧.(x count))"
                .as_bytes(),
        ),
        (
            "after-dot-imports.eu",
            "ib(m, f): f(m)\nir(v): v\n\
             r: { { import: \"identity.eu\" } a: [5] }.(⟦ x: a ⟧.(x count))"
                .as_bytes(),
        ),
        // an import that only `r` sees
        (
            "imports-it.eu",
            "` { import: \"identity.eu\" }\nr: ⟦ x: [5] ⟧.(x count)".as_bytes(),
        ),
        (
            "identity.eu",
            "ib(m, f): f(m)\nir(v): v\n⟦{}⟧: { :monad bind: ib  return: ir }".as_bytes(),
        ),
    ]);
    for (own, expected) in [
        ("monad.eu", "1"),
        ("elsewhere.eu", "1"),
        ("in-parentheses.eu", "1"),
        ("elsewhere-in-parentheses.eu", "1"),
        ("after-dot.eu", "1"),
        ("after-dot-imports.eu", "1"),
        ("function.eu", "2"),
        ("imports-it.eu", "1"),
    ] {
        // and with no earlier one
        for inputs in [&["list.eu", own][..], &[own]] {
            let args = [inputs, &["-e", "r", "-x", "text"]].concat();
            assert_prints(&eu(dir.path(), &args, None), expected);
        }
    }
}

/// `--collect-as` keeps its inputs apart, and a named input's names are
/// reached through its name.
#[test]
fn a_bracket_pair_does_not_reach_where_its_name_does_not() {
    let dir = project(&[
        (
            "list.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n⟦{}⟧: { :monad bind: lb  return: lr }".as_bytes(),
        ),
        ("use.eu", "r: ⟦ x: [1, 2] ⟧.(x + 1)".as_bytes()),
        (
            "after-block.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n\
             b: { ⟦{}⟧: { :monad bind: lb  return: lr }  a: 1 }\n\
             r: ⟦ x: [1, 2] ⟧.(x + 1)"
                .as_bytes(),
        ),
        (
            "after-dot.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n\
             b: { ⟦{}⟧: { :monad bind: lb  return: lr }  a: [1] }.(⟦ x: a ⟧.[x])\n\
             r: ⟦ x: [1, 2] ⟧.(x + 1)"
                .as_bytes(),
        ),
        (
            "after-dot-beside.eu",
            "lb(m, f): m mapcat(f)\nlr(v): [v]\n\
             r: [{ ⟦{}⟧: { :monad bind: lb  return: lr }  a: [1] }.(a), ⟦ x: [1] ⟧.[x]]"
                .as_bytes(),
        ),
        (
            "after-import.eu",
            "` { import: \"list.eu\" }\na: 1\nr: ⟦ x: [1, 2] ⟧.(x + 1)".as_bytes(),
        ),
        (
            "after-taken-apart.eu",
            "` { import: \"list.eu\" }\n[a, b]: [1, 2]\nr: ⟦ x: [1, 2] ⟧.(x + 1)".as_bytes(),
        ),
        (
            "no-monad.eu",
            "r: ⟦ x: [1, 2] ⟧.(x + 1)\n⟦{}⟧: { a: 1 }".as_bytes(),
        ),
        (
            "other-mark.eu",
            "r: ⟦ x: [1, 2] ⟧.(x + 1)\n⟦{}⟧: { :suppress a: 1 }".as_bytes(),
        ),
    ]);
    for args in [
        &["n=list.eu", "use.eu"][..],
        &["-c", "all", "list.eu", "use.eu"],
        // Inside one file, it ends with the block or declaration.
        &["after-block.eu"],
        &["after-dot.eu"],
        &["after-dot-beside.eu"],
        &["after-import.eu"],
        &["after-taken-apart.eu"],
        // A pair of its own that is for no monad hides an earlier one.
        &["list.eu", "no-monad.eu"],
        &["list.eu", "other-mark.eu"],
    ] {
        let output = eu(dir.path(), args, None);
        assert_fails(&output, 1, "inside non-monad bracket pair '⟦⟧'");
    }
}

/// When one file stops the check of them all, each is checked by itself. What
/// is then missing from a file, as it is in one before it, is not its mistake.
#[test]
fn a_check_does_not_blame_a_file_for_an_earlier_ones_bracket_pair() {
    let dir = project(&[
        (
            "list.eu",
            "⟦{}⟧: { :monad bind(m, f): m mapcat(f)  return(v): [v] }".as_bytes(),
        ),
        ("use.eu", "r: ⟦ x: [1, 2] ⟧.(x + 1)".as_bytes()),
        ("repeat.eu", b"a: 1\na: 2"),
    ]);
    let files = ["check", "list.eu", "use.eu", "repeat.eu"];
    let output = eu(dir.path(), &files[..3], None);
    assert!(output.status.success(), "{output:?}");
    let output = eu(dir.path(), &files, None);
    assert_fails(&output, 1, "repeat.eu:2:1");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!stderr.contains("use.eu"), "{stderr}");
    // Where no file declares it, it is a mistake.
    fs::write(dir.path().join("list.eu"), "a: 1").unwrap();
    for files in [&["check", "use.eu"], &files[..3]] {
        let output = eu(dir.path(), files, None);
        assert_fails(&output, 1, "inside non-monad bracket pair");
    }
}
