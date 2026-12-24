//! The tree-sitter grammar's character classes must be the rowan lexer's
//! (eu-ioz21.9, eu-fbyk).
//!
//! `editors/tree-sitter-eucalypt/src/scanner.c` decides where a declaration
//! starts by looking ahead for `name:`. It used to classify identifier
//! characters with `iswalpha()`, which follows the C locale: a native build
//! (Emacs, Neovim, the tree-sitter CLI) saw no non-ASCII letter as an
//! identifier, while the WASM build (emscripten's locale-independent libc)
//! did, so a block of Greek-named declarations parsed differently in each.
//!
//! The scanner now carries range tables generated from the rowan lexer's own
//! predicates (`is_normal_start`, `is_normal_continuation`, `is_oper_start`,
//! `is_oper_continuation` and `char::is_whitespace`), between `BEGIN GENERATED` / `END GENERATED`
//! markers, with the Unicode version of the toolchain that generated them.
//! This test regenerates them and fails if `scanner.c` differs. Under a
//! toolchain with another Unicode version (`char::UNICODE_VERSION`) only the
//! code points whose class does not hang on the Unicode version are compared
//! — those below U+0100 and every character literal the lexer's predicates
//! match by hand (such as `•`, read from `lex.rs`) — so a Rust release that
//! moves Unicode does not fail unrelated work.
//!
//! `grammar.js` tokenises operators itself, so it carries the scanner's two
//! operator tables again as regular expression classes, between markers of
//! their own. They must be exactly the scanner's, under any toolchain.
//!
//! Rewrite both files, under the Rust stable
//! that CI uses, with
//!
//! ```text
//! EU_UPDATE_SCANNER_TABLES=1 cargo test --test tree_sitter_scanner_tables_test
//! ```
//!
//! then regenerate the parser and rebuild the WASM (`npx tree-sitter generate`
//! and `npm run build-wasm` in the grammar directory).

use eucalypt::syntax::rowan::lex::{
    is_normal_continuation, is_normal_start, is_oper_continuation, is_oper_start,
};
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

const BEGIN: &str = "// BEGIN GENERATED CHARACTER TABLES";
const END: &str = "// END GENERATED CHARACTER TABLES";

const JS_BEGIN: &str = "// BEGIN GENERATED OPERATOR CHARACTERS";
const JS_END: &str = "// END GENERATED OPERATOR CHARACTERS";

fn grammar_file(name: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("editors/tree-sitter-eucalypt")
        .join(name)
}

/// The byte range of the block of `source` from `begin` to `end`, both
/// markers included.
fn block(source: &str, begin: &str, end: &str) -> std::ops::Range<usize> {
    let start = source.find(begin).unwrap_or_else(|| panic!("no {begin}"));
    let stop = source.find(end).unwrap_or_else(|| panic!("no {end}")) + end.len();
    start..stop
}

/// Can `c` start an operator, given that the lexer first tries it as the
/// start of a name?
fn starts_operator(c: char) -> bool {
    is_oper_start(c) && !is_normal_start(c)
}

/// The maximal ranges of code points satisfying `pred`.
fn ranges(pred: fn(char) -> bool) -> Vec<(u32, u32)> {
    let mut out: Vec<(u32, u32)> = Vec::new();
    for c in (0..=char::MAX as u32).filter_map(char::from_u32) {
        if !pred(c) {
            continue;
        }
        let cp = c as u32;
        match out.last_mut() {
            Some((_, hi)) if *hi + 1 == cp => *hi = cp,
            _ => out.push((cp, cp)),
        }
    }
    out
}

fn table(out: &mut String, name: &str, source: &str, pred: fn(char) -> bool) {
    let rs = ranges(pred);
    writeln!(out, "// {source}").unwrap();
    writeln!(out, "static const CharRange {name}[{}] = {{", rs.len()).unwrap();
    for chunk in rs.chunks(4) {
        let line: Vec<String> = chunk
            .iter()
            .map(|(lo, hi)| format!("{{0x{lo:04X}, 0x{hi:04X}}}"))
            .collect();
        writeln!(out, "    {},", line.join(", ")).unwrap();
    }
    writeln!(out, "}};").unwrap();
}

fn generated() -> String {
    let mut out = String::new();
    writeln!(out, "{BEGIN}").unwrap();
    writeln!(
        out,
        "// Generated from the rowan lexer by tests/tree_sitter_scanner_tables_test.rs.\n\
         // Do not edit: regenerate with\n\
         //   EU_UPDATE_SCANNER_TABLES=1 cargo test --test tree_sitter_scanner_tables_test"
    )
    .unwrap();
    let (major, minor, update) = char::UNICODE_VERSION;
    writeln!(out, "// Unicode {major}.{minor}.{update}").unwrap();
    writeln!(out).unwrap();
    table(
        &mut out,
        "IDENTIFIER_START",
        "is_normal_start in src/syntax/rowan/lex.rs",
        is_normal_start,
    );
    writeln!(out).unwrap();
    table(
        &mut out,
        "IDENTIFIER_CONT",
        "is_normal_continuation in src/syntax/rowan/lex.rs",
        is_normal_continuation,
    );
    writeln!(out).unwrap();
    table(
        &mut out,
        "OPERATOR_START",
        "is_oper_start and not is_normal_start in src/syntax/rowan/lex.rs",
        starts_operator,
    );
    writeln!(out).unwrap();
    table(
        &mut out,
        "OPERATOR_CONT",
        "is_oper_continuation in src/syntax/rowan/lex.rs",
        is_oper_continuation,
    );
    writeln!(out).unwrap();
    table(
        &mut out,
        "WHITESPACE",
        "char::is_whitespace, as the rowan lexer uses",
        char::is_whitespace,
    );
    write!(out, "{END}").unwrap();
    out
}

/// The `// Unicode x.y.z` line of a generated block.
fn unicode_line(block: &str) -> Option<&str> {
    block.lines().find(|l| l.starts_with("// Unicode "))
}

/// Each table's name and ranges, read back from a generated block.
fn parse_tables(block: &str) -> Vec<(String, Vec<(u32, u32)>)> {
    let hex = |s: &str| u32::from_str_radix(s.trim().trim_start_matches("0x"), 16).unwrap();
    let mut tables: Vec<(String, Vec<(u32, u32)>)> = Vec::new();
    for line in block.lines() {
        if let Some(rest) = line.strip_prefix("static const CharRange ") {
            let name = rest.split('[').next().unwrap().to_string();
            tables.push((name, Vec::new()));
        } else if let Some((_, ranges)) = tables.last_mut() {
            for pair in line.split('{').skip(1) {
                let pair = pair.split('}').next().unwrap();
                let (lo, hi) = pair.split_once(',').unwrap();
                ranges.push((hex(lo), hex(hi)));
            }
        }
    }
    tables
}

/// The two operator tables of `scanner_block` as the character classes
/// `grammar.js` builds its operator token from.
fn generated_js(scanner_block: &str) -> String {
    let tables = parse_tables(scanner_block);
    let mut out = String::new();
    writeln!(out, "{JS_BEGIN}").unwrap();
    writeln!(
        out,
        "// Generated from src/scanner.c's tables by\n\
         // tests/tree_sitter_scanner_tables_test.rs. Do not edit: regenerate with\n\
         //   EU_UPDATE_SCANNER_TABLES=1 cargo test --test tree_sitter_scanner_tables_test"
    )
    .unwrap();
    for name in ["OPERATOR_START", "OPERATOR_CONT"] {
        let (_, ranges) = tables
            .iter()
            .find(|(n, _)| n == name)
            .unwrap_or_else(|| panic!("scanner.c has no {name} table"));
        writeln!(out, "const {name} = [").unwrap();
        for chunk in ranges.chunks(4) {
            let line: String = chunk
                .iter()
                .map(|(lo, hi)| {
                    if lo == hi {
                        format!("\\\\u{{{lo:04X}}}")
                    } else {
                        format!("\\\\u{{{lo:04X}}}-\\\\u{{{hi:04X}}}")
                    }
                })
                .collect();
            writeln!(out, "  '{line}',").unwrap();
        }
        writeln!(out, "].join('');").unwrap();
    }
    write!(out, "{JS_END}").unwrap();
    out
}

/// Each table's name, with which of `probes` it contains.
fn probe_tables(block: &str, probes: &[u32]) -> Vec<(String, Vec<u32>)> {
    parse_tables(block)
        .into_iter()
        .map(|(name, ranges)| {
            let members = probes
                .iter()
                .copied()
                .filter(|cp| ranges.iter().any(|(lo, hi)| lo <= cp && cp <= hi))
                .collect();
            (name, members)
        })
        .collect()
}

/// The character literals in the bodies of the lexer's identifier
/// predicates: the cases it decides by hand rather than by Unicode property.
fn hand_written_chars() -> Vec<u32> {
    let lex =
        fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("src/syntax/rowan/lex.rs"))
            .expect("cannot read src/syntax/rowan/lex.rs");
    let mut found = Vec::new();
    for name in ["is_normal_start", "is_normal_continuation"] {
        let head = format!("pub fn {name}(");
        let body = &lex[lex
            .find(&head)
            .unwrap_or_else(|| panic!("no {name} in lex.rs"))..];
        let body = &body[..body.find("\n}").expect("unterminated function")];
        let mut rest = body;
        while let Some(i) = rest.find('\'') {
            let after = &rest[i + 1..];
            let mut chars = after.chars();
            if let (Some(c), Some('\'')) = (chars.next(), chars.next()) {
                found.push(c as u32);
                rest = &after[c.len_utf8() + 1..];
            } else {
                rest = after;
            }
        }
    }
    assert!(
        found.contains(&0x2022),
        "found no '•' arm in is_normal_start"
    );
    found
}

/// Code points whose class does not depend on the Unicode version.
fn stable_probes() -> Vec<u32> {
    let mut probes: Vec<u32> = (0..0x100).collect();
    probes.extend(hand_written_chars());
    probes.sort_unstable();
    probes.dedup();
    probes
}

const REGENERATE: &str = "regenerate with `EU_UPDATE_SCANNER_TABLES=1 cargo test --test \
    tree_sitter_scanner_tables_test` under the Rust stable CI uses, then run `npm ci && npx \
    tree-sitter generate && npm run build-wasm` in editors/tree-sitter-eucalypt and commit \
    grammar.js, src/, tree-sitter-eucalypt.wasm and wasm-manifest.json";

/// Replace the block of `path` between `begin` and `end` with `text`.
fn rewrite(path: &Path, begin: &str, end: &str, text: &str) {
    let mut source = fs::read_to_string(path).expect("cannot read grammar file");
    let range = block(&source, begin, end);
    if source[range.clone()] != *text {
        source.replace_range(range, text);
        fs::write(path, source).expect("cannot write grammar file");
    }
}

/// One test for both files, so that updating them happens in order:
/// `grammar.js` is generated from the updated `scanner.c`.
#[test]
fn grammar_character_tables_match_rowan_lexer() {
    let scanner_path = grammar_file("src/scanner.c");
    let grammar_path = grammar_file("grammar.js");
    if std::env::var_os("EU_UPDATE_SCANNER_TABLES").is_some() {
        let tables = generated();
        rewrite(&scanner_path, BEGIN, END, &tables);
        rewrite(&grammar_path, JS_BEGIN, JS_END, &generated_js(&tables));
    }

    let scanner = fs::read_to_string(&scanner_path).expect("cannot read scanner.c");
    let current = &scanner[block(&scanner, BEGIN, END)];

    let grammar = fs::read_to_string(&grammar_path).expect("cannot read grammar.js");
    assert!(
        grammar[block(&grammar, JS_BEGIN, JS_END)] == generated_js(current),
        "the operator characters in editors/tree-sitter-eucalypt/grammar.js are not \
         src/scanner.c's; {REGENERATE}"
    );

    let expected = generated();
    if current == expected {
        return;
    }
    let recorded = unicode_line(current).expect("scanner.c's tables record no Unicode version");
    let toolchain = unicode_line(&expected).unwrap();
    if recorded != toolchain {
        // Another Unicode version: compare only what does not depend on it.
        let probes = stable_probes();
        assert_eq!(
            probe_tables(current, &probes),
            probe_tables(&expected, &probes),
            "the character tables in editors/tree-sitter-eucalypt/src/scanner.c are not \
             the rowan lexer's below U+0100 or for its hand-written cases; {REGENERATE}"
        );
        eprintln!(
            "note: scanner.c's character tables are for {}, this toolchain has {}; \
             compared below U+0100 and for the lexer's hand-written cases only. To follow it, {REGENERATE}",
            &recorded[3..],
            &toolchain[3..]
        );
        return;
    }
    panic!(
        "the character tables in editors/tree-sitter-eucalypt/src/scanner.c are not the \
         rowan lexer's; {REGENERATE}"
    );
}
