//! WASM API for eucalypt — browser-facing evaluation interface.
//!
//! This module exposes a minimal JS API via wasm-bindgen:
//!
//! - `evaluate(source, format)` — evaluate eucalypt source and return JSON
//! - `evaluate_expr(source, format)` — the same, parsing the source as an
//!   expression (like CLI `-e`)
//! - `evaluate_with_options(source, format, options)` and
//!   `evaluate_expr_with_options(source, format, options)` — the same, with
//!   options given as a JSON string; every key is optional and an unknown
//!   key is an error:
//!
//!   ```json
//!   { "files": { "helpers.eu": "double(x): x * 2", "input.txt": "1\n2\n" },
//!     "max_steps": 5000000 }
//!   ```
//!
//!   `files` are files that `import` resolves against, by relative path
//!   (`.` and `..` resolved; an absolute path, and the names embedded code
//!   uses in error locations — `<input>`, `prelude`, `build-meta.yaml`,
//!   `resource:...` — are refused). They are found before the embedded
//!   libraries, so a supplied `reflect.eu` replaces the embedded one, also
//!   where an embedded library imports it by that name (as `contract.eu`
//!   does); an embedded library that imports another as `resource:<name>`
//!   (as `state.eu` imports lens) always gets the embedded one. An absolute
//!   import never reaches a supplied file. As in the CLI, an import
//!   resolves as written, then relative to the directory of each importing
//!   file, outermost first. One written import that would
//!   reach two different files is an error, as is an import cycle. Other
//!   formats are read as data by extension or by an explicit format
//!   (`text@input.txt`). `max_steps` is the step limit (default
//!   1,000,000): a program that runs longer fails with a "did not
//!   terminate" error instead of hanging the tab.
//! - `formats()` — return a JSON array of supported output format names
//!
//! The actual evaluation pipeline lives in [`crate::wasm_pipeline`] so it can
//! be tested on native targets.  This module is a thin wrapper that converts
//! the pipeline result into the JSON envelope that JS callers expect.

use wasm_bindgen::prelude::*;

use crate::wasm_pipeline;

/// Result of evaluating eucalypt source, serialised as JSON for JS callers.
///
/// On success:
/// ```json
/// { "success": true, "output": "---\nhello: world\n" }
/// ```
/// On failure:
/// ```json
/// { "success": false, "error": { "message": "...", "location": { ... } } }
/// ```
/// A location names its `file`: `<input>` for the source evaluated, else
/// a supplied file's path, or `resource:<name>` for an embedded library.
#[derive(serde::Serialize)]
struct EvalResult {
    success: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    output: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    error: Option<ErrorInfo>,
}

#[derive(serde::Serialize)]
struct ErrorInfo {
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    location: Option<WasmSourceLocation>,
    #[serde(skip_serializing_if = "Option::is_none")]
    notes: Option<Vec<String>>,
}

#[derive(serde::Serialize)]
struct WasmSourceLocation {
    file: String,
    line: usize,
    column: usize,
    end_line: usize,
    end_column: usize,
}

/// Evaluate a eucalypt unit (declarations) and return the result as JSON.
///
/// Input is parsed as a unit — the same as a `.eu` file.  This is the
/// default mode for the playground.
///
/// # Arguments
/// * `source` — eucalypt source code (declarations, like a `.eu` file)
/// * `format` — output format: `"yaml"`, `"json"`, `"toml"`, `"text"`, `"edn"`, `"html"`
///
/// # Returns
/// A JSON string containing an `EvalResult`.
#[wasm_bindgen]
pub fn evaluate(source: &str, format: &str) -> String {
    wrap_result(wasm_pipeline::evaluate_unit(source, format))
}

/// Evaluate a eucalypt expression and return the result as JSON.
///
/// Input is parsed as a bare expression — the same as CLI `-e`.
#[wasm_bindgen]
pub fn evaluate_expr(source: &str, format: &str) -> String {
    wrap_result(wasm_pipeline::evaluate_expr(source, format))
}

/// Evaluate a eucalypt unit with options (a JSON string: `files` for
/// imports and `max_steps`; see the module documentation) and return the
/// result as JSON. Invalid options give a failure result.
#[wasm_bindgen]
pub fn evaluate_with_options(source: &str, format: &str, options: &str) -> String {
    wrap_result(
        wasm_pipeline::EvalOptions::from_json(options)
            .and_then(|o| wasm_pipeline::evaluate_unit_with(source, format, &o)),
    )
}

/// Evaluate a eucalypt expression with options, as
/// [`evaluate_with_options`] does a unit.
#[wasm_bindgen]
pub fn evaluate_expr_with_options(source: &str, format: &str, options: &str) -> String {
    wrap_result(
        wasm_pipeline::EvalOptions::from_json(options)
            .and_then(|o| wasm_pipeline::evaluate_expr_with(source, format, &o)),
    )
}

fn wrap_result(outcome: Result<String, wasm_pipeline::PipelineError>) -> String {
    let result = match outcome {
        Ok(output) => EvalResult {
            success: true,
            output: Some(output),
            error: None,
        },
        Err(e) => EvalResult {
            success: false,
            output: None,
            error: Some(ErrorInfo {
                message: e.message,
                location: e.location.map(|loc| WasmSourceLocation {
                    file: loc.file,
                    line: loc.line,
                    column: loc.column,
                    end_line: loc.end_line,
                    end_column: loc.end_column,
                }),
                notes: e.notes,
            }),
        },
    };

    serde_json::to_string(&result).unwrap_or_else(|e| {
        format!(r#"{{"success":false,"error":{{"message":"serialisation error: {e}"}}}}"#)
    })
}

/// Return the list of supported output formats as a JSON array string.
#[wasm_bindgen]
pub fn formats() -> String {
    r#"["yaml","json","toml","text","edn","html"]"#.to_string()
}

#[cfg(test)]
#[cfg(target_arch = "wasm32")]
mod wasm_tests {
    use super::*;
    use crate::common::depth::{
        MAX_EXPRESSION_DEPTH, MAX_OUTPUT_DEPTH, MAX_PARALLEL_DEPTH, MAX_TYPE_DEPTH,
    };
    use wasm_bindgen_test::*;

    #[wasm_bindgen_test]
    fn test_evaluate_unit() {
        let result = evaluate("x: 1", "json");
        let parsed: serde_json::Value =
            serde_json::from_str(&result).expect("evaluate should return valid JSON");
        assert_eq!(parsed["success"], true);
        let output = parsed["output"].as_str().expect("should have output");
        let output_parsed: serde_json::Value =
            serde_json::from_str(output.trim()).expect("output should be valid JSON");
        assert_eq!(output_parsed["x"], 1);
    }

    #[wasm_bindgen_test]
    fn test_evaluate_expr() {
        let result = evaluate_expr("{x: 1}", "json");
        let parsed: serde_json::Value =
            serde_json::from_str(&result).expect("evaluate_expr should return valid JSON");
        assert_eq!(parsed["success"], true);
        let output = parsed["output"].as_str().expect("should have output");
        let output_parsed: serde_json::Value =
            serde_json::from_str(output.trim()).expect("output should be valid JSON");
        assert_eq!(output_parsed["x"], 1);
    }

    #[wasm_bindgen_test]
    fn test_evaluate_parse_error() {
        let result = evaluate("{{{{", "json");
        let parsed: serde_json::Value =
            serde_json::from_str(&result).expect("evaluate should return valid JSON even on error");
        // Under resilient parsing the partial tree may evaluate (success: true)
        // or fail at a later stage (success: false).  Both are acceptable.
        // When success is false, parse errors must appear in the error message
        // or notes so the caller has enough context to diagnose the problem.
        if parsed["success"].as_bool() == Some(false) {
            let message = parsed["error"]["message"].as_str().unwrap_or("");
            let notes_contain_parse = parsed["error"]["notes"]
                .as_array()
                .map(|ns| {
                    ns.iter()
                        .any(|n| n.as_str().unwrap_or("").to_lowercase().contains("parse"))
                })
                .unwrap_or(false);
            assert!(
                message.to_lowercase().contains("parse") || notes_contain_parse,
                "on failure, parse errors must appear in message or notes; got: {parsed}"
            );
        }
    }

    /// An array shape that fits the heap's largest object (u32::MAX bytes)
    /// but not wasm32's `isize::MAX` is reported as too large, not a
    /// "capacity overflow" panic when ndarray allocates it.
    #[wasm_bindgen_test]
    fn test_oversized_array_is_an_error_not_a_panic() {
        let result = evaluate("x: arr.zeros[300000000]", "json");
        let parsed: serde_json::Value =
            serde_json::from_str(&result).expect("evaluate should return valid JSON");
        assert_eq!(parsed["success"], false, "got: {parsed}");
        let message = parsed["error"]["message"].as_str().unwrap_or("");
        assert!(
            message.contains("too many elements") && message.contains("268435455"),
            "expected the array-too-large error; got: {parsed}"
        );
    }

    #[wasm_bindgen_test]
    fn test_evaluate_with_options_imports_a_supplied_file() {
        let options = r#"{"files": {"helpers.eu": "double(x): x * 2"}, "max_steps": 5000000}"#;
        let result =
            evaluate_with_options(r#"{ import: "helpers.eu" } x: double(21)"#, "json", options);
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert_eq!(parsed["success"], true, "got: {parsed}");
        let output: serde_json::Value =
            serde_json::from_str(parsed["output"].as_str().unwrap().trim()).unwrap();
        assert_eq!(output["x"], 42);
    }

    #[wasm_bindgen_test]
    fn test_evaluate_expr_with_options_step_limit() {
        let result = evaluate_expr_with_options("1 + 2", "json", r#"{"max_steps": 5}"#);
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert_eq!(parsed["success"], false, "got: {parsed}");
        let message = parsed["error"]["message"].as_str().unwrap_or("");
        assert!(message.contains("after 5 steps"), "got: {parsed}");
    }

    #[wasm_bindgen_test]
    fn test_evaluate_with_options_reports_bad_options() {
        let result = evaluate_with_options("x: 1", "json", r#"{"maxSteps": 5}"#);
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert_eq!(parsed["success"], false, "got: {parsed}");
        let message = parsed["error"]["message"].as_str().unwrap_or("");
        assert!(message.starts_with("invalid options"), "got: {parsed}");
    }

    /// The message and location of the error evaluating `source` gives.
    fn error_of(source: &str) -> (String, serde_json::Value) {
        let result = evaluate_with_options(source, "json", r#"{"max_steps": 50000000}"#);
        let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
        assert_eq!(parsed["success"], false, "got: {parsed}");
        let message = parsed["error"]["message"].as_str().unwrap();
        (message.to_string(), parsed["error"]["location"].clone())
    }

    /// Source nested past the limit is an error with a location. The host's
    /// stack is much smaller than the one `eu` gives itself, and overflowing
    /// it is a trap that takes the whole module down (eu-szq54).
    #[wasm_bindgen_test]
    fn test_source_nested_too_deeply_is_an_error_not_a_trap() {
        let nest = |open: &str, close: &str, n: usize| {
            format!("f(x): x\nx: {}1{}", open.repeat(n), close.repeat(n))
        };
        for n in [MAX_EXPRESSION_DEPTH + 1, 3_000, 100_000] {
            for (open, close) in [
                ("", " + 1"),
                ("", " f"),
                ("∸ ", ""),
                ("[", "]"),
                ("[", ""),
                ("(", ")"),
                ("f(", ")"),
                ("{a: ", "}"),
                ("{a: ", "}.a"),
                ("{g(x): ", "}"),
            ] {
                let (message, location) = error_of(&nest(open, close, n));
                assert_eq!(
                    message,
                    format!(
                        "expression nested too deeply: more than {MAX_EXPRESSION_DEPTH} levels"
                    ),
                    "{n} of {open:?} {close:?}"
                );
                assert_eq!(location["file"], "<input>", "{n} of {open:?} {close:?}");
                assert_eq!(location["line"], 2, "{n} of {open:?} {close:?}");
            }
        }
    }

    /// Levels that one pair of brackets adds are counted before anything
    /// recurses over them: the binds of monadic blocks, which add up when the
    /// blocks nest, and functions defined in blocks.
    #[wasm_bindgen_test]
    fn test_nested_blocks_of_many_levels_are_an_error_not_a_trap() {
        let binds = "a: 1 ".repeat(MAX_EXPRESSION_DEPTH / 2 - 10);
        let monadic = format!("{{ :let {binds} z: ");
        let returned = format!("{{ :let {binds} }}.(");
        let implicit = format!("{{ :m {binds} z: ");
        for (open, close) in [
            (monadic.as_str(), " }.(z)"),
            (returned.as_str(), ")"),
            (implicit.as_str(), " }"),
            ("{ ` \"d\" g(y): y + ", " }.g(1)"),
            (
                "{ ` \"d\" g([a, b], {c d: e}): a + ",
                " }.g([1, 2], {c: 1 d: 2})",
            ),
        ] {
            for n in [MAX_EXPRESSION_DEPTH / 2, MAX_EXPRESSION_DEPTH - 1] {
                let (message, location) = error_of(&format!(
                    "` {{ monad: true }}\nm: {{ bind(v, f): f(v) return(v): v }}\nx: {}1{}",
                    open.repeat(n),
                    close.repeat(n)
                ));
                let expected = format!(
                    "expression nested too deeply: more than {MAX_EXPRESSION_DEPTH} levels"
                );
                assert_eq!(message, expected, "{n} of {open:.40}");
                assert_eq!(location["line"], 3, "{n} of {open:.40}");
            }
        }
    }

    /// The limit holds for supplied files, whatever their format, and is
    /// reported in the file.
    #[wasm_bindgen_test]
    fn test_file_nested_too_deeply_is_an_error_not_a_trap() {
        // Each block holds the one before, by an alias.
        let aliases = |n: usize| {
            let blocks: Vec<String> = (1..n)
                .map(|i| format!("a{i}: &a{i} {{x: *a{}}}\n", i - 1))
                .collect();
            format!("a0: &a0 {{x: 1}}\n{}", blocks.concat())
        };
        let yaml = |n: usize| {
            let keys: Vec<String> = (0..n).map(|i| format!("{}a:", " ".repeat(i))).collect();
            format!("{} 1", keys.join("\n"))
        };
        let nest =
            |open: &str, close: &str, n: usize| format!("{}1{}", open.repeat(n), close.repeat(n));
        for n in [MAX_EXPRESSION_DEPTH + 1, 3_000] {
            for (name, text) in [
                ("d.eu", format!("a: {}", nest("[", "]", n))),
                ("d.yaml", yaml(n)),
                ("s.yaml", nest("- ", "", n)),
                ("a.yaml", aliases(n)),
                ("d.toml", format!("a = {}", nest("[", "]", n))),
                ("k.toml", format!("{}a = 1", "a.".repeat(n))),
                ("d.edn", nest("[", "]", n)),
                ("t.edn", nest("#a ", "", n)),
                ("d.xml", nest("<a>", "</a>", n)),
            ] {
                let mut files = serde_json::Map::new();
                files.insert(name.to_string(), text.into());
                let options = serde_json::json!({ "files": files }).to_string();
                let format = name.rsplit_once('.').unwrap().1;
                let source = format!("{{ import: \"d={format}@{name}\" }}\nx: 1");
                let result = evaluate_with_options(&source, "json", &options);
                let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
                assert_eq!(parsed["success"], false, "{n} levels of {name}");
                let error = &parsed["error"];
                let expected =
                    format!("nested too deeply: more than {MAX_EXPRESSION_DEPTH} levels");
                let message = error["message"].as_str().unwrap();
                assert!(message.contains(&expected), "{n} levels of {name}: {error}");
                assert_eq!(error["location"]["file"], name, "{n} levels of {name}");
            }
        }
    }

    /// So is data parsed at run time.
    #[wasm_bindgen_test]
    fn test_parsed_data_nested_too_deeply_is_an_error_not_a_trap() {
        let n = 20_000;
        for (format, text) in [
            ("yaml", format!("{}1", "- ".repeat(n))),
            ("toml", format!("a = {}1{}", "[".repeat(n), "]".repeat(n))),
            // Sixty tables, each inside the ten that its key's dots make.
            // (`{{` is a brace in a eucalypt string.)
            (
                "toml",
                format!(
                    "{}a = 1{}",
                    "a.a.a.a.a.a.a.a.a.a = {{".repeat(40),
                    "}}".repeat(40)
                ),
            ),
            ("edn", format!("{}1{}", "[".repeat(n), "]".repeat(n))),
            // A discarded form leaves the tag before it waiting.
            ("edn", format!("{}2", "#a #_ 1 ".repeat(n))),
            // Only `\tab` is the character here, and `x` ends the tag.
            (
                "edn",
                format!("[[#a #_ \\tabx] {}1{}]", "[".repeat(n), "]".repeat(n)),
            ),
            ("xml", format!("{}{}", "<a>".repeat(n), "</a>".repeat(n))),
        ] {
            let (message, _) = error_of(&format!("x: \"{text}\" parse-as(:{format}) nil?"));
            assert!(message.contains("nested too deeply"), "{format}: {message}");
        }
    }

    /// Source at the limit fits the stack.
    #[wasm_bindgen_test]
    fn test_source_nested_to_the_limit_evaluates() {
        let n = MAX_EXPRESSION_DEPTH - 1;
        for source in [
            format!("x: 1{}", " + 1".repeat(n)),
            format!("f(x): x\nx: {}1{}", "f(".repeat(n), ")".repeat(n)),
            format!("x: {}1{}", "[".repeat(n), "]".repeat(n)),
        ] {
            let result = evaluate_with_options(&source, "json", r#"{"max_steps": 50000000}"#);
            let parsed: serde_json::Value = serde_json::from_str(&result).unwrap();
            assert_eq!(parsed["success"], true, "{source}: {}", parsed["error"]);
        }
    }

    /// So is a type string, which is read inside the expression it is in.
    #[wasm_bindgen_test]
    fn test_type_nested_too_deeply_is_an_error_not_a_trap() {
        for n in [MAX_TYPE_DEPTH + 1, 3_000, 100_000] {
            for (open, close) in [("[", "]"), ("a → ", "")] {
                let ty = format!("{}a{}", open.repeat(n), close.repeat(n));
                let (message, _) = error_of(&format!("x: s\"{ty}\""));
                let expected = format!("type nested too deeply: more than {MAX_TYPE_DEPTH} levels");
                assert!(message.contains(&expected), "{n} of {open:?}: {message}");
            }
        }
    }

    /// So is a value that nests too deeply to render, built at run time.
    #[wasm_bindgen_test]
    fn test_output_nested_too_deeply_is_an_error_not_a_trap() {
        for source in [
            format!("w(l): [l]\nx: iterate(w, 1) nth({MAX_OUTPUT_DEPTH})"),
            "x: { self: x }".to_string(),
        ] {
            let (message, _) = error_of(&source);
            let expected = format!("nested too deeply: more than {MAX_OUTPUT_DEPTH} levels");
            assert!(message.contains(&expected), "{source}: {message}");
        }
    }

    /// So is a value too deep to copy, as `par-map` does with its results; one
    /// at the limit is copied, whether of lists or blocks.
    #[wasm_bindgen_test]
    fn test_par_map_value_nested_too_deeply_is_an_error_not_a_trap() {
        for wrap in ["[l]", "{ a: l }"] {
            let source = |n: usize| {
                format!("w(l): {wrap}\ng(n): iterate(w, 1) nth(n)\nx: [{n}] par-map(g) count")
            };
            let result = evaluate(&source(MAX_PARALLEL_DEPTH), "json");
            assert!(result.contains("\"success\":true"), "{wrap}: {result}");
            let (message, _) = error_of(&source(MAX_PARALLEL_DEPTH + 1));
            assert!(message.contains("nested too deeply"), "{wrap}: {message}");
        }
    }

    /// With a 32-bit `usize` a region's header and alignment can take its size
    /// past the end, to a small allocation for a large region.
    #[wasm_bindgen_test]
    fn test_a_byte_region_near_4_gib_is_refused() {
        use crate::eval::memory::{alloc::Allocator, heap::Heap};
        let heap = Heap::new();
        for size in [usize::MAX, usize::MAX - 7, usize::MAX - 30] {
            assert!(heap.alloc_bytes_uninit(size).is_err(), "{size}");
            assert!(heap.alloc_bytes(size).is_err(), "{size}");
        }
        // Not past the end, but more than the host will give.
        assert!(heap.alloc_bytes_uninit(usize::MAX - 31).is_err());
        assert_eq!(heap.stats().lobs_allocated, 0);
    }

    #[wasm_bindgen_test]
    fn test_formats() {
        let result = formats();
        let parsed: serde_json::Value =
            serde_json::from_str(&result).expect("formats should return valid JSON");
        assert!(parsed.is_array());
        let arr = parsed.as_array().unwrap();
        assert!(arr.contains(&serde_json::json!("json")));
        assert!(arr.contains(&serde_json::json!("yaml")));
    }
}
