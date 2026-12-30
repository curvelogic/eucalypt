//! The WebAssembly pipeline gives what `eu` does (eu-xind0.8).
//!
//! `src/wasm_pipeline.rs` builds for the host too, so this evaluates a sample
//! of the harness with it, and compares the output with that of the binary.
//! The two share the list of passes, but each loads and runs the program in
//! its own way, and the pipeline had a shorter list of its own.

mod common;

use common::BoundedOutput;
use eucalypt::wasm_pipeline::{evaluate_unit_with, EvalOptions};
use std::path::{Path, PathBuf};
use std::process::Command;

fn harness() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/harness")
}

/// What `eu` writes for the file `name`, or `None` if it fails.
fn from_binary(name: &str) -> Option<String> {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_eu"));
    cmd.current_dir(harness())
        .args(["--suppress-type-warnings", "-x", "yaml", name]);
    let output = cmd.bounded_output();
    output
        .status
        .success()
        .then(|| String::from_utf8(output.stdout).expect("not UTF-8"))
}

/// What the WebAssembly pipeline gives for the file `name`.
fn from_wasm_pipeline(name: &str) -> Result<String, String> {
    let source = std::fs::read_to_string(harness().join(name)).expect("cannot read");
    // The other files of the harness, for it to import.
    let files = std::fs::read_dir(harness())
        .expect("no harness")
        .map(|entry| entry.expect("no entry").path())
        .filter(|path| path.is_file())
        .filter_map(|path| {
            let text = std::fs::read_to_string(&path).ok()?;
            Some((path.file_name()?.to_str()?.to_string(), text))
        });
    let options = EvalOptions::new(files, Some(100_000_000)).expect("bad options");
    evaluate_unit_with(&source, "yaml", &options).map_err(|e| e.message)
}

/// Every sixteenth file of the harness, but for the slow ones, and those that
/// the pipeline used to get wrong: it knew none of the prelude's monads, and
/// it left the aliases in type strings as they were.
const SAMPLE: &[&str] = &[
    "018_metadata.eu",
    "038_partitions.eu",
    "059_nullary_operators.eu",
    "078_random.eu",
    "095_destructuring_integration.eu",
    "111_parse_as_xml.eu",
    "143_deep_transform.eu",
    "144_lookup_monad_semantics.eu",
    "145_list_monad.eu",
    "159_trace_lazy.eu",
    "176_sv_optional_fields.eu",
    "182_typedata_alias_resolution.eu",
    "204_meta_symbol_metadata.eu",
    "212_html_export.eu",
];

#[test]
fn a_sample_of_the_harness_gives_the_same_output() {
    const THREADS: usize = 4;
    std::thread::scope(|scope| {
        for first in 0..THREADS {
            std::thread::Builder::new()
                // As large as the one `eu` runs on.
                .stack_size(512 * 1024 * 1024)
                .spawn_scoped(scope, move || {
                    for name in SAMPLE.iter().skip(first).step_by(THREADS) {
                        let expected =
                            from_binary(name).unwrap_or_else(|| panic!("eu failed: {name}"));
                        assert_eq!(from_wasm_pipeline(name), Ok(expected), "{name}");
                    }
                })
                .expect("no thread");
        }
    });
}
