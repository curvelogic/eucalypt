//! Use tester and harness tests
use eucalypt::driver::{options::EucalyptOptions, tester};
use eucalypt::syntax::input::Input;
use std::{path::Path, path::PathBuf, str::FromStr};

mod common;
use common::{run_with_deadline, BoundedOutput};

/// Common options for all tests
pub fn opts(filename: &str) -> EucalyptOptions {
    let lib_path = vec![PathBuf::from("tests/harness")];
    let path = format!("tests/harness/{filename}");

    EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .build()
}

/// Common options for error tests
pub fn error_opts(filename: &str) -> EucalyptOptions {
    let lib_path = vec![PathBuf::from("tests/harness/errors")];
    let path = format!("tests/harness/errors/{filename}");

    EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .build()
}

/// Options for IO error tests — enables shell execution via --allow-io
pub fn io_error_opts(filename: &str) -> EucalyptOptions {
    let lib_path = vec![PathBuf::from("tests/harness/errors")];
    let path = format!("tests/harness/errors/{filename}");

    EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .with_allow_io()
        .build()
}

/// Options for IO monad tests — enables shell execution via --allow-io
pub fn io_opts(filename: &str) -> EucalyptOptions {
    let lib_path = vec![PathBuf::from("tests/harness")];
    let path = format!("tests/harness/{filename}");

    EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .with_allow_io()
        .build()
}

/// Parse and desugar the test files and analyse for expectations,
/// then run and assert success.
fn run_test(opt: &EucalyptOptions) {
    let exit_code = tester::test(opt).unwrap();
    assert_eq!(exit_code, 0);
}

/// Path to the eu binary built by cargo for this test run.
fn eu_binary() -> &'static Path {
    Path::new(env!("CARGO_BIN_EXE_eu"))
}

/// Run an error test against its `.expect` sidecar, which must exist and
/// must pin the primary label's location or say why not (eu-oxtcq M4,
/// eu-ziq8o).
fn run_error_test(opt: &EucalyptOptions) {
    let exit_code = tester::error_test_with_binary(eu_binary(), opt).unwrap();
    assert_eq!(exit_code, 0);
}

/// What a type-check fixture's `.expect` sidecar asks for. Its patterns are
/// plain text, not regexes, and `stderr:` may repeat, which is why this is
/// not the error fixtures' `ErrorExpectation`.
#[derive(Debug, PartialEq)]
struct TypecheckExpectation {
    exit: i32,
    stderr: Vec<String>,
    stderr_absent: Vec<String>,
}

impl TypecheckExpectation {
    /// Parse a sidecar. Anything that would assert less than its author
    /// meant is an error: an unknown key, an empty pattern (which every
    /// output contains), a second `exit:`, or none.
    fn parse(content: &str) -> Result<Self, String> {
        let mut exit = None;
        let mut stderr = Vec::new();
        let mut stderr_absent = Vec::new();
        for line in content.lines().map(str::trim) {
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let (key, value) = line
                .split_once(':')
                .ok_or_else(|| format!("not a `key: value` line: {line}"))?;
            let value = value.trim();
            let value = value
                .strip_prefix('"')
                .and_then(|v| v.strip_suffix('"'))
                .unwrap_or(value);
            if value.is_empty() {
                return Err(format!("'{key}' has no value"));
            }
            match key {
                "exit" if exit.is_some() => return Err("'exit' is given twice".to_string()),
                "exit" => {
                    let code: i32 = value
                        .parse()
                        .map_err(|e| format!("invalid exit code '{value}': {e}"))?;
                    exit = Some(code);
                }
                "stderr" => stderr.push(value.to_string()),
                "stderr-absent" => stderr_absent.push(value.to_string()),
                _ => return Err(format!("unknown key '{key}'")),
            }
        }
        Ok(TypecheckExpectation {
            exit: exit.ok_or("no 'exit' given")?,
            stderr,
            stderr_absent,
        })
    }
}

#[test]
fn typecheck_sidecars_that_assert_too_little_are_errors() {
    let parsed = TypecheckExpectation::parse(
        "# why\nexit: 1\nstderr: \"a: b\"\nstderr: c\nstderr-absent: \"d\"\n",
    );
    assert_eq!(
        parsed,
        Ok(TypecheckExpectation {
            exit: 1,
            stderr: vec!["a: b".to_string(), "c".to_string()],
            stderr_absent: vec!["d".to_string()],
        })
    );
    for (sidecar, complaint) in [
        ("exit: 0\nstderr: \"\"\n", "'stderr' has no value"),
        ("exit: 0\nstderr-absent:\n", "'stderr-absent' has no value"),
        ("exit: 0\nstdrr: warning\n", "unknown key 'stdrr'"),
        ("exit: 0\nexit: 1\n", "'exit' is given twice"),
        ("exit: 0\nwarning\n", "not a `key: value` line"),
        ("stderr: warning\n", "no 'exit' given"),
    ] {
        let error = TypecheckExpectation::parse(sidecar).unwrap_err();
        assert!(error.contains(complaint), "{sidecar:?}: {error}");
    }
}

/// Run a type check test via `eu check --strict`.
///
/// Validates exit code and stderr content against the `.expect` sidecar.
/// `stderr:` may be given more than once; every pattern must appear.
/// When the sidecar declares a non-empty `stderr:` pattern (`eu check
/// --strict` is genuinely expected to warn), also runs the plain eval
/// path (`eu <file>`, no subcommand) and asserts the *same* patterns
/// appear on its stderr too (eu-ntwg.1).
///
/// Type checking runs unconditionally on every invocation, independent
/// of `--strict` (see `docs/reference/...` / CLAUDE.md), so a warning
/// correctly detected under `check` must not go silently missing under
/// eval — that divergence (blob-core vs. source-compiled checker seeing
/// different things) is exactly what shipped invisibly in the
/// `065_lookup_key_typo_warns.eu` regression (`eu-rb5n`) before a
/// dedicated single-file test (`test_eval_path_warns_on_record_key_typo`
/// below) was added for it. This generalises that coverage to every
/// warning-bearing typecheck fixture rather than just the one file that
/// happened to trip it.
///
/// Deliberately scoped to the warning-bearing subset, not all 111
/// typecheck fixtures: many are check-only test material with no
/// meaningful eval-path contract, and some don't even terminate under
/// evaluation — `092_self_assign_arg_pos_ok.eu` (`ones: cons(1, ones)`)
/// is a deliberate infinite lazy fixpoint that exists purely to verify
/// the checker doesn't flag it, never to be evaluated. A full-fixture
/// eval sweep measured ~50s of added wall time (vs. ~16s for the
/// warning-bearing subset) for comparatively low incremental value: the
/// only extra signal it would catch is a *new* spurious warning
/// appearing solely on the eval path, a failure mode with no known
/// precedent (unlike 065's "warning goes missing" direction) — see the
/// eu-ntwg.1 PR description for the full measurement.
fn run_typecheck_test(filename: &str) {
    let path = format!("tests/harness/typecheck/{filename}");
    let expect_path = format!("{path}.expect");

    let output = std::process::Command::new(eu_binary())
        .args(["check", "--strict", &path])
        .bounded_output();

    let exit_code = output.status.code().unwrap_or(-1);
    let stderr = String::from_utf8_lossy(&output.stderr);

    // Parse the .expect sidecar
    let expect_content =
        std::fs::read_to_string(&expect_path).unwrap_or_else(|_| panic!("missing {expect_path}"));

    let TypecheckExpectation {
        exit: expected_exit,
        stderr: expected_stderr,
        stderr_absent: absent_stderr,
    } = TypecheckExpectation::parse(&expect_content)
        .unwrap_or_else(|e| panic!("{expect_path}: {e}"));

    assert_eq!(
        exit_code, expected_exit,
        "exit code mismatch for {filename}: expected {expected_exit}, got {exit_code}\nstderr: {stderr}"
    );

    for pattern in &expected_stderr {
        assert!(
            stderr.contains(pattern.as_str()),
            "stderr for {filename} does not contain \"{pattern}\"\nactual stderr:\n{stderr}"
        );
    }

    for pattern in &absent_stderr {
        assert!(
            !stderr.contains(pattern.as_str()),
            "stderr for {filename} unexpectedly contains \"{pattern}\"\nactual stderr:\n{stderr}"
        );
    }

    // Eval-path coverage (eu-ntwg.1): only for fixtures where `eu check
    // --strict` genuinely warns (a non-empty expected pattern) — see the
    // doc comment above for why the other fixtures are out of scope.
    //
    // 004_invalid_annotation.eu used to be excluded here (eu-5q08): `eu
    // check`'s annotation-syntax pre-pass rejected a malformed `type:`
    // string, but the plain-eval-path checker silently discarded the same
    // parse failure via `parse_scheme(..).ok()?`, treating it as "no
    // annotation". That divergence is fixed (`extract_annotation` in
    // `core/typecheck/check.rs` now emits an `invalid type annotation`
    // warning), so 004 is covered by this general mechanism like every
    // other warning-bearing fixture.
    if let Some(first) = expected_stderr.first() {
        let mut eval_cmd = std::process::Command::new(eu_binary());
        eval_cmd.args(["--heap-limit-mib", "2048", &path]);
        let eval_output = run_with_deadline(eval_cmd, std::time::Duration::from_secs(30))
            .unwrap_or_else(|| {
                panic!(
                    "eval path for {filename} did not complete within 30s \
                     (expected warning \"{first}\")"
                )
            });
        let eval_stderr = String::from_utf8_lossy(&eval_output.stderr);
        for pattern in &expected_stderr {
            assert!(
                eval_stderr.contains(pattern.as_str()),
                "eval path (`eu {filename}`, no subcommand) does not surface the \
             warning `eu check --strict` reports for the same file — \
             checker/eval divergence (eu-ntwg.1). Expected to find \
             \"{pattern}\" in stderr:\n{eval_stderr}"
            );
        }
    }
}

/// Run `eu doc` on a fixture file and assert that stdout contains all the given patterns.
fn run_doc_test(path: &str, extra_args: &[&str], expected_patterns: &[&str]) {
    let output = std::process::Command::new(eu_binary())
        .args(["doc"])
        .args(extra_args)
        .arg(path)
        .bounded_output();

    let exit_code = output.status.code().unwrap_or(-1);
    let stdout = String::from_utf8_lossy(&output.stdout);

    assert_eq!(
        exit_code, 0,
        "eu doc exited with {exit_code} for {path}\nstdout: {stdout}"
    );

    for pattern in expected_patterns {
        assert!(
            stdout.contains(pattern),
            "eu doc stdout for {path} does not contain {pattern:?}\nactual stdout:\n{stdout}"
        );
    }
}

#[test]
pub fn test_harness_001() {
    run_test(&opts("001_ski.eu").without_prelude());
}

#[test]
pub fn test_harness_002() {
    run_test(&opts("002_null.eu").without_prelude());
}

#[test]
pub fn test_harness_003() {
    run_test(&opts("003_unicode.eu"));
}

#[test]
pub fn test_harness_004() {
    run_test(&opts("004_bools.eu"));
}

#[test]
pub fn test_harness_005() {
    run_test(&opts("005_if.eu"));
}

#[test]
pub fn test_harness_006() {
    run_test(&opts("006_lists.eu"));
}

#[test]
pub fn test_harness_007() {
    run_test(&opts("007_recursion.eu"));
}

#[test]
pub fn test_harness_008() {
    run_test(&opts("008_folds.eu"));
}

#[test]
pub fn test_harness_009() {
    run_test(&opts("009_lazy.eu"));
}

#[test]
pub fn test_harness_010() {
    run_test(&opts("010_prelude.eu"));
}

#[test]
pub fn test_harness_011() {
    run_test(&opts("011_yaml.yaml"));
}

#[test]
pub fn test_harness_012() {
    run_test(&opts("012_arith.eu"));
}

#[test]
pub fn test_harness_014() {
    run_test(&opts("014_numeric_combinators.eu"));
}

#[test]
pub fn test_harness_015() {
    run_test(&opts("015_block_fns.eu"));
}

#[test]
pub fn test_harness_016() {
    run_test(&opts("016_string_fns.eu"));
}

#[test]
pub fn test_harness_017() {
    run_test(&opts("017_namespacing.eu"));
}

#[test]
pub fn test_harness_018() {
    run_test(&opts("018_metadata.eu"));
}

#[test]
pub fn test_harness_019() {
    run_test(&opts("019_env.eu"));
}

#[test]
pub fn test_harness_020() {
    run_test(&opts("020_op_precedence.eu"));
}

#[test]
pub fn test_harness_021() {
    run_test(&opts("021_calls_and_lookups.eu"));
}

#[test]
pub fn test_harness_022() {
    run_test(&opts("022_sections.eu"));
}

#[test]
pub fn test_harness_023() {
    run_test(&opts("023_yaml_embedding.yaml"));
}

#[test]
pub fn test_harness_024() {
    run_test(&opts("024_interpolation.eu"));
}

#[test]
pub fn test_harness_025() {
    run_test(&opts("025_updates.eu"));
}

#[test]
pub fn test_harness_026() {
    run_test(&opts("026_imports.eu"));
}

#[test]
pub fn test_harness_027() {
    run_test(&opts("027_unit_import.eu"));
}

#[test]
pub fn test_harness_029() {
    run_test(&opts("029_gen_lookup_static.eu"));
}

#[test]
pub fn test_harness_030() {
    run_test(&opts("030_text_import.eu"));
}

#[test]
pub fn test_harness_031() {
    run_test(&opts("031_block_anaphora.eu"));
}

#[test]
pub fn test_harness_032() {
    run_test(&opts("032_number_parse.eu"));
}

#[test]
pub fn test_harness_033() {
    run_test(&opts("033_scans.eu"));
}

#[test]
pub fn test_harness_034() {
    run_test(&opts("034_letters.eu"));
}

#[test]
pub fn test_harness_036() {
    run_test(&opts("036_takes_and_drops.eu"));
}

#[test]
pub fn test_harness_038() {
    run_test(&opts("038_partitions.eu"));
}

#[test]
pub fn test_harness_039() {
    run_test(&opts("039_tags.eu"));
}

#[test]
pub fn test_harness_040() {
    run_test(&opts("040_preserve_tags.yaml"));
}

#[test]
pub fn test_harness_041() {
    run_test(&opts("041_numeric_formats.eu"));
}

#[test]
pub fn test_harness_042() {
    run_test(&opts("042_dot_lookup_precedence.eu"));
}

#[test]
pub fn test_harness_043() {
    run_test(&opts("043_gen_lookup_dynamic.eu"));
}

#[test]
pub fn test_harness_044() {
    run_test(&opts("044_time.eu"));
}

#[test]
pub fn test_harness_045() {
    run_test(&opts("045_csv_import.eu"));
}

#[test]
pub fn test_harness_046() {
    run_test(&opts("046_commas.eu"));
}

#[test]
pub fn test_harness_047() {
    run_test(&opts("047_xml_import.eu"));
}

#[test]
pub fn test_harness_048() {
    run_test(&opts("048_parse_embed_core.eu"));
}

#[test]
pub fn test_harness_049() {
    run_test(&opts("049_tester.eu"));
}

#[test]
pub fn test_harness_050() {
    run_test(&opts("050_edn.edn"));
}

#[test]
pub fn test_harness_051() {
    run_test(&opts("051_head_or.eu"));
}

#[test]
pub fn test_harness_052() {
    run_test(&opts("052_group_by.eu"));
}

#[test]
pub fn test_harness_053() {
    run_test(&opts("053_discriminate.eu"));
}

#[test]
pub fn test_harness_054() {
    run_test(&opts("054_qsort.eu"));
}

#[test]
pub fn test_harness_055() {
    run_test(&opts("055_jsonl_import.eu"));
}

#[test]
pub fn test_harness_059() {
    run_test(&opts("059_nullary_operators.eu"));
}

#[test]
pub fn test_harness_060() {
    run_test(&opts("060_cstring.eu"));
}

#[test]
pub fn test_harness_061() {
    run_test(&opts("061_yaml_anchors.yaml"));
}

#[test]
pub fn test_harness_062() {
    run_test(&opts("062_yaml_merge.yaml"));
}

#[test]
pub fn test_harness_063() {
    run_test(&opts("063_yaml_timestamps.yaml"));
}

#[test]
pub fn test_harness_064() {
    run_test(&opts("064_polymorphic_cmp.eu"));
}

#[test]
pub fn test_harness_065() {
    run_test(&opts("065_version_assertions.eu"));
}

#[test]
pub fn test_harness_066() {
    run_test(&opts("066_base64.eu"));
}

#[test]
pub fn test_harness_067() {
    run_test(&opts("067_sha256.eu"));
}

#[test]
pub fn test_harness_068() {
    run_test(&opts("068_zdt_literals.eu"));
}

#[test]
pub fn test_harness_069() {
    run_test(&opts("069_sort_keys.eu"));
}

#[test]
pub fn test_harness_070() {
    run_test(&opts("070_bench_validation.eu"));
}

// ── Engine A/B canonical suite (eu-2sa6.6) ──────────────────────────────────
//
// The seven new class-coverage benches plus the frozen env-walk fold. Each
// carries a PASS/FAIL RESULT gated by an explicit `verify: ["default-expectation"]`
// (a bare `bench-*` target would otherwise auto-pass). These run under `cargo
// test`.
//
// They are >1s each by design (to escape the startup-noise floor), so the whole
// group adds ~15-20s to the suite.

#[test]
pub fn test_bench_015_block_merge() {
    run_test(&opts("bench/015_block_merge.eu"));
}

#[test]
pub fn test_bench_016_import_export_yaml() {
    run_test(&opts("bench/016_import_export_yaml.eu"));
}

#[test]
pub fn test_bench_017_import_export_toml() {
    run_test(&opts("bench/017_import_export_toml.eu"));
}

#[test]
pub fn test_bench_018_string_scale() {
    run_test(&opts("bench/018_string_scale.eu"));
}

#[test]
pub fn test_bench_019_list_scale() {
    run_test(&opts("bench/019_list_scale.eu"));
}

#[test]
pub fn test_bench_020_lookup_curve() {
    run_test(&opts("bench/020_lookup_curve.eu"));
}

#[test]
pub fn test_bench_021_io_loop() {
    // `io.map-m` over 1000 actions builds its bind chain via the prelude's
    // recursive `sequence` (non-tail: `seq-step` recurses into `sequence`
    // before constructing the bind), which recurses natively in Rust once
    // per IO step. In a release build this is cheap enough per frame to fit
    // comfortably in the default thread stack; in the unoptimised debug
    // build `cargo test` uses in CI, the much larger per-frame footprint
    // overflows the default test-thread stack (observed on ubuntu-latest,
    // windows-latest, and reproduced locally on macOS debug builds — this
    // is a debug-build stack-depth issue, not a platform/io.shell
    // portability issue). Run on a dedicated thread with a generous stack
    // rather than shrinking the bench's iteration count.
    std::thread::Builder::new()
        .stack_size(256 * 1024 * 1024)
        .spawn(|| run_test(&io_opts("bench/021_io_loop.eu")))
        .expect("spawn test_bench_021_io_loop thread")
        .join()
        .expect("test_bench_021_io_loop thread panicked");
}

#[test]
pub fn test_bench_022_hof_fold() {
    run_test(&opts("bench/022_hof_fold.eu"));
}

// Dict workloads (eu-oaz72.21): Dijkstra with a dict as the priority queue,
// and counting by key over 75 blinks of stone splitting.
#[test]
pub fn test_bench_023_dict_dijkstra() {
    run_test(&opts("bench/023_dict_dijkstra.eu"));
}

#[test]
pub fn test_bench_024_dict_counting() {
    run_test(&opts("bench/024_dict_counting.eu"));
}

// Grid lookups with `arr.get` (eu-oaz72.52).
#[test]
pub fn test_bench_025_array_grid_get() {
    run_test(&opts("bench/025_array_grid_get.eu"));
}

#[test]
pub fn test_harness_071() {
    run_test(&opts("071_sorting_lists.eu"));
}

#[test]
pub fn test_harness_072() {
    run_test(&opts("072_deep_find.eu"));
}

#[test]
pub fn test_harness_073() {
    run_test(&opts("073_block_lookup.eu"));
}

#[test]
pub fn test_harness_074() {
    run_test(&opts("074_sets.eu"));
}

/// eu-kco8y: unioning a small set into a large one shares the parts of the
/// large set that gain nothing, whichever operand the large set is, so a
/// loop of such unions does no more GC work than the same loop of
/// `set.add`. Unfixed, every union rebuilt the paths through the large set
/// to each of the small set's elements (and split rebuilt the small set at
/// each step), and under the heap limit the union loops collected about a
/// fifth more often than the `set.add` loops (124 to 131 collections
/// against 106 and 107); the first fix covered only `big set.union(small)`,
/// leaving `big ∪ small` and `set.union(big, small)` at 124 to 126.
///
/// The figures above are historical: they were measured under 8 MiB,
/// before eu-rskpd. The limit is now 14 MiB: it also counts the
/// continuation stack and the collector's working memory, and it is a hard
/// cap (eu-rskpd), so the targets need 11 MiB; 14 leaves room. There the
/// unions take 62 to 63 collections against 68 and 69 for `set.add`, and
/// the union fault gives 74 to 75.
///
/// The targets run only here (each once), and each must render `ok: true`.
/// This gate is wide for the union's own sharing; `split`'s share of the
/// saving is small (at 8 MiB a fault there alone gave 108 collections
/// against 107), and the unit test
/// `split_beyond_either_end_returns_the_tree` is what guards it. Which
/// stored key a union keeps is checked by `union-key-checks` in the file.
#[test]
pub fn test_harness_074_union_shares_large_set() {
    let file = "074_sets.eu";
    let limit = ["--heap-limit-mib", "14"];
    let run = |target: &str| {
        let (collections, out) = stat_and_stdout(file, target, &limit, "Collections");
        assert!(
            out.lines().any(|l| l.trim() == "ok: true"),
            "{target} gave a wrong result:\n{out}"
        );
        collections
    };
    for shape in ["members", "mixed"] {
        let by_add = run(&format!("add-{shape}"));
        for form in ["pipe", "op", "call"] {
            let target = format!("union-{form}-{shape}");
            let by_union = run(&target);
            assert!(
                by_union <= by_add,
                "{target} collected {by_union} times against {by_add} for the set.add \
                 loop: set.union is rebuilding the large set (eu-kco8y)"
            );
        }
    }
}

#[test]
pub fn test_harness_075() {
    run_test(&opts("075_deep_query.eu"));
}

#[test]
pub fn test_harness_076() {
    run_test(&opts("076_doc_gen.eu"));
}

#[test]
pub fn test_harness_077() {
    run_test(&opts("077_block_dce.eu"));
}

#[test]
pub fn test_harness_078() {
    run_test(&opts("078_random.eu"));
}

#[test]
pub fn test_harness_079() {
    run_test(&opts("079_streams.eu"));
}

#[test]
pub fn test_harness_080() {
    run_test(&opts("080_pow.eu"));
}

#[test]
pub fn test_harness_081() {
    run_test(&opts("081_division.eu"));
}

#[test]
pub fn test_harness_082() {
    run_test(&opts("082_graph.eu"));
}

#[test]
pub fn test_harness_083() {
    run_test(&opts("083_running.eu"));
}

#[test]
pub fn test_harness_084() {
    run_test(&opts("084_bitwise.eu"));
}

#[test]
pub fn test_harness_085() {
    run_test(&opts("085_deep_merge_dynamic.eu"));
}

#[test]
pub fn test_harness_086() {
    run_test(&opts("086_expr_anaphora_parens.eu"));
}

#[test]
pub fn test_harness_087() {
    run_test(&opts("087_arrays.eu"));
}

#[test]
pub fn test_harness_089() {
    run_test(&opts("089_sharing.eu"));
}

#[test]
pub fn test_harness_090() {
    run_test(&opts("090_relative_imports.eu"));
}

#[test]
pub fn test_harness_091() {
    run_test(&opts("091_destructure_block.eu"));
}

#[test]
pub fn test_harness_092() {
    run_test(&opts("092_destructure_list.eu"));
}

#[test]
pub fn test_harness_093() {
    run_test(&opts("093_cons_operator.eu"));
}

#[test]
pub fn test_harness_094() {
    run_test(&opts("094_juxtaposed_call.eu"));
}

#[test]
pub fn test_harness_095() {
    run_test(&opts("095_destructuring_integration.eu"));
}

#[test]
pub fn test_harness_096() {
    run_test(&opts("096_monadic_blocks.eu"));
}

#[test]
pub fn test_harness_097() {
    run_test(&opts("097_idiot_brackets.eu"));
}

#[test]
pub fn test_harness_098() {
    run_test(&opts("098_juxtaposed_definitions.eu"));
}

#[test]
pub fn test_harness_099() {
    run_test(&opts("099_expression_anaphora.eu"));
}

#[test]
pub fn test_harness_100() {
    run_test(&opts("100_if_tail_recursion.eu"));
}

#[test]
pub fn test_harness_101() {
    run_test(&opts("101_non_nil_postfix.eu"));
}

#[test]
pub fn test_harness_102() {
    run_test(&opts("102_destructure_list_in_block.eu"));
}

#[test]
pub fn test_harness_103() {
    run_test(&opts("103_io_render.eu"));
}

#[test]
pub fn test_harness_104() {
    run_test(&io_opts("104_io_basic.eu"));
}

#[test]
pub fn test_harness_105() {
    run_test(&io_opts("105_io_chain.eu"));
}

#[test]
pub fn test_harness_106() {
    run_test(&io_opts("106_io_block_chain.eu"));
}

#[test]
pub fn test_harness_107() {
    run_test(&opts("107_parse_as_json.eu"));
}

#[test]
pub fn test_harness_108() {
    run_test(&opts("108_parse_as_yaml.eu"));
}

#[test]
pub fn test_harness_109() {
    run_test(&opts("109_parse_as_toml.eu"));
}

#[test]
pub fn test_harness_110() {
    run_test(&opts("110_parse_as_csv.eu"));
}

#[test]
pub fn test_harness_111() {
    run_test(&opts("111_parse_as_xml.eu"));
}

#[test]
pub fn test_harness_112() {
    run_test(&opts("112_parse_as_edn.eu"));
}

#[test]
pub fn test_harness_113() {
    run_test(&opts("113_parse_as_jsonl.eu"));
}

#[test]
pub fn test_harness_114() {
    run_test(&opts("114_parse_as_roundtrip.eu"));
}

#[test]
pub fn test_harness_115() {
    run_test(&opts("115_parse_as_data_only.eu"));
}

#[test]
pub fn test_harness_116() {
    run_test(&io_opts("116_io_shell_with.eu"));
}

#[test]
pub fn test_harness_370() {
    run_test(&io_opts("370_io_files.eu"));
}

#[test]
pub fn test_harness_117() {
    run_test(&io_opts("117_io_exec.eu"));
}

#[test]
pub fn test_harness_118() {
    run_test(&io_opts("118_io_exec_with.eu"));
}

#[test]
pub fn test_harness_119() {
    run_test(&io_opts("119_monad_utility.eu"));
}

#[test]
pub fn test_harness_120() {
    run_test(&opts("120_random_monad.eu"));
}

#[test]
pub fn test_harness_121() {
    run_test(&io_opts("121_io_exec_not_found.eu"));
}

#[test]
pub fn test_harness_122() {
    run_test(&opts("122_str_replace.eu"));
}

/// 123_render_to_string.eu's `test-large-block-render` target renders a
/// 5,000-key block in json, yaml, toml, edn and eu and checks the output.
/// Rendering a block once copied its entries so far on every key and
/// value (eu-oaz72.207), which takes minutes here instead of seconds, so
/// the target runs under a deadline and must print `RESULT: PASS`; the
/// in-process run then applies the verdict of every target in the file.
#[test]
pub fn test_harness_123() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args([
        "--heap-limit-mib",
        "2048",
        "-t",
        "test-large-block-render",
        "-j",
        "tests/harness/123_render_to_string.eu",
    ]);
    let deadline = std::time::Duration::from_secs(180);
    let output = run_with_deadline(cmd, deadline).unwrap_or_else(|| {
        panic!(
            "123_render_to_string.eu target test-large-block-render did not complete \
             within {}s — rendering a large block is no longer linear in its \
             size (TableAccumulator in src/export/table.rs)",
            deadline.as_secs()
        )
    });
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success() && stdout.contains("\"RESULT\": \"PASS\""),
        "test-large-block-render did not pass: status {:?}\nstdout:\n{stdout}\nstderr:\n{}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    run_test(&opts("123_render_to_string.eu"));
}

#[test]
pub fn test_harness_124() {
    run_test(&opts("124_cstring_escapes.eu"));
}

#[test]
pub fn test_harness_125() {
    run_test(&opts("125_expectations.eu"));
}

#[test]
pub fn test_harness_126() {
    run_test(&opts("126_type_predicates.eu"));
}

#[test]
pub fn test_harness_127() {
    run_test(&opts("127_merge_metadata.eu"));
}

/// A block threaded through a loop of merges must not retain its earlier
/// versions (eu-5ehp6): the result of MERGE, MERGEWITH (through `<<`) and
/// each metadata path (left only, right only, both) is built over a frame
/// holding only its parts, not over the wrapper's frames, which hold the
/// operands. Unfixed, each of those targets outgrows the heap limit.
///
/// `merge-chain-arg` merges a block built by `block-of(j)`, where `j` is an
/// evaluated number in the caller's frame. It must reach `block-of` by
/// value, not behind an alias over that frame, which would pin the frame
/// and its `st` in every merged block (eu-mjbfu). Unfixed, it still
/// completes under the heap limit (about 2,000 blocks), so the peak-blocks
/// bound is what gates it. It runs under both dispatch paths, because the
/// pre-decoded and byte-dispatch argument builders each have their own
/// settledness predicate (`bc_is_settled_pd`, `bc_is_settled`).
#[test]
pub fn test_harness_127_merge_retention() {
    let file = "127_merge_metadata.eu";
    for target in [
        "merge-chain",
        "merge-chain-meta",
        "merge-chain-rmeta",
        "merge-chain-both-meta",
        "merge-chain-fresh-meta",
        "deep-merge-chain",
        "deep-merge-chain-meta",
        "deep-merge-chain-rmeta",
        "deep-merge-chain-both-meta",
    ] {
        let peak = stat(file, target, &["--heap-limit-mib", "64"], "Peak Blocks");
        assert!(
            peak < 1500,
            "{target} peaked at {peak} heap blocks: merged blocks are retaining \
             their predecessors (eu-5ehp6)"
        );
    }
    for predecode in ["1", "0"] {
        let peak = stat_with_env(
            file,
            "merge-chain-arg",
            &["--heap-limit-mib", "64"],
            &[("EU_PREDECODE", predecode)],
            "Peak Blocks",
        );
        assert!(
            peak < 1500,
            "merge-chain-arg (EU_PREDECODE={predecode}) peaked at {peak} heap \
             blocks: an evaluated native argument is passed as an alias over the \
             caller's frame, pinning every earlier version (eu-mjbfu)"
        );
    }
}

/// Merging onto a block with 80,000 layers of metadata takes time in
/// proportion to the layers. With a walk along the layers for each one, it
/// takes minutes.
#[test]
pub fn test_harness_127_merge_many_layers() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["-t", "merge-many-layers"]);
    cmd.arg("tests/harness/127_merge_metadata.eu");
    let deadline = std::time::Duration::from_secs(60);
    let output = run_with_deadline(cmd, deadline)
        .unwrap_or_else(|| panic!("merge-many-layers did not complete within {deadline:?}"));
    assert!(String::from_utf8_lossy(&output.stdout).contains("ok: true"));
}

/// A one-field override costs within twice a fresh construction (eu-5ehp6).
/// MERGE tries the native MERGE_FAST before its interpreted walk over both
/// entry lists; when both lists can be read without forcing, it merges in
/// one step. Without it, overriding one field of a four-field block costs
/// about 3.4 times building the block afresh. `override-cost` merges blocks
/// of literal `BlockPair` entries; `override-kv-cost` starts from a merge
/// result over a block built from key-value lists, so every step reads its
/// `BlockKvList` entries in place.
#[test]
pub fn test_harness_127_merge_fast_cost() {
    let file = "127_merge_metadata.eu";
    let construct = ticks(file, "construct-cost", &[]);
    for target in ["override-cost", "override-kv-cost"] {
        let merged = ticks(file, target, &[]);
        assert!(
            merged <= 2 * construct,
            "{target} took {merged} ticks against {construct} for fresh construction: \
             a one-field override should cost within twice a fresh block (eu-5ehp6)"
        );
    }
}

#[test]
pub fn test_harness_128() {
    run_test(&opts("128_parse_args.eu"));
}

#[test]
pub fn test_harness_129() {
    run_test(&opts("129_monadic_implicit_return.eu"));
}

#[test]
/// 130_vec.eu includes negative sample counts and an empty-vec shuffle,
/// which once recursed forever in `stream-advance` (eu-oaz72.95). A
/// regression there hangs rather than fails, so a bounded run of the
/// `test` target gates first and `run_test` then applies the verdict.
pub fn test_harness_130() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args([
        "--heap-limit-mib",
        "2048",
        "-t",
        "test",
        "tests/harness/130_vec.eu",
    ]);
    let deadline = std::time::Duration::from_secs(30);
    run_with_deadline(cmd, deadline).unwrap_or_else(|| {
        panic!(
            "130_vec.eu did not complete within {}s — a negative sample count \
             or an empty-vec shuffle no longer returns (`stream-advance` in \
             lib/prelude.eu)",
            deadline.as_secs()
        )
    });
    run_test(&opts("130_vec.eu"));
}

#[test]
pub fn test_harness_131() {
    run_test(&opts("131_debug.eu"));
}

#[test]
pub fn test_harness_132() {
    run_test(&opts("132_safe_navigation.eu"));
}

#[test]
pub fn test_harness_133() {
    run_test(&opts("133_lens_import.eu"));
}

#[test]
pub fn test_lib_lens() {
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str("lens.eu").unwrap()])
        .with_lib_path(vec![PathBuf::from("lib")]);
    run_test(&opt);
}

/// Runs `lib/markup.eu` as the top-level file so its own `test-*` target
/// (`test-deconstruct-head`) is auto-discovered and executed (eu-8t2j).
/// Mirrors `test_lib_lens` above, which does the same for `lib/lens.eu`'s
/// eight `test-*` targets — every baked-in library resource that ships an
/// embedded test target must have a harness test exercising it this way.
#[test]
pub fn test_lib_markup() {
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str("markup.eu").unwrap()])
        .with_lib_path(vec![PathBuf::from("lib")]);
    run_test(&opt);
}

#[test]
pub fn test_harness_134() {
    run_test(&opts("134_match_predicate.eu"));
}

#[test]
pub fn test_harness_135() {
    run_test(&opts("135_dynamic_key_merge.eu"));
}

/// Runs on a 4 MiB stack, against the 256 MiB `eu` itself has, so that a
/// document nested once per list element overflows on a 60,000-element list
/// rather than needing about a million (eu-sll1u).
#[test]
pub fn test_harness_136() {
    std::thread::Builder::new()
        .stack_size(4 * 1024 * 1024)
        .spawn(|| run_test(&opts("136_eu_format.eu")))
        .expect("spawn the small-stack thread")
        .join()
        .expect("136_eu_format.eu passes on a small stack");
}

#[test]
pub fn test_harness_137() {
    run_test(&opts("137_diamond_import.eu"));
}

/// window, window-all, partition and partition-all, including eu-oaz72.49
/// (positive arguments unchanged once non-positive ones became errors) and
/// eu-oaz72.56 (`window-all` linear and lazy, gated by the `lazy` and `cost`
/// targets' tick budgets; `window` with a step past the end of the list).
#[test]
pub fn test_harness_138() {
    run_test(&opts("138_partition_window_all.eu"));
}

#[test]
pub fn test_harness_139() {
    run_test(&opts("139_import_alias_rule3.eu"));
}

#[test]
pub fn test_harness_140() {
    run_test(&opts("140_state_monad.eu"));
}

#[test]
pub fn test_harness_141() {
    run_test(&opts("141_deep_destructuring.eu"));
}

#[test]
pub fn test_gc_001() {
    run_test(&opts("gc/gc_001_basic_collection.eu"));
}

#[test]
pub fn test_gc_002() {
    run_test(&opts("gc/gc_002_stress_allocation.eu"));
}

#[test]
pub fn test_gc_003() {
    run_test(&opts("gc/gc_003_memory_pressure.eu"));
}

#[test]
pub fn test_gc_004() {
    run_test(&opts("gc/gc_004_fragmentation.eu"));
}

#[test]
pub fn test_gc_005() {
    run_test(&opts("gc/gc_005_collection_cycles.eu"));
}

#[test]
pub fn test_gc_006() {
    run_test(&opts("gc/gc_006_object_lifecycle.eu"));
}

#[test]
pub fn test_gc_007() {
    run_test(&opts("gc/gc_007_concurrent_allocation.eu"));
}

#[test]
pub fn test_gc_008() {
    run_test(&opts("gc/gc_008_edge_cases.eu"));
}

#[test]
pub fn test_gc_009() {
    run_test(&opts("gc/gc_009_performance_regression.eu"));
}

#[test]
pub fn test_gc_010() {
    run_test(&opts("gc/gc_010_comprehensive_stress.eu"));
}

#[test]
pub fn test_gc_011() {
    run_test(&opts("gc/gc_011_ndarray_evacuation.eu"));
}

// Error tests — validate against `.expect` sidecars when present

#[test]
pub fn test_error_001() {
    run_error_test(&error_opts("001_dot_in_metadata_key.eu"));
}

#[test]
pub fn test_error_002() {
    run_error_test(&error_opts("002_lists.eu"));
}

#[test]
pub fn test_error_003() {
    run_error_test(&error_opts("003_free_var_arg.eu"));
}

#[test]
pub fn test_error_004() {
    run_error_test(&error_opts("004_circular.eu"));
}

#[test]
pub fn test_error_005() {
    run_error_test(&error_opts("005_free_var.eu"));
}

#[test]
pub fn test_error_006() {
    run_error_test(&error_opts("006_div_by_zero.eu"));
}

#[test]
pub fn test_error_008() {
    run_error_test(&error_opts("008_op_spacing.eu"));
}

#[test]
pub fn test_error_009() {
    run_error_test(&error_opts("009_panic.eu"));
}

#[test]
pub fn test_error_010() {
    run_error_test(&error_opts("010_assert.eu"));
}

#[test]
pub fn test_error_011() {
    run_error_test(&error_opts("011_assert_pred.eu"));
}

#[test]
pub fn test_error_012() {
    run_error_test(&error_opts("012_bad_value.eu"));
}

#[test]
pub fn test_error_013() {
    run_error_test(&error_opts("013_bad_nested_value.eu"));
}

#[test]
pub fn test_error_014() {
    run_error_test(&error_opts("014_unterm_strlit.eu"));
}

#[test]
pub fn test_error_015() {
    run_error_test(&error_opts("015_missing_argtuple_close.eu"));
}

#[test]
pub fn test_error_016() {
    run_error_test(&error_opts("016_empty_brackets.eu"));
}

#[test]
pub fn test_error_017() {
    run_error_test(&error_opts("017_too_many_args.eu"));
}

#[test]
pub fn test_error_019() {
    run_error_test(&error_opts("019_no_such_key.eu"));
}

#[test]
pub fn test_error_020() {
    run_error_test(&error_opts("020_no_such_key_fn.eu"));
}

#[test]
pub fn test_error_021() {
    run_error_test(&error_opts("021_bad_num_parse.eu"));
}

#[test]
pub fn test_error_023() {
    run_error_test(&error_opts("023_arg_types.eu"));
}

#[test]
pub fn test_error_024() {
    run_error_test(&error_opts("024_invalid_zdt_literal.eu"));
}

#[test]
pub fn test_error_025() {
    run_error_test(&error_opts("025_malformed_zdt_literal.eu"));
}

#[test]
pub fn test_error_026() {
    run_error_test(&error_opts("026_empty_zdt_literal.eu"));
}

#[test]
pub fn test_error_027() {
    run_error_test(&error_opts("027_self_ref.eu"));
}

#[test]
pub fn test_error_028() {
    run_error_test(&error_opts("028_mutual_cycle.eu"));
}

#[test]
pub fn test_error_029() {
    run_error_test(&error_opts("029_type_mismatch_num.eu"));
}

#[test]
pub fn test_error_030() {
    run_error_test(&error_opts("030_type_mismatch_str.eu"));
}

#[test]
pub fn test_error_031() {
    run_error_test(&error_opts("031_type_mismatch_block_as_num.eu"));
}

#[test]
pub fn test_error_032() {
    run_error_test(&error_opts("032_type_mismatch_num_as_str.eu"));
}

#[test]
pub fn test_error_033() {
    run_error_test(&error_opts("033_type_mismatch_str_as_num.eu"));
}

#[test]
pub fn test_error_034() {
    run_error_test(&error_opts("034_did_you_mean.eu"));
}

#[test]
pub fn test_error_035() {
    run_error_test(&error_opts("035_nested_fn_trace.eu"));
}

#[test]
pub fn test_error_036() {
    run_error_test(&error_opts("036_arrow_as_lambda.eu"));
}

#[test]
pub fn test_error_038() {
    run_error_test(&error_opts("038_double_equals.eu"));
}

#[test]
pub fn test_error_040() {
    run_error_test(&error_opts("040_json_error_format.eu"));
}

#[test]
pub fn test_error_041() {
    run_error_test(&error_opts("041_modulo_by_zero.eu"));
}

#[test]
pub fn test_error_042() {
    run_error_test(&error_opts("042_map_non_list.eu"));
}

#[test]
pub fn test_error_043() {
    run_error_test(&error_opts("043_assignment_syntax.eu"));
}

#[test]
pub fn test_error_044() {
    run_error_test(&error_opts("044_double_colon_type_annot.eu"));
}

#[test]
pub fn test_error_045() {
    run_error_test(&error_opts("045_list_plus_concat.eu"));
}

#[test]
pub fn test_error_046() {
    run_error_test(&error_opts("046_import_keyword.eu"));
}

#[test]
pub fn test_error_047() {
    run_error_test(&error_opts("047_str_plus_plus.eu"));
}

#[test]
pub fn test_error_048() {
    run_error_test(&error_opts("048_unclosed_interpolation.eu"));
}

#[test]
pub fn test_error_049() {
    run_error_test(&error_opts("049_dot_on_number.eu"));
}

#[test]
pub fn test_error_050() {
    run_error_test(&error_opts("050_dot_on_string.eu"));
}

#[test]
pub fn test_error_051() {
    run_error_test(&error_opts("051_missing_flatten.eu"));
}

#[test]
pub fn test_error_052() {
    run_error_test(&error_opts("052_missing_length.eu"));
}

#[test]
pub fn test_error_053() {
    run_error_test(&error_opts("053_block_in_arithmetic.eu"));
}

#[test]
pub fn test_error_054() {
    run_error_test(&error_opts("054_num_merge_hint.eu"));
}

#[test]
pub fn test_error_055() {
    run_error_test(&error_opts("055_list_not_callable.eu"));
}

#[test]
pub fn test_error_056() {
    run_error_test(&error_opts("056_fold_hint.eu"));
}

#[test]
pub fn test_error_057() {
    run_error_test(&error_opts("057_head_empty_list.eu"));
}

#[test]
pub fn test_error_058() {
    run_error_test(&error_opts("058_python_true.eu"));
}

#[test]
pub fn test_error_059() {
    run_error_test(&error_opts("059_else_keyword.eu"));
}

#[test]
pub fn test_error_060() {
    run_error_test(&error_opts("060_return_keyword.eu"));
}

#[test]
pub fn test_error_061() {
    run_error_test(&error_opts("061_lambda_keyword.eu"));
}

#[test]
pub fn test_error_064() {
    run_error_test(&error_opts("064_has_string_not_sym.eu"));
}

#[test]
pub fn test_error_065() {
    run_error_test(&error_opts("065_even_predicate_hint.eu"));
}

#[test]
pub fn test_error_066() {
    run_error_test(&error_opts("066_odd_predicate_hint.eu"));
}

#[test]
pub fn test_error_067() {
    run_error_test(&error_opts("067_str_upper_hint.eu"));
}

#[test]
pub fn test_error_068() {
    run_error_test(&error_opts("068_str_lower_hint.eu"));
}

#[test]
pub fn test_error_069() {
    run_error_test(&error_opts("069_parse_num_hint.eu"));
}

#[test]
pub fn test_error_070() {
    run_error_test(&error_opts("070_str_upper_method.eu"));
}

#[test]
pub fn test_error_071() {
    run_error_test(&error_opts("071_def_keyword.eu"));
}

#[test]
pub fn test_error_072() {
    run_error_test(&io_error_opts("072_io_fail.eu"));
}

#[test]
pub fn test_error_073() {
    run_error_test(&error_opts("073_sprintf_hint.eu"));
}

#[test]
pub fn test_error_074() {
    run_error_test(&error_opts("074_where_keyword.eu"));
}

#[test]
pub fn test_error_075() {
    run_error_test(&error_opts("075_let_keyword.eu"));
}

#[test]
pub fn test_error_076() {
    run_error_test(&error_opts("076_fn_keyword.eu"));
}

#[test]
pub fn test_error_077() {
    run_error_test(&error_opts("077_double_anaphora.eu"));
}

#[test]
pub fn test_error_078() {
    run_error_test(&error_opts("078_anon_anaphor_scope.eu"));
}

#[test]
pub fn test_error_079() {
    run_error_test(&error_opts("079_camelcase_take_while.eu"));
}

#[test]
pub fn test_error_080() {
    run_error_test(&error_opts("080_array_oob.eu"));
}

#[test]
pub fn test_error_081() {
    run_error_test(&error_opts("081_array_shape_mismatch.eu"));
}

#[test]
pub fn test_error_082() {
    run_error_test(&error_opts("082_array_reshape_mismatch.eu"));
}

#[test]
pub fn test_error_083() {
    run_error_test(&error_opts("083_array_arith_mismatch.eu"));
}

#[test]
pub fn test_error_084() {
    run_error_test(&error_opts("084_destructure_missing_field.eu"));
}

#[test]
pub fn test_error_085() {
    run_error_test(&error_opts("085_destructure_short_list.eu"));
}

#[test]
pub fn test_error_086() {
    run_error_test(&error_opts("086_destructure_empty_cons.eu"));
}

#[test]
pub fn test_error_087() {
    run_error_test(&error_opts("087_bad_regex.eu"));
}

#[test]
pub fn test_error_088() {
    run_error_test(&error_opts("088_numeric_range.eu"));
}

/// An overflow between two computed operands carets the failing operator,
/// not the last operand evaluated (eu-oaz72.63).
#[test]
pub fn test_error_088_numeric_range_literal_operands() {
    run_error_test(&error_opts("088_numeric_range_literal_operands.eu"));
}

/// Integer `^` out of the i64 range is a numeric overflow, with the
/// caret on the `^`, not a silently imprecise float.
#[test]
pub fn test_error_088_numeric_range_pow() {
    run_error_test(&error_opts("088_numeric_range_pow.eu"));
}

/// Overflow of a sum of in-range powers carets the `+`.
#[test]
pub fn test_error_088_numeric_range_pow_sum() {
    run_error_test(&error_opts("088_numeric_range_pow_sum.eu"));
}

#[test]
pub fn test_error_089() {
    run_error_test(&error_opts("089_numeric_domain.eu"));
}

#[test]
pub fn test_error_090() {
    run_error_test(&error_opts("090_bad_format_string.eu"));
}

#[test]
pub fn test_error_091() {
    // UnknownFormat: verify the error message text directly from the error type.
    // The full pipeline test would require running with -x xml, which the standard
    // harness cannot express, so we test the error variant message directly.
    let err = eucalypt::eval::error::ExecutionError::UnknownFormat("xml".to_string());
    let msg = format!("{err}");
    assert!(
        msg.contains("unknown export format"),
        "expected 'unknown export format' in error, got: {msg}"
    );
    assert!(
        msg.contains("xml"),
        "expected format name 'xml' in error, got: {msg}"
    );
}

#[test]
pub fn test_error_092() {
    // TargetNotFound: verify the error message text directly from the error type.
    // The full pipeline test would require -t nonexistent, which the standard
    // harness cannot express, so we test the error variant message directly.
    let err = eucalypt::core::error::CoreError::TargetNotFound("nonexistent".to_string());
    let msg = format!("{err}");
    assert!(
        msg.contains("not found"),
        "expected 'not found' in error, got: {msg}"
    );
    assert!(
        msg.contains("list-targets"),
        "expected 'list-targets' hint in error, got: {msg}"
    );
}

#[test]
pub fn test_error_093() {
    run_error_test(&error_opts("093_monad_missing_marker.eu"));
}

#[test]
pub fn test_error_094() {
    // Run with the :result target so the evaluand is the IO PAP, which
    // triggers "IO operations require --allow-io" when no flag is given.
    use eucalypt::driver::options::EucalyptOptions;
    let lib_path = vec![
        std::path::PathBuf::from("tests/harness/errors"),
        std::path::PathBuf::from("tests/harness"),
    ];
    let path = "tests/harness/errors/094_io_no_flag.eu".to_string();
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .with_target(Some("result".to_string()))
        .build();
    run_error_test(&opt);
}

#[test]
pub fn test_error_095() {
    run_error_test(&error_opts("095_parse_as_bad_format.eu"));
}

#[test]
pub fn test_error_096() {
    run_error_test(&error_opts("096_parse_as_bad_input.eu"));
}

#[test]
pub fn test_error_097() {
    run_error_test(&error_opts("097_div_by_zero_source_loc.eu"));
}

#[test]
pub fn test_error_098() {
    run_error_test(&error_opts("098_type_mismatch_operator_loc.eu"));
}

#[test]
pub fn test_error_099() {
    run_error_test(&error_opts("099_string_minus_loc.eu"));
}

#[test]
pub fn test_error_100() {
    run_error_test(&error_opts("100_fn_call_source_loc.eu"));
}

#[test]
pub fn test_error_101() {
    run_error_test(&error_opts("101_named_fn_source_loc.eu"));
}

#[test]
pub fn test_error_102() {
    run_error_test(&error_opts("102_dot_on_list_source_loc.eu"));
}

#[test]
pub fn test_error_103() {
    run_error_test(&error_opts("103_comparison_type_mismatch.eu"));
}

#[test]
pub fn test_error_104() {
    run_error_test(&error_opts("104_comparison_type_mismatch_lte.eu"));
}

#[test]
pub fn test_error_105() {
    run_error_test(&error_opts("105_base64_decode_invalid.eu"));
}

#[test]
pub fn test_error_106() {
    use eucalypt::driver::options::EucalyptOptions;
    let lib_path = vec![
        std::path::PathBuf::from("tests/harness/errors"),
        std::path::PathBuf::from("tests/harness"),
    ];
    let path = "tests/harness/errors/106_io_check_fail.eu".to_string();
    let opt = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(&path).unwrap()])
        .with_lib_path(lib_path)
        .with_allow_io()
        .build();
    run_error_test(&opt);
}

#[test]
pub fn test_error_107() {
    run_error_test(&error_opts("107_source_location_in_error.eu"));
}

#[test]
pub fn test_error_108() {
    run_error_test(&error_opts("108_secondary_labels.eu"));
}

#[test]
pub fn test_error_109() {
    run_error_test(&error_opts("109_unknown_arg.eu"));
}

#[test]
pub fn test_error_110() {
    run_error_test(&error_opts("110_unknown_short_arg.eu"));
}

#[test]
pub fn test_error_111() {
    run_error_test(&error_opts("111_missing_option_value.eu"));
}

#[test]
pub fn test_error_112() {
    run_error_test(&error_opts("112_head_empty_list.eu"));
}

#[test]
pub fn test_error_113() {
    run_error_test(&error_opts("113_tail_empty_list.eu"));
}

#[test]
pub fn test_error_115() {
    run_error_test(&error_opts("115_render_as_invalid_format.eu"));
}

#[test]
pub fn test_error_116() {
    run_error_test(&error_opts("116_dbg_scalar.eu"));
}

#[test]
pub fn test_error_117() {
    run_error_test(&error_opts("117_dbg_list.eu"));
}

#[test]
pub fn test_error_118() {
    run_error_test(&error_opts("118_dbg_pipeline_tap.eu"));
}

#[test]
pub fn test_error_119() {
    run_error_test(&error_opts("119_dbg_function_wrap.eu"));
}

#[test]
pub fn test_error_120() {
    run_error_test(&error_opts("120_dbg_pipeline_function.eu"));
}

#[test]
pub fn test_error_121() {
    run_error_test(&error_opts("121_dbg_labelled.eu"));
}

#[test]
pub fn test_error_122() {
    run_error_test(&error_opts("122_dbg_multiarg_function.eu"));
}

#[test]
pub fn test_error_123() {
    run_error_test(&error_opts("123_dbg_block.eu"));
}

#[test]
pub fn test_error_124() {
    run_error_test(
        &io_error_opts("124_dbg_io_map.eu")
            .with_target(Some("result".to_string()))
            .build(),
    );
}

#[test]
pub fn test_error_125() {
    run_error_test(
        &io_error_opts("125_dbg_io_function_wrap.eu")
            .with_target(Some("result".to_string()))
            .build(),
    );
}

#[test]
pub fn test_error_126() {
    run_error_test(&error_opts("126_stray_colon_in_call_args.eu"));
}

#[test]
pub fn test_error_127() {
    run_error_test(&error_opts("127_type_mismatch_value_str.eu"));
}

#[test]
pub fn test_error_128() {
    run_error_test(&error_opts("128_type_mismatch_value_sym.eu"));
}

#[test]
pub fn test_error_129() {
    run_error_test(&error_opts("129_head_tail_not_list.eu"));
}

#[test]
pub fn test_error_130() {
    run_error_test(&error_opts("130_simple_lookup_key_not_found.eu"));
}

#[test]
pub fn test_error_131() {
    run_error_test(&error_opts("131_map_user_location.eu"));
}

#[test]
pub fn test_error_132() {
    run_error_test(&error_opts("132_foldl_user_location.eu"));
}

#[test]
pub fn test_error_133() {
    run_error_test(&error_opts("133_stack_trace_cycle_dedup.eu"));
}

#[test]
pub fn test_error_134() {
    run_error_test(&error_opts("134_bool_where_value.eu"));
}

#[test]
pub fn test_error_139() {
    run_error_test(&error_opts("139_list_index_oob.eu"));
}

#[test]
pub fn test_error_140() {
    run_error_test(&error_opts("140_invalid_string_interpolation.eu"));
}

#[test]
pub fn test_error_141() {
    run_error_test(&error_opts("141_calzdt_year_overflow.eu"));
}

#[test]
pub fn test_error_142() {
    run_error_test(&error_opts("142_render_unknown_format.eu"));
}

#[test]
pub fn test_error_143() {
    run_error_test(&error_opts("143_bitwise_float.eu"));
}

#[test]
pub fn test_error_144() {
    run_error_test(&error_opts("144_str_replace_hint.eu"));
}

#[test]
pub fn test_error_145() {
    run_error_test(&error_opts("145_str_starts_with_hint.eu"));
}

#[test]
pub fn test_error_146() {
    run_error_test(&error_opts("146_str_ends_with_hint.eu"));
}

#[test]
pub fn test_error_147() {
    run_error_test(&error_opts("147_str_contains_hint.eu"));
}

#[test]
pub fn test_error_148() {
    run_error_test(&error_opts("148_not_callable_source_loc.eu"));
}

#[test]
pub fn test_error_149() {
    run_error_test(&error_opts("149_not_value_source_loc.eu"));
}

#[test]
pub fn test_error_150() {
    run_error_test(&error_opts("150_bad_timezone_source_loc.eu"));
}

#[test]
pub fn test_error_151() {
    run_error_test(&error_opts("151_set_add_non_set.eu"));
}

#[test]
pub fn test_error_152() {
    run_error_test(&error_opts("152_set_element_type_mismatch.eu"));
}

#[test]
pub fn test_error_153() {
    run_error_test(&error_opts("153_unexpected_expr_stg_compiler.eu"));
}

#[test]
pub fn test_error_135() {
    run_error_test(&error_opts("135_head_empty_list.eu"));
}

#[test]
pub fn test_error_136() {
    run_error_test(&error_opts("136_tail_empty_list.eu"));
}

#[test]
pub fn test_error_137() {
    run_error_test(&error_opts("137_user_panic.eu"));
}

#[test]
pub fn test_error_138() {
    run_error_test(&error_opts("138_internal_no_panic_prefix.eu"));
}

#[test]
pub fn test_harness_142() {
    run_test(&opts("142_consecutive_metadata_blocks.eu"));
}

#[test]
pub fn test_harness_143() {
    run_test(&opts("143_deep_transform.eu"));
}

#[test]
pub fn test_harness_144() {
    run_test(&opts("144_lookup_monad_semantics.eu"));
}

#[test]
pub fn test_harness_145() {
    run_test(&opts("145_list_monad.eu"));
}

#[test]
pub fn test_harness_146() {
    run_test(&opts("146_ceil_floor_brackets.eu"));
}

#[test]
pub fn test_harness_147() {
    run_test(&opts("147_type_annotations.eu"));
}

#[test]
pub fn test_harness_148() {
    run_test(&opts("148_symbol_target_shortcut.eu"));
}

#[test]
pub fn test_harness_149() {
    run_test(&opts("149_bracket_inline_monad.eu"));
}

#[test]
pub fn test_harness_150() {
    run_test(&opts("150_named_diamond_import.eu"));
}

#[test]
pub fn test_harness_151() {
    run_test(&opts("151_nested_named_diamond.eu"));
}

#[test]
pub fn test_harness_152() {
    run_test(&opts("152_at_operator.eu"));
}

#[test]
pub fn test_harness_153() {
    run_test(&opts("153_cross_type_eq.eu"));
}

#[test]
pub fn test_harness_154() {
    run_test(&opts("154_fmt_lazy_values.eu"));
}

#[test]
pub fn test_harness_155() {
    run_test(&opts("155_cross_import_bracket.eu"));
}

#[test]
pub fn test_harness_156() {
    run_test(&opts("156_plain_doc_string_render.eu"));
}

#[test]
pub fn test_harness_157() {
    run_test(&opts("157_static_lookup_branches.eu"));
}

#[test]
pub fn test_harness_158() {
    run_test(&opts("158_export_internal.eu"));
}

/// Run a trace test: execute via the `eu` binary, check exit code 0 and verify
/// that every pattern in `expected_stderr` appears somewhere in stderr output.
fn run_trace_test(filename: &str, expected_stderr: &[&str]) {
    let path = format!("tests/harness/{filename}");
    let output = std::process::Command::new(eu_binary())
        .arg(&path)
        .bounded_output();

    let exit_code = output.status.code().unwrap_or(-1);
    let stderr = String::from_utf8_lossy(&output.stderr);

    assert_eq!(
        exit_code, 0,
        "trace test {filename} exited with code {exit_code}\nstderr:\n{stderr}"
    );

    for pattern in expected_stderr {
        assert!(
            stderr.contains(pattern),
            "stderr for {filename} does not contain {pattern:?}\nactual stderr:\n{stderr}"
        );
    }
}

/// Trace entry only (lazy): args shown as `<thunk>`.
#[test]
pub fn test_harness_159() {
    run_trace_test("159_trace_lazy.eu", &["→ add(x: <thunk>, y: <thunk>)"]);
}

/// Trace entry only (strict): args forced before logging.
#[test]
pub fn test_harness_160() {
    run_trace_test("160_trace_strict.eu", &["→ add(x: 1, y: 2)"]);
}

/// Trace entry and exit (lazy): result shown as `<thunk>`.
#[test]
pub fn test_harness_161() {
    run_trace_test(
        "161_trace_exit.eu",
        &["→ add(x: <thunk>, y: <thunk>)", "← add: <thunk>"],
    );
}

/// Trace entry and exit (strict): args and result forced before logging.
#[test]
pub fn test_harness_162() {
    run_trace_test(
        "162_trace_strict_exit.eu",
        &["→ add(x: 1, y: 2)", "← add: 3"],
    );
}

#[test]
pub fn test_harness_163() {
    run_test(&opts("163_prelude_selection.eu"));
}

#[test]
pub fn test_harness_164() {
    run_test(&opts("164_s_string.eu"));
}

/// Demand annotation. The `strict-accumulators` target (eu-oaz72.27) runs
/// self-recursive and mutually recursive accumulator loops: its
/// `constant-stack` validator FAILs on master, where loop A
/// (`(n = 0) then(a, loop(a + 1, n - 1))`) grew the stack two frames per
/// step. `test-laziness` checks that accumulators not needed on every path,
/// values captured by a returned closure and `foldl`'s accumulator stay lazy.
#[test]
pub fn test_harness_165() {
    run_test(&opts("165_demand_annotation.eu"));
}

#[test]
pub fn test_error_154() {
    run_error_test(&error_opts("154_internal_import_error.eu"));
}

#[test]
pub fn test_error_155() {
    run_error_test(&error_opts("155_block_content_in_soup_bracket.eu"));
}

#[test]
pub fn test_error_156() {
    run_error_test(&error_opts("156_soup_content_in_monad_bracket.eu"));
}

#[test]
pub fn test_error_157() {
    run_error_test(&error_opts("157_self_ref_function_call.eu"));
}

#[test]
pub fn test_target_symbol_shortcut_alpha() {
    let output = std::process::Command::new(eu_binary())
        .args(["-t", "alpha", "tests/harness/148_symbol_target_shortcut.eu"])
        .bounded_output();
    assert_eq!(output.status.code(), Some(0), "eu -t alpha should succeed");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(stdout, "---\n1\n", "alpha target should render 1");
}

#[test]
pub fn test_target_symbol_shortcut_self_named() {
    let output = std::process::Command::new(eu_binary())
        .args([
            "-t",
            "self-named",
            "tests/harness/148_symbol_target_shortcut.eu",
        ])
        .bounded_output();
    assert_eq!(
        output.status.code(),
        Some(0),
        "eu -t self-named should succeed"
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(stdout, "---\n3\n", "self-named target should render 3");
}

/// A `:suppress` declaration is left out of the rendered document. The
/// 148 fixture cannot show this: its `:main` target is rendered instead of
/// the whole file, so nothing outside that target appears either way.
#[test]
pub fn test_target_symbol_suppress_still_works() {
    let output = run_source(
        "suppressed.eu",
        "shown: 1\n\n` :suppress\nhidden: 99\n",
        &[],
        &[],
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(0), "stderr was:\n{stderr}");
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(stdout, "---\nshown: 1\n");
}

// ── Type check message tests ──────────────────────────────────────────────────

#[test]
pub fn test_typecheck_001_arg_mismatch() {
    run_typecheck_test("001_arg_mismatch.eu");
}

#[test]
pub fn test_typecheck_002_multi_arg() {
    run_typecheck_test("002_multi_arg.eu");
}

#[test]
pub fn test_typecheck_003_annotation_mismatch() {
    run_typecheck_test("003_annotation_mismatch.eu");
}

/// Also gates the eu-5q08 regression: a malformed `type:` annotation used to
/// be a hard error under `eu check --strict` but silently discarded (no
/// diagnostic at all, exit 0) under plain `eu` evaluation, even though type
/// checking runs unconditionally on every invocation. `extract_annotation`
/// in `core/typecheck/check.rs` discarded the `parse_scheme` `Err` via
/// `.ok()?` instead of surfacing it as a `TypeWarning`. Now that the fix is
/// in place, `run_typecheck_test`'s general eval-path parity check (see its
/// doc comment) covers this fixture like every other warning-bearing one,
/// so the once-separate standalone eval-path test has been folded in here.
#[test]
pub fn test_typecheck_004_invalid_annotation() {
    run_typecheck_test("004_invalid_annotation.eu");
}

#[test]
pub fn test_typecheck_005_no_warnings() {
    run_typecheck_test("005_no_warnings.eu");
}

#[test]
pub fn test_typecheck_006_polymorphic() {
    run_typecheck_test("006_polymorphic.eu");
}

#[test]
pub fn test_typecheck_007_type_unchecked() {
    run_typecheck_test("007_type_unchecked.eu");
}

#[test]
pub fn test_typecheck_008_literal_symbol() {
    run_typecheck_test("008_literal_symbol.eu");
}

#[test]
pub fn test_typecheck_009_function_name_in_warning() {
    run_typecheck_test("009_function_name_in_warning.eu");
}

#[test]
pub fn test_typecheck_010_for_number_binding() {
    run_typecheck_test("010_for_number_binding.eu");
}

#[test]
pub fn test_typecheck_011_for_string_binding() {
    run_typecheck_test("011_for_string_binding.eu");
}

#[test]
pub fn test_typecheck_012_for_correct_binding() {
    run_typecheck_test("012_for_correct_binding.eu");
}

#[test]
pub fn test_typecheck_013_io_number_binding() {
    run_typecheck_test("013_io_number_binding.eu");
}

#[test]
pub fn test_typecheck_014_let_any_binding() {
    run_typecheck_test("014_let_any_binding.eu");
}

// ── Prelude type annotation regression tests ──────────────────────────────────

/// Run `eu check <path>` and assert zero warnings (exit 0, empty stderr).
fn run_prelude_check(path: &str) {
    let output = std::process::Command::new(eu_binary())
        .args(["check", path])
        .bounded_output();

    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        output.status.code(),
        Some(0),
        "eu check {path} exited with non-zero status; stderr:\n{stderr}"
    );
    assert!(
        stderr.is_empty(),
        "eu check {path} produced unexpected warnings:\n{stderr}"
    );
}

#[test]
pub fn test_prelude_check_zero_warnings() {
    run_prelude_check("lib/prelude.eu");
}

#[test]
pub fn test_state_check_zero_warnings() {
    run_prelude_check("lib/state.eu");
}

#[test]
pub fn test_typecheck_015_row_var_no_warning() {
    run_typecheck_test("015_row_var_no_warning.eu");
}

#[test]
pub fn test_typecheck_016_row_var_missing_field() {
    run_typecheck_test("016_row_var_missing_field.eu");
}

#[test]
pub fn test_typecheck_017_row_var_wrong_field_type() {
    run_typecheck_test("017_row_var_wrong_field_type.eu");
}

#[test]
pub fn test_typecheck_018_block_app_merge_no_warn() {
    run_typecheck_test("018_block_app_merge_no_warn.eu");
}

#[test]
pub fn test_typecheck_019_block_app_rhs_overrides() {
    run_typecheck_test("019_block_app_rhs_overrides.eu");
}

#[test]
pub fn test_typecheck_020_block_app_gradual_boundary() {
    run_typecheck_test("020_block_app_gradual_boundary.eu");
}

#[test]
pub fn test_typecheck_021_row_var_block_app_preserves_field() {
    run_typecheck_test("021_row_var_block_app_preserves_field.eu");
}

// DEFERRED: `synthesise_app` does not yet propagate row variable bindings
// from function arguments into the return type.  When `extend({x:1})` is
// checked, unification binds `r → {}` but that substitution is not applied
// to the declared return type, so the result is treated as open and `result.w`
// produces no warning.  This test documents the desired end state.
#[test]
pub fn test_typecheck_022_row_var_block_app_absent_field_warns() {
    run_typecheck_test("022_row_var_block_app_absent_field_warns.eu");
}

// ── Monad namespace field type tests ─────────────────────────────────────────
//
// Verify that the explicit record type annotations on monad namespaces do not
// produce spurious warnings for well-typed direct field access calls.
//
// DEFERRED: type-mismatch warnings for direct-call monad field access
//   e.g. `for.bind(42, identity)` should warn "expected [a], found number".
//   The checker currently does not synthesise types through direct field access
//   on namespace bindings defined with function-definition syntax (f(x): ...).
//   Colon-block syntax (tests 010–014) is the supported path today.

#[test]
pub fn test_typecheck_023_for_map_no_warning() {
    run_typecheck_test("023_for_map_no_warning.eu");
}

#[test]
pub fn test_typecheck_024_for_bind_no_warning() {
    run_typecheck_test("024_for_bind_no_warning.eu");
}

// ── Row polymorphism prelude annotations ────────────────────────────────────

#[test]
pub fn test_typecheck_025_merge_row_poly_no_warning() {
    run_typecheck_test("025_merge_row_poly_no_warning.eu");
}

#[test]
pub fn test_typecheck_029_merge_all_row_poly_no_warning() {
    run_typecheck_test("029_merge_all_row_poly_no_warning.eu");
}

// ── Dict type prelude annotations ──────────────────────────────────────────

#[test]
pub fn test_typecheck_026_map_values_dict_no_warning() {
    run_typecheck_test("026_map_values_dict_no_warning.eu");
}

#[test]
pub fn test_typecheck_027_values_keys_dict_no_warning() {
    run_typecheck_test("027_values_keys_dict_no_warning.eu");
}

#[test]
pub fn test_typecheck_028_group_by_dict_no_warning() {
    run_typecheck_test("028_group_by_dict_no_warning.eu");
}

// ── Recursive types (equirecursive Mu) ─────────────────────────────────────

#[test]
pub fn test_typecheck_030_recursive_alias_no_hang() {
    run_typecheck_test("030_recursive_alias_no_hang.eu");
}

#[test]
pub fn test_typecheck_031_json_function_no_warning() {
    run_typecheck_test("031_json_function_no_warning.eu");
}

#[test]
pub fn test_typecheck_032_nonrecursive_alias_flat() {
    run_typecheck_test("032_nonrecursive_alias_flat.eu");
}

#[test]
pub fn test_typecheck_033_json_dict_no_warning() {
    run_typecheck_test("033_json_dict_no_warning.eu");
}

#[test]
pub fn test_typecheck_034_literal_string_synthesis() {
    run_typecheck_test("034_literal_string_synthesis.eu");
}

#[test]
pub fn test_typecheck_035_literal_string_dsl() {
    run_typecheck_test("035_literal_string_dsl.eu");
}

#[test]
pub fn test_typecheck_036_literal_string_mismatch() {
    run_typecheck_test("036_literal_string_mismatch.eu");
}

#[test]
pub fn test_typecheck_037_union_absorbs_literal_string() {
    run_typecheck_test("037_union_absorbs_literal_string.eu");
}

#[test]
pub fn test_typecheck_038_literal_string_annotation_widens() {
    run_typecheck_test("038_literal_string_annotation_widens.eu");
}

#[test]
pub fn test_typecheck_039_narrowing_true_branch_no_warn() {
    run_typecheck_test("039_narrowing_true_branch_no_warn.eu");
}

#[test]
pub fn test_typecheck_040_narrowing_subtraction_no_warn() {
    run_typecheck_test("040_narrowing_subtraction_no_warn.eu");
}

#[test]
pub fn test_typecheck_041_narrowing_cond_no_warn() {
    run_typecheck_test("041_narrowing_cond_no_warn.eu");
}

#[test]
pub fn test_typecheck_042_narrowing_rebind_not_narrowed() {
    run_typecheck_test("042_narrowing_rebind_not_narrowed.eu");
}

#[test]
pub fn test_typecheck_043_narrowing_nil_check() {
    run_typecheck_test("043_narrowing_nil_check.eu");
}

#[test]
pub fn test_typecheck_044_clause_operator() {
    run_typecheck_test("044_clause_operator.eu");
}

#[test]
pub fn test_typecheck_045_narrowing_union_subtraction() {
    run_typecheck_test("045_narrowing_union_subtraction.eu");
}

#[test]
pub fn test_typecheck_046_narrowing_then_no_warn() {
    run_typecheck_test("046_narrowing_then_no_warn.eu");
}

#[test]
pub fn test_typecheck_047_narrowing_user_brancher() {
    run_typecheck_test("047_narrowing_user_brancher.eu");
}

#[test]
pub fn test_typecheck_048_nonempty_list_literal_tuple() {
    run_typecheck_test("048_nonempty_list_literal_tuple.eu");
}

#[test]
pub fn test_typecheck_049_nonempty_nil_narrowing() {
    run_typecheck_test("049_nonempty_nil_narrowing.eu");
}

#[test]
pub fn test_typecheck_050_nonempty_head_tuple_precise() {
    run_typecheck_test("050_nonempty_head_tuple_precise.eu");
}

#[test]
pub fn test_typecheck_051_nonempty_empty_head_warns() {
    run_typecheck_test("051_nonempty_empty_head_warns.eu");
}

#[test]
pub fn test_typecheck_052_for_elem_type_correct_use() {
    run_typecheck_test("052_for_elem_type_correct_use.eu");
}

#[test]
pub fn test_typecheck_053_for_string_elem_correct() {
    run_typecheck_test("053_for_string_elem_correct.eu");
}

#[test]
pub fn test_typecheck_054_io_elem_type_correct() {
    run_typecheck_test("054_io_elem_type_correct.eu");
}

#[test]
pub fn test_typecheck_055_user_monad_elem_type() {
    run_typecheck_test("055_user_monad_elem_type.eu");
}

#[test]
pub fn test_typecheck_056_hkt_list_app_no_warning() {
    run_typecheck_test("056_hkt_list_app_no_warning.eu");
}

#[test]
pub fn test_typecheck_057_hkt_forall_annotation_parse() {
    run_typecheck_test("057_hkt_forall_annotation_parse.eu");
}

#[test]
pub fn test_typecheck_058_hkt_kind_annotation_parse() {
    run_typecheck_test("058_hkt_kind_annotation_parse.eu");
}

#[test]
pub fn test_typecheck_059_user_monad_hkt_map_type() {
    run_typecheck_test("059_user_monad_hkt_map_type.eu");
}

#[test]
pub fn test_typecheck_060_let_correct_binding() {
    run_typecheck_test("060_let_correct_binding.eu");
}

#[test]
pub fn test_typecheck_061_let_wrong_type() {
    run_typecheck_test("061_let_wrong_type.eu");
}

#[test]
pub fn test_typecheck_062_for_correct_binding() {
    run_typecheck_test("062_for_correct_binding.eu");
}

#[test]
pub fn test_typecheck_063_for_wrong_binding() {
    run_typecheck_test("063_for_wrong_binding.eu");
}

// ── B6: Dependent record indexed access ────────────────────────────────────

#[test]
pub fn test_typecheck_064_lookup_literal_key_correct() {
    run_typecheck_test("064_lookup_literal_key_correct.eu");
}

#[test]
pub fn test_typecheck_065_lookup_key_typo_warns() {
    run_typecheck_test("065_lookup_key_typo_warns.eu");
}

#[test]
pub fn test_typecheck_066_lookup_open_record_no_warning() {
    run_typecheck_test("066_lookup_open_record_no_warning.eu");
}

#[test]
pub fn test_typecheck_067_lookup_dict_value_type() {
    run_typecheck_test("067_lookup_dict_value_type.eu");
}

#[test]
pub fn test_typecheck_068_projection_second_correct() {
    run_typecheck_test("068_projection_second_correct.eu");
}

#[test]
pub fn test_typecheck_069_projection_value_type_mismatch() {
    run_typecheck_test("069_projection_value_type_mismatch.eu");
}

// ── B7: Prelude type-summary cache — behaviour preservation ──────────────────

#[test]
pub fn test_typecheck_070_predicate_narrowing() {
    run_typecheck_test("070_predicate_narrowing.eu");
}

#[test]
pub fn test_typecheck_071_then_brancher() {
    run_typecheck_test("071_then_brancher.eu");
}

#[test]
pub fn test_typecheck_072_user_brancher_wrapping_free() {
    run_typecheck_test("072_user_brancher_wrapping_free.eu");
}

#[test]
pub fn test_typecheck_073_head_tail_free() {
    run_typecheck_test("073_head_tail_free.eu");
}

#[test]
pub fn test_typecheck_074_partial_type_parses() {
    run_typecheck_test("074_partial_type_parses.eu");
}

#[test]
pub fn test_typecheck_075_execution_error_type() {
    run_typecheck_test("075_execution_error_type.eu");
}

#[test]
pub fn test_typecheck_076_partial_warns_in_total_position() {
    run_typecheck_test("076_partial_warns_in_total_position.eu");
}

#[test]
pub fn test_typecheck_077_partial_silent_in_any() {
    run_typecheck_test("077_partial_silent_in_any.eu");
}

#[test]
pub fn test_typecheck_078_merge_row_inference_no_warn() {
    run_typecheck_test("078_merge_row_inference_no_warn.eu");
}

#[test]
pub fn test_typecheck_079_merge_row_field_type_mismatch() {
    run_typecheck_test("079_merge_row_field_type_mismatch.eu");
}

#[test]
pub fn test_typecheck_080_non_block_param_no_row_var() {
    run_typecheck_test("080_non_block_param_no_row_var.eu");
}

#[test]
pub fn test_typecheck_081_constraint_satisfied() {
    run_typecheck_test("081_constraint_satisfied.eu");
}

#[test]
pub fn test_typecheck_082_constraint_violated() {
    run_typecheck_test("082_constraint_violated.eu");
}

#[test]
pub fn test_typecheck_083_constraint_gradual_any() {
    run_typecheck_test("083_constraint_gradual_any.eu");
}

#[test]
pub fn test_typecheck_084_random_correct_binding() {
    run_typecheck_test("084_random_correct_binding.eu");
}

#[test]
pub fn test_typecheck_085_random_wrong_binding() {
    run_typecheck_test("085_random_wrong_binding.eu");
}

#[test]
pub fn test_typecheck_086_user_monad_with_monad_meta() {
    run_typecheck_test("086_user_monad_with_monad_meta.eu");
}

#[test]
pub fn test_typecheck_087_for_wrong_element_type() {
    run_typecheck_test("087_for_wrong_element_type.eu");
}

#[test]
pub fn test_typecheck_088_deprecated_bare() {
    run_typecheck_test("088_deprecated_bare.eu");
}

#[test]
pub fn test_typecheck_089_deprecated_with_message() {
    run_typecheck_test("089_deprecated_with_message.eu");
}

#[test]
pub fn test_typecheck_090_deprecated_with_replacement() {
    run_typecheck_test("090_deprecated_with_replacement.eu");
}

#[test]
pub fn test_typecheck_091_deprecated_not_referenced() {
    run_typecheck_test("091_deprecated_not_referenced.eu");
}

#[test]
pub fn test_error_158() {
    run_error_test(&error_opts("158_self_assign_direct.eu"));
}

#[test]
pub fn test_error_159() {
    run_error_test(&error_opts("159_self_assign_function_pos.eu"));
}

#[test]
pub fn test_error_160() {
    run_error_test(&error_opts("160_unclosed_block.eu"));
}

#[test]
pub fn test_error_161() {
    run_error_test(&error_opts("161_unclosed_list.eu"));
}

#[test]
pub fn test_error_162() {
    run_error_test(&error_opts("162_unclosed_paren.eu"));
}

#[test]
pub fn test_error_163() {
    run_error_test(&error_opts("163_malformed_decl_head.eu"));
}

#[test]
/// W4p2: a bare colon (no head) at block level is wrapped in ERROR;
/// surrounding valid declarations still parse.
pub fn test_error_164() {
    run_error_test(&error_opts("164_error_recovery_bare_colon.eu"));
}

#[test]
/// W4p2: a malformed declaration inside a nested block is wrapped in ERROR;
/// the outer block and sibling declarations still parse.
pub fn test_error_165() {
    run_error_test(&error_opts("165_error_recovery_nested_block.eu"));
}

#[test]
/// W4p2: a malformed declaration (bare colon) alongside valid declarations
/// reports an error with a span pointing at the bare colon, not the start
/// of the file.
pub fn test_error_166() {
    run_error_test(&error_opts("error_166.eu"));
}

#[test]
/// eu-9tah.3: a git import block missing the mandatory `commit` field
/// produces a clear error message referencing the commit SHA requirement.
pub fn test_error_167() {
    run_error_test(&error_opts("error_167.eu"));
}

#[test]
/// io.shell without a cmd field should produce a proper IoFail error, not a panic.
pub fn test_error_168() {
    run_error_test(&io_error_opts("168_io_shell_missing_cmd.eu"));
}

/// Regression coverage for eu-1tkk.7.21: the "IO operations are not
/// permitted" error (raised when a `requires-io` target is run *without*
/// `--allow-io`) lost its source location between 0.13.2 and 0.14 **in blob
/// (default) prelude mode**. Root cause: entering a blob-reconstructed
/// prelude global (`io.shell` / `io.fail` / ...) stamps the machine's live
/// annotation register with a `Smid::global_slot` identity — deliberately
/// "valid" (so blame classification can key on it) but resolving to no
/// source position — which clobbered the real user call site that had been
/// recorded moments earlier.
///
/// **Both prelude modes** (eu-oaz72.202): these tests once carried
/// `#[cfg(prelude_blob_ok)]`, on the reasoning that source-prelude mode
/// legitimately showed no location. It did not: in that mode prelude code
/// carries real prelude locations, which overwrote the user call site in the
/// machine's fallback register, so the error lost its location in source
/// mode alone — a source/blob divergence. The machine now keeps the last
/// *user-file* location as the fallback, so both modes report the call
/// site. The suppression of non-user primary labels (eu-1tkk.7.8) is
/// unchanged. Without the cfg gate they run in both CI configurations
/// (blob, and no blob — the source prelude); they also pass with a blob
/// present under `EU_SOURCE_PRELUDE=1`, which no CI job runs today.
///
/// Each fixture also has a `test_error_*` function with its `.expect`
/// sidecar, but only `094`'s runs without `--allow-io`. These all do, against
/// the binary itself, and check where the primary label points: at the call
/// in the fixture. `io.fail` needs no permission, so `072` fails with its own
/// message; the others say that IO is not permitted.
#[test]
pub fn test_error_072_fails_with_its_message_when_io_is_not_allowed() {
    // `io.fail` performs nothing, so it needs no permission.
    let output = std::process::Command::new(eu_binary())
        .args(["tests/harness/errors/072_io_fail.eu"])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "stderr was:\n{stderr}");
    assert!(
        stderr.contains("io.fail: deliberate test failure")
            && stderr.contains("072_io_fail.eu:3:7"),
        "stderr was:\n{stderr}"
    );
    assert!(!stderr.contains("not permitted"), "stderr was:\n{stderr}");
}

#[test]
pub fn test_error_094_not_allowed_has_location() {
    let output = std::process::Command::new(eu_binary())
        .args(["tests/harness/errors/094_io_no_flag.eu", "-t", "result"])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "stderr was:\n{stderr}");
    assert!(
        stderr.contains("IO operations are not permitted"),
        "stderr was:\n{stderr}"
    );
    assert!(
        stderr.contains("094_io_no_flag.eu:4:9"),
        "expected the not-permitted error to carry the io.shell call site \
         (094_io_no_flag.eu:4:9), but stderr was:\n{stderr}"
    );
}

#[test]
pub fn test_error_106_not_allowed_has_location() {
    let output = std::process::Command::new(eu_binary())
        .args(["tests/harness/errors/106_io_check_fail.eu"])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "stderr was:\n{stderr}");
    assert!(
        stderr.contains("IO operations are not permitted"),
        "stderr was:\n{stderr}"
    );
    assert!(
        stderr.contains("106_io_check_fail.eu:2:23"),
        "expected the not-permitted error to carry the io.shell call site \
         (106_io_check_fail.eu:2:23), but stderr was:\n{stderr}"
    );
}

#[test]
pub fn test_error_168_not_allowed_has_location() {
    let output = std::process::Command::new(eu_binary())
        .args(["tests/harness/errors/168_io_shell_missing_cmd.eu"])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(1), "stderr was:\n{stderr}");
    assert!(
        stderr.contains("IO operations are not permitted"),
        "stderr was:\n{stderr}"
    );
    assert!(
        stderr.contains("168_io_shell_missing_cmd.eu:4:7"),
        "expected the not-permitted error to carry the io.shell call site \
         (168_io_shell_missing_cmd.eu:4:7), but stderr was:\n{stderr}"
    );
}

#[test]
/// Importing a malformed JSONL stream should produce a clear error, not a panic.
pub fn test_error_169() {
    run_error_test(&error_opts("169_malformed_jsonl_stream.eu"));
}

#[test]
/// graph.topo-sort with non-numeric edge values used to produce a locationless
/// Panic from collect_num_list; after the fix it emits a NotValue error with
/// source location.
pub fn test_error_173() {
    run_error_test(&error_opts("error_173.eu"));
}

#[test]
/// str.join-on on a list of numbers used to emit TypeMismatch with
/// Smid::default(); after the fix StrListIterator carries the call-site Smid.
pub fn test_error_174() {
    run_error_test(&error_opts("error_174.eu"));
}

#[test]
/// sort-nums on a string used to produce a locationless type-mismatch error
/// from DataIterator; after the fix the error carries the call-site Smid.
pub fn test_error_175() {
    run_error_test(&error_opts("error_175.eu"));
}

#[test]
/// Assertion failure on an interpolated string used to show `<string>` instead
/// of the actual string value in the EXPECT FAILED message (eu-kw67).
/// After the fix, `render_debug_repr_forced` evaluates the inner thunk and
/// shows the real string.
pub fn test_error_176() {
    run_error_test(&error_opts("error_176.eu"));
}

#[test]
/// Assertion failure diagnostic used to show the prelude `//=` definition
/// as the primary source location (eu-4qy4).  After the fix, when no
/// user-file source location is available, the prelude label is suppressed.
pub fn test_error_177() {
    run_error_test(&error_opts("error_177.eu"));
}

#[test]
/// Syntactically invalid type-DSL in an s-string produces a compile error.
pub fn test_error_178() {
    run_error_test(&error_opts("error_178.eu"));
}

#[test]
/// Exporting a JSON u64 value exceeding i64::MAX to YAML must produce an
/// ordinary diagnostic — `EU-RENDER-UNREPRESENTABLE`, with a primary label
/// on the offending value — rather than aborting the process with a Rust
/// panic. The sidecar asserts the label's `file:line:col`, not just the
/// wording, and anchors on the `┌─` line so that a location regression
/// cannot be masked by the `while evaluating (outermost first):` note
/// (eu-1tkk.7.20).
pub fn test_error_171() {
    run_error_test(&error_opts("171_yaml_large_uint.eu"));
}

#[test]
/// The same value exported to TOML: TOML integers are signed 64-bit too, so
/// this reached an `unreachable!` in the TOML exporter and aborted the
/// process. Companion to `test_error_171` (eu-1tkk.7.20).
pub fn test_error_211() {
    run_error_test(&error_opts("211_toml_large_uint.eu"));
}

#[test]
/// Rendering an ordinary block as html aborted the process with a Rust
/// panic in the markup emitter's state machine — the shape every
/// `eu -x html file.eu` without a target produces. Now a diagnostic
/// (eu-1tkk.7.24).
pub fn test_error_214() {
    run_error_test(&error_opts("214_html_block_shape.eu"));
}

#[test]
/// Rendering a bare scalar as html silently produced no output at all and
/// exited 0. Now the same shape check reports it (eu-1tkk.7.24).
pub fn test_error_215() {
    run_error_test(&error_opts("215_html_scalar_shape.eu"));
}

/// HTML has no way to escape a tag or attribute name, so one it cannot hold
/// was written as it was, and what was in it was read as markup.
#[test]
pub fn test_error_495_html_attribute_name() {
    run_error_test(&error_opts("495_html_attribute_name.eu"));
}

#[test]
pub fn test_error_496_html_tag_name() {
    run_error_test(&error_opts("496_html_tag_name.eu"));
}

/// A list as an attribute's value put the names and values after it out of
/// step, so that a value was written as a name.
#[test]
pub fn test_error_497_html_attribute_value_list() {
    run_error_test(&error_opts("497_html_attribute_value_list.eu"));
}

/// A list or block as the tag was passed over, and the text after it became
/// the tag.
#[test]
pub fn test_error_500_html_tag_list() {
    run_error_test(&error_opts("500_html_tag_list.eu"));
}

#[test]
pub fn test_error_512_xml_unclosed_element() {
    run_error_test(&error_opts("512_xml_unclosed_element.eu"));
}

#[test]
pub fn test_error_513_xml_no_element() {
    run_error_test(&error_opts("513_xml_no_element.eu"));
}

#[test]
pub fn test_error_514_graph_too_many_nodes() {
    run_error_test(&error_opts("514_graph_too_many_nodes.eu"));
}

#[test]
pub fn test_error_515_graph_fractional_nodes() {
    run_error_test(&error_opts("515_graph_fractional_nodes.eu"));
}

#[test]
pub fn test_error_516_graph_negative_nodes() {
    run_error_test(&error_opts("516_graph_negative_nodes.eu"));
}

#[test]
pub fn test_error_517_lone_quote() {
    run_error_test(&error_opts("517_lone_quote.eu"));
}

#[test]
pub fn test_error_518_monadic_block_trailing_dot() {
    run_error_test(&error_opts("518_monadic_block_trailing_dot.eu"));
}

#[test]
pub fn test_error_519_import_lone_bracket() {
    run_error_test(&error_opts("519_import_lone_bracket.eu"));
}

#[test]
pub fn test_error_520_many_syntax_errors() {
    run_error_test(&error_opts("520_many_syntax_errors.eu"));
}

#[test]
pub fn test_error_521_contract_many_violations() {
    run_error_test(&error_opts("521_contract_many_violations.eu"));
}

#[test]
pub fn test_error_522_io_timeout_not_whole() {
    run_error_test(&io_error_opts("522_io_timeout_not_whole.eu"));
}

#[test]
pub fn test_error_523_io_stdin_list() {
    run_error_test(&io_error_opts("523_io_stdin_list.eu"));
}

#[test]
pub fn test_error_524_io_timeout_list() {
    run_error_test(&io_error_opts("524_io_timeout_list.eu"));
}

/// Run `eu` on `source`, saved as `name`, with `args` and `env`.
fn run_source(
    name: &str,
    source: &str,
    args: &[&str],
    env: &[(&str, &std::ffi::OsStr)],
) -> std::process::Output {
    let dir = tempfile::tempdir().expect("temporary directory");
    let path = dir.path().join(name);
    std::fs::write(&path, source).expect("write source");
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.arg(&path).args(args).envs(env.iter().copied());
    run_with_deadline(cmd, std::time::Duration::from_secs(300)).expect("eu did not finish")
}

/// eu-ewvw2 — `par-map` inside a `par-map` worker runs in that worker. Each
/// level forked again, so a recursive function multiplied the processes.
#[test]
#[cfg(unix)]
pub fn test_par_map_does_not_fork_in_a_worker() {
    let source = "sums(n): if(n < 2, n, [n - 1, n - 2] par-map(sums) sum)\nresult: sums(5)\n";
    let on = |value: &'static str| std::ffi::OsStr::new(value);
    let env = [("EU_PP_TRACE", on("1")), ("EU_PP_WORKERS", on("2"))];
    let out = run_source("nested.eu", source, &["-j"], &env);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{stderr}");
    assert!(String::from_utf8_lossy(&out.stdout).contains("\"result\": 5"));
    assert_eq!(stderr.matches("forked").count(), 1, "{stderr}");
    assert!(stderr.contains("sequential (inside a worker)"), "{stderr}");
}

/// eu-ewvw2 — the environment block is built on every run, and a variable that
/// is not Unicode panicked.
#[test]
#[cfg(unix)]
pub fn test_environment_variable_that_is_not_unicode() {
    use std::os::unix::ffi::OsStrExt;
    let bad = std::ffi::OsStr::from_bytes(b"a\xffb");
    let out = run_source("env.eu", "x: io.env.BAD\n", &["-j"], &[("BAD", bad)]);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("\"x\": \"a\u{fffd}b\""), "{stdout}");
}

/// eu-ewvw2 — a command-line argument that is not Unicode panicked. It
/// is a usage error.
#[test]
#[cfg(target_os = "linux")]
pub fn test_argument_that_is_not_unicode() {
    use std::os::unix::ffi::OsStrExt;
    let bad = std::ffi::OsStr::from_bytes(b"a\xffb.eu");
    let deadline = std::time::Duration::from_secs(300);

    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["-e", "1"]).arg("-t").arg(bad);
    let out = run_with_deadline(cmd, deadline).expect("eu did not finish");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("invalid UTF-8"), "{stderr}");
    assert_eq!(out.status.code(), Some(2), "{stderr}");
}

/// eu-ewvw2 — each bind nested in another's action took a native stack frame.
/// A debug build runs this on a small stack, so that a short list shows it.
#[test]
#[cfg(unix)]
pub fn test_io_binds_nested_to_the_left() {
    let source = "add(n, x): io.return(x + n)\n\
                  step(acc, n): io.bind(acc, add(n))\n\
                  ` :main\n\
                  main: range(0, 20000) foldl(step, io.return(0))\n";
    let stack = std::ffi::OsStr::new("16384");
    let out = run_source("binds.eu", source, &["-j"], &[("EU_TEST_STACK_KIB", stack)]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&out.stdout).trim(), "199990000");
}

/// eu-ewvw2 — an array with far too many dimensions is refused, by their
/// number, within 3 GiB.
#[test]
#[cfg(target_os = "linux")]
pub fn test_array_of_many_dimensions_is_refused_in_little_memory() {
    let mut cmd = std::process::Command::new("sh");
    cmd.args(["-c", "ulimit -v 3000000; exec \"$0\" \"$@\""])
        .arg(eu_binary())
        .args(["-e", "arr.zeros(repeat(1) take(30000))"])
        // `eu -e` reads standard input when it is a pipe, and waits for its end.
        .stdin(std::process::Stdio::null());
    let out = run_with_deadline(cmd, std::time::Duration::from_secs(300)).expect("eu finishes");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("at most 32 dimensions"), "{stderr}");
}

#[test]
pub fn test_error_501_html_tag_block() {
    run_error_test(&error_opts("501_html_tag_block.eu"));
}

/// eu-92f0m.18 — `edn-format` panics on such a character.
#[test]
pub fn test_error_498_edn_character_cut() {
    run_error_test(&error_opts("498_edn_character_cut.eu"));
}

/// Text read at run time has the nesting limit that an imported file has.
#[test]
pub fn test_error_499_parse_as_nested_too_deeply() {
    run_error_test(&error_opts("499_parse_as_nested_too_deeply.eu"));
}

#[test]
/// eu-1z503 — a non-text block key aborted the process inside
/// `AsKey::as_key`. Reachable from ordinary source via `kv-block(1, "a")`,
/// though not from any importer: they all normalise or reject such keys.
pub fn test_error_218() {
    run_error_test(&error_opts("218_json_block_key.eu"));
}

#[test]
/// eu-1z503, TOML's `as_str().unwrap()`. Companion to `test_error_218`.
pub fn test_error_219() {
    run_error_test(&error_opts("219_toml_block_key.eu"));
}

#[test]
/// eu-1z503, the eu exporter's `panic!` on a non-string/symbol key.
/// Companion to `test_error_218`.
pub fn test_error_220() {
    run_error_test(&error_opts("220_eu_block_key.eu"));
}

#[test]
/// TOML has no null, and the exporter rendered one as an empty string —
/// so a null and a genuine "" became indistinguishable in the output and
/// on re-import. Now reported, with the offending lookup labelled
/// (eu-1tkk.7.28).
pub fn test_error_216() {
    run_error_test(&error_opts("216_toml_null.eu"));
}

#[test]
/// YAML mappings with complex (non-scalar) keys should produce a clear error,
/// not a panic. Covers the bad-key-type path in the YAML parser.
pub fn test_error_172() {
    run_error_test(&error_opts("172_yaml_complex_key.eu"));
}

#[test]
/// A failing numeric assertion must render actual/expected through the
/// intrinsic ABI and raise `AssertionFailed`, not panic (eu-mr5e).
pub fn test_error_179() {
    run_error_test(&error_opts("179_assert_fail_scalar.eu"));
}

#[test]
/// A key-not-found lookup on a large block walks the whole kv-pair spine to
/// build the "did you mean?" hint; the walk must stay GC-safe (eu-f3ss).
pub fn test_error_180() {
    run_error_test(&error_opts("180_lookup_fail_large_block.eu"));
}

#[test]
/// An exact-arity call to a user-defined function takes the `DirectApp` fast
/// path, which used to suppress the call site's `Ann` wrapper; an error raised
/// inside the prelude then reached the diagnostic with no user location at all.
/// After the fix the call site anchors the span and the trace (eu-1tkk.7).
pub fn test_error_181() {
    run_error_test(&error_opts("181_direct_app_call_site.eu"));
}

#[test]
/// A static `.key` lookup on a value that evaluates to a function (not a
/// block) used to report the self-contradictory "tried to call a function
/// as a function" (NotCallable with actual_type = "function"). After the
/// fix it raises `LookupOnFunction`, reporting the actual mistake — a key
/// lookup on a non-block — instead of a fabricated call (eu-m93j).
pub fn test_191_lookup_on_function() {
    run_error_test(&error_opts("191_lookup_on_function.eu"));
}

#[test]
/// `add(1) + 1`: a partial application (1 of 2 args supplied) used in
/// arithmetic. Function values have no data-constructor tag, so `num_arg`
/// used to default straight to `Block.tag()`, reporting "found block" and a
/// misdirecting "did you mean block.field?" hint for a value that was never
/// a block. After the fix, `num_arg` checks arity first and raises
/// `ExecutionError::UnexpectedFunction`, reporting "found a function"
/// instead (eu-1tkk.7.9). Also covers the `catenation_arith` diagnostics
/// corpus fixture's underlying message-content bug.
pub fn test_192_function_not_block() {
    run_error_test(&error_opts("192_function_not_block.eu"));
}

#[test]
/// `xs nth(10)` on a three-element list: the Phase 2 curated trace
/// (eu-1tkk.7.12). Gates all three properties design spec §4.3 asks of a
/// boundary combinator at once, in order, via one `(?s)` stderr regex:
/// the message reports the real index and the real length rather than
/// leaking `drop`'s mechanical "tail of empty list"; the primary location
/// is the user's own `xs nth(10)` call site, not a `[prelude]` line; and
/// the curated `while evaluating (outermost first):` note keeps the user
/// frame *and* names the boundary combinator (`in 'nth'`) that the raw
/// continuation dump alone no longer carries — `nth` raises at its own
/// edge, so its frame lives in the env (lexical scope) trace and is
/// recovered by `curate_trace_with_env`.
pub fn test_193_curated_trace() {
    run_error_test(&error_opts("193_curated_trace.eu"));
}

/// Wall-clock budget for the eu-gua64 complexity gate below.
///
/// A correct compiler runs `210_inline_arg_sharing.eu` in ~0.15s
/// (debug build, measured); one that duplicates inlined arguments needs
/// 2^29 evaluation steps — over ten minutes in a *release* build and far
/// longer in a debug one. Three orders of magnitude of headroom either
/// side, so a heavily loaded build machine cannot flip the verdict.
const GUA64_DEADLINE: std::time::Duration = std::time::Duration::from_secs(180);

#[test]
/// eu-gua64: the inliner must share, not copy, a non-atomic argument
/// whose binder the callee uses more than once.
///
/// This is a *complexity* regression, so the verdict alone cannot gate
/// it — the duplicating compiler computes exactly the same answers, just
/// exponentially more slowly. The deadline below is the gate, and it runs
/// first: with the defect present the subprocess is killed and the test
/// fails, rather than the suite hanging. `run_test` afterwards applies
/// the ordinary harness verdict (`RESULT` computed from all ten checks in
/// the file) so the correctness half is gated the usual way.
pub fn test_210_inline_arg_sharing() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args([
        "--heap-limit-mib",
        "2048",
        "-t",
        "main",
        "tests/harness/210_inline_arg_sharing.eu",
    ]);
    let output = run_with_deadline(cmd, GUA64_DEADLINE).unwrap_or_else(|| {
        panic!(
            "210_inline_arg_sharing.eu did not complete within {}s — \
             the inliner is duplicating a non-atomic argument across the \
             repeated uses of its binder, making the recursive caller 2^n \
             (eu-gua64, `beta_reduce` in src/core/inline/reduce.rs)",
            GUA64_DEADLINE.as_secs()
        )
    });
    assert!(
        output.status.success(),
        "eu exited {:?} on 210_inline_arg_sharing.eu\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stderr)
    );

    run_test(&opts("210_inline_arg_sharing.eu"));
}

/// Tick count for evaluating one top-level binding of a harness file with
/// `-e`, so the measured binding needs no target metadata.
fn ticks_for_binding(file: &str, binding: &str) -> u64 {
    ticks_for_binding_with(file, binding, &[])
}

/// How long [`ticks_for_binding_with`] waits for `eu`. Tick counts are the
/// gate, so this only stops a run that would never end (an exponential
/// regression) from hanging the suite; a correct run takes about a second.
const TICKS_DEADLINE: std::time::Duration = std::time::Duration::from_secs(600);

/// [`ticks_for_binding`] with `extra` arguments to `eu run` (such as
/// `--source-prelude`), failing if `eu` has not finished within
/// [`TICKS_DEADLINE`].
fn ticks_for_binding_with(file: &str, binding: &str, extra: &[&str]) -> u64 {
    let path = format!("tests/harness/{file}");
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["run", "-S", "--heap-limit-mib", "8192"])
        .args(extra)
        .args(["-e", binding, &path]);
    let output = run_with_deadline(cmd, TICKS_DEADLINE).unwrap_or_else(|| {
        panic!(
            "eu did not finish {file} binding {binding} {extra:?} within {}s",
            TICKS_DEADLINE.as_secs()
        )
    });
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "eu failed on {file} binding {binding}:\n{stderr}"
    );
    stderr
        .lines()
        .find_map(|l| {
            let (key, value) = l.split_once(':')?;
            (key.trim() == "Ticks").then(|| value.trim().replace(',', "").parse().ok())?
        })
        .unwrap_or_else(|| panic!("no Ticks in -S output:\n{stderr}"))
}

#[test]
/// eu-w2oi8: an argument whose binder occurs once, but under a lambda, is
/// evaluated once per application of that lambda if it is substituted,
/// so the inliner must bind it once instead.
///
/// `walk` in `210_inline_arg_sharing.eu` applies `_ + k` once per list
/// element. With a heavy argument for `k` substituted, each extra element
/// costs a whole `heavy(200)` (about 2,200 ticks); shared, it costs what the
/// control costs, which passes the same value through a name (about 150).
/// The gate compares the cost of 20 extra elements in the two arms, so the
/// one-off cost of computing `k` cancels out.
pub fn test_210_arg_under_lambda_shared() {
    let file = "210_inline_arg_sharing.eu";

    // Positive control: the gate below only reaches `beta_reduce` if the
    // inliner still copies `walk` into the call site. `walk` uses `xs`
    // twice, so a specialised copy binds it as `__shared_xs` whether or not
    // the fix is present; and with the fix, `k` (used once, under a lambda)
    // is bound as `__shared_k`.
    let dump = std::process::Command::new(eu_binary())
        .args([
            "dump",
            "pruned",
            "--embed",
            &format!("tests/harness/{file}"),
        ])
        .bounded_output();
    assert!(dump.status.success(), "eu dump pruned failed on {file}");
    let dump = String::from_utf8_lossy(&dump.stdout);
    let start = dump
        .find("lam-raw-small: ")
        .unwrap_or_else(|| panic!("no lam-raw-small binding in the pruned dump of {file}"));
    let end = dump[start..]
        .find("lam-raw-large: ")
        .map_or(dump.len(), |n| start + n);
    let site = &dump[start..end];
    assert!(
        site.contains("__shared_xs"),
        "`walk` is no longer copy-specialised into `lam-raw-small`, so the tick \
         gate below cannot reach `beta_reduce`: {site}"
    );
    assert!(
        site.contains("__shared_k"),
        "`k`, used once under a lambda in `walk`, was substituted rather than \
         bound once (eu-w2oi8, `beta_reduce` in src/core/inline/reduce.rs): {site}"
    );

    let slope = |small: &str, large: &str| {
        let (s, l) = (
            ticks_for_binding(file, small),
            ticks_for_binding(file, large),
        );
        l.checked_sub(s).unwrap_or_else(|| {
            panic!("{large} cost {l} ticks, fewer than {small} at {s}: the fixture no longer scales with N")
        })
    };
    let shared = slope("lam-shared-small", "lam-shared-large");
    let raw = slope("lam-raw-small", "lam-raw-large");
    assert!(
        raw <= shared * 2,
        "20 extra elements cost {raw} ticks with the argument written in place \
         against {shared} with it shared through a name: the argument is \
         recomputed on each application of the lambda it occurs under \
         (eu-w2oi8, `beta_reduce` in src/core/inline/reduce.rs)"
    );
}

#[test]
/// eu-bc34x: a metadata-annotated binding's RHS must memoise once and be
/// shared across every reader, the same as an unannotated one.
///
/// This is a *complexity* regression (multiplicative instead of additive
/// cost), so the verdict alone cannot gate it — the unfixed VM computes
/// exactly the same answers, just far more slowly. The gate counts VM
/// ticks, so a loaded machine cannot move it (eu-5zqwo): `t1` and `t2`
/// read an annotated binding `reads` times, `t3` reads an unannotated
/// one the same way. Shared, all three cost the same (about 100,000
/// ticks); with the defect, each read of an annotated binding re-runs
/// `slow(size)`, about `reads` (200) times as many. `run_test` afterwards
/// applies the ordinary harness verdict (`RESULT` computed from all five
/// checks in the file, including that metadata is still readable after the
/// binding has been forced) so the correctness half is gated the usual way.
pub fn test_228_meta_body_memoisation() {
    let file = "228_meta_body_memoisation.eu";
    let plain = ticks_for_binding(file, "t3");
    for annotated in ["t1", "t2"] {
        let ticks = ticks_for_binding(file, annotated);
        assert!(
            ticks <= plain * 2,
            "{annotated} cost {ticks} ticks against {plain} for the unannotated \
             control t3: a metadata-annotated binding's body is being recomputed \
             on every read instead of memoising once (eu-bc34x, `return_meta` in \
             src/eval/bytecode/machine.rs)"
        );
    }

    run_test(&opts(file));
}

/// Output looks through the layers of a value's metadata without calculating
/// the value again for each look (eu-xind0.25).
#[test]
pub fn test_228_layered_metadata_output() {
    let file = "228_meta_body_memoisation.eu";
    let plain = ticks_for_binding(file, "plain-item");
    let layered = ticks_for_binding(file, "layered-item");
    assert!(
        layered <= plain * 3 / 2,
        "output of a value under three layers of metadata cost {layered} ticks \
         against {plain} with none: it is calculated more than once"
    );
}

/// String interpolation lexing: close braces after an interpolation
/// (eu-uhd7d) and whitespace inside one (eu-oaz72.3).
#[test]
pub fn test_230_string_interpolation() {
    run_test(&opts("230_string_interpolation.eu"));
}

/// eu-oaz72.5: set and vec storage lives in the GC heap with string
/// elements traced. Churns string sets/vecs whose strings are reachable only
/// through the container, and checks contents, order and set algebra.
#[test]
pub fn test_gc_013() {
    run_test(&opts("gc/gc_013_native_storage.eu"));
}

/// eu-oaz72.55 — large-object churn computes correctly and a large object
/// live across the churn survives; `tests/large_object_churn_test.rs`
/// gates that the dead ones are freed.
#[test]
pub fn test_gc_014() {
    run_test(&opts("gc/gc_014_large_object_churn.eu"));
}

/// `take`, `drop`, `split-at` and `rotate` with counts at or below zero
/// terminate (eu-oaz72.35, eu-oaz72.43).
#[test]
pub fn test_232_negative_counts() {
    run_test(&opts("232_negative_counts.eu"));
}

/// eu-oaz72.34 — a self-recursive loop through `if` or `then` with a strict
/// accumulator must run in constant stack: the curried `then(t, f)(c)` that
/// catenation produces is reduced to a saturated `if`. The `loops` target's
/// `constant-stack` validator checks `max-stack` and FAILs on master, where
/// each `then` iteration pushed a frame (max-stack ~1e5 at n = 1e5).
/// eu-oaz72.147 adds parameter-step and parameter-test loops: the inliner no
/// longer copies a self-recursive combinator into itself (max-stack ~5e4 on
/// master).
#[test]
pub fn test_233_constant_stack_loops() {
    run_test(&opts("233_constant_stack_loops.eu"));
}

/// eu-oaz72.36 — a list built by `foldr` or `filter` is computed once and
/// shared across traversals. Each target sums its list eight times; its
/// `shared` validator checks the tick count and FAILs on master, where a
/// constructor field copied out of a deeper frame, or a parameter reached
/// through an alias binding, was recomputed on every traversal. The
/// `namespace-lookup` target's `built-once` validator counts allocations and
/// FAILs in blob mode on master, where `.` on an unforced prelude global
/// rebuilt the namespace block on every read (eu-oaz72.94).
#[test]
pub fn test_236_constructor_field_sharing() {
    run_test(&opts("236_constructor_field_sharing.eu"));
}

/// eu-oaz72.134 — the assignment-style check must give the same answer in
/// both prelude modes. With the blob, prelude names are still free when the
/// check runs and `xs tail head = 2 && true` was rejected before evaluation
/// as a declaration of `head`; with the source prelude, `=` is bound and the
/// check never fired, so `r: result = 42` reported only an unresolved
/// variable. Each fixture runs here with and without `--source-prelude`
/// (blob mode needs a fresh blob; `scripts/blob-mode-tests.sh` sweeps this
/// target with one).
#[test]
pub fn test_251_prelude_modes_agree_on_assignment_style() {
    let deadline = std::time::Duration::from_secs(120);
    let run = |cmd: std::process::Command, what: &str| {
        run_with_deadline(cmd, deadline)
            .unwrap_or_else(|| panic!("{what} did not finish within {}s", deadline.as_secs()))
    };
    for mode in [None, Some("--source-prelude")] {
        let label = mode.unwrap_or("default prelude");

        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg("test");
        cmd.args(mode);
        cmd.arg("tests/harness/251_assignment_style_prelude_modes.eu");
        cmd.args(["--heap-limit-mib", "2048"]);
        let out = run(cmd, "eu test 251");
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert!(
            out.status.success() && stdout.contains("PASS") && !stdout.contains("FAIL"),
            "251_assignment_style_prelude_modes failed ({label}):\n{stdout}{stderr}"
        );

        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg("run");
        cmd.args(mode);
        cmd.arg("tests/harness/errors/281_assignment_style_in_expression.eu");
        cmd.args(["--heap-limit-mib", "2048"]);
        let out = run(cmd, "eu run 281");
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(
            out.status.code(),
            Some(1),
            "({label}) stderr was:\n{stderr}"
        );
        assert!(
            stderr.contains("assignment-style syntax: 'result = ...'"),
            "expected the assignment-style diagnostic ({label}), stderr was:\n{stderr}"
        );
    }
}

/// Dicts (eu-oaz72.21). Every target must pass; in addition a lazy dict
/// value lives in a memoising cell, so three reads of it — through `get`,
/// `get-or` and `to-list`, from several dict versions sharing the cell, and
/// for values built by `update` and `merge-with` — must cost about one fold,
/// not three, and a dict threaded through a loop must not retain its earlier
/// versions.
#[test]
pub fn test_250_dict() {
    let file = "250_dict.eu";
    let fold = ticks_with_demand_analysis(file, "fold");
    for target in [
        "of-shared",
        "assoc-shared",
        "to-list-shared",
        "update-shared",
        "merge-shared",
        // `merge-with-strict` forces the cell it stores, so later reads
        // share that one evaluation (eu-oaz72.124).
        "merge-strict-shared",
        // A thunk over an evaluated variable, stored and also read through its
        // own slot, or stored twice: still one evaluation (eu-oaz72.84).
        "slot-shared",
        "store-twice-shared",
    ] {
        let shared = ticks_with_demand_analysis(file, target);
        assert!(
            shared * 2 < fold * 3,
            "target {target}: three reads cost {shared} ticks against {fold} for one \
             fold: the dict value is recomputed on each read (eu-oaz72.21)"
        );
    }
    // A non-updatable thunk value: only the dict's value cell memoises it.
    let once = ticks_with_demand_analysis(file, "merged-once");
    let shared = ticks_with_demand_analysis(file, "merged-shared");
    assert!(
        shared * 10 < once * 12,
        "three dict reads of a non-updatable thunk cost {shared} ticks against {once} \
         for one read: the value cell does not memoise it (eu-oaz72.21)"
    );
    // Threading a dict through a loop must not retain earlier versions.
    let peak = stat(file, "assoc-chain", &[], "Peak Blocks");
    assert!(
        peak < 2500,
        "assoc-chain peaked at {peak} heap blocks: earlier dict versions are being \
         retained by stored values (eu-oaz72.21)"
    );
    // A stored value that refers back to itself must stay shared: forcing the
    // stored stream costs about what forcing it without a dict does. (Trimming
    // afresh at every level of the cycle made it 8x or more, eu-oaz72.84.)
    let stored = ticks(file, "stream-stored-run", &[]);
    let plain = ticks(file, "stream-plain-run", &[]);
    assert!(
        stored < plain * 2,
        "a stored self-referential stream took {stored} ticks against {plain} without a \
         dict: its sharing is lost (eu-oaz72.84)"
    );
    // The same for evaluated list values: `memo_cell` rebuilds them over fresh
    // frames, so they do not pin the frame holding the previous version
    // (eu-oaz72.70). Unfixed, the run outgrows the heap limit.
    let peak = stat(
        file,
        "assoc-chain-lists",
        &["--heap-limit-mib", "64"],
        "Peak Blocks",
    );
    assert!(
        peak < 2500,
        "assoc-chain-lists peaked at {peak} heap blocks: earlier dict versions are \
         being retained by stored list values (eu-oaz72.70)"
    );
    // The same for unevaluated values built over an evaluated variable (a list
    // with a computed element, a block literal): `memo_cell` shares one cell
    // holding the thunk over just the variables it reads with the slot that
    // named it, so the stored value no longer pins the caller's frame
    // (eu-oaz72.84). Unfixed, the run outgrows the heap limit.
    let peak = stat(
        file,
        "assoc-chain-lazy",
        &["--heap-limit-mib", "64"],
        "Peak Blocks",
    );
    assert!(
        peak < 2500,
        "assoc-chain-lazy peaked at {peak} heap blocks: earlier dict versions are \
         being retained by stored unevaluated values (eu-oaz72.84)"
    );
    // The same for an evaluated value that reaches one part twice (`[p, p]`,
    // `p` a let-bound pair with an unevaluated field): the part is rebuilt
    // once and shared, so the second visit does not find its field already
    // replaced by a cell and refuse the whole value, which then pinned the
    // caller's frame (eu-oaz72.157). Unfixed, the run outgrows the heap
    // limit.
    let peak = stat(
        file,
        "assoc-chain-dag",
        &["--heap-limit-mib", "64"],
        "Peak Blocks",
    );
    assert!(
        peak < 2500,
        "assoc-chain-dag peaked at {peak} heap blocks: a stored value that shares a part \
         is refused and retains earlier dict versions (eu-oaz72.157)"
    );
    // A value `memo_cell` refuses (it holds a function) is refused before
    // anything is copied (eu-oaz72.157): storing twenty pairs then a function
    // allocates no more than storing the function first, which is refused at
    // its first field. Unfixed, the pairs were copied and dropped at every
    // store, about a third more heap.
    let last = stat(file, "refuse-last", &[], "Blocks Allocated");
    let first = stat(file, "refuse-first", &[], "Blocks Allocated");
    assert!(
        last * 100 <= first * 105,
        "refuse-last allocated {last} heap blocks against {first} for refuse-first: a \
         refused value's parts are copied before it is refused (eu-oaz72.157)"
    );
    // The same for `dict.update`: the new value's application is built over
    // a fresh frame `[f, old]`, not the caller's frame, which holds the
    // previous version.
    let peak = stat(
        file,
        "update-chain",
        &["--heap-limit-mib", "64"],
        "Peak Blocks",
    );
    assert!(
        peak < 2500,
        "update-chain peaked at {peak} heap blocks: earlier dict versions are being \
         retained by updated values (eu-oaz72.21)"
    );
    run_test(&opts(file));
}

#[test]
pub fn test_241_set_vec_of() {
    run_test(&opts("241_set_vec_of.eu"));
}

/// mulmod, powmod and modinv are exact across the i64 range and normalise
/// negative operands into [0, m) (eu-oaz72.24).
#[test]
pub fn test_291_modular_arithmetic() {
    run_test(&opts("291_modular_arithmetic.eu"));
}

/// `seq(a, b)` forces `a` to WHNF and returns `b`; `foldl-strict` and `iota`
/// use it and keep their results, laziness and constant stack (eu-oaz72.161).
#[test]
pub fn test_292_seq_intrinsic() {
    run_test(&opts("292_seq_intrinsic.eu"));
}

/// The BFS and Dijkstra templates of the Advent of Code cookbook
/// (eu-oaz72.16), with the Dijkstra queue a dict keyed by `[priority, seq]`
/// (eu-oaz72.22).
#[test]
pub fn test_255_search_templates() {
    run_test(&opts("255_search_templates.eu"));
}

/// Ticks reported by `-S` for one target of a harness file, run with demand
/// analysis suppressed.
fn ticks_without_demand_analysis(file: &str, target: &str) -> u64 {
    ticks(file, target, &["--suppress-demand-analysis"])
}

/// Tick count for one target of a harness file, run with demand analysis.
fn ticks_with_demand_analysis(file: &str, target: &str) -> u64 {
    ticks(file, target, &[])
}

fn ticks(file: &str, target: &str, flags: &[&str]) -> u64 {
    stat(file, target, flags, "Ticks")
}

/// One numeric `-S` statistic (e.g. `Ticks`, `Peak Blocks`) for one target
/// of a harness file.
fn stat(file: &str, target: &str, flags: &[&str], name: &str) -> u64 {
    stat_with_env(file, target, flags, &[], name)
}

/// [`stat`], with extra environment variables set for the `eu` process.
fn stat_with_env(
    file: &str,
    target: &str,
    flags: &[&str],
    env: &[(&str, &str)],
    name: &str,
) -> u64 {
    stat_env_stdout(file, target, flags, env, name).0
}

/// [`stat`], with the target's rendered output.
fn stat_and_stdout(file: &str, target: &str, flags: &[&str], name: &str) -> (u64, String) {
    stat_env_stdout(file, target, flags, &[], name)
}

/// [`stat_with_env`], with the target's rendered output.
fn stat_env_stdout(
    file: &str,
    target: &str,
    flags: &[&str],
    env: &[(&str, &str)],
    name: &str,
) -> (u64, String) {
    let path = format!("tests/harness/{file}");
    let mut args = vec!["run"];
    if !flags.contains(&"--heap-limit-mib") {
        // A regression these gates exist to catch should fail with its
        // numbers, not by exhausting the machine.
        args.extend_from_slice(&["--heap-limit-mib", "8192"]);
    }
    args.extend_from_slice(flags);
    args.extend_from_slice(&["-S", "-t", target, &path]);
    let output = std::process::Command::new(eu_binary())
        .args(&args)
        .envs(env.iter().copied())
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        output.status.success(),
        "eu failed on {file} target {target}:\n{stderr}"
    );
    let value = stderr
        .lines()
        .find_map(|l| {
            let (key, value) = l.split_once(':')?;
            (key.trim() == name).then(|| value.trim().replace(',', "").parse().ok())?
        })
        .unwrap_or_else(|| panic!("no {name} in -S output:\n{stderr}"));
    (value, String::from_utf8_lossy(&output.stdout).into_owned())
}

/// eu-oaz72.48 — a list element referring to a let-bound thunk outside the
/// list's own frame was copied when the list was taken apart, so each force
/// updated a copy and recomputed the thunk. With demand analysis suppressed
/// (as on master, where it hid nothing), forcing the element three times must
/// cost about one fold, not three.
#[test]
pub fn test_237_list_element_sharing() {
    let file = "237_list_element_sharing.eu";
    let fold = ticks_without_demand_analysis(file, "fold");
    let shared = ticks_without_demand_analysis(file, "shared");
    assert!(
        shared * 2 < fold * 3,
        "three forces of a list element cost {shared} ticks against {fold} for one \
         fold: the element's thunk is recomputed on each force (eu-oaz72.48)"
    );
    run_test(&opts(file));
}

/// eu-oaz72.47: the pre-compiled prelude resolves intrinsic aliases in each
/// binding body, so `foldl` and the loops built on it branch on an inlined
/// case rather than calling the global `if`. The per-element tick budgets
/// FAIL against a blob compiled without it (blob mode only; source mode
/// inlined these already).
#[test]
pub fn test_235_prelude_loops_inline_if() {
    run_test(&opts("235_prelude_loops_inline_if.eu"));
}

/// eu-oaz72.175: the pre-compiled prelude runs the demand analysis over each
/// body, so `range` forces its counter and a streaming fold keeps constant
/// heap. Without it the counter's alias chain pins every cell (about 12,900
/// blocks at 400k). Blob mode only: the source prelude never had the defect.
#[cfg(prelude_blob_ok)]
#[test]
pub fn test_235_blob_range_does_not_retain_list() {
    let file = "235_prelude_loops_inline_if.eu";
    let small = stat(file, "retention-small", &[], "Peak Blocks");
    let large = stat(file, "retention-large", &[], "Peak Blocks");
    assert!(
        large <= 1100,
        "range(0, 400000) foldl-strict peaked at {large} heap blocks: the list is \
         retained (eu-oaz72.175)"
    );
    assert!(
        large <= small + 16,
        "peak heap grew with the list: {small} blocks at 100k, {large} at 400k \
         (eu-oaz72.175)"
    );
}

/// eu-x4ygj: the `*-kept` shapes keep an element and then walk a long run
/// through a thunk; the `Update` memoising it held its home frame, which
/// reached the run's start, so before the fix the large twin peaked at about
/// 1.6 (`filter-kept`) to 4.3 (`loop-kept`) times the small one's heap with
/// the source prelude, and 1.7 (`filter-kept`) to 4.9 (`dedupe-kept`) times
/// with the blob prelude.
///
/// eu-j9mbo: a list built through `append` (and `concat`, `mapcat`, `cross`,
/// `combinations`), `map` or `filter` is walked in constant heap. Arguments
/// used to be passed as alias closures over the caller's whole frame, so
/// the `l2` that `append` threads unforced through every step, or a global
/// such as `[]` or `append` itself, pinned the frame holding the evaluated
/// head of the list being consumed; `filter` built its fold step in a frame
/// that held the list. Each large list is four times its small
/// twin; before the fix the large ones peaked at several times the small
/// ones' heap.
#[test]
pub fn test_341_append_does_not_retain_list() {
    let file = "341_append_retention.eu";
    for shape in [
        "append",
        "map",
        "filter",
        "filter-sparse",
        "concat",
        "mapcat",
        "cross",
        "combinations",
        "comb-filter",
        "filter-kept",
        "loop-kept",
        "dedupe-kept",
    ] {
        let small = stat(file, &format!("{shape}-small"), &[], "Peak Blocks");
        let large = stat(file, &format!("{shape}-large"), &[], "Peak Blocks");
        assert!(
            large <= small + 256 && large <= 2048,
            "{shape}: peak heap grew with the list: {small} blocks for the small \
             list, {large} for one four times as long; the consumed prefix is \
             retained (eu-j9mbo; eu-x4ygj for the `*-kept` shapes)"
        );
    }
    // A thunk boxed into an argument cell is written back into the caller's
    // slot, so caller and callee share one evaluation: forcing it on both
    // sides costs about what forcing it once does. Without the write-back
    // each side evaluates its own copy and `sharing-both` costs twice as much.
    let once = ticks(file, "sharing-once", &[]);
    let both = ticks(file, "sharing-both", &[]);
    assert!(
        both * 2 < once * 3,
        "a thunk forced by both callee and caller took {both} ticks against {once} \
         for one force: the argument cell is not shared with the caller's slot (eu-j9mbo)"
    );
    // A list walked twice is evaluated once: the second walk reads the cells
    // the first memoised, so an `Update` whose slot is still reachable writes
    // its value back although it holds the slot weakly (eu-x4ygj).
    let once = ticks(file, "memo-once", &[]);
    let twice = ticks(file, "memo-twice", &[]);
    assert!(
        twice * 4 < once * 5,
        "a list walked twice took {twice} ticks against {once} for one walk: \
         the first walk's thunks were not memoised (eu-x4ygj)"
    );
    run_test(&opts(file));
}

/// Reformat `source` as `eu fmt --reformat` does and check the result
/// parses and is a fixed point. Returns the reformatted text.
fn reformat_round_trip(label: &str, source: &str) -> String {
    use eucalypt::syntax::export::format::{format_source, FormatterConfig};
    use eucalypt::syntax::rowan::parse_unit;

    let config = FormatterConfig::new(80, 2, true);
    let once =
        format_source(source, &config).unwrap_or_else(|e| panic!("{label}: reformat failed: {e}"));
    let errors = parse_unit(&once).errors().clone();
    assert!(
        errors.is_empty(),
        "{label}: reformatted output does not parse: {errors:?}\n{once}"
    );
    let twice = format_source(&once, &config)
        .unwrap_or_else(|e| panic!("{label}: second reformat failed: {e}"));
    assert_eq!(once, twice, "{label}: reformat is not idempotent");
    once
}

#[test]
/// eu-oaz72.6: reformatting a file that opens with a unit docstring keeps it
/// unit metadata (no backtick), and keeps block and declaration metadata.
/// The file passes, its reformat parses and is a fixed point, and the
/// reformatted copy passes too. LSP formatting shares this path; see
/// `src/driver/lsp/formatting.rs` for its test on the same file.
pub fn test_242_fmt_leading_docstring() {
    let name = "242_fmt_leading_docstring.eu";
    run_test(&opts(name));

    let source = std::fs::read_to_string(format!("tests/harness/{name}")).unwrap();
    let formatted = reformat_round_trip(name, &source);

    let dir = tempfile::tempdir().expect("tempdir");
    let path = dir.path().join(name);
    std::fs::write(&path, formatted).unwrap();
    let reformatted_opts = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(path.to_str().unwrap()).unwrap()])
        .build();
    run_test(&reformatted_opts);
}

#[test]
/// eu-oaz72.150: `eu fmt --reformat` laid out nested blocks and lists on one
/// line by their own width, ignoring the column they start at, so nested
/// lines passed the width. Every line of the reformatted file fits in 80
/// columns, a second pass changes nothing, and the reformatted copy passes.
pub fn test_337_fmt_line_width() {
    let name = "337_fmt_line_width.eu";
    run_test(&opts(name));

    let source = std::fs::read_to_string(format!("tests/harness/{name}")).unwrap();
    let formatted = reformat_round_trip(name, &source);
    for line in formatted.lines() {
        assert!(
            line.chars().count() <= 80,
            "{name}: reformatted line is wider than 80 columns: {line:?}\n{formatted}"
        );
    }

    let dir = tempfile::tempdir().expect("tempdir");
    let path = dir.path().join(name);
    std::fs::write(&path, formatted).unwrap();
    let reformatted_opts = EucalyptOptions::default()
        .with_explicit_inputs(vec![Input::from_str(path.to_str().unwrap()).unwrap()])
        .build();
    run_test(&reformatted_opts);
}

#[test]
/// eu-oaz72.6: every shipped library and AoC 2025 example reformats to
/// source that parses and reformats to itself.
pub fn test_235_oaz72_6_reformat_corpus_round_trip() {
    let mut files: Vec<PathBuf> = ["lib", "examples/aoc25"]
        .iter()
        .flat_map(|dir| std::fs::read_dir(dir).unwrap())
        .map(|entry| entry.unwrap().path())
        .filter(|p| p.extension().is_some_and(|e| e == "eu"))
        .collect();
    files.sort();
    assert!(
        files.len() >= 20,
        "expected the lib and aoc25 corpus, got {files:?}"
    );
    for file in files {
        let source = std::fs::read_to_string(&file).unwrap();
        reformat_round_trip(&file.display().to_string(), &source);
    }
}

/// eu-oaz72.4: collection runs on allocation volume, not only at the heap
/// limit. The fixture allocates far past the 32 MiB minimum trigger with
/// little live data and checks that data live across the collections
/// survives them. Each check is in RESULT.
#[test]
pub fn test_gc_012() {
    run_test(&opts("gc/gc_012_volume_trigger.eu"));
}

/// eu-oaz72.40: a binding referred to once inside a block field or list
/// element was marked AtMostOnce, so it skipped its update frame and each
/// read through the structure recomputed it. With demand analysis on, three
/// reads must cost about one fold, not three.
#[test]
pub fn test_239_constructor_sharing() {
    let file = "239_constructor_sharing.eu";
    let fold = ticks_with_demand_analysis(file, "fold");
    for target in ["list-body", "list-field"] {
        let shared = ticks_with_demand_analysis(file, target);
        assert!(
            shared * 2 < fold * 3,
            "target {target}: three reads cost {shared} ticks against {fold} for one \
             fold: the binding is recomputed on each read (eu-oaz72.40)"
        );
    }
    run_test(&opts(file));
}

/// eu-oaz72.41 — a binding captured by a lambda was left AtMostOnce, so its
/// update was elided and every call of the lambda recomputed it. With
/// demand analysis on, six calls must cost about one fold.
#[test]
pub fn test_240_lambda_capture_sharing() {
    let file = "240_lambda_capture_sharing.eu";
    let fold = ticks_with_demand_analysis(file, "fold");
    for target in ["let-bound", "returned", "partial-app"] {
        let shared = ticks_with_demand_analysis(file, target);
        assert!(
            shared * 2 < fold * 3,
            "target {target}: six calls cost {shared} ticks against {fold} for one \
             fold: the captured binding is recomputed on each call (eu-oaz72.41)"
        );
    }
    run_test(&opts(file));
}

#[test]
/// eu-8a49h — a shipped library imported by filename (`Locator::Fs` served
/// from baked-in resource text) was classified as *user* code, so a frame
/// inside it could win `to_diagnostic`'s "prefer a user file" test and become
/// the **primary label**, excerpting library internals the user did not write.
///
/// The regex deliberately anchors on the `┌─` primary-label line rather than
/// merely finding the fixture's name somewhere in the output: before the fix
/// the user's file still appeared in the `while evaluating (outermost
/// first):` note, so a looser pattern passes either way and gates nothing.
pub fn test_194_library_blame() {
    run_error_test(&error_opts("194_library_blame.eu"));
}

#[test]
/// The same `xs nth(10)` failure as 193, but with ten unrelated bindings
/// declared *between* the list and the call (eu-og3u6). 193 cannot see this
/// bug: with only two declarations, the stale annotation the bytecode engine
/// leaked out of the first rendered binding happened to be `result`'s own.
/// Once anything renders before it, the leak made the primary label and the
/// trace anchor name `pad0` — a binding the user never called — for a
/// failure raised inside `nth`. The regex pins the primary label's own
/// `file:line:col` (line 15, the `result` declaration) *before* the
/// `while evaluating (outermost first):` marker, so a regression that only
/// fixes the note cannot satisfy it.
pub fn test_195_trace_anchor() {
    run_error_test(&error_opts("195_trace_anchor.eu"));
}

#[test]
/// SV3 (eu-u9xj.1) — `ensure` on non-conforming data raises
/// `EU-EVAL-CONTRACT`. One `(?s)` regex gates the whole shape at once: the
/// code, the headline's violation count and rendered spec type, and both
/// violation lines as notes — a `:type-mismatch` with a path and a
/// closed-record `:unexpected`.
pub fn test_201_contract_violation() {
    run_error_test(&error_opts("201_contract_violation.eu"));
}

#[test]
/// SV3 (eu-u9xj.1) — a malformed *spec* raises through `panic`, a different
/// `ExecutionError` variant from the `ContractViolation` a non-conforming
/// *value* produces. This is what makes design decision 6 testable: a schema
/// typo must not masquerade as bad input data.
pub fn test_202_contract_bad_spec() {
    run_error_test(&error_opts("202_contract_bad_spec.eu"));
}

#[test]
/// eu-mqlkv — an invalid embedding (here a `{{`-escaped record type inside
/// an s-string, where single braces are correct) in an *imported* unit used
/// to abort the process with exit 101 via
/// `.expect("failure translating import")`, while the same file evaluated
/// directly produced a clean codespan diagnostic. Gates that the import
/// path now diagnoses too: exit 1, "invalid embedding" on stderr.
pub fn test_206_import_bad_embedding() {
    run_error_test(&error_opts("206_import_bad_embedding.eu"));
}

#[test]
/// eu-mqlkv — the fix is not specific to invalid embeddings: *any*
/// `CoreError` raised while translating an import took the same panicking
/// route. This exercises `CoreError::VersionRequirementFailed` from an
/// imported unit's unsatisfiable `requires:`.
pub fn test_207_import_bad_requires() {
    run_error_test(&error_opts("207_import_bad_requires.eu"));
}

#[test]
/// eu-mqlkv, **site 2 of 3** — `rowan_declaration_to_binding`'s
/// scoped-import loop, reached by a declaration-scoped
/// `` ` { import: … } `` rather than unit metadata. Each of the three
/// `.expect` sites panicked independently, so each needs its own gate:
/// without this test two thirds of the fix could be reverted with the
/// suite green while users still hit exit 101.
pub fn test_208_scoped_import_bad_embedding() {
    run_error_test(&error_opts("208_scoped_import_bad_embedding.eu"));
}

#[test]
/// eu-mqlkv, **site 3 of 3** — the `Block` impl's block-metadata import
/// loop, reached by leading metadata on a nested block rather than on the
/// unit or on a declaration.
pub fn test_209_block_import_bad_embedding() {
    run_error_test(&error_opts("209_block_import_bad_embedding.eu"));
}

#[test]
/// eu-u9xj.6 (PP) — a par-map whose f returns a non-serialisable value (a
/// function) raises the parallel-boundary error naming the value kind and the
/// combinator, on the sequential path too (exit 1). Validated against the
/// `.expect` sidecar.
pub fn test_error_225_pp_non_serialisable() {
    run_error_test(&error_opts("225_pp_non_serialisable.eu"));
}

#[test]
/// eu-u9xj.6 (PP) — the boundary error names the combinator the user actually
/// wrote. The reductions are prelude wrappers over the one `__PARMAP`
/// primitive, so without the combinator symbol threaded through they all
/// reported themselves as `par-map`.
pub fn test_error_226_pp_concat_non_serialisable() {
    run_error_test(&error_opts("226_pp_concat_non_serialisable.eu"));
}

#[test]
pub fn test_error_227_pp_non_serialisable_metadata() {
    run_error_test(&error_opts("227_pp_non_serialisable_metadata.eu"));
}

#[test]
/// eu-1tkk.7.40 — the type checker had already diagnosed this argument, and
/// its finding now rides into the runtime error's labels. The sidecar demands
/// the `expected number, found "8"` text twice: once from the warning, and
/// again from the error below it. Sever the link and the second occurrence
/// disappears, so the pattern fails.
pub fn test_error_228_type_warning_argument_span() {
    run_error_test(&error_opts("228_type_warning_argument_span.eu"));
}

#[test]
/// eu-1tkk.7.38 — the primary caret for an under-applied call spans the
/// whole call (`foldl(+, 0)`, eleven columns), not just the callee name
/// (`foldl`, five). The sidecar pins the caret run to exactly eleven, so
/// reverting the shunting yard to stamping the `App` with `f.smid()`
/// fails this test.
pub fn test_error_229_underapplied_call_span() {
    run_error_test(&error_opts("229_underapplied_call_span.eu"));
}

#[test]
/// eu-1tkk.7.34 — a lazily built value forced in a different declaration from
/// the one that rejects it. The primary must mark the rejecting operation (the
/// `+` in `step-one`, line 6 column 22), not the demand site in `step-two`
/// where the thunk merely happened to be forced.
pub fn test_error_230_lazy_demand_site_blame() {
    run_error_test(&error_opts("230_lazy_demand_site_blame.eu"));
}

#[test]
/// eu-1tkk.7.44 — `NoBranchForDataTag` shares `TypeMismatch`'s exact
/// "type mismatch: expected X, found Y" message text, so it joins the
/// `EU-EVAL-TYPE` code allow-list. `n.foo` on a number raises
/// `NoBranchForDataTag` via the `LookupLitForce` continuation (not
/// `TypeMismatch`); the sidecar pins the coded header.
pub fn test_error_231_nobranch_datatag_code() {
    run_error_test(&error_opts("231_nobranch_datatag_code.eu"));
}

#[test]
/// eu-oaz72.2: an unclosed unicode bracket at end of file reports a parse
/// error instead of panicking the parser.
pub fn test_error_232_unclosed_bracket_eof() {
    run_error_test(&error_opts("232_unclosed_bracket_eof.eu"));
}

#[test]
/// eu-oaz72.42: an unclosed bracket mid-file is reported at the opening
/// bracket.
pub fn test_error_333_unclosed_bracket_open() {
    run_error_test(&error_opts("333_unclosed_bracket_open.eu"));
}

#[test]
/// eu-oaz72.43: a negative index to nth is an error rather than a hang on
/// an infinite list (checked on a finite one to stay bounded).
pub fn test_error_233_nth_negative() {
    run_error_test(&error_opts("233_nth_negative.eu"));
}

#[test]
/// eu-oaz72.43: a negative index to update-nth is an error, not a silent
/// update of element 0.
pub fn test_error_234_update_nth_negative() {
    run_error_test(&error_opts("234_update_nth_negative.eu"));
}

#[test]
/// eu-oaz72.49: a zero step to window is an error rather than a hang.
pub fn test_error_473_window_step_zero() {
    run_error_test(&error_opts("473_window_step_zero.eu"));
}

#[test]
/// eu-oaz72.21: `dict.get` of an absent key is an error naming the key.
pub fn test_error_250_dict_get_missing() {
    run_error_test(&error_opts("250_dict_get_missing.eu"));
}

#[test]
/// eu-3wlb6: `dict.get-in` of an absent key is an error naming the key.
pub fn test_error_250_dict_get_in_missing() {
    run_error_test(&error_opts("250_dict_get_in_missing.eu"));
}

#[test]
/// eu-oaz72.21: a block cannot be a dict key.
pub fn test_error_250_dict_bad_key() {
    run_error_test(&error_opts("250_dict_bad_key.eu"));
}

#[test]
/// eu-oaz72.30: a set element may be a boolean, but a dict key may not.
pub fn test_error_250_dict_boolean_key() {
    run_error_test(&error_opts("250_dict_boolean_key.eu"));
}

#[test]
/// eu-oaz72.30: a set element may be null, but a dict key may not.
pub fn test_error_250_dict_null_key() {
    run_error_test(&error_opts("250_dict_null_key.eu"));
}

#[test]
/// eu-oaz72.21: list keys nested more than 32 deep are an error, not unbounded recursion.
pub fn test_error_250_dict_key_depth() {
    run_error_test(&error_opts("250_dict_key_depth.eu"));
}

#[test]
/// eu-oaz72.21: a `dict.of` element must be a two-element `[key, value]` list.
pub fn test_error_250_dict_bad_pair() {
    run_error_test(&error_opts("250_dict_bad_pair.eu"));
}

#[test]
/// eu-oaz72.21: a computed bad `dict.of` element is described evaluated, not as an alias.
pub fn test_error_250_dict_bad_pair_computed() {
    run_error_test(&error_opts("250_dict_bad_pair_computed.eu"));
}

#[test]
/// eu-oaz72.21: a dict with a list key cannot render, and the error names the key.
pub fn test_error_250_dict_render() {
    run_error_test(&error_opts("250_dict_render.eu"));
}

#[test]
/// eu-oaz72.21: two dict keys rendering as the same mapping key is an error naming both.
pub fn test_error_250_dict_render_collision() {
    run_error_test(&error_opts("250_dict_render_collision.eu"));
}

#[test]
/// eu-oaz72.21: a dict render error carries no stale source location.
pub fn test_error_250_dict_render_location() {
    run_error_test(&error_opts("250_dict_render_location.eu"));
}

#[test]
/// eu-oaz72.21: a dict value that depends on itself is reported as a cycle.
pub fn test_error_250_dict_value_cycle() {
    run_error_test(&error_opts("250_dict_value_cycle.eu"));
}

#[test]
/// eu-oaz72.21: dict operations reject a value that is not a dict.
pub fn test_error_250_dict_not_a_dict() {
    run_error_test(&error_opts("250_dict_not_a_dict.eu"));
}

#[test]
/// eu-oaz72.21: `dict.pop-min` of an empty dict is an error naming the operation.
pub fn test_error_250_dict_pop_empty() {
    run_error_test(&error_opts("250_dict_pop_empty.eu"));
}

#[test]
/// eu-oaz72.21: `dict.to-block` rejects a list key, naming it.
pub fn test_error_250_dict_to_block_list_key() {
    run_error_test(&error_opts("250_dict_to_block_list_key.eu"));
}

#[test]
/// eu-oaz72.21: `dict.to-block` rejects two keys naming the same block entry.
pub fn test_error_250_dict_to_block_collision() {
    run_error_test(&error_opts("250_dict_to_block_collision.eu"));
}

#[test]
/// eu-oaz72.21: `dict.update-strict` evaluates the new value when it stores it.
pub fn test_error_250_dict_update_strict() {
    run_error_test(&error_opts("250_dict_update_strict.eu"));
}

#[test]
/// eu-oaz72.21: `dict.merge-with-strict` evaluates each combined value when it stores it.
pub fn test_error_250_dict_merge_strict() {
    run_error_test(&error_opts("250_dict_merge_strict.eu"));
}

#[test]
/// eu-oaz72.124: `dict.merge-with-strict` evaluates the combined value at every
/// shared key, not only the first.
pub fn test_error_250_dict_merge_strict_later() {
    run_error_test(&error_opts("250_dict_merge_strict_later.eu"));
}

#[test]
/// eu-oaz72.124: `dict.merge-with-strict` evaluates `b` before `a`, so when
/// both fail the error is `b`'s.
pub fn test_error_250_dict_merge_strict_order() {
    run_error_test(&error_opts("250_dict_merge_strict_order.eu"));
}

#[test]
/// eu-oaz72.124: `dict.merge-with-strict` rejects a non-dict `a` even when `b`
/// is empty.
pub fn test_error_250_dict_merge_strict_not_dict() {
    run_error_test(&error_opts("250_dict_merge_strict_not_dict.eu"));
}

#[test]
/// eu-oaz72.32: a non-primitive element in set.of / set.from-list raises the
/// typed "expected a primitive value" error with help, as set.add does.
pub fn test_error_241_set_of_non_primitive() {
    run_error_test(&error_opts("241_set_of_non_primitive.eu"));
}

#[test]
/// A set element nested more than 32 lists deep raises the typed element
/// error naming the limit, as a dict key does.
pub fn test_error_478_set_element_depth() {
    run_error_test(&error_opts("478_set_element_depth.eu"));
}

/// Each reachable integer overflow site in arith.rs has a fixture, so the
/// error each one builds is gated (eu-7n1ss).
#[test]
pub fn test_error_479_arith_overflow_add_mixed() {
    run_error_test(&error_opts("479_arith_overflow_add_mixed.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_div() {
    run_error_test(&error_opts("479_arith_overflow_div.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_div_mixed() {
    run_error_test(&error_opts("479_arith_overflow_div_mixed.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_mul() {
    run_error_test(&error_opts("479_arith_overflow_mul.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_quot() {
    run_error_test(&error_opts("479_arith_overflow_quot.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_quot_mixed() {
    run_error_test(&error_opts("479_arith_overflow_quot_mixed.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_sub() {
    run_error_test(&error_opts("479_arith_overflow_sub.eu"));
}

#[test]
pub fn test_error_479_arith_overflow_sub_mixed() {
    run_error_test(&error_opts("479_arith_overflow_sub_mixed.eu"));
}

#[test]
/// eu-oaz72.32: a datetime element in set.of raises set.add's type mismatch,
/// not "empty boxed value" from its unforced inner value.
pub fn test_error_236_set_of_datetime() {
    run_error_test(&error_opts("236_set_of_datetime.eu"));
}

#[test]
/// eu-oaz72.32: a function element in set.from-list raises set.add's error.
pub fn test_error_237_set_of_function() {
    run_error_test(&error_opts("237_set_of_function.eu"));
}

#[test]
/// eu-oaz72.49: a negative step to window is an error rather than a hang.
pub fn test_error_474_window_step_negative() {
    run_error_test(&error_opts("474_window_step_negative.eu"));
}

#[test]
/// eu-oaz72.49: a zero size to window is an error rather than an infinite
/// list of empty windows.
pub fn test_error_475_window_size_zero() {
    run_error_test(&error_opts("475_window_size_zero.eu"));
}

#[test]
/// eu-oaz72.49: a zero step to window-all is an error rather than a hang.
pub fn test_error_476_window_all_step_zero() {
    run_error_test(&error_opts("476_window_all_step_zero.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_261_and_or_between_booleans() {
    run_error_test(&error_opts("261_and_or_between_booleans.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_262_catenation_before_comparison() {
    run_error_test(&error_opts("262_catenation_before_comparison.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_263_catenation_before_sum() {
    run_error_test(&error_opts("263_catenation_before_sum.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_264_literal_after_value() {
    run_error_test(&error_opts("264_literal_after_value.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_266_const_operator_unresolved_name() {
    run_error_test(&error_opts("266_const_operator_unresolved_name.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_267_str_looked_up_on_number() {
    run_error_test(&error_opts("267_str_looked_up_on_number.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_268_arrow_lambda_in_call_argument() {
    run_error_test(&error_opts("268_arrow_lambda_in_call_argument.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_269_lookup_on_string_literal() {
    run_error_test(&error_opts("269_lookup_on_string_literal.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_270_lookup_on_continuation_line() {
    run_error_test(&error_opts("270_lookup_on_continuation_line.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_271_namespace_call_beside_merge() {
    run_error_test(&error_opts("271_namespace_call_beside_merge.eu"));
}

/// Diagnostic hints shown only on source evidence (eu-oaz72.28).
#[test]
pub fn test_error_272_logical_word_inside_string() {
    run_error_test(&error_opts("272_logical_word_inside_string.eu"));
}

/// `nth` is not strict in its list: a negative index is reported before
/// the list is forced, in blob mode as in source mode (eu-oaz72.77).
#[test]
pub fn test_error_274_nth_negative_lazy_list() {
    run_error_test(&error_opts("274_nth_negative_lazy_list.eu"));
}

/// Array shapes are validated before ndarray sees them: an oversized,
/// overflowing or fractional dimension is a named error, not a panic
/// (eu-oaz72.96).
#[test]
pub fn test_error_276_array_shape_too_large() {
    run_error_test(&error_opts("276_array_shape_too_large.eu"));
}

#[test]
pub fn test_error_276_array_shape_overflow() {
    run_error_test(&error_opts("276_array_shape_overflow.eu"));
}

#[test]
pub fn test_error_276_array_shape_not_integer() {
    run_error_test(&error_opts("276_array_shape_not_integer.eu"));
}

#[test]
pub fn test_error_276_array_shape_reshape_overflow() {
    run_error_test(&error_opts("276_array_shape_reshape_overflow.eu"));
}

#[test]
/// W4p2 integration: valid declarations structurally equivalent to those
/// that would survive error recovery evaluate correctly end-to-end.
/// Paired with test_error_164/165 to prove the full recovery story:
/// malformed declarations are isolated, valid ones evaluate to correct values.
pub fn test_166_error_recovery_eval() {
    run_test(&opts("166_error_recovery_eval.eu"));
}

#[test]
/// Namespace lambda hoisting pass (eu-398r): verifies that inlinable
/// namespace members (str.to-upper, str.to-lower, str.of) are correctly
/// hoisted to top-level OtherLet bindings and their call sites rewritten,
/// while the namespace block itself remains usable as a value.
pub fn test_167_namespace_hoisting() {
    run_test(&opts("167_namespace_hoisting.eu"));
}

#[test]
/// Blob namespace hoisting (eu-9tah.7): verifies that namespace member
/// calls (str.to-upper, str.trim, str.split-on, str.join-on) are correctly
/// resolved via the blob's hoisted globals, and that namespace blocks remain
/// accessible as values when the blob pipeline is active.
pub fn test_168_blob_namespace_hoisting() {
    run_test(&opts("168_blob_namespace_hoisting.eu"));
}

#[test]
/// LetRec SCC splitting: independent bindings become non-recursive Let
/// scopes, mutually recursive groups stay as LetRec, blocks are untouched.
pub fn test_169_letrec_scc_splitting() {
    run_test(&opts("169_letrec_scc_splitting.eu"));
}

#[test]
/// Strict eager evaluation: Seq forces strict thunks at definition time
pub fn test_170_strict_eager_eval() {
    run_test(&opts("170_strict_eager_eval.eu"));
}

#[test]
/// Strict prelude args: Seq forces strict args at global call sites
pub fn test_171_strict_prelude_args() {
    run_test(&opts("171_strict_prelude_args.eu"));
}

#[test]
/// Idiot-bracket expressions accepted as juxtaposed call targets: ⌈expr⌉[args]
/// and ⌈expr⌉{block} are parsed as calls, not catenation with a list literal.
pub fn test_172_idiot_bracket_juxtaposed_call() {
    run_test(&opts("172_idiot_bracket_juxtaposed_call.eu"));
}

#[test]
/// Verify CG1 direct-dispatch (DirectApp) correctness across pipeline, direct,
/// nested, and user-function call patterns.
pub fn test_173_direct_app_dispatch() {
    run_test(&opts("173_direct_app_dispatch.eu"));
}

/// Spec and contract validation: s-string type data, `as-spec`, `match?`,
/// `validate` and `ensure` (eu-sv1, eu-sv2, eu-r9oy, eu-u9xj.1). One target each.
#[test]
pub fn test_174_spec_validation() {
    run_test(&opts("174_spec_validation.eu"));
}

#[test]
pub fn test_176_sv_optional_fields() {
    run_test(&opts("176_sv_optional_fields.eu"));
}

#[test]
pub fn test_177_sv_optional_fields_to_data() {
    run_test(&opts("177_sv_optional_fields_to_data.eu"));
}

#[test]
pub fn test_178_sv_optional_fields_to_spec() {
    run_test(&opts("178_sv_optional_fields_to_spec.eu"));
}

/// Demand analysis and laziness soundness (eu-cg3, eu-v8n8, eu-2sa6,
/// eu-oaz72.1, eu-oaz72.40). One target each.
#[test]
pub fn test_179_demand_laziness() {
    run_test(&opts("179_demand_laziness.eu"));
}

#[test]
/// CG1 DirectApp for Ref::L local callees: user-defined letrec functions
/// called at exact arity should use the DirectApp fast path.
pub fn test_180_direct_app_local() {
    run_test(&opts("180_direct_app_local.eu"));
}

/// Target `test-prelude-types` (eu-porum): inferred aliases whose fields
/// come from prelude calls resolve to concrete types in both prelude modes
/// (blob mode via `scripts/blob-mode-tests.sh`).
#[test]
pub fn test_182_typedata_alias_resolution() {
    run_test(&opts("182_typedata_alias_resolution.eu"));
}

#[test]
pub fn test_183_widen_type_def_literals() {
    run_test(&opts("183_widen_type_def_literals.eu"));
}

#[test]
pub fn test_184_fused_primop_gc() {
    run_test(&opts("184_fused_primop_gc.eu"));
}

#[test]
pub fn test_185_bytecode_large_literal() {
    run_test(&opts("185_bytecode_large_literal.eu"));
}

#[test]
/// Regression for eu-2sa6.16: `lib/markup.eu` declared `tag`/`attrs`/
/// `content` with `=` instead of `:`, which Rowan lenient-parsed as
/// declaration metadata rather than raising a parse error, leaving the
/// accessors silently undefined.
pub fn test_186_markup_accessors() {
    run_test(&opts("186_markup_accessors.eu"));
}

#[test]
pub fn test_187_sv_prefix_list() {
    run_test(&opts("187_sv_prefix_list.eu"));
}

/// eu-odkp — regression test for XML import silently dropping entity /
/// character references in text content (and splitting the surrounding
/// text into separate trimmed nodes) since the quick-xml 0.25→0.41 bump.
/// See the .eu file for full context.
#[test]
pub fn test_190_xml_entity_refs() {
    run_test(&opts("190_xml_entity_refs.eu"));
}

/// eu-3aa6s — regression test for `meta()` raising "expected block, found
/// symbol" on every `{ :sym … }` shorthand block: META merged each metadata
/// layer with the recursive result for the body, and Merge is a block
/// operation. See the .eu file for full context.
#[test]
pub fn test_204_meta_symbol_metadata() {
    run_test(&opts("204_meta_symbol_metadata.eu"));
}

// EF1 combined effect monad (do): uses io.shell, so runs with --allow-io.
#[test]
pub fn test_203_do_monad() {
    run_test(&io_opts("203_do_monad.eu"));
}

/// eu-frf2o — regression test for a metadata-annotated inline block literal
/// used as a call/catenation operand. The STG compiler emitted the `Meta`
/// binder group as a non-recursive `Let`, so the node's sibling references
/// escaped into the enclosing frame: a blackhole at the top level and a
/// silently wrong value (the caller's first argument) inside a function.
/// See the .eu file for full context.
#[test]
pub fn test_205_inline_annotated_block() {
    run_test(&opts("205_inline_annotated_block.eu"));
}

/// eu-1tkk.7.24 — the html exporter's success path, which had no
/// end-to-end coverage of any kind before this. Asserts the exact
/// serialised html for four hiccup shapes, via `render-as(:html)` so the
/// assertion can be an ordinary string equality inside the harness.
///
/// eu-0r3d6 — the target with many attributes runs first, under a deadline:
/// rendering them was quadratic in their number.
#[test]
pub fn test_212_html_export() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args([
        "--heap-limit-mib",
        "2048",
        "-t",
        "test-many-attributes",
        "-j",
        "tests/harness/212_html_export.eu",
    ]);
    let deadline = std::time::Duration::from_secs(75);
    let output = run_with_deadline(cmd, deadline).unwrap_or_else(|| {
        panic!(
            "212_html_export.eu target test-many-attributes did not complete \
             within {}s — rendering an element is no longer linear in its \
             attributes (Expectation::feed_str in src/export/markup.rs)",
            deadline.as_secs()
        )
    });
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(
        output.status.success() && stdout.contains("\"RESULT\": \"PASS\""),
        "test-many-attributes did not pass: status {:?}\nstdout:\n{stdout}\nstderr:\n{}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    run_test(&opts("212_html_export.eu"));
}

/// eu-1z503 — `kv-block` and `block` accept any key, so a block key that
/// is not text is reachable from ordinary source. yaml and edn represent
/// such a key and must keep doing so; json, toml and eu cannot and reject
/// it (errors/198-200). This fixture pins the working half.
#[test]
pub fn test_217_non_text_block_keys() {
    run_test(&opts("217_non_text_block_keys.eu"));
}

/// eu-1tkk.7.23 — EDN export of an integer above i64::MAX rounded it
/// through f64, so 9999999999999999999 came out as 10000000000000000000:
/// a wrong number, with no panic and no error to notice it by. EDN
/// integers are arbitrary precision, so this must stay exact.
#[test]
pub fn test_213_edn_large_integer() {
    run_test(&opts("213_edn_large_integer.eu"));
}

/// eu-wpswc — the semantics half of the settled-slot argument pass-through
/// that made `xs map(f) fold` linear: results, laziness over self-referential
/// mapped structures, and sharing of a reused partial application. The
/// complexity class itself is gated on VM ticks by
/// `tests/fold_over_map_growth_test.rs`.
#[test]
pub fn test_221_settled_slot_passthrough() {
    run_test(&opts("221_settled_slot_passthrough.eu"));
}

/// eu-u9xj.6 (PP) — the process-parallelism combinators are semantically
/// identical to their sequential forms. This in-process test exercises the
/// SEQUENTIAL path only (the libtest harness process is multi-threaded, so it
/// must not force the COW-fork path — forking a multi-threaded process is
/// unsafe, spike R1); the sequential path still round-trips every result
/// through the same serialise/deserialise codec the fork path uses. The real
/// fork path is validated out-of-process below.
#[test]
pub fn test_222_pp_process_parallel_equivalence() {
    run_test(&opts("222_process_parallel_equivalence.eu"));
}

/// eu-u9xj.6 (PP) — a streaming import must not disable `par-*`, and `par-*`
/// must not consume a stream destructively. Regression test for the first
/// boundary check, which keyed on producer REGISTRATION (import time) held in
/// process-lifetime state, so any unit naming a stream import lost `par-*` —
/// as did every later unit evaluated by the same process.
#[test]
pub fn test_224_pp_process_parallel_stream_import() {
    run_test(&opts("224_process_parallel_stream_import.eu"));
}

/// eu-pazes — `max-of`/`min-of` must be linear in list length.
///
/// The fixture's own `RESULT` gates the semantics; this wrapper gates the
/// COMPLEXITY, by counting VM ticks out of process.
///
/// `--source-prelude` is deliberate, and is what makes this a gate at all.
/// The blow-up guarded against is inlining work duplication: `max(l, r):
/// if(l > r, l, r)` uses `r` twice, so beta-reducing `max(l head, max-of(l
/// tail))` at the call site leaves two copies of the recursive call and gives
/// T(n) = 2·T(n−1). That reduction happens only on the SOURCE-prelude path —
/// in blob mode `max-of` is an opaque baked global that is never inlined, so
/// the superseded definition measures LINEAR there (`range(1, 20000) max-of`
/// in 153 ms) while on the source path it needs 2.6 s for **22** elements and
/// does not finish 24 within 60 s. Without the flag this test would pass in
/// every blob-mode job with the old definition restored.
///
/// The gate compares VM tick counts, not wall-clock time, so a loaded
/// machine cannot move it (eu-5zqwo): each scale check is evaluated on its
/// own at `few` and `more` (8 and 16 elements), then at `small` and
/// `large` (2,000 and 4,000), and twice the elements must cost under three
/// times the ticks. A linear reduction measures 2.0 at most; the
/// exponential shape 256 at `few`, where it still finishes at once; a
/// quadratic one 4 at `small`. The whole file then runs under `eu test`
/// for the semantic checks.
#[test]
pub fn test_223_max_of_linear() {
    let file = "223_max_of_linear.eu";
    for (short, long) in [("few", "more"), ("small", "large")] {
        for shape in ["max-asc", "max-desc", "min-asc", "min-desc"] {
            let ticks = |size: &str| {
                ticks_for_binding_with(file, &format!("t-{shape}-{size}"), &["--source-prelude"])
            };
            let (s, l) = (ticks(short), ticks(long));
            assert!(
                l > s,
                "t-{shape}-{long} cost {l} ticks, no more than {s} for t-{shape}-{short}: \
                 the checks no longer scale with the list"
            );
            assert!(
                l < s * 3,
                "t-{shape}-{long} cost {l} ticks against {s} for t-{shape}-{short}, half \
                 the elements: max-of/min-of are no longer linear in list length (eu-pazes)"
            );
        }
    }

    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["test", "--source-prelude", &format!("tests/harness/{file}")])
        .args(["--heap-limit-mib", "8192"]);
    let out = run_with_deadline(cmd, TICKS_DEADLINE)
        .unwrap_or_else(|| panic!("{file} did not finish within {TICKS_DEADLINE:?}"));
    assert!(
        out.status.success(),
        "{file} failed: {}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

/// eu-u9xj.6 (PP) — the actual COW-fork path, validated out of process (a
/// fresh single-threaded-at-fork `eu` binary, safe to fork) on BOTH bytecode
/// dispatch configurations (default pre-decoded, and `EU_PREDECODE=0`
/// byte-dispatch). Their stdout must be byte-identical to the sequential
/// (oracle) run — the core "never semantically observable" guarantee (spec
/// §8) plus dispatch-config equivalence (spike R5). eu-1hcw retains the
/// byte-dispatch path through a soak period.
///
/// GC verification of the fork path is not forced here (a blob-less debug
/// binary compiling the prelude from source under `EU_GC_VERIFY=2`, spawned
/// three times, is far too slow for the shared blob-less `test` job). Instead
/// the dedicated `test-pp-parallelism` CI job runs this test with a prelude
/// blob generated first and `EU_GC_VERIFY=2` in the job environment, which the
/// spawned binary inherits — forking under verification, quickly.
///
/// The parallel runs assert on `EU_PP_TRACE` that they DID fork. Without that
/// the test is a tautology: the whole point of the design is that the fork is
/// unobservable in the output, so a build that silently never forks — because
/// the process is not a declared fork-safe host, say — would pass by matching
/// the oracle it never left.
#[test]
pub fn test_pp_fork_path_equivalence_both_dispatch_configs() {
    let fixture = "tests/harness/testdata/pp_fork_fixture.eu";

    let run = |env: &[(&str, &str)], must_fork: bool| -> String {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(fixture).arg("--heap-limit-mib").arg("12288");
        for (k, v) in env {
            cmd.env(k, v);
        }
        // Generous deadline: a blob-less debug binary compiles the whole
        // prelude from source on every spawn (the shared `test` job runs
        // blob-less by design).
        let out = run_with_deadline(cmd, std::time::Duration::from_secs(300))
            .expect("eu did not complete within the deadline");
        let stderr = String::from_utf8_lossy(&out.stderr).to_string();
        assert!(
            out.status.success(),
            "eu exited non-zero for env {env:?}: {stderr}"
        );
        // Only unix has a fork path at all; on Windows every `par-*` is
        // sequential by construction, so requiring a fork there would fail a
        // correct build. The equivalence assertions below still run — they
        // just compare two sequential runs, which is a cheap smoke test of the
        // combinators and the codec on that platform.
        if must_fork && cfg!(unix) {
            assert!(
                stderr.contains("forked"),
                "expected the COW-fork path for env {env:?}, but the trace says:\n{stderr}"
            );
        }
        let stdout = String::from_utf8(out.stdout).expect("eu stdout was not utf-8");
        // The fixture's own oracle checks: `par-*` compared against `map`
        // itself, as rendered text. Comparing the three configurations with
        // each other cannot catch a codec defect — they all share the codec —
        // so these are what gate it (metadata loss, eu-u9xj.6 review A2).
        for key in ["map-ok", "meta-ok"] {
            assert!(
                stdout.contains(&format!("{key}: true")),
                "{key} was not true for env {env:?} — par-map diverged from map:\n{stdout}"
            );
        }
        stdout
    };

    // eu-2obtj: DEFAULT_THRESHOLD dropped from 1024 to 2, so this fixture's
    // 16 elements now clear the default threshold too — the oracle must
    // force the sequential path explicitly (it no longer falls out of
    // "just don't override anything") to stay a genuine sequential baseline
    // rather than silently becoming a third fork run.
    let oracle = run(&[("EU_PP_THRESHOLD", "999999999")], false);
    let fork_predecoded = run(
        &[
            ("EU_PP_THRESHOLD", "1"),
            ("EU_PP_WORKERS", "4"),
            ("EU_PP_TRACE", "1"),
        ],
        true,
    );
    // eu-1hcw: the byte-dispatch path within the bytecode engine, retained
    // through a soak period.
    let fork_byte_dispatch = run(
        &[
            ("EU_PREDECODE", "0"),
            ("EU_PP_THRESHOLD", "1"),
            ("EU_PP_WORKERS", "4"),
            ("EU_PP_TRACE", "1"),
        ],
        true,
    );

    assert_eq!(
        fork_predecoded, oracle,
        "pre-decoded fork path diverged from the sequential result"
    );
    assert_eq!(
        fork_byte_dispatch, oracle,
        "byte-dispatch fork path diverged from the sequential result"
    );
}

/// eu-2obtj — the DEFAULT threshold now forks whenever a `par-map` has at
/// least two elements (previously 1024, which excluded every workload this
/// small). Asserts the NEW default: a 4-element `par-map` forks with **no**
/// `EU_PP_THRESHOLD` override at all, and that `EU_PP_THRESHOLD` still works
/// as an escape hatch to force the sequential fallback back on.
///
/// Fault-injection verified: reverting `DEFAULT_THRESHOLD` to 1024 makes the
/// first assertion below fail (the default-config run reports "sequential
/// (below threshold)" rather than "forked"); restoring the change to 2 makes
/// it pass again.
#[test]
pub fn test_pp_default_threshold_forks_small_list() {
    let fixture = "tests/harness/testdata/pp_small_fork_fixture.eu";

    let run = |env: &[(&str, &str)]| -> String {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(fixture).arg("--heap-limit-mib").arg("12288");
        for (k, v) in env {
            cmd.env(k, v);
        }
        let out = run_with_deadline(cmd, std::time::Duration::from_secs(120))
            .expect("eu did not complete within the deadline");
        assert!(
            out.status.success(),
            "eu exited non-zero for env {env:?}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        String::from_utf8_lossy(&out.stderr).to_string()
    };

    // Default configuration — no EU_PP_THRESHOLD override at all. On unix
    // this must fork: DEFAULT_THRESHOLD is 2, and the fixture has 4 elements.
    let default_stderr = run(&[("EU_PP_TRACE", "1")]);
    if cfg!(unix) {
        assert!(
            default_stderr.contains("forked"),
            "expected the default configuration to fork a 4-element par-map \
             (DEFAULT_THRESHOLD=2), but the trace says:\n{default_stderr}"
        );
    }

    // EU_PP_THRESHOLD remains a working escape hatch to force sequential.
    // `EU_PP_TRACE` (like the rest of the fork machinery) only has an effect
    // on unix — on Windows `par-*` never forks in the first place, so there
    // is no trace output to assert on.
    let forced_seq_stderr = run(&[("EU_PP_TRACE", "1"), ("EU_PP_THRESHOLD", "999999999")]);
    if cfg!(unix) {
        assert!(
            forced_seq_stderr.contains("sequential"),
            "expected EU_PP_THRESHOLD=999999999 to force the sequential path, \
             but the trace says:\n{forced_seq_stderr}"
        );
    }
}

/// eu-bq58t — the shipped `DEFAULT_THRESHOLD` (2) at its boundary, in both
/// directions, with no `EU_PP_THRESHOLD` override: a 2-element `par-map`
/// forks and a 1-element one takes the sequential path.
/// `test_pp_default_threshold_forks_small_list` also runs with no override,
/// but only well above the boundary (4 elements). `EU_PP_WORKERS=4` is set so
/// the result does not depend on the runner's core count (the worker count
/// is not the threshold).
///
/// A 1-element list is kept sequential by three things in `decide_workers`:
/// the threshold, its `n < 2` guard and the `w.min(n)` cap. The 1-element
/// half therefore fails only when all three let it through.
///
/// Fault-injection verified: `DEFAULT_THRESHOLD = 3` fails the 2-element
/// assertion ("sequential (below threshold)"); `DEFAULT_THRESHOLD = 1` with
/// the `n < 2` guard and the `w.min(n)` cap both dropped fails the 1-element
/// assertion ("forked 4 workers"); restored, both pass.
#[test]
pub fn test_pp_default_threshold_boundary() {
    let run = |fixture: &str| -> String {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(fixture)
            .arg("--heap-limit-mib")
            .arg("12288")
            .env("EU_PP_TRACE", "1")
            .env("EU_PP_WORKERS", "4")
            .env_remove("EU_PP_THRESHOLD");
        let out = run_with_deadline(cmd, std::time::Duration::from_secs(120))
            .expect("eu did not complete within the deadline");
        let stderr = String::from_utf8_lossy(&out.stderr).to_string();
        assert!(
            out.status.success(),
            "eu exited non-zero for {fixture}: {stderr}"
        );
        stderr
    };

    // `par-*` forks only on unix; elsewhere there is no trace to assert on.
    if !cfg!(unix) {
        return;
    }

    let at_threshold = run("tests/harness/testdata/pp_two_elem_fixture.eu");
    assert!(
        at_threshold.contains("2 elements — forked"),
        "expected a 2-element par-map to fork under the default threshold, \
         but the trace says:\n{at_threshold}"
    );

    let below_threshold = run("tests/harness/testdata/pp_one_elem_fixture.eu");
    assert!(
        below_threshold.contains("1 elements — sequential (below threshold)"),
        "expected a 1-element par-map to stay sequential under the default \
         threshold, but the trace says:\n{below_threshold}"
    );
}

/// eu-bq58t — a worker whose serialised results overflow its arena segment
/// (the documented `PER_ELEM_CAP` weakness) must make `try_parallel` fall back
/// to the sequential path, and that path must produce the `map` result.
///
/// Each element of the fixture maps to a 1000-number list, far over the 4 KiB
/// per-element budget. The first run asserts the fork was attempted and
/// declined, and that the value matches `map`. The second run, under
/// `EU_PP_STRICT=1`, shows that the decline came from a failed fork path
/// rather than from a gate before it: strict mode turns the fault into an
/// error.
///
/// Fault-injection verified: raising `PER_ELEM_CAP` to 1 MiB (so nothing
/// overflows) fails the decline assertion (the trace says "forked"); making
/// `try_parallel` return an error instead of falling back when a worker fails
/// fails the first run (non-zero exit); restored, both pass.
#[test]
pub fn test_pp_arena_overflow_falls_back_to_sequential() {
    let fixture = "tests/harness/testdata/pp_arena_overflow_fixture.eu";

    let run = |strict: bool| -> std::process::Output {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(fixture)
            .arg("--heap-limit-mib")
            .arg("12288")
            .env("EU_PP_TRACE", "1")
            .env("EU_PP_THRESHOLD", "1")
            .env("EU_PP_WORKERS", "4");
        if strict {
            cmd.env("EU_PP_STRICT", "1");
        } else {
            cmd.env_remove("EU_PP_STRICT");
        }
        run_with_deadline(cmd, std::time::Duration::from_secs(300))
            .expect("eu did not complete within the deadline")
    };

    let out = run(false);
    let stderr = String::from_utf8_lossy(&out.stderr).to_string();
    let stdout = String::from_utf8_lossy(&out.stdout).to_string();
    assert!(out.status.success(), "eu exited non-zero: {stderr}");
    assert!(
        stdout.contains("map-ok: true"),
        "the sequential fallback diverged from map:\n{stdout}"
    );

    // Only unix has a fork path to overflow.
    if !cfg!(unix) {
        return;
    }
    assert!(
        stderr.contains("sequential (fork path declined)"),
        "expected the overflowing fork path to be declined, but the trace says:\n{stderr}"
    );

    let strict = run(true);
    let strict_stderr = String::from_utf8_lossy(&strict.stderr).to_string();
    assert!(
        !strict.status.success() && strict_stderr.contains("EU_PP_STRICT=1 forbids"),
        "expected EU_PP_STRICT=1 to turn the overflow into an error, but eu \
         exited {:?} with:\n{strict_stderr}",
        strict.status.code()
    );
}

/// eu-u9xj.6 (PP) — the parallel driver must survive a collection that
/// happens *during* the map.
///
/// The driver accumulates heap handles across `force()` calls (mapping N
/// elements means holding N results while forcing each), and `force()` runs
/// the machine, which collects. Handles left on the Rust stack are invisible
/// to the collector, so evacuation relocates the objects behind them and the
/// driver then dereferences stale pointers — a SIGSEGV, a bounds panic, or
/// (worse) a silently wrong value. They belong in the machine's root set.
///
/// **Why the existing coverage could not catch this.** `EU_GC_VERIFY=2`
/// verifies reachability *from roots*, and these handles were not roots, so
/// verification was structurally incapable of seeing them; the
/// `test-pp-parallelism` CI job gives no coverage here. And
/// `pp_fork_fixture.eu` is 16 elements with a trivial `f`, so no collection
/// occurs during its map and the window never opens.
///
/// This test opens the window deliberately: a heap limit low enough that the
/// collection trigger (allocation volume, capped at the headroom below the
/// limit — eu-oaz72.4) is reached partway through the map, plus `EU_GC_STRESS=1`, which forces every collection to evacuate
/// rather than merely mark — so a stale handle is guaranteed to be stale, not
/// merely at risk. The answer is compared with the `map` oracle, not with
/// another run of the driver.
///
/// Fault-injection verified: holding the element and result handles on the
/// Rust stack across the forces (the pre-fix shape) makes this SIGSEGV or
/// panic 3/3 in both configurations; restoring the root set makes it pass.
///
/// The sequential configuration runs with the default dispatch only. The
/// driver and serialiser are written entirely against the `IntrinsicMachine`
/// ABI, so there is one implementation for both dispatch paths, and byte
/// dispatch is covered by the fork configuration below.
#[test]
pub fn test_pp_gc_collects_during_par_map() {
    let seq_fixture = "tests/harness/testdata/pp_gc_stress_fixture.eu";
    let seq_oracle_fixture = "tests/harness/testdata/pp_gc_stress_oracle.eu";
    let fork_fixture = "tests/harness/testdata/pp_gc_fork_fixture.eu";
    let fork_oracle_fixture = "tests/harness/testdata/pp_gc_fork_oracle.eu";

    let run = |file: &str, env: &[(&str, &str)], heap_mib: &str| -> String {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(file).arg("--heap-limit-mib").arg(heap_mib);
        // `EU_GC_VERIFY` is removed deliberately, not overlooked. The
        // `test-pp-parallelism` CI job sets it to 2 for the whole job, and it
        // is the wrong tool here twice over: it verifies reachability *from
        // roots*, so it is structurally incapable of seeing the bug this test
        // exists for, and it re-traverses the heap after every mark — which on
        // a fixture chosen to collect as often as possible multiplied the job
        // from under two minutes to sixteen. The fork path still runs under
        // `EU_GC_VERIFY=2` in that job via
        // `test_pp_fork_path_equivalence_both_dispatch_configs`, so no
        // coverage is lost.
        cmd.env_remove("EU_GC_VERIFY");
        for (k, v) in env {
            cmd.env(k, v);
        }
        // Generous: a blob-less debug binary compiles the whole prelude from
        // source on every spawn, and the GC-stress runs collect on every poll
        // once the limit is reached.
        let out = run_with_deadline(cmd, std::time::Duration::from_secs(600))
            .expect("eu did not complete within the deadline");
        let stderr = String::from_utf8_lossy(&out.stderr).to_string();
        assert!(
            out.status.success(),
            "eu exited {:?} for {file} with env {env:?} — a stale heap handle in the \
             parallel driver looks exactly like this (SIGSEGV, a bounds panic, or a \
             corrupt-environment error):\n{stderr}",
            out.status.code()
        );
        String::from_utf8(out.stdout).expect("eu stdout was not utf-8")
    };

    // The oracles are ordinary `map`, run without a limit and without stress:
    // fast, and not themselves under test.
    let seq_oracle = run(seq_oracle_fixture, &[], "0");
    let fork_oracle = run(fork_oracle_fixture, &[], "0");

    let sequential = run(
        seq_fixture,
        &[("EU_GC_STRESS", "1"), ("EU_PP_THRESHOLD", "100000")],
        "8",
    );
    assert_eq!(
        sequential, seq_oracle,
        "par-map (sequential path) diverged from map under GC stress"
    );

    // The fork path exercises the same rooting code inside each worker.
    //
    // `EU_PP_STRICT=1` is load-bearing here, not decoration. Without it a
    // worker that dies is *not* an observable event: the parent catches the
    // non-zero exit and re-runs the whole map sequentially, so the program
    // prints the correct answer and exits 0. A defect confined to worker code
    // would be invisible to any output comparison — a gate that cannot fail.
    // Verified: removing the root set from the worker loop leaves this test
    // passing without the flag, and fails it with the flag.
    //
    // Only unix has a fork path; elsewhere this is a second sequential run and
    // the flag has no effect.
    //
    // Both dispatch paths: the default, and byte dispatch (`EU_PREDECODE=0`),
    // which eu-1hcw retains through a soak period.
    for dispatch in [None, Some(("EU_PREDECODE", "0"))] {
        let mut env = vec![
            ("EU_GC_STRESS", "1"),
            ("EU_PP_THRESHOLD", "1"),
            ("EU_PP_WORKERS", "4"),
            ("EU_PP_STRICT", "1"),
        ];
        if let Some(e) = dispatch {
            env.push(e);
        }
        // A larger fixture than the sequential configuration above: the fork
        // path splits the work four ways, so each worker needs enough
        // allocation *within its own chunk* to trigger a collection. On a
        // smaller shape no worker collects and removing the worker-loop root
        // set goes undetected — verified (again after eu-oaz72.4 changed the
        // trigger), which is why there are two fixtures.
        let forked = run(fork_fixture, &env, "8");
        assert_eq!(
            forked, fork_oracle,
            "par-map (fork path, dispatch {dispatch:?}) diverged from map under GC stress"
        );
    }
}

/// The parallel driver and its codec root everything they hold: a collection
/// at any point where they allocate or evaluate something changes nothing
/// (eu-gd3d2, eu-xind0.24).
///
/// `EU_GC_INTRINSIC_COLLECT=1` collects at every such point, freeing whatever
/// it does not reach; `EU_GC_STRESS=1` makes each collection evacuate and
/// `EU_GC_POISON=1` poisons the freed lines, so a stale pointer crashes or
/// trips the poison check rather than reading memory that merely has not been
/// reused yet. The output is compared with the `map` oracle.
///
/// The number of collections shows that they happened. With results that are
/// bare numbers it can be worked out, so a driver that stopped collecting at
/// any one of its points fails.
///
/// Fault injection, each fault failing this test: no poll in `Cx::alloc_into`,
/// `Cx::force` or `Cx::force_field`; `Cx::force` or `Cx::force_field` reading
/// the value before it polls; a builder in `deserialise_value` given a pointer
/// read before the last allocation.
#[test]
pub fn test_pp_gc_collects_while_building_result() {
    let fixture = "tests/harness/testdata/pp_collect_fixture.eu";
    let oracle_fixture = "tests/harness/testdata/pp_collect_oracle.eu";
    let scalar_fixture = "tests/harness/testdata/pp_collect_scalar_fixture.eu";
    let scalar_oracle_fixture = "tests/harness/testdata/pp_collect_scalar_oracle.eu";
    // Mapping 24 elements to numbers, in points where the driver may collect.
    // Taking the list apart: evaluating it, then each of its 24 tails.
    const ELEMENTS: usize = 1 + 24;
    // Making the calls `f(x)` and evaluating them, which the workers do on the
    // fork path, where their collections are not counted.
    const CALLS: usize = 24 + 24;
    // Rebuilding the results, then the list of them: 24 cells and its end.
    const RESULTS: usize = 24 + 25;

    // Runs `eu -S` and returns (stdout, stderr, collections).
    let run = |file: &str, env: &[(&str, &str)]| -> (String, String, usize) {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(file).arg("-S").arg("-x").arg("json");
        // Each collection here is forced by the knob, so `EU_GC_VERIFY`
        // (which the `test-pp-parallelism` CI job sets for the whole job)
        // would only multiply the run time; like the test above, this one
        // targets handles that are not roots, which the verifier cannot see.
        cmd.env_remove("EU_GC_VERIFY");
        for (k, v) in env {
            cmd.env(k, v);
        }
        let out = run_with_deadline(cmd, std::time::Duration::from_secs(600))
            .expect("eu did not complete within the deadline");
        let stderr = String::from_utf8_lossy(&out.stderr).to_string();
        assert!(
            out.status.success(),
            "eu exited {:?} for {file} with env {env:?} — a value the driver held \
             without rooting it looks exactly like this \
             (SIGSEGV or a GC POISON panic):\n{stderr}",
            out.status.code()
        );
        // `-S` prints the count with thousands separators (`1,024`).
        let collections = stderr
            .lines()
            .find_map(|l| l.trim().strip_prefix("Collections"))
            .and_then(|rest| {
                rest.trim_start_matches([' ', ':'])
                    .trim()
                    .replace(',', "")
                    .parse()
                    .ok()
            })
            .unwrap_or_else(|| panic!("no collection count in -S output:\n{stderr}"));
        (
            String::from_utf8(out.stdout).expect("eu stdout was not utf-8"),
            stderr,
            collections,
        )
    };

    let (oracle, _, _) = run(oracle_fixture, &[]);
    let (scalar_oracle, _, scalar_oracle_collections) = run(scalar_oracle_fixture, &[]);
    // Left alone these fixtures never collect, so every collection the runs
    // below report was forced inside the driver.
    assert_eq!(
        scalar_oracle_collections, 0,
        "the scalar oracle collected on its own, so the counts below would no \
         longer be the driver's"
    );

    let knob = [
        ("EU_GC_INTRINSIC_COLLECT", "1"),
        ("EU_GC_STRESS", "1"),
        ("EU_GC_POISON", "1"),
        ("EU_PP_TRACE", "1"),
    ];
    let sequential_env: Vec<(&str, &str)> = knob
        .iter()
        .copied()
        .chain([("EU_PP_THRESHOLD", "100000")])
        .collect();

    // The fork path: the parent rebuilds every worker's results through the
    // codec and builds the list from them. `EU_PP_STRICT=1` so a fault is an
    // error rather than a silent sequential re-run. Both dispatch configs, as
    // in the test above. On non-unix these are further sequential runs.
    let fork_envs: Vec<Vec<(&str, &str)>> = [None, Some(("EU_PREDECODE", "0"))]
        .into_iter()
        .map(|dispatch| {
            knob.iter()
                .copied()
                .chain([
                    ("EU_PP_THRESHOLD", "1"),
                    ("EU_PP_WORKERS", "4"),
                    ("EU_PP_STRICT", "1"),
                ])
                .chain(dispatch)
                .collect()
        })
        .collect();

    let configs: Vec<(&str, &Vec<(&str, &str)>)> = std::iter::once(("sequential", &sequential_env))
        .chain(fork_envs.iter().map(|e| ("fork", e)))
        .collect();

    for (path, env) in configs {
        // `EU_PP_TRACE` only reports on unix, where there is a fork path to
        // tell apart from; elsewhere every run is sequential.
        let (expect_trace, expected) = match path {
            "fork" if cfg!(unix) => ("forked 4 workers", ELEMENTS + RESULTS),
            _ => ("sequential", ELEMENTS + CALLS + RESULTS),
        };

        for (file, oracle, at_least) in [
            (scalar_fixture, &scalar_oracle, expected),
            // Taking apart and rebuilding a compound result has many more
            // points of its own.
            (fixture, &oracle, 100),
        ] {
            let (out, stderr, collections) = run(file, env);
            if cfg!(unix) {
                assert!(
                    stderr.contains(expect_trace),
                    "expected the {path} path for {file} ({env:?}):\n{stderr}"
                );
            }
            assert_eq!(
                &out, oracle,
                "par-map ({path} path, {env:?}) diverged from map on {file} with \
                 collections forced inside the driver"
            );
            assert!(
                collections >= at_least,
                "{path} path ({env:?}): {collections} collections for {file}, expected \
                 at least {at_least}: somewhere the driver no longer collects"
            );
        }
    }
}

#[test]
pub fn test_typecheck_092_self_assign_arg_pos_ok() {
    run_typecheck_test("092_self_assign_arg_pos_ok.eu");
}

#[test]
pub fn test_typecheck_093_type_def_bare_symbol_shorthand() {
    run_typecheck_test("093_type_def_bare_symbol_shorthand.eu");
}

#[test]
pub fn test_typecheck_094_type_def_true_structured_metadata() {
    run_typecheck_test("094_type_def_true_structured_metadata.eu");
}

#[test]
pub fn test_typecheck_095_type_def_explicit_string_regression() {
    run_typecheck_test("095_type_def_explicit_string_regression.eu");
}

#[test]
pub fn test_typecheck_096_result_def_explicit_name() {
    run_typecheck_test("096_result_def_explicit_name.eu");
}

#[test]
pub fn test_typecheck_097_result_def_true_binding_name() {
    run_typecheck_test("097_result_def_true_binding_name.eu");
}

#[test]
pub fn test_typecheck_098_result_def_on_non_function_warns() {
    run_typecheck_test("098_result_def_on_non_function_warns.eu");
}

#[test]
pub fn test_typecheck_099_both_type_def_and_result_def() {
    run_typecheck_test("099_both_type_def_and_result_def.eu");
}

#[test]
pub fn test_typecheck_100_target_bare_symbol_regression() {
    run_typecheck_test("100_target_bare_symbol_regression.eu");
}

#[test]
pub fn test_typecheck_101_unrecognised_bare_symbol_target_shortcut() {
    run_typecheck_test("101_unrecognised_bare_symbol_target_shortcut.eu");
}

#[test]
pub fn test_typecheck_102_types_alias_with_docstring() {
    run_typecheck_test("102_types_alias_with_docstring.eu");
}

#[test]
pub fn test_typecheck_103_interpolation_string_type() {
    run_typecheck_test("103_interpolation_string_type.eu");
}

#[test]
pub fn test_typecheck_105_optional_field_no_warning() {
    run_typecheck_test("105_optional_field_no_warning.eu");
}

#[test]
pub fn test_typecheck_106_optional_field_with_value_no_warning() {
    run_typecheck_test("106_optional_field_with_value_no_warning.eu");
}

#[test]
pub fn test_typecheck_107_optional_field_missing_required_warns() {
    run_typecheck_test("107_optional_field_missing_required_warns.eu");
}

#[test]
pub fn test_typecheck_108_optional_field_wrong_type_warns() {
    run_typecheck_test("108_optional_field_wrong_type_warns.eu");
}

#[test]
pub fn test_typecheck_109_prefix_list_no_warning() {
    run_typecheck_test("109_prefix_list_no_warning.eu");
}

#[test]
pub fn test_typecheck_110_prefix_list_wrong_shape_warns() {
    run_typecheck_test("110_prefix_list_wrong_shape_warns.eu");
}

#[test]
pub fn test_typecheck_111_prefix_list_out_of_prefix_partial() {
    run_typecheck_test("111_prefix_list_out_of_prefix_partial.eu");
}

/// Regression for eu-3621: `eu check --strict` must exit non-zero on a
/// genuine rowan parse error, not just print it and exit 0. This fixture is
/// deliberately unparseable — see its header comment — so
/// `run_typecheck_test`'s exit-code assertion is itself the regression
/// gate: previously `check_annotation_syntax` printed the parse error but
/// never counted it, so `total_issues` stayed 0 and `eu check --strict`
/// wrongly reported success.
#[test]
pub fn test_typecheck_112_check_strict_parse_error_exits_nonzero() {
    run_typecheck_test("112_check_strict_parse_error_exits_nonzero.eu");
}

#[test]
pub fn test_typecheck_113_deprecated_namespace_member() {
    run_typecheck_test("113_deprecated_namespace_member.eu");
}

#[test]
pub fn test_typecheck_114_deprecated_member_precision() {
    run_typecheck_test("114_deprecated_member_precision.eu");
}

// Prelude-declared deprecation. The `stderr:` pattern in the sidecar makes
// `run_typecheck_test` drive the evaluate path as well as `eu check`, which
// is where blob mode differs — see `tests/blob_deprecation_test.rs` and
// eu-vbctt.
#[test]
pub fn test_typecheck_115_deprecated_prelude_member() {
    run_typecheck_test("115_deprecated_prelude_member.eu");
}

#[test]
pub fn test_typecheck_126_deprecated_str_fmt() {
    run_typecheck_test("126_deprecated_str_fmt.eu");
}

#[test]
pub fn test_typecheck_116_dict_typed_no_warning() {
    run_typecheck_test("116_dict_typed_no_warning.eu");
}

#[test]
pub fn test_typecheck_118_dict_mixed_types_no_warning() {
    run_typecheck_test("118_dict_mixed_types_no_warning.eu");
}

#[test]
pub fn test_typecheck_119_dict_update_non_function_warns() {
    run_typecheck_test("119_dict_update_non_function_warns.eu");
}

#[test]
pub fn test_typecheck_120_dict_get_or_default_in_result() {
    run_typecheck_test("120_dict_get_or_default_in_result.eu");
}

#[test]
pub fn test_typecheck_121_lookup_or_union_result() {
    run_typecheck_test("121_lookup_or_union_result.eu");
}

#[test]
pub fn test_typecheck_122_deep_transform_rule_must_be_function() {
    run_typecheck_test("122_deep_transform_rule_must_be_function.eu");
}

#[test]
pub fn test_typecheck_123_fnil_nullable_arg() {
    run_typecheck_test("123_fnil_nullable_arg.eu");
}

#[test]
pub fn test_typecheck_124_coalesce_result_may_be_null() {
    run_typecheck_test("124_coalesce_result_may_be_null.eu");
}

#[test]
pub fn test_typecheck_125_str_matches_flat_list() {
    run_typecheck_test("125_str_matches_flat_list.eu");
}

/// Idiomatic uses of `interleave` and `parse-as` are clean under `--strict`.
#[test]
pub fn test_typecheck_127_strict_clean_idiomatic() {
    run_typecheck_test("127_strict_clean_idiomatic.eu");
}

/// Literal symbols inside tuples widen on type-variable binding (eu-oaz72.127).
#[test]
pub fn test_typecheck_128_tuple_literal_symbols_widen() {
    run_typecheck_test("128_tuple_literal_symbols_widen.eu");
}

/// A union of record types (list of records with differing fields) is
/// accepted where a `Dict` is expected (eu-oaz72.169).
#[test]
pub fn test_typecheck_129_record_union_lookup() {
    run_typecheck_test("129_record_union_lookup.eu");
}

/// A union with a non-record member still warns against `Dict`.
#[test]
pub fn test_typecheck_130_record_union_mismatch_warns() {
    run_typecheck_test("130_record_union_mismatch_warns.eu");
}

/// A union *parameter* still rejects a wider argument (eu-oaz72.169).
#[test]
pub fn test_typecheck_131_union_param_rejects_wide_arg() {
    run_typecheck_test("131_union_param_rejects_wide_arg.eu");
}

/// The union rule stays argument-side inside callback types (eu-oaz72.169).
#[test]
pub fn test_typecheck_132_union_callback_param_rejects() {
    run_typecheck_test("132_union_callback_param_rejects.eu");
}

/// A `prelude:` unit-metadata override is honoured by the type checker on
/// both `eu check` and the evaluate path (eu-oaz72.177).
#[test]
pub fn test_typecheck_133_prelude_override_type_mismatch() {
    run_typecheck_test("133_prelude_override_type_mismatch.eu");
}

/// Derived monad combinators on identity-like monads and `random` check
/// clean: an abstract `m a` is gradual against a concrete type (eu-oaz72.170);
/// monadic blocks and monad results used as blocks check clean (eu-oaz72.171).
#[test]
pub fn test_typecheck_134_identity_monad_derived_no_warning() {
    run_typecheck_test("134_identity_monad_derived_no_warning.eu");
}

/// `io.map` on a non-IO argument warns: `m` is resolved to `IO` from the
/// `monad:` metadata on `io` (eu-oaz72.183).
#[test]
pub fn test_typecheck_154_io_monad_map_misuse_warns() {
    run_typecheck_test("154_io_monad_map_misuse_warns.eu");
}

/// `random.map` on a non-action warns: `m` is resolved from the `monad:`
/// metadata on `random` (eu-oaz72.183).
#[test]
pub fn test_typecheck_155_random_monad_map_misuse_warns() {
    run_typecheck_test("155_random_monad_map_misuse_warns.eu");
}

/// `random.join` on a string warns: its parameter is `m (m a)`, which the
/// type parser and renderer must keep nested (eu-oaz72.183).
#[test]
pub fn test_typecheck_156_random_monad_join_misuse_warns() {
    run_typecheck_test("156_random_monad_join_misuse_warns.eu");
}

/// A user monad declaring `monad: s"a"` is the identity monad, so its
/// derived `map` is checked precisely (eu-oaz72.183).
#[test]
pub fn test_typecheck_157_metadata_identity_monad_map_misuse_warns() {
    run_typecheck_test("157_metadata_identity_monad_map_misuse_warns.eu");
}

/// A `:let` block's result is checked: `let` is the identity monad
/// (`monad: s"a"`) and the bind continuation's result is inferred
/// (eu-oaz72.183).
#[test]
pub fn test_typecheck_158_let_monad_block_misuse_warns() {
    run_typecheck_test("158_let_monad_block_misuse_warns.eu");
}

/// `let.return` is the identity, so its result type is checked
/// (eu-oaz72.183).
#[test]
pub fn test_typecheck_159_let_monad_return_misuse_warns() {
    run_typecheck_test("159_let_monad_return_misuse_warns.eu");
}

/// A misused binding in a typed monadic block is reported once, by the
/// binding's `__type_hint` check, not again by `bind` now that its
/// parameter is concrete (eu-oaz72.183).
#[test]
pub fn test_typecheck_monadic_binding_mismatch_reported_once() {
    for name in [
        "010_for_number_binding.eu",
        "011_for_string_binding.eu",
        "013_io_number_binding.eu",
        "063_for_wrong_binding.eu",
        "085_random_wrong_binding.eu",
    ] {
        let path = format!("tests/harness/typecheck/{name}");
        let output = std::process::Command::new(eu_binary())
            .args(["check", &path])
            .bounded_output();
        let stderr = String::from_utf8_lossy(&output.stderr);
        // Strip ANSI colour codes, which the renderer may emit.
        let mut plain = String::new();
        let mut chars = stderr.chars();
        while let Some(c) = chars.next() {
            if c == '\u{1b}' {
                for c in chars.by_ref() {
                    if c == 'm' {
                        break;
                    }
                }
            } else {
                plain.push(c);
            }
        }
        let warnings = plain
            .lines()
            .filter(|l| l.starts_with("warning") && !l.starts_with("warning: eucalypt@"))
            .count();
        assert_eq!(warnings, 1, "{name}: expected one warning, got:\n{stderr}");
    }
}

/// A lambda argument's result type is inferred in any higher-order call,
/// so a misused result warns (eu-oaz72.183).
#[test]
pub fn test_typecheck_161_lambda_result_inferred_misuse_warns() {
    run_typecheck_test("161_lambda_result_inferred_misuse_warns.eu");
}

/// A correct higher-order call with an inferred lambda result checks
/// clean (eu-oaz72.183).
#[test]
pub fn test_typecheck_162_lambda_result_inferred_no_warning() {
    run_typecheck_test("162_lambda_result_inferred_no_warning.eu");
}

/// `result-def` with no `type:` captures the return type inferred from a
/// lambda body with no block-used parameter (eu-7c6er).
#[test]
pub fn test_typecheck_163_result_def_inferred_misuse_warns() {
    run_typecheck_test("163_result_def_inferred_misuse_warns.eu");
}

/// `result-def` with no `type:` on a function whose body infers as `any`
/// warns and registers nothing (eu-7c6er).
#[test]
pub fn test_typecheck_164_result_def_inferred_any_warns() {
    run_typecheck_test("164_result_def_inferred_any_warns.eu");
}

/// `result-def` with no `type:` captures a function-typed body as that
/// function type, one arrow peeled per parameter (eu-7c6er).
#[test]
pub fn test_typecheck_165_result_def_inferred_function_body() {
    run_typecheck_test("165_result_def_inferred_function_body.eu");
}

/// `result-def` with `type:` ending `→ _` infers the alias from the body
/// with each parameter bound to its annotated type (eu-7c6er).
#[test]
pub fn test_typecheck_166_result_def_annotated_params_infer() {
    run_typecheck_test("166_result_def_annotated_params_infer.eu");
}

/// `result-def` with `type:` ending `→ _` whose body infers as `any`
/// warns and registers nothing (eu-7c6er).
#[test]
pub fn test_typecheck_167_result_def_annotated_any_body_warns() {
    run_typecheck_test("167_result_def_annotated_any_body_warns.eu");
}

/// `result-def` on a function annotated to return `any` warns and
/// registers nothing (eu-7c6er).
#[test]
pub fn test_typecheck_168_result_def_any_return_warns() {
    run_typecheck_test("168_result_def_any_return_warns.eu");
}

/// `_` as a return type outside a `result-def` binding's `type:` is an
/// invalid annotation (eu-7c6er).
#[test]
pub fn test_typecheck_169_infer_return_without_result_def_warns() {
    run_typecheck_test("169_infer_return_without_result_def_warns.eu");
}

/// `type-def` on a binding whose `type:` ends in `→ _` warns rather than
/// registering `→ any` (eu-7c6er).
#[test]
pub fn test_typecheck_170_type_def_infer_return_warns() {
    run_typecheck_test("170_type_def_infer_return_warns.eu");
}

/// A caller misusing a `→ _` function's inferred result warns, though it
/// comes before the definition (eu-7c6er, decision 69).
#[test]
pub fn test_typecheck_171_result_def_infer_caller_misuse_warns() {
    run_typecheck_test("171_result_def_infer_caller_misuse_warns.eu");
}

/// A `→ _` body built from an unannotated sibling exposes its refined
/// inferred result to callers (eu-7c6er, decision 69).
#[test]
pub fn test_typecheck_172_result_def_infer_caller_sibling_body_warns() {
    run_typecheck_test("172_result_def_infer_caller_sibling_body_warns.eu");
}

/// Callers using a `→ _` function's inferred result correctly check clean
/// (eu-7c6er, decision 69).
#[test]
pub fn test_typecheck_173_result_def_infer_caller_correct_no_warning() {
    run_typecheck_test("173_result_def_infer_caller_correct_no_warning.eu");
}

/// A `result-def` function with no `type:` keeps type `any` for its
/// callers (eu-7c6er, decision 69).
#[test]
pub fn test_typecheck_174_result_def_untyped_callers_unchecked() {
    run_typecheck_test("174_result_def_untyped_callers_unchecked.eu");
}

#[test]
pub fn test_typecheck_175_set_element_access_no_warning() {
    run_typecheck_test("175_set_element_access_no_warning.eu");
}

/// Blocks in a list literal check against a list of closed records, as a
/// lone block does against a closed record: directly, nested, through a
/// record alias and from `then` branches (eu-b15bq).
#[test]
pub fn test_typecheck_176_list_literal_closed_records_no_warning() {
    run_typecheck_test("176_list_literal_closed_records_no_warning.eu");
}

/// A wrong field type in a list-literal element still warns against a
/// list-of-records annotation (eu-b15bq).
#[test]
pub fn test_typecheck_177_list_literal_record_field_mismatch_warns() {
    run_typecheck_test("177_list_literal_record_field_mismatch_warns.eu");
}

/// A number where an operator expects a function warns, though cook strips
/// the operator's annotation (eu-cro39).
#[test]
pub fn test_typecheck_178_operator_uncallable_operand_warns() {
    run_typecheck_test("178_operator_uncallable_operand_warns.eu");
}

/// A parenthesised negative literal where a function is expected carries the
/// section hint (eu-cro39).
#[test]
pub fn test_typecheck_179_parenthesised_negative_literal_hint() {
    run_typecheck_test("179_parenthesised_negative_literal_hint.eu");
}

/// Sections, named functions and blocks composed by operators do not warn
/// (eu-cro39).
#[test]
pub fn test_typecheck_180_operator_function_operands_no_warning() {
    run_typecheck_test("180_operator_function_operands_no_warning.eu");
}

/// An unparenthesised negative literal where an operator expects a function
/// warns, without the section hint (eu-cro39).
#[test]
pub fn test_typecheck_181_unparenthesised_negative_literal_operand_warns() {
    run_typecheck_test("181_unparenthesised_negative_literal_operand_warns.eu");
}

/// A parenthesised name bound to a negative number warns without the section
/// hint, which is only for a literal written in place (eu-cro39).
#[test]
pub fn test_typecheck_182_parenthesised_name_no_section_hint() {
    run_typecheck_test("182_parenthesised_name_no_section_hint.eu");
}

/// A lambda parameter does not inherit an earlier sibling let binding's
/// branch, projection or drop shape, and a brancher local to a lambda body
/// guards a `block?`-tested projection (eu-oaz72.204).
#[test]
pub fn test_typecheck_183_lambda_param_no_stale_let_shape() {
    run_typecheck_test("183_lambda_param_no_stale_let_shape.eu");
}

/// A user binding named `block?` does not guard a projection
/// (eu-oaz72.204).
#[test]
pub fn test_typecheck_184_shadowed_block_test_not_a_guard() {
    run_typecheck_test("184_shadowed_block_test_not_a_guard.eu");
}

/// A user binding named `not` does not negate a `block?` guard
/// (eu-oaz72.204).
#[test]
pub fn test_typecheck_185_shadowed_not_not_a_guard() {
    run_typecheck_test("185_shadowed_not_not_a_guard.eu");
}

/// Checking a guard against a self-referential `not` or `¬` binding
/// terminates (eu-oaz72.204).
#[test]
pub fn test_typecheck_186_self_referential_not_terminates() {
    run_typecheck_test("186_self_referential_not_terminates.eu");
}

/// A user `¬` applying its own parameter is not the prelude `¬`, even
/// beside an unrelated `not: __NOT` (eu-oaz72.204).
#[test]
pub fn test_typecheck_187_not_lambda_param_not_a_guard() {
    run_typecheck_test("187_not_lambda_param_not_a_guard.eu");
}

/// The arr construction and shape functions check clean where their
/// results are used as declared; `arr.dim` is a number (eu-hfe9g).
#[test]
pub fn test_typecheck_188_array_construction_types() {
    run_typecheck_test("188_array_construction_types.eu");
}

/// A user function named `merge` carries no block requirement on its
/// arguments; the prelude's `merge` still does.
#[test]
pub fn test_typecheck_189_user_merge_no_block_requirement() {
    run_typecheck_test("189_user_merge_no_block_requirement.eu");
}

/// A user binding named like an intrinsic-backed type predicate does not
/// narrow.
#[test]
pub fn test_typecheck_190_user_type_predicate_does_not_narrow() {
    run_typecheck_test("190_user_type_predicate_does_not_narrow.eu");
}

/// A user binding named `null?` does not narrow.
#[test]
pub fn test_typecheck_191_user_null_predicate_does_not_narrow() {
    run_typecheck_test("191_user_null_predicate_does_not_narrow.eu");
}

/// A user binding named `non-nil?` does not narrow.
#[test]
pub fn test_typecheck_192_user_non_nil_predicate_does_not_narrow() {
    run_typecheck_test("192_user_non_nil_predicate_does_not_narrow.eu");
}

/// A user binding named `not` does not invert a condition's narrowing.
#[test]
pub fn test_typecheck_193_user_not_does_not_invert_narrowing() {
    run_typecheck_test("193_user_not_does_not_invert_narrowing.eu");
}

/// The prelude's `not`, `¬` and `non-nil?`, exact user copies of
/// `non-nil?` and `null?`, and `null?` over `__EQ`, still narrow.
#[test]
pub fn test_typecheck_194_prelude_not_and_non_nil_narrow_no_warning() {
    run_typecheck_test("194_prelude_not_and_non_nil_narrow_no_warning.eu");
}

/// `non-nil?` defined over a user `complement` does not narrow.
#[test]
pub fn test_typecheck_195_user_complement_non_nil_does_not_narrow() {
    run_typecheck_test("195_user_complement_non_nil_does_not_narrow.eu");
}

/// `null?` defined over a user `=` does not narrow.
#[test]
pub fn test_typecheck_196_user_eq_null_predicate_does_not_narrow() {
    run_typecheck_test("196_user_eq_null_predicate_does_not_narrow.eu");
}

/// A `complement` whose `compose` is its own parameter is not the
/// prelude's, even beside an inner binding of `compose`.
#[test]
pub fn test_typecheck_197_complement_param_not_prelude_compose() {
    run_typecheck_test("197_complement_param_not_prelude_compose.eu");
}

/// A `null?` whose `null` is its own parameter is not the prelude's, even
/// beside an inner binding of `null`.
#[test]
pub fn test_typecheck_198_null_predicate_param_not_prelude_null() {
    run_typecheck_test("198_null_predicate_param_not_prelude_null.eu");
}

/// A block literal argument checks against a closed record parameter when
/// its field types are subtypes of the parameter's: tuple against list,
/// symbol against union, nested, in a list, by catenation (eu-lrybm).
#[test]
pub fn test_typecheck_199_record_field_depth_subtyping_no_warning() {
    run_typecheck_test("199_record_field_depth_subtyping_no_warning.eu");
}

/// A block literal argument whose field types are not subtypes of the
/// parameter's still warns: wrong primitive, symbol outside the union, a
/// field the closed record lacks, nested, and in a list (eu-lrybm).
#[test]
pub fn test_typecheck_200_record_field_depth_subtyping_mismatch_warns() {
    run_typecheck_test("200_record_field_depth_subtyping_mismatch_warns.eu");
}

/// An annotation nested too deeply is ignored with a warning; one exactly at
/// the limit is still checked (eu-92f0m.11).
#[test]
pub fn test_typecheck_203_type_nested_too_deeply_warns() {
    run_typecheck_test("203_type_nested_too_deeply_warns.eu");
}

/// The metadata on an operator's declaration reaches the type checker, for the
/// operator and its callers; a malformed `type:` is reported once (eu-nlrpu).
#[test]
pub fn test_typecheck_204_operator_annotation_warns() {
    run_typecheck_test("204_operator_annotation_warns.eu");
}

/// An annotated operator used as its type says gives no warning (eu-nlrpu).
#[test]
pub fn test_typecheck_205_operator_annotation_no_warning() {
    run_typecheck_test("205_operator_annotation_no_warning.eu");
}

/// An alias imported inside `types:` is registered though no entry of the
/// block names it (eu-92f0m.16).
#[test]
pub fn test_typecheck_206_imported_aliases_registered() {
    run_typecheck_test("206_imported_aliases_registered.eu");
}

/// A test inside a branch narrows what the branch already knows.
#[test]
pub fn test_typecheck_207_nested_narrowing() {
    run_typecheck_test("207_nested_narrowing.eu");
}

/// `list?` and `block?` keep the element and field types already known.
#[test]
pub fn test_typecheck_208_narrowing_keeps_known_type() {
    run_typecheck_test("208_narrowing_keeps_known_type.eu");
}

/// A user's own `head`, `drop` or `lookup` has the type it declares.
#[test]
pub fn test_typecheck_209_own_function_named_as_prelude() {
    run_typecheck_test("209_own_function_named_as_prelude.eu");
}

/// A block type inferred from use is shown by the fields read.
#[test]
pub fn test_typecheck_210_inferred_block_names_its_fields() {
    run_typecheck_test("210_inferred_block_names_its_fields.eu");
}

#[test]
pub fn test_typecheck_211_recursive_type_narrowing() {
    run_typecheck_test("211_recursive_type_narrowing.eu");
}

#[test]
pub fn test_typecheck_212_name_defined_by_itself() {
    run_typecheck_test("212_name_defined_by_itself.eu");
}

/// Arguments of branching functions, `lookup` and interpolations are checked.
#[test]
pub fn test_typecheck_213_branch_and_lookup_arguments() {
    run_typecheck_test("213_branch_and_lookup_arguments.eu");
}

/// A misspelt type name is reported, in a contract and an alias too.
#[test]
pub fn test_typecheck_214_unknown_type_names() {
    run_typecheck_test("214_unknown_type_names.eu");
}

/// Aliases declared anywhere, and type variables, are not unknown names.
#[test]
pub fn test_typecheck_215_known_type_names_no_warning() {
    run_typecheck_test("215_known_type_names_no_warning.eu");
}

/// An alias declared after its use still checks calls.
#[test]
pub fn test_typecheck_216_alias_declared_after_use() {
    run_typecheck_test("216_alias_declared_after_use.eu");
}

/// A function annotated with a type that is not a function's is reported.
#[test]
pub fn test_typecheck_217_function_annotated_as_a_value() {
    run_typecheck_test("217_function_annotated_as_a_value.eu");
}

/// A function type may have more parameters, or be part of a wider type.
#[test]
pub fn test_typecheck_218_function_annotated_as_a_function() {
    run_typecheck_test("218_function_annotated_as_a_function.eu");
}

/// An unterminated record type is an error.
#[test]
pub fn test_typecheck_219_unterminated_record_type() {
    run_typecheck_test("219_unterminated_record_type.eu");
}

/// An annotation that is an interpolated string is reported.
#[test]
pub fn test_typecheck_220_interpolated_type_string() {
    run_typecheck_test("220_interpolated_type_string.eu");
}

/// A closed record type rejects a field it does not name.
#[test]
pub fn test_typecheck_221_closed_record_extra_field() {
    run_typecheck_test("221_closed_record_extra_field.eu");
}

/// `T?` is null or `T`, and `T!` is a `T` that may fail.
#[test]
pub fn test_typecheck_222_nullable_and_fallible() {
    run_typecheck_test("222_nullable_and_fallible.eu");
}

/// Test 223: the prelude's operators check their operands
#[test]
pub fn test_typecheck_223_operator_operands() {
    run_typecheck_test("223_operator_operands.eu");
}

/// Test 224: correct uses of the prelude's operators do not warn
#[test]
pub fn test_typecheck_224_operators_no_warning() {
    run_typecheck_test("224_operators_no_warning.eu");
}

/// Test 225: mutually recursive aliases, and an inner alias of an outer's name
#[test]
pub fn test_typecheck_225_aliases_that_share_names() {
    run_typecheck_test("225_aliases_that_share_names.eu");
}

/// Test 226: a value of an unresolved `m a` type as an argument
#[test]
pub fn test_typecheck_226_abstract_constructor_argument() {
    run_typecheck_test("226_abstract_constructor_argument.eu");
}

/// Test 227: the bodies of functions without annotations are checked
#[test]
pub fn test_typecheck_227_unannotated_function_bodies() {
    run_typecheck_test("227_unannotated_function_bodies.eu");
}

/// Test 228: correct functions without annotations do not warn
#[test]
pub fn test_typecheck_228_unannotated_function_bodies_no_warning() {
    run_typecheck_test("228_unannotated_function_bodies_no_warning.eu");
}

/// Test 229: aliases mean what they do in the scope that declares them, and
/// four that refer to each other are checked promptly
#[test]
pub fn test_typecheck_229_alias_scopes() {
    run_typecheck_test("229_alias_scopes.eu");
}

/// Test 230: mistakes in the use of aliases that share a name
#[test]
pub fn test_typecheck_230_alias_scopes_mistakes() {
    run_typecheck_test("230_alias_scopes_mistakes.eu");
}

/// A key overridden by block merge, or repeated in another block, is not a
/// duplicate (eu-oaz72.201).
#[test]
pub fn test_typecheck_202_block_merge_override_no_warning() {
    run_typecheck_test("202_block_merge_override_no_warning.eu");
}

/// A duplicate key in an imported file is an error at its place there, for
/// `eu check` as for a run.
#[test]
pub fn test_duplicate_key_in_import() {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("lib.eu"), "q: 1\nq: 2\n").unwrap();
    std::fs::write(dir.path().join("in.eu"), "{ import: \"lib.eu\" }\na: q\n").unwrap();
    for args in [&["check", "in.eu"][..], &["in.eu"][..]] {
        let output = std::process::Command::new(eu_binary())
            .args(args)
            .current_dir(dir.path())
            .bounded_output();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{args:?}: {stderr}");
        assert_eq!(
            stderr.matches("duplicate key").count(),
            1,
            "{args:?}: {stderr}"
        );
        assert!(stderr.contains("lib.eu:2:1"), "{args:?}: {stderr}");
    }
}

/// Of two values for one key in imported data the last wins, however it is
/// read. EDN, TOML and XML forbid the repeat, so there it is an error.
#[test]
pub fn test_duplicate_keys_in_imported_data() {
    let dir = tempfile::tempdir().expect("tempdir");
    for (input, text, accepted) in [
        ("d=dup.yaml", "a: 1\nb: 2\na: 3\n", true),
        ("d=dup.json", "{\"a\": 1, \"b\": 2, \"a\": 3}", true),
        ("d=dup.jsonl", "{\"a\": 1, \"b\": 2, \"a\": 3}\n", true),
        ("d=dup.csv", "a,b,a\n1,2,3\n", true),
        ("d=dup.edn", "{:a 1 :b 2 :a 3}", false),
        ("d=dup.toml", "a = 1\nb = 2\na = 3\n", false),
        ("d=xml@dup.xml", "<r a='1' b='2' a='3'/>", false),
    ] {
        let name = input.rsplit(['=', '@']).next().unwrap();
        std::fs::write(dir.path().join(name), text).unwrap();
        // One value of `a` however it is read: looked up, listed or rendered.
        let of_row = "{ r: if(d list?, d head, d) }.\
                      [r.a str.of, r elements count, r render-as(:json) str.matches-of(\"3\") count]";
        let output = std::process::Command::new(eu_binary())
            .args([input, "-e", of_row, "-j"])
            .current_dir(dir.path())
            .bounded_output();
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.success(), accepted, "{input}: {stderr}");
        if accepted {
            let read: Vec<&str> = stdout.split_whitespace().collect();
            assert_eq!(read.concat(), "[\"3\",2,1]", "{input}: {stderr}");
        } else {
            assert!(
                stderr.to_lowercase().contains("duplicate"),
                "{input}: {stderr}"
            );
        }
    }
}

/// `do`'s prelude actions match its declared wrapper, so a `:do` block of
/// lifted state and random actions checks clean (eu-oaz72.183).
#[test]
pub fn test_typecheck_160_do_block_lifted_actions_no_warning() {
    run_typecheck_test("160_do_block_lifted_actions_no_warning.eu");
}

/// A list-destructuring parameter with a block element is not a block
/// parameter: the valid call checks clean (eu-oaz72.172).
#[test]
pub fn test_typecheck_136_list_block_param_no_warning() {
    run_typecheck_test("136_list_block_param_no_warning.eu");
}

/// Block-param detection through a nested let still warns on a non-block.
#[test]
pub fn test_typecheck_137_block_param_nested_projection_warns() {
    run_typecheck_test("137_block_param_nested_projection_warns.eu");
}

/// An annotated block-returning function called inside a block does not make
/// the enclosing parameter a block: the valid call checks clean (eu-oaz72.184).
#[test]
pub fn test_typecheck_138_block_fn_call_in_block_no_warning() {
    run_typecheck_test("138_block_fn_call_in_block_no_warning.eu");
}

/// A real block parameter projected through a sibling binding still warns on
/// a non-block (eu-oaz72.184).
#[test]
pub fn test_typecheck_139_block_fn_call_in_block_mismatch_warns() {
    run_typecheck_test("139_block_fn_call_in_block_mismatch_warns.eu");
}

/// `drop` with a literal count keeps a heterogeneous list's tuple shape, so
/// mapping, filtering and indexing the suffix checks clean (eu-oaz72.174).
#[test]
pub fn test_typecheck_140_tuple_drop_keeps_shape_no_warning() {
    run_typecheck_test("140_tuple_drop_keeps_shape_no_warning.eu");
}

/// A genuine non-list left in a dropped tuple suffix still warns
/// (eu-oaz72.174).
#[test]
pub fn test_typecheck_141_tuple_drop_suffix_mismatch_warns() {
    run_typecheck_test("141_tuple_drop_suffix_mismatch_warns.eu");
}

/// A precise tuple path that falls through on a non-tuple argument must not
/// synthesise that argument twice: each of the three warnings appears once
/// (eu-oaz72.174).
#[test]
pub fn test_typecheck_142_tuple_projection_fallthrough_warns_once() {
    let file = "142_tuple_projection_fallthrough_warns_once.eu";
    run_typecheck_test(file);
    let output = std::process::Command::new(eu_binary())
        .args(["check", &format!("tests/harness/typecheck/{file}")])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    let warnings = stderr
        .lines()
        .filter(|l| l.contains("expected [string], found [number]"))
        .count();
    assert_eq!(warnings, 3, "expected one warning per binding:\n{stderr}");
}

/// A projection guarded by `block?` on the same parameter is not a block use:
/// non-block arguments check clean under `then`, `if`, a negated guard, `and`
/// and `or` (eu-oaz72.194).
#[test]
pub fn test_typecheck_143_block_guard_param_no_warning() {
    run_typecheck_test("143_block_guard_param_no_warning.eu");
}

/// A projection on the unguarded side of a `block?` test still makes the
/// parameter a block (eu-oaz72.194).
#[test]
pub fn test_typecheck_144_block_guard_unguarded_use_warns() {
    run_typecheck_test("144_block_guard_unguarded_use_warns.eu");
}

/// A `block?` guard on one parameter does not excuse projecting another
/// (eu-oaz72.194).
#[test]
pub fn test_typecheck_145_block_guard_other_param_warns() {
    run_typecheck_test("145_block_guard_other_param_warns.eu");
}

/// A `block?` guard of the wrong polarity (`or(x block?, …)`,
/// `and(x block? not, …)`) protects nothing: both calls warn
/// (eu-oaz72.194).
#[test]
pub fn test_typecheck_146_block_guard_wrong_polarity_warns() {
    let file = "146_block_guard_wrong_polarity_warns.eu";
    run_typecheck_test(file);
    let output = std::process::Command::new(eu_binary())
        .args(["check", &format!("tests/harness/typecheck/{file}")])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    for name in ["h-or", "h-and-not"] {
        let pattern = format!("type mismatch calling '{name}'");
        assert!(
            stderr.contains(&pattern),
            "expected \"{pattern}\" in stderr:\n{stderr}"
        );
    }
}

/// `Dict(T)` is a deprecated alias for the block type `block(T)`
/// (eu-oaz72.129): an annotation using it warns, pointing to `block(T)`.
#[test]
pub fn test_typecheck_147_dict_block_type_deprecated_warns() {
    run_typecheck_test("147_dict_block_type_deprecated_warns.eu");
}

/// A `types:` alias spelled with `Dict(T)` warns too (eu-oaz72.129).
#[test]
pub fn test_typecheck_148_dict_alias_deprecated_warns() {
    run_typecheck_test("148_dict_alias_deprecated_warns.eu");
}

/// `block(T)` is homogeneous: a mismatched value is reported against
/// `block(number)` (eu-oaz72.129).
#[test]
pub fn test_typecheck_149_block_type_mismatch_warns() {
    run_typecheck_test("149_block_type_mismatch_warns.eu");
}

/// An s-string `type:` annotation using `Dict(T)` warns (eu-oaz72.129).
#[test]
pub fn test_typecheck_151_dict_sstring_deprecated_warns() {
    run_typecheck_test("151_dict_sstring_deprecated_warns.eu");
}

/// An s-string `types:` alias using `Dict(T)` warns (eu-oaz72.129).
#[test]
pub fn test_typecheck_152_dict_sstring_alias_deprecated_warns() {
    run_typecheck_test("152_dict_sstring_alias_deprecated_warns.eu");
}

/// `Dict(T)` as a record field's type warns (eu-oaz72.129).
#[test]
pub fn test_typecheck_153_dict_record_field_deprecated_warns() {
    run_typecheck_test("153_dict_record_field_deprecated_warns.eu");
}

/// Well-typed `block(T)` and bare `block` code checks clean, with no
/// deprecation warning (eu-oaz72.129).
#[test]
pub fn test_typecheck_150_block_type_no_warning() {
    run_typecheck_test("150_block_type_no_warning.eu");
}

/// Idiomatic uses of the eu-oaz72.26 helpers are strict-clean; `index-of`
/// must accept a mixed-type list.
#[test]
pub fn test_typecheck_135_aoc_helpers_strict_clean() {
    run_typecheck_test("135_aoc_helpers_strict_clean.eu");
}

/// The dict prelude signatures must not warn on valid dict code: the
/// dict harness test checks clean under `eu check --strict`
/// (eu-oaz72.21 round 2).
#[test]
pub fn test_250_dict_checks_clean_strict() {
    let output = std::process::Command::new(eu_binary())
        .args(["check", "--strict", "tests/harness/250_dict.eu"])
        .bounded_output();
    assert!(
        output.status.success(),
        "eu check --strict tests/harness/250_dict.eu warned:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
pub fn test_typecheck_117_dict_typed_value_mismatch_warns() {
    run_typecheck_test("117_dict_typed_value_mismatch_warns.eu");
}

// ── eu doc tests ──────────────────────────────────────────────────────────────

/// `eu doc` on a documented fixture produces Markdown with the expected content.
#[test]
pub fn test_doc_001_markdown_basic() {
    run_doc_test(
        "tests/harness/doc/001_documented.eu",
        &[],
        &[
            "# 001_documented",
            "## Combinators",
            "`identity(x)`",
            "Identity function",
            "`k(x, y)`",
            "Constant function",
            "## Data",
            "`version`",
            "A version string.",
        ],
    );
}

/// `eu doc` documents members of nested namespace blocks, but not scoping
/// helpers or plain data blocks.
#[test]
pub fn test_doc_nested_namespaces() {
    let output = std::process::Command::new(eu_binary())
        .args(["doc", "tests/harness/doc/003_nested_namespaces.eu"])
        .bounded_output();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(output.status.code(), Some(0), "{stdout}");
    for pattern in [
        "#### `deep(x)`",
        "Deep function doc.",
        // An undocumented sub-namespace keeps its documented members.
        "#### `loud(x)`",
        "Quiet member doc.",
        // Headings clamp at level six rather than dropping deeper members.
        "###### `l5`",
        "###### `l1.l2.l3.l4.l5.l6`",
        "###### `l1.l2.l3.l4.l5.l6.bottom(x)`\n\nBelow the last heading level.",
    ] {
        assert!(stdout.contains(pattern), "missing {pattern:?}:\n{stdout}");
    }
    for hidden in ["helper-hidden", "data-hidden", "private-hidden", "#######"] {
        assert!(!stdout.contains(hidden), "leaked {hidden:?}:\n{stdout}");
    }
}

/// `eu doc --check` counts namespace members at every depth it renders.
#[test]
pub fn test_doc_nested_namespaces_coverage() {
    let output = std::process::Command::new(eu_binary())
        .args([
            "doc",
            "--check",
            "tests/harness/doc/003_nested_namespaces.eu",
        ])
        .bounded_output();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(output.status.code(), Some(0), "{stdout}");
    assert!(
        stdout.contains("12/15 public bindings documented"),
        "unexpected coverage:\n{stdout}"
    );
    assert!(
        stdout.contains(
            "Undocumented:\n  - outer.cfg-undoc\n  - outer.cfg-private\n  - outer.quiet\n"
        ),
        "unexpected undocumented list:\n{stdout}"
    );
}

/// `eu doc` extracts type annotations and renders them in a code block.
#[test]
pub fn test_doc_002_type_annotations() {
    run_doc_test(
        "tests/harness/doc/001_documented.eu",
        &[],
        &["type: a → a", "type: string"],
    );
}

/// `eu doc` suppresses `:internal` bindings from the output.
#[test]
pub fn test_doc_003_internal_suppressed() {
    let output = std::process::Command::new(eu_binary())
        .args(["doc", "tests/harness/doc/001_documented.eu"])
        .bounded_output();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(output.status.code(), Some(0), "eu doc should succeed");
    assert!(
        stdout.contains("identity(x)"),
        "eu doc should print the documented bindings, got:\n{stdout}"
    );
    assert!(
        !stdout.contains("_internal-helper"),
        "eu doc should suppress :internal binding, but stdout contains _internal-helper:\n{stdout}"
    );
}

/// `eu doc --format json` produces valid JSON with a `$schema` key.
#[test]
pub fn test_doc_004_json_format() {
    run_doc_test(
        "tests/harness/doc/001_documented.eu",
        &["--format", "json"],
        &["\"$schema\":", "\"title\":"],
    );
}

/// `eu doc --check` produces a coverage report.
#[test]
pub fn test_doc_005_coverage_check() {
    run_doc_test(
        "tests/harness/doc/001_documented.eu",
        &["--check"],
        &["Documentation coverage", "documented"],
    );
}

/// Run `eu doc` and return its exit code, standard output and standard error.
fn run_doc(args: &[&str]) -> (Option<i32>, String, String) {
    let output = std::process::Command::new(eu_binary())
        .arg("doc")
        .args(args)
        .bounded_output();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    )
}

/// `:suppress` declarations and operators are documented and counted, and
/// only `:internal` hides one; braces in a doc string are kept.
#[test]
pub fn test_doc_008_suppressed_and_operators() {
    let fixture = "tests/harness/doc/004_suppressed.eu";
    let (code, stdout, stderr) = run_doc(&[fixture]);
    assert_eq!(code, Some(0), "{stdout}{stderr}");
    for pattern in [
        "### `quiet(x)`",
        "### `x <+> y`",
        "### `¿ x`",
        "Takes a block such as {stdin: s}.",
    ] {
        assert!(stdout.contains(pattern), "missing {pattern:?}:\n{stdout}");
    }
    assert!(!stdout.contains("hidden"), "leaked:\n{stdout}");

    let (code, stdout, stderr) = run_doc(&["--check", fixture]);
    assert_eq!(code, Some(0), "{stdout}{stderr}");
    assert!(
        stdout.contains("3/4 public bindings documented (75%)")
            && stdout.contains("Undocumented:\n  - ¿\n"),
        "unexpected coverage:\n{stdout}"
    );
}

/// `eu doc --check` fails when a doc string's signature is not the
/// definition's, and names each one.
#[test]
pub fn test_doc_009_signature_mismatch_fails_check() {
    let fixture = "tests/harness/doc/005_signature_mismatch.eu";
    let (code, stdout, stderr) = run_doc(&["--check", fixture]);
    assert_eq!(code, Some(1), "{stdout}{stderr}");
    for pattern in [
        "- renamed: the doc string says `renamed(a)`, but it is defined as `renamed(b)`",
        "- short: the doc string says `short(a)`, but it is defined as `short(a, b)`",
        "- moved: the doc string says `old-name(x)`, but its name is `moved`",
        "- <+>: the doc string says `a <+> b`, but it is defined as `x <+> y`",
        "- typed: the doc string says `typed(a, b)`, but its type has 1 argument",
    ] {
        assert!(stdout.contains(pattern), "missing {pattern:?}:\n{stdout}");
    }
    assert!(!stdout.contains("- right"), "false report:\n{stdout}");

    // Without `--check` it is only documented
    assert_eq!(run_doc(&[fixture]).0, Some(0));
}

/// A file that does not parse is an error, not a shorter document.
#[test]
pub fn test_doc_010_parse_error_fails() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("lost.eu");
    std::fs::write(&path, "first: 1\n\nsecond: { a: (1 + }\n\nthird: 3\n").unwrap();
    let file = path.to_str().unwrap();
    for args in [&[file][..], &["--check", file], &["--format", "json", file]] {
        let (code, stdout, stderr) = run_doc(args);
        assert_eq!(code, Some(1), "{args:?}: {stdout}{stderr}");
        assert_eq!(stdout, "", "{args:?} documented part of the file");
        assert!(stderr.contains("lost.eu"), "{args:?}: {stderr}");
    }
}

/// Every public name in the prelude has a doc string, each signature is that
/// of its definition, and every section is on a page.
#[test]
pub fn test_doc_011_prelude_check() {
    let (code, stdout, stderr) = run_doc(&["--prelude", "--check"]);
    assert_eq!(code, Some(0), "{stdout}{stderr}");
    assert!(stdout.contains("(100%)"), "{stdout}");
}

/// The pages in `docs/reference/prelude/` are those that `eu doc` generates.
/// To update them: `eu doc --prelude --output-dir docs/reference/prelude`.
#[test]
pub fn test_doc_012_prelude_pages_are_up_to_date() {
    let dir = "docs/reference/prelude";
    let (code, stdout, stderr) = run_doc(&["--check", "--output-dir", dir]);
    assert_eq!(
        code,
        Some(0),
        "run `eu doc --prelude --output-dir {dir}`:\n{stdout}{stderr}"
    );
    // It checks the doc strings as well
    assert!(stdout.contains("(100%)"), "{stdout}");
    let operators = std::fs::read_to_string(format!("{dir}/operators.md")).unwrap();
    for row in ["| 95 |", "`x f`", "`:lookup`, `:call` | `b.k`", "`c => r`"] {
        assert!(operators.contains(row), "missing {row:?}:\n{operators}");
    }
}

/// `--check --output-dir` reports pages that differ, are missing or are not
/// generated, and changes none of them.
#[test]
pub fn test_doc_013_stale_pages_fail_check() {
    let dir = tempfile::tempdir().unwrap();
    let out = dir.path().to_str().unwrap();
    assert_eq!(run_doc(&["--prelude", "--output-dir", out]).0, Some(0));
    assert_eq!(run_doc(&["--check", "--output-dir", out]).0, Some(0));
    std::fs::write(dir.path().join("lists.md"), "edited").unwrap();
    std::fs::remove_file(dir.path().join("sets.md")).unwrap();
    std::fs::write(dir.path().join("extra.md"), "").unwrap();
    let (code, _, stderr) = run_doc(&["--check", "--output-dir", out]);
    assert_eq!(code, Some(1), "{stderr}");
    for page in ["lists.md", "sets.md", "extra.md"] {
        assert!(stderr.contains(page), "{page} not reported:\n{stderr}");
    }
    assert!(!stderr.contains("dicts.md"), "{stderr}");
    assert_eq!(
        std::fs::read_to_string(dir.path().join("lists.md")).unwrap(),
        "edited"
    );
}

/// A checkout with Windows line endings is up to date, supplements too.
#[test]
pub fn test_doc_014_prelude_pages_with_crlf() {
    fn copy(from: &std::path::Path, to: &std::path::Path) {
        std::fs::create_dir_all(to).unwrap();
        for file in std::fs::read_dir(from).unwrap().flatten() {
            let target = to.join(file.file_name());
            if file.path().is_dir() {
                copy(&file.path(), &target);
            } else {
                let text = std::fs::read_to_string(file.path()).unwrap();
                let text = text.replace("\r\n", "\n").replace('\n', "\r\n");
                std::fs::write(target, text).unwrap();
            }
        }
    }
    let dir = tempfile::tempdir().unwrap();
    copy("docs/reference/prelude".as_ref(), dir.path());
    let out = dir.path().to_str().unwrap();
    let (code, stdout, stderr) = run_doc(&["--check", "--output-dir", out]);
    assert_eq!(code, Some(0), "{stdout}{stderr}");

    // A supplement that no page takes in is reported
    std::fs::write(dir.path().join("supplements/lists/renamed.md"), "Lost").unwrap();
    let (code, _, stderr) = run_doc(&["--check", "--output-dir", out]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(stderr.contains("lists/renamed.md"), "{stderr}");
}

/// A program cannot use the prelude's `:internal` helpers, whether the
/// prelude is the compiled one or is loaded from source; the prelude's own
/// functions still can.
#[test]
pub fn test_prelude_internals_are_hidden_in_both_prelude_modes() {
    let run = |mode: &[&str], expr: &str| {
        let output = std::process::Command::new(eu_binary())
            .args(mode)
            .args(["-e", expr])
            .stdin(std::process::Stdio::null())
            .bounded_output();
        (
            output.status.code(),
            String::from_utf8_lossy(&output.stdout).into_owned(),
            String::from_utf8_lossy(&output.stderr).into_owned(),
        )
    };
    for mode in [&[][..], &["--source-prelude"]] {
        for (expr, name) in [
            ("__take(1, [1, 2])", "__take"),
            ("{ x: [4, 6] map(__gcd(2)) }", "__gcd"),
        ] {
            let (code, stdout, stderr) = run(mode, expr);
            assert_eq!(code, Some(1), "{mode:?} {expr}: {stdout}{stderr}");
            assert!(
                stderr.contains(&format!("unresolved variable '{name}'"))
                    && stderr.contains("export: :internal"),
                "{mode:?} {expr}: {stderr}"
            );
        }
        // One's own declaration of the name is not affected
        for expr in ["[1, 2] take(1) count", "{ __take: 1 }.(__take)"] {
            let (code, stdout, stderr) = run(mode, expr);
            assert_eq!(code, Some(0), "{mode:?} {expr}: {stderr}");
            assert!(stdout.contains('1'), "{mode:?} {expr}: {stdout}");
        }
    }
}

/// `eu doc` renders all items from a `see-also: [...]` list.
#[test]
pub fn test_doc_007_see_also() {
    run_doc_test(
        "tests/harness/doc/002_see_also.eu",
        &[],
        &["**See also:** `k`, `identity`"],
    );
}

/// `eu doc --prelude` runs without error and produces the prelude reference.
#[test]
pub fn test_doc_006_prelude() {
    let output = std::process::Command::new(eu_binary())
        .args(["doc", "--prelude"])
        .bounded_output();
    let exit_code = output.status.code().unwrap_or(-1);
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert_eq!(
        exit_code, 0,
        "eu doc --prelude exited with {exit_code}\nstdout: {stdout}"
    );
    assert!(
        stdout.contains("# Prelude Reference"),
        "eu doc --prelude should produce '# Prelude Reference'\nstdout: {stdout}"
    );
}

// ── Phase 2: type checking default-on ────────────────────────────────────────

/// Type checker runs unconditionally — no flag needed to see warnings.
#[test]
pub fn test_type_warnings_run_unconditionally() {
    // 001_arg_mismatch.eu calls `double("hello")` where double: number -> number.
    // Without any flag, the type checker must run and emit a warning.
    let output = std::process::Command::new(eu_binary())
        .arg("tests/harness/typecheck/001_arg_mismatch.eu")
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("type mismatch"),
        "eu should emit type warnings unconditionally, but stderr was:\n{stderr}"
    );
    // The mismatch is also a mistake at run time, reported as such.
    assert_eq!(output.status.code(), Some(1), "stderr was:\n{stderr}");
    assert!(
        stderr.contains("EU-EVAL-TYPE"),
        "the run should end in the type error, but stderr was:\n{stderr}"
    );
}

/// `--suppress-type-warnings` silences type warnings (checker still runs, no stderr output).
///
/// Uses `104_suppress_type_warnings_ok.eu` which has an annotation mismatch but a
/// runtime behaviour that succeeds (identity function called with a string), so the
/// exit code is 0 both with and without suppression.
#[test]
pub fn test_suppress_type_warnings_silences_output() {
    // Without suppression: warning appears in stderr.
    let without = std::process::Command::new(eu_binary())
        .arg("tests/harness/typecheck/104_suppress_type_warnings_ok.eu")
        .bounded_output();
    let stderr_without = String::from_utf8_lossy(&without.stderr);
    assert!(
        stderr_without.contains("type mismatch"),
        "without --suppress-type-warnings, warning should appear:\n{stderr_without}"
    );

    // With suppression: no warning in stderr, exit still 0.
    let with = std::process::Command::new(eu_binary())
        .args([
            "--suppress-type-warnings",
            "tests/harness/typecheck/104_suppress_type_warnings_ok.eu",
        ])
        .bounded_output();
    let exit_code = with.status.code().unwrap_or(-1);
    let stderr_with = String::from_utf8_lossy(&with.stderr);
    assert_eq!(
        exit_code, 0,
        "--suppress-type-warnings should not affect exit code:\n{stderr_with}"
    );
    assert!(
        !stderr_with.contains("type mismatch"),
        "--suppress-type-warnings should silence type warnings, but stderr was:\n{stderr_with}"
    );
}

/// `--type-check` is a silent no-op — behaviour is identical to omitting it.
#[test]
pub fn test_type_check_flag_is_noop() {
    let without = std::process::Command::new(eu_binary())
        .arg("tests/harness/typecheck/001_arg_mismatch.eu")
        .bounded_output();
    let with = std::process::Command::new(eu_binary())
        .args([
            "--type-check",
            "tests/harness/typecheck/001_arg_mismatch.eu",
        ])
        .bounded_output();
    assert_eq!(
        without.status.code(),
        with.status.code(),
        "--type-check flag should not change exit code"
    );
    // Both should emit the same type warning.
    let stderr_with = String::from_utf8_lossy(&with.stderr);
    assert!(
        stderr_with.contains("type mismatch"),
        "--type-check should not suppress warnings:\n{stderr_with}"
    );
}

/// `--strict` causes the run to abort with exit 1 when there are type warnings.
#[test]
pub fn test_strict_aborts_on_type_warnings() {
    let output = std::process::Command::new(eu_binary())
        .args(["--strict", "tests/harness/typecheck/001_arg_mismatch.eu"])
        .bounded_output();
    let exit_code = output.status.code().unwrap_or(-1);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        exit_code, 1,
        "eu --strict should exit 1 when there are type warnings:\n{stderr}"
    );
    assert!(
        stderr.contains("type mismatch"),
        "eu --strict should still print type warnings:\n{stderr}"
    );
}

/// The eval path (`eu <file>`, no subcommand) must produce the same type
/// warning as `eu check --strict` for a record-membership constraint that
/// needs the prelude's actual *definitions* (not just declared type
/// schemes) to check — `lookup(:naem, person)` against a closed record type
/// (eu-rb5n). This is the regression the blob-core merged check
/// (`run_type_checker_from_blob_core`) exists to fix: seeding the checker
/// with only the blob's prelude type *summary* cannot see that `lookup`'s
/// body indexes into the record, so it silently missed this warning.
#[test]
pub fn test_eval_path_warns_on_record_key_typo() {
    let output = std::process::Command::new(eu_binary())
        .arg("tests/harness/typecheck/065_lookup_key_typo_warns.eu")
        .bounded_output();
    let exit_code = output.status.code().unwrap_or(-1);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        exit_code, 1,
        "eval path should exit 1 (execution error after the warning):\n{stderr}"
    );
    assert!(
        stderr.contains("unknown record key :naem"),
        "eval path should warn on the record key typo, matching `eu check`:\n{stderr}"
    );
}

/// The blob-core merged check (default config) and the source-prelude merged
/// check (`EU_SOURCE_PRELUDE=1`) must produce byte-identical output for the
/// same file (eu-rb5n condition 2/4: the blob path is only a startup
/// optimisation, never a different answer). Covers a representative spread:
/// a warning case, a suppressed case, and a case needing the deeper
/// prefix-list inference.
///
/// # Two ways this used to be vacuous (eu-1tkk.7.43)
///
/// It compared `eu check --strict` invocations. `eu check` returns from
/// `bin/eu.rs` at the `opt.check()` branch, *before* the
/// `maybe_load_prelude_blob` call further down — it goes through
/// `run_type_checker`, which always loads prelude source. So
/// `EU_SOURCE_PRELUDE=1` made no difference to it, and the test compared the
/// source prelude with itself no matter what CI did. The eval path
/// (`eu --strict <file>`, as `test_eval_path_warns_on_record_key_typo` uses)
/// is the one `run_type_checker_from_blob_core` is reached from, so that is
/// what this drives now.
///
/// It was also ungated, and so ran in the blob-less "Test Suite" job where
/// there is no blob to differ from — the same hazard the tick-parity tripwire
/// records for itself. `cfg(prelude_blob_ok)` plus the blob-mode sweep in
/// `scripts/blob-mode-tests.sh` puts it in a configuration where the two sides
/// are genuinely different pipelines.
#[cfg(prelude_blob_ok)]
#[test]
pub fn test_config_matrix_blob_vs_source_prelude_byte_equal() {
    let files = [
        "tests/harness/typecheck/065_lookup_key_typo_warns.eu",
        "tests/harness/typecheck/104_suppress_type_warnings_ok.eu",
        "tests/harness/typecheck/111_prefix_list_out_of_prefix_partial.eu",
    ];
    for file in files {
        let blob = std::process::Command::new(eu_binary())
            .args(["--strict", file])
            .bounded_output();
        let source = std::process::Command::new(eu_binary())
            .env("EU_SOURCE_PRELUDE", "1")
            .args(["--strict", file])
            .bounded_output();

        // Precondition: each fixture must actually produce a diagnostic,
        // otherwise byte-equality of two empty streams proves nothing.
        let blob_err = String::from_utf8_lossy(&blob.stderr);
        assert!(
            blob_err.contains(file),
            "fixture {file} should produce a located diagnostic under the blob:\n{blob_err}"
        );
        assert_eq!(
            blob.status.code(),
            source.status.code(),
            "exit code differs between blob-core and source-prelude checks for {file}"
        );
        assert_eq!(
            blob_err,
            String::from_utf8_lossy(&source.stderr),
            "stderr differs between blob-core and source-prelude checks for {file}"
        );
    }
}

/// Blob-core vs source-prelude equivalence on the *eval* path, for a file
/// big enough to reach the `Smid` range the blob's baked cores occupy
/// (eu-r4647).
///
/// Two things distinguish this from the matrix above.
///
/// First, it drives the eval path (`eu --strict <file>`, as
/// `test_eval_path_warns_on_record_key_typo` does), not `eu check`.
/// `run_type_checker_from_blob_core` — the function that injects the
/// blob's baked cores — is reached only from `bin/eu.rs`; `eu check` goes
/// through `run_type_checker`, which always loads prelude source, so
/// `EU_SOURCE_PRELUDE` makes no difference to it either way.
///
/// Second, it is large. `cargo xtask prelude-compile` bakes `Smid`s
/// minted by its own `SourceMap` into `PreludeBlob::desugared_unit_cores`
/// (high-water mark 7357 on the checked-in prelude), and
/// `run_type_checker_from_blob_core` injects them into a fresh runtime
/// `SourceMap`. Only once the user's own file mints past that mark do the
/// two spaces overlap — at which point, before the fix, a foreign index
/// resolved against a real user declaration. A short fixture cannot see
/// that, whatever else it checks.
///
/// `SourceMap::reserve_foreign_range` closes the aliasing by shifting
/// everything this process mints above the foreign range. This test is
/// the guard on the other side of that shift: with the real blob and a
/// genuinely large file, the rendered diagnostic must stay byte-identical
/// to the source-prelude path, which it will not be if the offsetting is
/// wrong.
///
/// Gated on `prelude_blob_ok` because it is only meaningful with a blob
/// present — without one both invocations take the source path and the
/// comparison is a tautology. Note that restoring a `lib/prelude.blob`
/// with an older mtime will not retrigger `build.rs`, leaving this
/// compiled out while looking green; `touch build.rs` forces it.
#[cfg(prelude_blob_ok)]
#[test]
pub fn test_blob_core_vs_source_prelude_byte_equal_on_a_large_file() {
    use std::io::Write as _;

    // Comfortably past the 7357 `Smid`s the checked-in prelude bakes, so
    // the user file's own indices span the whole foreign range.
    const FILLER_DECLS: usize = 9000;

    let dir = tempfile::tempdir().expect("tempdir");
    let path = dir.path().join("large.eu");
    let mut f = std::fs::File::create(&path).expect("create fixture");
    for i in 0..FILLER_DECLS {
        writeln!(f, "filler{i}: {i}").expect("write fixture");
    }
    // A genuine, user-sited mismatch at the very end of the file, so its
    // label sits at a byte offset only a large file can produce.
    writeln!(f, "` {{ type: \"number -> number\" }}").expect("write fixture");
    writeln!(f, "double(x): x * 2").expect("write fixture");
    writeln!(f, "result: double(\"hello\")").expect("write fixture");
    drop(f);
    let path = path.to_str().expect("utf8 path");

    let blob = std::process::Command::new(eu_binary())
        .args(["--strict", path])
        .bounded_output();
    let source = std::process::Command::new(eu_binary())
        .env("EU_SOURCE_PRELUDE", "1")
        .args(["--strict", path])
        .bounded_output();

    let blob_err = String::from_utf8_lossy(&blob.stderr);
    let source_err = String::from_utf8_lossy(&source.stderr);

    // Precondition: the fixture must actually produce a located
    // diagnostic, otherwise byte-equality proves nothing.
    assert!(
        blob_err.contains("type mismatch") && blob_err.contains("large.eu"),
        "fixture should produce a located type mismatch under the blob:\n{blob_err}"
    );
    assert_eq!(
        blob.status.code(),
        source.status.code(),
        "exit code differs between blob-core and source-prelude eval-path checks"
    );
    assert_eq!(
        blob_err, source_err,
        "stderr differs between blob-core and source-prelude eval-path checks on a large file"
    );
}

/// eu-oaz72.51: under `EU_GC_POISON` at a small heap limit, list churn
/// must collect many times without any GC hole diagnostic. The former
/// hole check treated every stale (dead) header in a reclaimed hole as
/// a live object and printed hundreds of thousands of false
/// `GC HOLE WARNING` lines; the check now verifies that each poisoned
/// hole is untouched, so any `GC HOLE` output is a genuine defect.
#[test]
fn gc_poison_small_heap_churn_reports_no_hole() {
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.env("EU_GC_POISON", "1").args([
        "--heap-limit-mib",
        "2",
        "-S",
        "tests/fixtures/gc_hole_churn.eu",
        "-e",
        "result",
    ]);
    let out = run_with_deadline(cmd, std::time::Duration::from_secs(300))
        .expect("eu did not finish within the deadline");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "eu failed: {}",
        stderr.chars().take(4000).collect::<String>()
    );
    assert!(
        stdout.lines().any(|l| l.trim() == "18393300"),
        "wrong result: {stdout}"
    );
    // Precondition: the run must actually collect, or it proves nothing.
    let collections: usize = stderr
        .lines()
        .find(|l| l.trim_start().starts_with("Collections"))
        .and_then(|l| l.split(':').nth(1))
        .map(|n| n.trim().replace(',', ""))
        .and_then(|n| n.parse().ok())
        .expect("no Collections line in -S statistics");
    assert!(
        collections >= 100,
        "expected many collections, got {collections}"
    );
    let holes = stderr.lines().filter(|l| l.contains("GC HOLE")).count();
    assert_eq!(
        holes,
        0,
        "GC hole diagnostics under EU_GC_POISON, first: {}",
        stderr.lines().find(|l| l.contains("GC HOLE")).unwrap_or("")
    );
}

/// A target that carries checks but is not run by the tester (not named
/// `test-…`, no `verify`) must fail the file, so its checks cannot be
/// silently skipped.
#[test]
pub fn test_tester_fails_unrun_checked_target() {
    let exit_code = tester::test(&opts("testdata/unrun_checked_target.eu")).unwrap();
    assert_eq!(exit_code, 1);
}

/// A target with nothing in it checks nothing, so it must not pass
/// (eu-xind0.1).
#[test]
pub fn test_tester_fails_target_without_checks() {
    let exit_code = tester::test(&opts("testdata/target_without_checks.eu")).unwrap();
    assert_eq!(exit_code, 1);
}

/// A `verify` function that does not look at `exit` cannot pass a target
/// that stopped with an error (eu-xind0.1).
#[test]
pub fn test_tester_fails_verified_target_that_crashed() {
    let exit_code = tester::test(&opts("testdata/verified_target_crashes.eu")).unwrap();
    assert_eq!(exit_code, 1);
}

/// One that does can, on its own or with others that do not: a test may
/// expect an error, or accept one. It is not run on evidence that no run
/// gave, which it may not be able to read.
#[test]
pub fn test_tester_passes_target_that_expects_an_error() {
    let exit_code = tester::test(&opts("testdata/verified_target_expects_error.eu")).unwrap();
    assert_eq!(exit_code, 0);
}

/// A checked target nested inside a target that runs is still reported:
/// its failing `RESULT` does not decide the outer verdict, so it would
/// otherwise pass silently (eu-oaz72.69).
#[test]
pub fn test_tester_reports_nested_checked_target() {
    let exit_code = tester::test(&opts("testdata/nested_checked_target.eu")).unwrap();
    assert_eq!(exit_code, 1);
}

/// A `num` that fails inside a user function carets that `num` call,
/// not the caller (eu-oaz72.118).
#[test]
pub fn test_error_377_num_call_site() {
    run_error_test(&error_opts("377_num_call_site.eu"));
}

/// The divides operator `∣` inherits `%`'s zero-divisor error.
#[test]
pub fn test_error_273_divides_zero_divisor() {
    run_error_test(&error_opts("273_divides_zero_divisor.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_vec_nth_negative() {
    run_error_test(&error_opts("277_vec_nth_negative.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_vec_nth_non_integer() {
    run_error_test(&error_opts("277_vec_nth_non_integer.eu"));
}

/// A large whole float in an intrinsic error prints exactly (eu-oaz72.155).
#[test]
pub fn test_error_307_vec_index_large_negative() {
    run_error_test(&error_opts("307_vec_index_large_negative.eu"));
}

/// A large whole float in an intrinsic error prints exactly (eu-oaz72.155).
#[test]
pub fn test_error_307_vec_index_large_out_of_range() {
    run_error_test(&error_opts("307_vec_index_large_out_of_range.eu"));
}

/// A large whole float in an intrinsic error prints exactly (eu-oaz72.155).
#[test]
pub fn test_error_307_code_point_large_negative() {
    run_error_test(&error_opts("307_code_point_large_negative.eu"));
}

/// A large whole float in an intrinsic error prints exactly (eu-oaz72.155).
#[test]
pub fn test_error_307_code_point_large_above_max() {
    run_error_test(&error_opts("307_code_point_large_above_max.eu"));
}

/// Large floats in index/code-point errors print exactly, huge ones capped (eu-oaz72.156).
#[test]
pub fn test_error_308_array_negative_large() {
    run_error_test(&error_opts("308_array_negative_large.eu"));
}

/// Large floats in index/code-point errors print exactly, huge ones capped (eu-oaz72.156).
#[test]
pub fn test_error_308_array_negative_huge() {
    run_error_test(&error_opts("308_array_negative_huge.eu"));
}

/// Large floats in index/code-point errors print exactly, huge ones capped (eu-oaz72.156).
#[test]
pub fn test_error_308_vec_index_huge() {
    run_error_test(&error_opts("308_vec_index_huge.eu"));
}

/// Large floats in index/code-point errors print exactly, huge ones capped (eu-oaz72.156).
#[test]
pub fn test_error_308_code_point_huge() {
    run_error_test(&error_opts("308_code_point_huge.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_vec_nth_out_of_range() {
    run_error_test(&error_opts("277_vec_nth_out_of_range.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_vec_slice_negative() {
    run_error_test(&error_opts("277_vec_slice_negative.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_vec_slice_non_integer() {
    run_error_test(&error_opts("277_vec_slice_non_integer.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_array_get_non_integer() {
    run_error_test(&error_opts("277_array_get_non_integer.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_array_slice_negative() {
    run_error_test(&error_opts("277_array_slice_negative.eu"));
}

/// Vec and array indices are neither clamped nor truncated (eu-oaz72.88).
#[test]
pub fn test_error_277_array_slice_non_integer() {
    run_error_test(&error_opts("277_array_slice_non_integer.eu"));
}

/// `arr.neighbours` offsets are not truncated (eu-oaz72.97).
#[test]
pub fn test_error_362_array_neighbours_non_integer_offset() {
    run_error_test(&error_opts("362_array_neighbours_non_integer_offset.eu"));
}

/// A negative array coordinate error names the function (eu-oaz72.97).
#[test]
pub fn test_error_363_array_get_negative() {
    run_error_test(&error_opts("363_array_get_negative.eu"));
}

/// An empty shape with too many sub-arrays is rejected at construction
/// rather than rendering endlessly (eu-oaz72.99).
#[test]
pub fn test_error_364_array_empty_shape_too_large() {
    run_error_test(&error_opts("364_array_empty_shape_too_large.eu"));
}

/// An intrinsic passed point-free is blamed at its use site when it fails
/// later (eu-oaz72.119).
#[test]
pub fn test_error_365_point_free_intrinsic_location() {
    run_error_test(&error_opts("365_point_free_intrinsic_location.eu"));
}

/// A case with no fallback that receives a number blames the case, not the
/// code that last computed a value (eu-oaz72.122).
#[test]
pub fn test_error_366_case_native_stale_annotation() {
    run_error_test(&error_opts("366_case_native_stale_annotation.eu"));
}

/// A string intrinsic handed an under-applied call blames the call
/// (eu-oaz72.151).
#[test]
pub fn test_error_367_function_operand_string_intrinsic() {
    run_error_test(&error_opts("367_function_operand_string_intrinsic.eu"));
}

/// A comparison handed an under-applied call blames the call
/// (eu-oaz72.151).
#[test]
pub fn test_error_368_function_operand_comparison() {
    run_error_test(&error_opts("368_function_operand_comparison.eu"));
}

/// Type data is not accepted as a set element (eu-oaz72.144).
#[test]
pub fn test_error_369_type_data_set_element() {
    run_error_test(&error_opts("369_type_data_set_element.eu"));
}

/// The lone-anaphor note replaces the remaining-arguments hint, and quotes
/// a multi-line call on one line, keeping a string's spaces (eu-oaz72.141).
#[test]
pub fn test_error_370_lone_anaphor_no_arity_hint() {
    run_error_test(&error_opts("370_lone_anaphor_no_arity_hint.eu"));
}

/// A lone anaphor passed on to another function is labelled at its call in
/// both prelude modes (eu-oaz72.141).
#[test]
pub fn test_error_371_lone_anaphor_passed_on() {
    run_error_test(&error_opts("371_lone_anaphor_passed_on.eu"));
}

/// A lone anaphor in a call inside a `map` argument gets its note
/// (eu-oaz72.141).
#[test]
pub fn test_error_372_lone_anaphor_in_map() {
    run_error_test(&error_opts("372_lone_anaphor_in_map.eu"));
}

/// A lone anaphor in one argument of a two-argument call, reaching a
/// primitive comparison, is a type error with the lone-anaphor note, not an
/// internal environment-index error (eu-sylbt).
#[test]
pub fn test_error_384_lone_anaphor_primitive_operand() {
    run_error_test(&error_opts("384_lone_anaphor_primitive_operand.eu"));
}

/// `identity` handed to a primitive comparison is a type error, not an
/// internal environment-index error (eu-sylbt).
#[test]
pub fn test_error_385_identity_primitive_operand() {
    run_error_test(&error_opts("385_identity_primitive_operand.eu"));
}

/// A function whose body is a bare reference to an enclosing binding,
/// handed to a primitive operation, is a type error rather than a crash
/// (eu-sylbt).
#[test]
pub fn test_error_386_constant_function_primitive_operand() {
    run_error_test(&error_opts("386_constant_function_primitive_operand.eu"));
}

/// The block-local form of 386: a function whose body is a bare reference to
/// a sibling binding is a type error rather than a crash (eu-sylbt).
#[test]
pub fn test_error_387_constant_function_operand_in_block() {
    run_error_test(&error_opts("387_constant_function_operand_in_block.eu"));
}

/// A function given to `io.fail` as its message is reported rather than
/// followed into a crash (eu-sylbt: `scalar_string_inner` guard).
#[test]
pub fn test_error_388_io_fail_function_message() {
    run_error_test(&io_error_opts("388_io_fail_function_message.eu"));
}

/// A function given to `io.shell` as its spec is reported rather than
/// followed into a crash (eu-sylbt: `scalar_string_inner` guard).
#[test]
pub fn test_error_389_io_shell_function_spec() {
    run_error_test(&io_error_opts("389_io_shell_function_spec.eu"));
}

/// A function as an `io.exec` command element is reported rather than
/// followed into a crash (eu-sylbt: `scalar_string_inner` guard).
#[test]
pub fn test_error_390_io_exec_function_arg() {
    run_error_test(&io_error_opts("390_io_exec_function_arg.eu"));
}

/// `dbg` on a boxed number whose payload is still a thunk (`set.size`)
/// prints the value, not `<number>` (eu-skjmb).
#[test]
pub fn test_error_404_dbg_lazy_number() {
    run_error_test(&error_opts("404_dbg_lazy_number.eu"));
}

/// `▶` traces the operand beside it, not the operator expression that
/// follows: it binds more tightly than all but lookups and calls
/// (eu-xind0.32).
#[test]
pub fn test_error_670_dbg_binds_tightly() {
    run_error_test(&error_opts("670_dbg_binds_tightly.eu"));
}

/// `▶` on an interpolated string (a boxed string with a lazy payload)
/// prints the value, not `<string>` (eu-skjmb).
#[test]
pub fn test_error_405_dbg_lazy_string() {
    run_error_test(&error_opts("405_dbg_lazy_string.eu"));
}

/// A lone anaphor passed as a dict key gets the lone-anaphor note
/// (eu-fnhjw).
#[test]
pub fn test_error_395_lone_anaphor_dict_key() {
    run_error_test(&error_opts("395_lone_anaphor_dict_key.eu"));
}

/// A function rejected as a dict key that came from another argument is
/// not blamed on a lone anaphor in the call (eu-fnhjw).
#[test]
pub fn test_error_396_lone_anaphor_other_dict_key() {
    run_error_test(&error_opts("396_lone_anaphor_other_dict_key.eu"));
}

/// A named function rejected as a dict key is not blamed on a lone anaphor
/// in another argument (eu-fnhjw).
#[test]
pub fn test_error_418_lone_anaphor_named_function_dict_key() {
    run_error_test(&error_opts("418_lone_anaphor_named_function_dict_key.eu"));
}

/// A lone anaphor given as a set element gets the lone-anaphor note
/// (eu-sskt1).
#[test]
pub fn test_error_470_lone_anaphor_set_element() {
    run_error_test(&error_opts("470_lone_anaphor_set_element.eu"));
}

/// A named function rejected as a set element is not blamed on a lone
/// anaphor in another argument (eu-sskt1).
#[test]
pub fn test_error_471_lone_anaphor_other_set_element() {
    run_error_test(&error_opts("471_lone_anaphor_other_set_element.eu"));
}

/// A lone anaphor as the key of `dict.contains?`, an intrinsic alias, gets
/// the lone-anaphor note (eu-h6bpz).
#[test]
pub fn test_error_472_lone_anaphor_dict_contains_key() {
    run_error_test(&error_opts("472_lone_anaphor_dict_contains_key.eu"));
}

/// A prelude function rejected as a dict key is not blamed on a lone
/// anaphor in another argument (eu-fnhjw).
#[test]
pub fn test_error_419_lone_anaphor_prelude_function_dict_key() {
    run_error_test(&error_opts("419_lone_anaphor_prelude_function_dict_key.eu"));
}

/// An anaphoric section rejected as a dict key is not blamed on a lone
/// anaphor in another argument (eu-fnhjw).
#[test]
pub fn test_error_420_lone_anaphor_anaphoric_section_dict_key() {
    run_error_test(&error_opts(
        "420_lone_anaphor_anaphoric_section_dict_key.eu",
    ));
}

/// An operator section rejected as a dict key is not blamed on a lone
/// anaphor in another argument (eu-fnhjw).
#[test]
pub fn test_error_421_lone_anaphor_operator_section_dict_key() {
    run_error_test(&error_opts("421_lone_anaphor_operator_section_dict_key.eu"));
}

/// With a lone anaphor in two arguments, the note names only the one
/// rejected as a dict key (eu-fnhjw).
#[test]
pub fn test_error_422_lone_anaphor_two_anaphors_dict_key() {
    run_error_test(&error_opts("422_lone_anaphor_two_anaphors_dict_key.eu"));
}

/// A list key holding a function is not blamed on a lone anaphor in
/// another argument (eu-fnhjw).
#[test]
pub fn test_error_423_lone_anaphor_list_function_dict_key() {
    run_error_test(&error_opts("423_lone_anaphor_list_function_dict_key.eu"));
}

/// The arr construction and shape functions (arr.of, arr.put, arr.swap,
/// arr.dim, arr.eye, arr.stack, arr.concat, arr.unstack) reject bad input
/// with errors naming the function, the element or index, and the shapes
/// (eu-y290u, eu-u9eex, eu-hfe9g, eu-l6s80, eu-sgrc7).
#[test]
pub fn test_error_425_array_of_ragged() {
    run_error_test(&error_opts("425_array_of_ragged.eu"));
}

#[test]
pub fn test_error_425_array_of_ragged_deep() {
    run_error_test(&error_opts("425_array_of_ragged_deep.eu"));
}

#[test]
pub fn test_error_425_array_of_number_for_list() {
    run_error_test(&error_opts("425_array_of_number_for_list.eu"));
}

#[test]
pub fn test_error_425_array_of_list_for_number() {
    run_error_test(&error_opts("425_array_of_list_for_number.eu"));
}

#[test]
pub fn test_error_425_array_of_non_number() {
    run_error_test(&error_opts("425_array_of_non_number.eu"));
}

#[test]
pub fn test_error_425_array_of_not_list() {
    run_error_test(&error_opts("425_array_of_not_list.eu"));
}

#[test]
pub fn test_error_425_array_put_shape_mismatch() {
    run_error_test(&error_opts("425_array_put_shape_mismatch.eu"));
}

#[test]
pub fn test_error_425_array_put_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_put_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_put_index_out_of_bounds() {
    run_error_test(&error_opts("425_array_put_index_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_put_negative_index() {
    run_error_test(&error_opts("425_array_put_negative_index.eu"));
}

#[test]
pub fn test_error_425_array_swap_index_out_of_bounds() {
    run_error_test(&error_opts("425_array_swap_index_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_swap_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_swap_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_swap_non_integer() {
    run_error_test(&error_opts("425_array_swap_non_integer.eu"));
}

#[test]
pub fn test_error_425_array_dim_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_dim_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_dim_negative_axis() {
    run_error_test(&error_opts("425_array_dim_negative_axis.eu"));
}

#[test]
pub fn test_error_425_array_eye_negative() {
    run_error_test(&error_opts("425_array_eye_negative.eu"));
}

#[test]
pub fn test_error_425_array_eye_non_integer() {
    run_error_test(&error_opts("425_array_eye_non_integer.eu"));
}

#[test]
pub fn test_error_425_array_eye_too_large() {
    run_error_test(&error_opts("425_array_eye_too_large.eu"));
}

#[test]
pub fn test_error_425_array_stack_empty() {
    run_error_test(&error_opts("425_array_stack_empty.eu"));
}

#[test]
pub fn test_error_425_array_stack_shape_mismatch() {
    run_error_test(&error_opts("425_array_stack_shape_mismatch.eu"));
}

#[test]
pub fn test_error_425_array_stack_not_array() {
    run_error_test(&error_opts("425_array_stack_not_array.eu"));
}

#[test]
pub fn test_error_425_array_stack_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_stack_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_concat_empty() {
    run_error_test(&error_opts("425_array_concat_empty.eu"));
}

#[test]
pub fn test_error_425_array_concat_shape_mismatch() {
    run_error_test(&error_opts("425_array_concat_shape_mismatch.eu"));
}

#[test]
pub fn test_error_425_array_concat_rank_mismatch() {
    run_error_test(&error_opts("425_array_concat_rank_mismatch.eu"));
}

#[test]
pub fn test_error_425_array_concat_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_concat_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_concat_not_array() {
    run_error_test(&error_opts("425_array_concat_not_array.eu"));
}

#[test]
pub fn test_error_425_array_unstack_axis_out_of_bounds() {
    run_error_test(&error_opts("425_array_unstack_axis_out_of_bounds.eu"));
}

#[test]
pub fn test_error_425_array_of_number() {
    run_error_test(&error_opts("425_array_of_number.eu"));
}

#[test]
pub fn test_error_425_array_of_ragged_mid_pipeline() {
    run_error_test(&error_opts("425_array_of_ragged_mid_pipeline.eu"));
}

#[test]
pub fn test_error_425_array_put_mid_pipeline() {
    run_error_test(&error_opts("425_array_put_mid_pipeline.eu"));
}

#[test]
pub fn test_error_425_array_stack_mid_pipeline() {
    run_error_test(&error_opts("425_array_stack_mid_pipeline.eu"));
}

#[test]
pub fn test_error_425_array_put_sub_not_array() {
    run_error_test(&error_opts("425_array_put_sub_not_array.eu"));
}

#[test]
pub fn test_error_425_array_dim_not_array() {
    run_error_test(&error_opts("425_array_dim_not_array.eu"));
}

#[test]
pub fn test_error_425_array_stack_not_list() {
    run_error_test(&error_opts("425_array_stack_not_list.eu"));
}

#[test]
pub fn test_error_425_array_concat_list_element() {
    run_error_test(&error_opts("425_array_concat_list_element.eu"));
}

#[test]
pub fn test_error_425_array_stack_infinite_list_element() {
    run_error_test(&error_opts("425_array_stack_infinite_list_element.eu"));
}

#[test]
pub fn test_error_425_array_concat_infinite_list_element() {
    run_error_test(&error_opts("425_array_concat_infinite_list_element.eu"));
}

#[test]
pub fn test_error_425_array_of_string_for_list() {
    run_error_test(&error_opts("425_array_of_string_for_list.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_take() {
    run_error_test(&error_opts("275_non_integer_take.eu"));
}

/// A non-integer argument to `gcd` is an error (eu-oaz72.26).
#[test]
pub fn test_error_337_non_integer_gcd() {
    run_error_test(&error_opts("337_non_integer_gcd.eu"));
}

/// A non-integer argument to `lcm` is an error (eu-oaz72.26).
#[test]
pub fn test_error_338_non_integer_lcm() {
    run_error_test(&error_opts("338_non_integer_lcm.eu"));
}

/// A non-integer bound to `merge-intervals` is an error (eu-oaz72.26).
#[test]
pub fn test_error_339_non_integer_merge_intervals() {
    run_error_test(&error_opts("339_non_integer_merge_intervals.eu"));
}

/// An inverted `merge-intervals` interval is an error (eu-oaz72.26, decision 53).
#[test]
pub fn test_error_340_inverted_interval_merge_intervals() {
    run_error_test(&error_opts("340_inverted_interval_merge_intervals.eu"));
}

/// A non-number `merge-intervals` bound is an error (eu-oaz72.26, decision 53).
#[test]
pub fn test_error_341_non_number_merge_intervals() {
    run_error_test(&error_opts("341_non_number_merge_intervals.eu"));
}

/// A list bound to `merge-intervals` is an error naming it (eu-oaz72.26, decision 53).
#[test]
pub fn test_error_342_list_bound_merge_intervals() {
    run_error_test(&error_opts("342_list_bound_merge_intervals.eu"));
}

/// `update-value` on a non-block is a type error at the call (eu-1jfqn).
#[test]
pub fn test_error_477_update_value_non_block() {
    run_error_test(&error_opts("477_update_value_non_block.eu"));
}

/// A three-element `merge-intervals` interval is an error naming it (eu-oaz72.190, decision 67).
#[test]
pub fn test_error_373_three_element_interval_merge_intervals() {
    run_error_test(&error_opts("373_three_element_interval_merge_intervals.eu"));
}

/// A one-element `merge-intervals` interval is an error naming it (eu-oaz72.190, decision 67).
#[test]
pub fn test_error_374_one_element_interval_merge_intervals() {
    run_error_test(&error_opts("374_one_element_interval_merge_intervals.eu"));
}

/// An empty `merge-intervals` interval is an error naming it (eu-oaz72.190, decision 67).
#[test]
pub fn test_error_375_empty_interval_merge_intervals() {
    run_error_test(&error_opts("375_empty_interval_merge_intervals.eu"));
}

/// An infinite `merge-intervals` interval is an error naming it, without walking the whole interval (eu-oaz72.190).
#[test]
pub fn test_error_376_infinite_interval_merge_intervals() {
    run_error_test(&error_opts("376_infinite_interval_merge_intervals.eu"));
}

#[test]
pub fn test_error_378_block_pattern_non_name_field() {
    run_error_test(&error_opts("378_block_pattern_non_name_field.eu"));
}

#[test]
pub fn test_error_379_block_pattern_non_name_leading_field() {
    run_error_test(&error_opts("379_block_pattern_non_name_leading_field.eu"));
}

#[test]
pub fn test_error_380_block_pattern_function_declaration() {
    run_error_test(&error_opts("380_block_pattern_function_declaration.eu"));
}

/// A block pattern as a bracket pair parameter is a located error (eu-hvuqc).
#[test]
pub fn test_error_381_bracket_pair_block_parameter() {
    run_error_test(&error_opts("381_bracket_pair_block_parameter.eu"));
}

#[test]
pub fn test_error_382_bracket_pair_block_parameter_parens() {
    run_error_test(&error_opts("382_bracket_pair_block_parameter_parens.eu"));
}

#[test]
pub fn test_error_383_bracket_pair_monad_marker_content() {
    run_error_test(&error_opts("383_bracket_pair_monad_marker_content.eu"));
}

/// A non-scalar io.exec argument is an error naming the argument, not
/// silently dropped (eu-2f4c1).
#[test]
pub fn test_error_398_io_exec_non_scalar_arg() {
    run_error_test(&io_error_opts("398_io_exec_non_scalar_arg.eu"));
}

/// A function as the io.shell command is reported as a function, not as a
/// missing 'cmd' field (eu-2f4c1).
#[test]
pub fn test_error_399_io_shell_function_command() {
    run_error_test(&io_error_opts("399_io_shell_function_command.eu"));
}

/// A non-scalar io.shell-with option is an error, not silently replaced by
/// its default (eu-2f4c1).
#[test]
pub fn test_error_402_io_shell_with_non_scalar_option() {
    run_error_test(&io_error_opts("402_io_shell_with_non_scalar_option.eu"));
}

/// A block as the io.shell command is reported as a block, not as a missing
/// 'cmd' field (eu-2f4c1).
#[test]
pub fn test_error_403_io_shell_block_command() {
    run_error_test(&io_error_opts("403_io_shell_block_command.eu"));
}

/// `as-spec` rejects `_`, which is only an inferred return type in a
/// `result-def` binding's `type:` (eu-7c6er).
#[test]
pub fn test_error_391_infer_return_type_as_spec() {
    run_error_test(&error_opts("391_infer_return_type_as_spec.eu"));
}

/// A `types:` alias using `_` is rejected, not silently dropped (eu-7c6er).
#[test]
pub fn test_error_392_infer_return_type_in_types_alias() {
    run_error_test(&error_opts("392_infer_return_type_in_types_alias.eu"));
}

/// A function whose body is a data constructor is reported as a function,
/// not decoded as that data (eu-cvntu).
#[test]
pub fn test_error_397_constructor_body_function_operand() {
    run_error_test(&error_opts("397_constructor_body_function_operand.eu"));
}

/// A failed assertion reports a function as `<function>`, not as unevaluated
/// (eu-cvntu).
#[test]
pub fn test_error_400_assert_function_actual() {
    run_error_test(&error_opts("400_assert_function_actual.eu"));
}

#[test]
pub fn test_error_406_ln_non_positive() {
    run_error_test(&error_opts("406_ln_non_positive.eu"));
}

#[test]
pub fn test_error_407_log2_non_positive() {
    run_error_test(&error_opts("407_log2_non_positive.eu"));
}

#[test]
pub fn test_error_408_log10_non_positive() {
    run_error_test(&error_opts("408_log10_non_positive.eu"));
}

#[test]
pub fn test_error_409_log_base_one() {
    run_error_test(&error_opts("409_log_base_one.eu"));
}

#[test]
pub fn test_error_410_log_base_non_positive() {
    run_error_test(&error_opts("410_log_base_non_positive.eu"));
}

#[test]
pub fn test_error_411_log_non_positive() {
    run_error_test(&error_opts("411_log_non_positive.eu"));
}

#[test]
pub fn test_error_412_exp_overflow() {
    run_error_test(&error_opts("412_exp_overflow.eu"));
}

#[test]
pub fn test_error_413_sqrt_negative() {
    run_error_test(&error_opts("413_sqrt_negative.eu"));
}

#[test]
pub fn test_error_414_ilog_base_too_small() {
    run_error_test(&error_opts("414_ilog_base_too_small.eu"));
}

#[test]
pub fn test_error_415_ilog_base_fractional() {
    run_error_test(&error_opts("415_ilog_base_fractional.eu"));
}

#[test]
pub fn test_error_416_ilog_argument_too_small() {
    run_error_test(&error_opts("416_ilog_argument_too_small.eu"));
}

#[test]
pub fn test_error_417_ilog_argument_fractional() {
    run_error_test(&error_opts("417_ilog_argument_fractional.eu"));
}

/// An error inside an inlined prelude combinator keeps the user's call site
/// as its primary label in a program of 1000+ declarations, whose own
/// source locations would otherwise reach the indices baked into the
/// pre-compiled prelude (eu-cq9ne).
#[test]
pub fn test_error_424_when_label_large_program() {
    run_error_test(&error_opts("424_when_label_large_program.eu"));
}

/// `arr.abs` of a number is an error (eu-9kv17).
#[test]
pub fn test_error_426_array_abs_not_array() {
    run_error_test(&error_opts("426_array_abs_not_array.eu"));
}

/// `arr.argmax` along a fractional axis is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_argmax_non_integer_axis() {
    run_error_test(&error_opts("426_array_argmax_non_integer_axis.eu"));
}

/// `arr.argmin` along an empty axis is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_argmin_empty_axis() {
    run_error_test(&error_opts("426_array_argmin_empty_axis.eu"));
}

/// `arr.close?` of lists is an error (eu-9rlfz).
#[test]
pub fn test_error_426_array_close_not_array() {
    run_error_test(&error_opts("426_array_close_not_array.eu"));
}

/// `arr.dot` of vectors of different lengths is an error (eu-dpd8k).
#[test]
pub fn test_error_426_array_dot_length_mismatch() {
    run_error_test(&error_opts("426_array_dot_length_mismatch.eu"));
}

/// `arr.dot` of operands bound on earlier lines reports at the call, not
/// where its result is first forced (eu-dpd8k).
#[test]
pub fn test_error_426_array_dot_bindings() {
    run_error_test(&error_opts("426_array_dot_bindings.eu"));
}

/// `arr.dot` of a matrix is an error (eu-dpd8k).
#[test]
pub fn test_error_426_array_dot_not_vector() {
    run_error_test(&error_opts("426_array_dot_not_vector.eu"));
}

/// `arr.matmul` with mismatched inner dimensions is an error (eu-dpd8k).
#[test]
pub fn test_error_426_array_matmul_inner_mismatch() {
    run_error_test(&error_opts("426_array_matmul_inner_mismatch.eu"));
}

/// `arr.matmul` of a vector by a matrix is an error (eu-dpd8k).
#[test]
pub fn test_error_426_array_matmul_rank() {
    run_error_test(&error_opts("426_array_matmul_rank.eu"));
}

/// `arr.matmul` whose product exceeds the largest array is an error (eu-dpd8k).
#[test]
pub fn test_error_426_array_matmul_too_large() {
    run_error_test(&error_opts("426_array_matmul_too_large.eu"));
}

/// `arr.max` along an empty axis is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_max_empty_axis() {
    run_error_test(&error_opts("426_array_max_empty_axis.eu"));
}

#[test]
pub fn test_error_426_array_max_mid_pipeline() {
    run_error_test(&error_opts("426_array_max_mid_pipeline.eu"));
}

/// `arr.get` of an infinite element is an error, not 0.
#[test]
pub fn test_error_426_array_get_non_finite() {
    run_error_test(&error_opts("426_array_get_non_finite.eu"));
}

/// `arr.get-or` of an infinite element that is in bounds is an error, not the
/// default (eu-8kz2i).
#[test]
pub fn test_error_426_array_get_or_non_finite() {
    run_error_test(&error_opts("426_array_get_or_non_finite.eu"));
}

/// `arr.to-list` of an overflowed element is an error, not 0.
#[test]
pub fn test_error_426_array_to_list_non_finite() {
    run_error_test(&error_opts("426_array_to_list_non_finite.eu"));
}

/// `arr.neighbours` reading a NaN element is an error, not 0.
#[test]
pub fn test_error_426_array_neighbours_non_finite() {
    run_error_test(&error_opts("426_array_neighbours_non_finite.eu"));
}

/// Rendering an array that holds an infinity is an error, not 0.
#[test]
pub fn test_error_426_array_render_non_finite() {
    run_error_test(&error_opts("426_array_render_non_finite.eu"));
}

/// `arr.max` of a vector holding a NaN is an error, not a number.
#[test]
pub fn test_error_426_array_max_nan_result() {
    run_error_test(&error_opts("426_array_max_nan_result.eu"));
}

/// `arr.min` of a vector holding -infinity is an error, not a number.
#[test]
pub fn test_error_426_array_min_infinite_result() {
    run_error_test(&error_opts("426_array_min_infinite_result.eu"));
}

/// `arr.sum` of a vector that overflows is an error, not a number.
#[test]
pub fn test_error_426_array_sum_overflow() {
    run_error_test(&error_opts("426_array_sum_overflow.eu"));
}

/// `arr.dot` that overflows is an error, not a number.
#[test]
pub fn test_error_426_array_dot_overflow() {
    run_error_test(&error_opts("426_array_dot_overflow.eu"));
}

/// `arr.min` along a negative axis is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_min_negative_axis() {
    run_error_test(&error_opts("426_array_min_negative_axis.eu"));
}

/// `arr.neg` of a list is an error (eu-9kv17).
#[test]
pub fn test_error_426_array_neg_not_array() {
    run_error_test(&error_opts("426_array_neg_not_array.eu"));
}

/// `arr.sum` along an axis the array does not have is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_sum_axis_out_of_bounds() {
    run_error_test(&error_opts("426_array_sum_axis_out_of_bounds.eu"));
}

/// `arr.sum` of a list is an error (eu-xe6bd).
#[test]
pub fn test_error_426_array_sum_not_array() {
    run_error_test(&error_opts("426_array_sum_not_array.eu"));
}

/// `set.min` of an empty set is an error naming the operation (eu-s5vm2).
#[test]
pub fn test_error_427_set_min_empty() {
    run_error_test(&error_opts("427_set_min_empty.eu"));
}

/// `set.max` of an empty set is an error naming the operation (eu-s5vm2).
#[test]
pub fn test_error_427_set_max_empty() {
    run_error_test(&error_opts("427_set_max_empty.eu"));
}

/// `set.pop-min` of an empty set is an error naming the operation (eu-s5vm2).
#[test]
pub fn test_error_427_set_pop_min_empty() {
    run_error_test(&error_opts("427_set_pop_min_empty.eu"));
}

/// `set.pop-max` of an empty set is an error naming the operation (eu-s5vm2).
#[test]
pub fn test_error_427_set_pop_max_empty() {
    run_error_test(&error_opts("427_set_pop_max_empty.eu"));
}

/// Calling a composition whose operand is the number `(-1)` names the number,
/// points back at the operand and gives the section hint (eu-cro39).
#[test]
pub fn test_error_428_composed_negative_literal_call() {
    run_error_test(&error_opts("428_composed_negative_literal_call.eu"));
}

/// A composition called lazily, far from where it was built, still points
/// back at the number operand (eu-cro39).
#[test]
pub fn test_error_429_composed_number_called_far_away() {
    run_error_test(&error_opts("429_composed_number_called_far_away.eu"));
}

/// A named number composed with `∘` is named and located, with no section
/// hint (eu-cro39).
#[test]
pub fn test_error_430_composed_named_number_call() {
    run_error_test(&error_opts("430_composed_named_number_call.eu"));
}

/// A number the user calls directly is not traced to an operand elsewhere
/// that happens to hold the same value (eu-cro39).
#[test]
pub fn test_error_431_called_number_not_traced_to_unrelated_operand() {
    run_error_test(&error_opts(
        "431_called_number_not_traced_to_unrelated_operand.eu",
    ));
}

/// A number called inside library code is not traced to an operand holding
/// a different value (eu-cro39).
#[test]
pub fn test_error_432_called_number_other_value_not_traced() {
    run_error_test(&error_opts("432_called_number_other_value_not_traced.eu"));
}

/// A number called in library code is not traced to a named operand bound to
/// a different value (eu-cro39).
#[test]
pub fn test_error_433_called_number_named_operand_other_value() {
    run_error_test(&error_opts(
        "433_called_number_named_operand_other_value.eu",
    ));
}

/// `linalg.rref` of a vector is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_not_matrix() {
    run_error_test(&error_opts("443_linalg_rref_not_matrix.eu"));
}

/// A negative tolerance to `linalg.rref-tol` is an error (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_tol_negative() {
    run_error_test(&error_opts("443_linalg_rref_tol_negative.eu"));
}

/// A tolerance to `linalg.rref-tol` that is not a number is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_tol_not_number() {
    run_error_test(&error_opts("443_linalg_rref_tol_not_number.eu"));
}

/// Residue in an earlier pivot column that overflows under a tiny tolerance
/// is an error naming `linalg.rref-tol`, not `arr.get` (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_tol_residue_overflow() {
    run_error_test(&error_opts("443_linalg_rref_tol_residue_overflow.eu"));
}

/// A right-hand side of the wrong length to `linalg.solve` is an error (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_solve_length_mismatch() {
    run_error_test(&error_opts("443_linalg_solve_length_mismatch.eu"));
}

/// A matrix right-hand side to `linalg.solve` is an error (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_solve_rhs_not_vector() {
    run_error_test(&error_opts("443_linalg_solve_rhs_not_vector.eu"));
}

/// `linalg.rref` of a matrix holding NaN is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_non_finite() {
    run_error_test(&error_opts("443_linalg_rref_non_finite.eu"));
}

/// `linalg.rref-tol` of a matrix holding an infinity is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_tol_matrix_non_finite() {
    run_error_test(&error_opts("443_linalg_rref_tol_matrix_non_finite.eu"));
}

/// `linalg.solve` with an infinite right-hand side entry is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_solve_rhs_non_finite() {
    run_error_test(&error_opts("443_linalg_solve_rhs_non_finite.eu"));
}

/// An elimination in `linalg.rref` that overflows is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_overflow() {
    run_error_test(&error_opts("443_linalg_rref_overflow.eu"));
}

/// An elimination in `linalg.solve` that overflows is an error naming it (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_solve_overflow() {
    run_error_test(&error_opts("443_linalg_solve_overflow.eu"));
}

/// Normalising by a pivot just above a tolerance of 0 can overflow; that is
/// an error naming `linalg.rref-tol`, not an infinity in the result (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_rref_tol_normalise_overflow() {
    run_error_test(&error_opts("443_linalg_rref_tol_normalise_overflow.eu"));
}

/// A nested list in place of a matrix to `linalg.solve` is an error (eu-zgpj0).
#[test]
pub fn test_error_443_linalg_solve_not_matrix() {
    run_error_test(&error_opts("443_linalg_solve_not_matrix.eu"));
}

/// A non-integer argument to `combinations` is an error (eu-oaz72.26).
#[test]
pub fn test_error_336_non_integer_combinations() {
    run_error_test(&error_opts("336_non_integer_combinations.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_drop() {
    run_error_test(&error_opts("275_non_integer_drop.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_split_at() {
    run_error_test(&error_opts("275_non_integer_split_at.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_rotate() {
    run_error_test(&error_opts("275_non_integer_rotate.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_nth() {
    run_error_test(&error_opts("275_non_integer_nth.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_update_nth() {
    run_error_test(&error_opts("275_non_integer_update_nth.eu"));
}

/// An index past the end is an out-of-range error from `update-nth`
/// (eu-oaz72.100), not a destructuring error.
#[test]
pub fn test_error_360_update_nth_past_end() {
    run_error_test(&error_opts("360_update_nth_past_end.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_window_size() {
    run_error_test(&error_opts("275_non_integer_window_size.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_window_step() {
    run_error_test(&error_opts("275_non_integer_window_step.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_window_all_size() {
    run_error_test(&error_opts("275_non_integer_window_all_size.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_window_all_step() {
    run_error_test(&error_opts("275_non_integer_window_all_step.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_random_sample() {
    run_error_test(&error_opts("275_non_integer_random_sample.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_set_sample() {
    run_error_test(&error_opts("275_non_integer_set_sample.eu"));
}

/// A non-integer count, index, size or step is an error (eu-oaz72.58).
#[test]
pub fn test_error_275_non_integer_vec_sample() {
    run_error_test(&error_opts("275_non_integer_vec_sample.eu"));
}

/// An intrinsic reports its own call site, not the code that computed its
/// argument (eu-oaz72.63).
#[test]
pub fn test_error_278_intrinsic_call_site_set_add() {
    run_error_test(&error_opts("278_intrinsic_call_site_set_add.eu"));
}

/// An intrinsic reports its own call site, not the code that computed its
/// argument (eu-oaz72.63).
#[test]
pub fn test_error_278_intrinsic_call_site_set_remove() {
    run_error_test(&error_opts("278_intrinsic_call_site_set_remove.eu"));
}

/// An intrinsic reports its own call site, not the code that computed its
/// argument (eu-oaz72.63).
#[test]
pub fn test_error_278_intrinsic_call_site_set_of() {
    run_error_test(&error_opts("278_intrinsic_call_site_set_of.eu"));
}

/// An intrinsic reports its own call site, not the code that computed its
/// argument (eu-oaz72.63).
#[test]
pub fn test_error_278_intrinsic_call_site_vec_of() {
    run_error_test(&error_opts("278_intrinsic_call_site_vec_of.eu"));
}

/// The operator in a pipeline step receives the step's function, and the
/// error states the parse (eu-oaz72.29).
#[test]
pub fn test_error_279_catenation_step_receives_function() {
    run_error_test(&error_opts("279_catenation_step_receives_function.eu"));
}

/// A parenthesised pipeline step gets no parse note (eu-oaz72.29).
#[test]
pub fn test_error_280_catenation_parenthesised_step() {
    run_error_test(&error_opts("280_catenation_parenthesised_step.eu"));
}

#[test]
pub fn test_error_281_assignment_style_in_expression() {
    run_error_test(&error_opts("281_assignment_style_in_expression.eu"));
}

/// A lone anaphor argument makes the argument the identity function, and
/// the error states it (eu-oaz72.132).
#[test]
pub fn test_error_286_lone_anaphor_argument() {
    run_error_test(&error_opts("286_lone_anaphor_argument.eu"));
}

/// An anaphoric section passed where a value is wanted gets no
/// lone-anaphor note (eu-oaz72.132).
#[test]
pub fn test_error_287_anaphoric_section_argument() {
    run_error_test(&error_opts("287_anaphoric_section_argument.eu"));
}

/// The argument of a function whose body is its parameter keeps its own
/// location, so the pipeline-step note is shown (eu-oaz72.133).
#[test]
pub fn test_error_282_catenation_step_identity_argument() {
    run_error_test(&error_opts("282_catenation_step_identity_argument.eu"));
}

/// No pipeline-step note when the function comes from an operator's right
/// operand (eu-oaz72.133).
#[test]
pub fn test_error_283_catenation_function_from_right() {
    run_error_test(&error_opts("283_catenation_function_from_right.eu"));
}

#[test]
pub fn test_error_288_vec_of_block_element() {
    run_error_test(&error_opts("288_vec_of_block_element.eu"));
}

#[test]
pub fn test_error_289_vec_of_function_element() {
    run_error_test(&error_opts("289_vec_of_function_element.eu"));
}

#[test]
pub fn test_error_290_set_of_random_stream_element() {
    run_error_test(&error_opts("290_set_of_random_stream_element.eu"));
}

/// Leftover tokens in a closed string interpolation are a parse error,
/// not dropped: `{ a b }` used to evaluate as `{a}` (eu-oaz72.50).
#[test]
pub fn test_error_284_interpolation_two_names() {
    run_error_test(&error_opts("284_interpolation_two_names.eu"));
}

/// `{{` is not an escape in a c-string: `c"{{}}"` is a parse error whose
/// help names `\{`, never a silent wrong answer (eu-oaz72.128).
#[test]
pub fn test_error_343_cstring_doubled_brace() {
    run_error_test(&error_opts("343_cstring_doubled_brace.eu"));
}

/// `{{` before dotted content in a c-string (`c"{{a.b}}"`) gets the
/// c-string help too, not the plain-string "escape it by doubling"
/// (eu-oaz72.128).
#[test]
pub fn test_error_361_cstring_doubled_brace_dotted() {
    run_error_test(&error_opts("361_cstring_doubled_brace_dotted.eu"));
}

/// A leading dot in a string interpolation is a parse error: `{.x}` used
/// to read silently as `{x}` (eu-oaz72.139).
#[test]
pub fn test_error_344_interpolation_stray_dot() {
    run_error_test(&error_opts("344_interpolation_stray_dot.eu"));
}

#[test]
pub fn test_error_291_modinv_not_invertible() {
    run_error_test(&error_opts("291_modinv_not_invertible.eu"));
}

#[test]
pub fn test_error_292_modulus_not_positive() {
    run_error_test(&error_opts("292_modulus_not_positive.eu"));
}

#[test]
pub fn test_error_293_powmod_negative_exponent() {
    run_error_test(&error_opts("293_powmod_negative_exponent.eu"));
}

#[test]
pub fn test_error_294_modular_non_integer() {
    run_error_test(&error_opts("294_modular_non_integer.eu"));
}

#[test]
pub fn test_error_295_modular_out_of_range() {
    run_error_test(&error_opts("295_modular_out_of_range.eu"));
}

#[test]
pub fn test_error_296_bitwise_float_out_of_range() {
    run_error_test(&error_opts("296_bitwise_float_out_of_range.eu"));
}

#[test]
pub fn test_error_297_code_point_surrogate() {
    run_error_test(&error_opts("297_code_point_surrogate.eu"));
}

#[test]
pub fn test_error_298_code_point_too_large() {
    run_error_test(&error_opts("298_code_point_too_large.eu"));
}

#[test]
pub fn test_error_299_code_point_fractional() {
    run_error_test(&error_opts("299_code_point_fractional.eu"));
}

#[test]
pub fn test_error_300_code_point_not_one_char() {
    run_error_test(&error_opts("300_code_point_not_one_char.eu"));
}

#[test]
pub fn test_error_301_code_point_negative() {
    run_error_test(&error_opts("301_code_point_negative.eu"));
}

#[test]
pub fn test_error_302_of_code_point_surrogate() {
    run_error_test(&error_opts("302_of_code_point_surrogate.eu"));
}

#[test]
pub fn test_error_303_of_code_point_too_large() {
    run_error_test(&error_opts("303_of_code_point_too_large.eu"));
}

#[test]
pub fn test_error_304_crt_non_coprime() {
    run_error_test(&error_opts("304_crt_non_coprime.eu"));
}

#[test]
pub fn test_error_305_exact_error_number() {
    run_error_test(&error_opts("305_exact_error_number.eu"));
}

#[test]
pub fn test_error_306_complex_result_large_float() {
    run_error_test(&error_opts("306_complex_result_large_float.eu"));
}

#[test]
pub fn test_error_316_stored_value_trace() {
    run_error_test(&error_opts("316_stored_value_trace.eu"));
}

#[test]
pub fn test_error_317_stored_list_field_trace() {
    run_error_test(&error_opts("317_stored_list_field_trace.eu"));
}

#[test]
pub fn test_error_250_dict_detached_label() {
    run_error_test(&error_opts("250_dict_detached_label.eu"));
}

#[test]
/// `iota` evaluates its counter from the third cell on, so an erroring start
/// surfaces there (its first two cells stay lazy, gated by harness 165).
pub fn test_error_309() {
    run_error_test(&error_opts("309_iota_third_cell_start_forced.eu"));
}

#[test]
/// `seq` forces its first argument, so an error there surfaces (eu-oaz72.161).
pub fn test_error_310() {
    run_error_test(&error_opts("310_seq_forces_first_argument.eu"));
}

#[test]
/// `seq` evaluates its first argument before its second, so with both
/// erroring the first error surfaces (eu-oaz72.161).
pub fn test_error_311() {
    run_error_test(&error_opts("311_seq_first_argument_before_second.eu"));
}

#[test]
/// A huge array dimension is shown capped (eu-oaz72.160).
pub fn test_error_312() {
    run_error_test(&error_opts("312_array_dims_capped.eu"));
}

#[test]
/// A huge array index is reported as given, not saturated (eu-oaz72.160).
pub fn test_error_313() {
    run_error_test(&error_opts("313_array_index_not_saturated.eu"));
}

#[test]
/// A huge modular operand is shown capped (eu-oaz72.160).
pub fn test_error_314() {
    run_error_test(&error_opts("314_modular_operand_capped.eu"));
}

#[test]
/// A huge bitwise operand is shown capped (eu-oaz72.160).
pub fn test_error_315() {
    run_error_test(&error_opts("315_bitwise_operand_capped.eu"));
}

/// gcd and lcm on integers (eu-oaz72.26, owner decision 43).
#[test]
pub fn test_333_gcd_lcm() {
    run_test(&opts("333_gcd_lcm.eu"));
}

/// enumerate, find, index-of, frequencies, combinations and permutations,
/// including laziness (eu-oaz72.26, owner decision 43).
#[test]
pub fn test_334_list_helpers() {
    run_test(&opts("334_list_helpers.eu"));
}

/// str.reverse and merge-intervals (eu-oaz72.26, owner decision 43).
#[test]
pub fn test_335_reverse_and_intervals() {
    run_test(&opts("335_reverse_and_intervals.eu"));
}

/// The in-process runner shares `eu`'s eval-path type check, so a warning
/// it emits reaches the target's stderr (eu-8ke8a).
#[test]
pub fn test_336_eval_path_type_warning() {
    run_test(&opts("336_eval_path_type_warning.eu"));
}

/// Prelude sites converted to constant-stack strict forms (eu-oaz72.165,
/// owner decisions 40 and 41).
#[test]
pub fn test_300_strict_prelude_sites() {
    run_test(&opts("300_strict_prelude_sites.eu"));
}

/// The verdict path in `lib/test.eu` does not depend on the prelude it is
/// used to test (eu-v52oy).  `verification` runs over a fixed evidence file
/// against a copy of the prelude whose `all-true?` answers true on its false
/// branch and whose `any-true?` answers false on its true branch (so `all`
/// and `any` are wrong too).  A target with `RESULT: FAIL`, a block with a
/// false value and no `RESULT`, and a hardcoded `RESULT: PASS` beside an
/// `EXPECT FAILED` diagnostic and one that crashed must each still be judged
/// FAIL, and the overall
/// verdict FAIL; a passing target must still pass.  The same evidence is
/// also run against the real prelude and with no prelude at all, which
/// must agree: the no-prelude run fails if any prelude name is used on the
/// verdict path.
#[test]
pub fn test_verdict_independent_of_prelude_faults() {
    let dir = tempfile::tempdir().expect("temp dir");
    let prelude = std::fs::read_to_string("lib/prelude.eu").expect("read prelude");
    let all_true = "all-true?(l): if(l nil?, true, if(l head, all-true?(l tail), false))";
    let any_true = "any-true?(l): if(l nil?, false, if(l head, true, any-true?(l tail)))";
    assert!(prelude.contains(all_true), "all-true? definition moved");
    assert!(prelude.contains(any_true), "any-true? definition moved");
    let faulted = prelude
        .replace(
            all_true,
            "all-true?(l): if(l nil?, true, if(l head, all-true?(l tail), true))",
        )
        .replace(
            any_true,
            "any-true?(l): if(l nil?, false, if(l head, false, any-true?(l tail)))",
        );
    std::fs::write(dir.path().join("faulted-prelude.eu"), faulted).expect("write prelude");
    std::fs::write(dir.path().join("subject.eu"), "{}\n").expect("write subject");
    std::fs::write(
        dir.path().join("evidence.yaml"),
        r#"tests:
  explicit-fail:
    exit: 0
    stderr: []
    result: { a: true, RESULT: FAIL }
    expectations: [{ function-key: default-expectation }]
  auto-false:
    exit: 0
    stderr: []
    result: { a: true, b: false }
    expectations: [{ function-key: default-expectation }]
  masked-assertion:
    exit: 0
    stderr: ["EXPECT FAILED: 1 //=> 2"]
    result: { RESULT: PASS }
    expectations: [{ function-key: default-expectation }]
  crashed:
    exit: 1
    stderr: []
    result: { RESULT: PASS }
    expectations: [{ function-key: default-expectation }]
  passing:
    exit: 0
    stderr: []
    result: { a: true, RESULT: PASS }
    expectations: [{ function-key: default-expectation }]
"#,
    )
    .expect("write evidence");
    std::fs::write(dir.path().join("exit-checked.json"), "[]").expect("write exit-checked");

    // "" runs with no prelude at all: any prelude name left on the
    // verdict path is then an unresolved variable and the run fails.
    for prelude_input in ["faulted-prelude.eu", "resource:prelude", ""] {
        let mut args = vec!["-Q"];
        if !prelude_input.is_empty() {
            args.push(prelude_input);
        }
        let output = std::process::Command::new(eu_binary())
            .current_dir(dir.path())
            .args(args)
            .args([
                "evidence=evidence.yaml",
                "subject=subject.eu",
                "exit-checked=exit-checked.json",
                "resource:test",
                "-t",
                "verify",
                "-x",
                "json",
            ])
            .bounded_output();
        assert!(
            output.status.success(),
            "{prelude_input}: eu failed: {output:?}"
        );
        let stdout = String::from_utf8_lossy(&output.stdout);
        let value: serde_json::Value = serde_json::from_str(&stdout).expect("JSON output");
        for (test, expected) in [
            ("explicit-fail", "FAIL"),
            ("auto-false", "FAIL"),
            ("masked-assertion", "FAIL"),
            ("crashed", "FAIL"),
            ("passing", "PASS"),
        ] {
            assert_eq!(
                value["tests"][test]["validation"][0]["result"], expected,
                "{prelude_input}: {test}: {stdout}"
            );
        }
        assert_eq!(value["overall"], "FAIL", "{prelude_input}: {stdout}");
    }
}

/// Inlining must not capture names across a nested block (eu-oaz72.182), and
/// beta reduction must keep a shadowed parameter apart (eu-oaz72.205).
#[test]
pub fn test_346_inline_name_capture() {
    run_test(&opts("346_inline_name_capture.eu"));
}

#[test]
pub fn test_error_330_reduce_forces_each_step() {
    run_error_test(&error_opts("330_reduce_forces_each_step.eu"));
}

#[test]
pub fn test_error_331_iterate_applies_f_at_cell() {
    run_error_test(&error_opts("331_iterate_applies_f_at_cell.eu"));
}

#[test]
pub fn test_error_347_missing_prelude_path() {
    run_error_test(&error_opts("347_missing_prelude_path.eu"));
}

#[test]
pub fn test_error_351_mixed_width_overflow() {
    run_error_test(&error_opts("351_mixed_width_overflow.eu"));
}

#[test]
pub fn test_error_352_dict_update_strict_evaluates() {
    run_error_test(&error_opts("352_dict_update_strict_evaluates.eu"));
}

#[test]
pub fn test_error_348_import_missing_file_named_like_library() {
    run_error_test(&error_opts("348_import_missing_file_named_like_library.eu"));
}

#[test]
pub fn test_error_349_data_import_missing_file_named_like_library() {
    run_error_test(&error_opts(
        "349_data_import_missing_file_named_like_library.eu",
    ));
}

#[test]
pub fn test_error_350_data_import_after_library_import() {
    run_error_test(&error_opts("350_data_import_after_library_import.eu"));
}

#[test]
pub fn test_error_332_scanl_applies_op_at_cell() {
    run_error_test(&error_opts("332_scanl_applies_op_at_cell.eu"));
}

/// Closed let/letrec bindings (eu-oaz72.175): closed and not-closed shapes.
#[test]
pub fn test_301_closed_bindings() {
    run_test(&opts("301_closed_bindings.eu"));
}

/// An error inside a closed binding keeps its trace (eu-oaz72.175).
#[test]
pub fn test_error_334_closed_binding_trace() {
    run_error_test(&error_opts("334_closed_binding_trace.eu"));
}

/// Fixtures that had no test, or no sidecar, and so asserted nothing
/// (eu-oxtcq M4). x018 and x021 are not errors today; their sidecars pin that
/// so a change in behaviour is seen. x007 (eu-oaz72.199) and x022 (eu-xind0.4)
/// are located errors.
#[test]
pub fn test_error_x007_bad_block_element() {
    run_error_test(&error_opts("x007_bad_block_element.eu"));
}

/// A one-element list entry given to `block` is a located error, as x007's
/// three-element one is (eu-oaz72.199).
#[test]
pub fn test_error_480_block_short_entry() {
    run_error_test(&error_opts("480_block_short_entry.eu"));
}

/// An empty list entry gets the same `[key, value]` pair message
/// (eu-oaz72.199).
#[test]
pub fn test_error_481_block_empty_entry() {
    run_error_test(&error_opts("481_block_empty_entry.eu"));
}

/// A block-pattern field whose pattern is not a name, list pattern or
/// block pattern is a located error, not a silent binding of the field's
/// own name: a missing comma, a literal, a list that is not a pattern
/// (eu-ioz21.16).
#[test]
pub fn test_error_482_block_pattern_missing_comma() {
    run_error_test(&error_opts("482_block_pattern_missing_comma.eu"));
}

#[test]
pub fn test_error_483_block_pattern_literal_field() {
    run_error_test(&error_opts("483_block_pattern_literal_field.eu"));
}

#[test]
pub fn test_error_484_block_pattern_non_pattern_list() {
    run_error_test(&error_opts("484_block_pattern_non_pattern_list.eu"));
}

#[test]
pub fn test_error_485_block_pattern_operator_field() {
    run_error_test(&error_opts("485_block_pattern_operator_field.eu"));
}

#[test]
pub fn test_error_486_block_pattern_empty_list_field() {
    run_error_test(&error_opts("486_block_pattern_empty_list_field.eu"));
}

#[test]
pub fn test_error_x018_missing_comma() {
    run_error_test(&error_opts("x018_missing_comma.eu"));
}

#[test]
pub fn test_error_x021_dot_in_key() {
    run_error_test(&error_opts("x021_dot_in_key.eu"));
}

#[test]
pub fn test_error_x022_redef() {
    run_error_test(&error_opts("x022_redef.eu"));
}

/// An unknown export format named with `-x` (eu-oxtcq M4: this fixture had
/// a sidecar but no test).
#[test]
pub fn test_error_091_unknown_format() {
    let opt = error_opts("091_unknown_format.eu").with_export_type("nonexistent".to_string());
    run_error_test(&opt);
}

/// A target named with `-t` that the file does not declare (eu-oxtcq M4:
/// this fixture had a sidecar but no test).
#[test]
pub fn test_error_092_target_not_found() {
    let opt = error_opts("092_target_not_found.eu").with_target(Some("nonexistent".to_string()));
    run_error_test(&opt);
}

/// Every error fixture must have a test here: an `.eu` file in
/// `tests/harness/errors/` that no test names is never run, and its
/// sidecar gates nothing (eu-oxtcq M4 found six such fixtures).
#[test]
pub fn every_error_fixture_has_a_test() {
    // A Windows checkout may give this file CRLF line endings; normalise so
    // the item boundary below (`}` at column 0) is found on every platform.
    let this_file = include_str!("harness_test.rs").replace("\r\n", "\n");
    let this_file = this_file.as_str();
    let mut missing = vec![];
    for entry in std::fs::read_dir("tests/harness/errors").expect("errors dir") {
        let path = entry.expect("dir entry").path();
        if path.extension().and_then(|e| e.to_str()) != Some("eu") {
            continue;
        }
        let name = path.file_name().unwrap().to_string_lossy().into_owned();
        let quoted = format!("\"{name}\"");
        let pathed = format!("/{name}\"");
        // A site counts only if the test it sits in is a `#[test]` and is
        // not `#[ignore]`d. The item holding the site runs from the end of
        // the previous top-level item (a `}` at column 0) to the site, so
        // its whole attribute block is inspected, in whatever order.
        let live = this_file
            .match_indices(quoted.as_str())
            .chain(this_file.match_indices(pathed.as_str()))
            .any(|(i, _)| {
                let head = &this_file[..i];
                let item = &head[head.rfind("\n}\n").map_or(0, |e| e + 3)..];
                item.contains("#[test]") && !item.contains("#[ignore")
            });
        if !live {
            missing.push(name);
        }
    }
    missing.sort();
    assert!(
        missing.is_empty(),
        "error fixtures with no live (un-ignored) test in tests/harness_test.rs: {missing:?}"
    );
}

/// `eu check` must honour `prelude:` unit metadata exactly as evaluation
/// does (eu-oaz72.173): the alternative prelude's bindings are known, so
/// `--strict` exits 0 with no spurious "assignment-style" error.
#[test]
pub fn test_check_honours_prelude_metadata() {
    let output = std::process::Command::new(eu_binary())
        .args([
            "check",
            "--strict",
            "tests/harness/163_prelude_selection.eu",
        ])
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        output.status.code(),
        Some(0),
        "eu check --strict must accept a prelude: override; stderr:\n{stderr}"
    );
    assert!(
        stderr.is_empty(),
        "eu check must run cleanly (a skipped check prints a pipeline warning):\n{stderr}"
    );
}

/// An unreadable `prelude:` override must fail `eu check` (strict or not) rather
/// than silently skip the check (eu-oaz72.173 review).
#[test]
pub fn test_check_fails_on_missing_prelude_override() {
    let dir = std::env::temp_dir().join(format!("eu-check-prelude-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("bad.eu");
    std::fs::write(&file, "{ prelude: \"nonexistent-prelude.eu\" }\n\nx: 1\n").unwrap();
    let output = std::process::Command::new(eu_binary())
        .args(["check"])
        .arg(&file)
        .bounded_output();
    assert_eq!(
        output.status.code(),
        Some(1),
        "stderr:\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let _ = std::fs::remove_dir_all(&dir);
}

/// A `prelude:` path that does not exist must be an error naming the path on
/// `eu`, `eu check` and `eu check --strict`, even when its file stem matches a
/// bundled library (eu-oaz72.181).
#[test]
pub fn test_missing_prelude_path_is_an_error() {
    let file = "tests/harness/errors/347_missing_prelude_path.eu";
    for args in [
        vec![file],
        vec!["check", file],
        vec!["check", "--strict", file],
    ] {
        let output = std::process::Command::new(eu_binary())
            .args(&args)
            .bounded_output();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{args:?}:\n{stderr}");
        assert!(
            stderr.contains("could not read 'nope/prelude.eu'")
                && stderr.contains("not resolved relative to the file"),
            "{args:?}:\n{stderr}"
        );
    }
}

#[test]
pub fn test_347_list_split_on() {
    run_test(&opts("347_list_split_on.eu"));
}

#[test]
pub fn test_349_unit_metadata_uses_prelude() {
    run_test(&opts("349_unit_metadata_uses_prelude.eu"));
}

#[test]
pub fn test_350_type_str_round_trip() {
    run_test(&opts("350_type_str_round_trip.eu"));
}

#[test]
pub fn test_351_operator_metadata_at_run_time() {
    run_test(&opts("351_operator_metadata_at_run_time.eu"));
}

#[test]
/// The reformatted copy is run by tests/fmt_test.rs.
pub fn test_355_fmt_keeps_meaning() {
    run_test(&opts("355_fmt_keeps_meaning.eu"));
}

/// An operator's malformed `type:` is reported once, whether the operator is
/// used or pruned, and though another declaration has the same mistake
/// (eu-nlrpu).
#[test]
pub fn test_malformed_operator_annotation_reported_once() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(
        dir.path().join("case.eu"),
        "` { type: \"number -> [\" }\nf(x): x\n\n\
         ` { type: \"number -> [\" }\n(a <+> b): a\n\n\
         pruned: f(3)\nused: f(3) <+> 4\n",
    )
    .expect("write case");
    for name in ["pruned", "used"] {
        let output = std::process::Command::new(eu_binary())
            .current_dir(dir.path())
            .args(["case.eu", "-e", name])
            .bounded_output();
        let err = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(0), "{name}:\n{err}");
        assert_eq!(
            err.matches("invalid type annotation").count(),
            2,
            "{name}:\n{err}"
        );
    }
}

/// A `:let` binding keeps its value's tag and metadata: the checker's
/// `__type_hint` never reaches run time (eu-oaz72.183).
#[test]
pub fn test_338_let_block_keeps_metadata() {
    run_test(&opts("338_let_block_keeps_metadata.eu"));
}

/// A lens path in a function body carries no checker hint at run time:
/// the `compile_body` arm of the hint strip (eu-oaz72.183).
#[test]
pub fn test_339_lens_path_in_function_keeps_no_hint() {
    run_test(&opts("339_lens_path_in_function_keeps_no_hint.eu"));
}

/// `count` is a direct strict loop, not `foldl-strict` with a lambda: its
/// values and laziness in elements (eu-2oo6x).
#[test]
pub fn test_340_count_direct_loop() {
    run_test(&opts("340_count_direct_loop.eu"));
}

/// eu-2oo6x: per-element tick budgets for `ℕ take(n) count`, `range count`
/// and `filter count` (n = 100,000). Measured before / after the direct loop:
/// source mode 113 / 101 (take, range) and 163 / 151 (filter); blob mode
/// 134 / 120 and 184 / 170. Each budget sits between the two.
#[test]
pub fn test_340_count_tick_budgets() {
    let file = "340_count_direct_loop.eu";
    let n = 100_000;
    let (list_budget, filter_budget) = if cfg!(prelude_blob_ok) {
        (126, 176)
    } else {
        (106, 156)
    };
    for (target, budget) in [
        ("take-count", list_budget),
        ("range-count", list_budget),
        ("filter-count", filter_budget),
    ] {
        let ticks = stat(file, target, &[], "Ticks");
        assert!(
            ticks < budget * n,
            "{target} took {ticks} ticks, over {budget} per element (eu-2oo6x)"
        );
    }
}

#[test]
pub fn test_342_list_nub_by() {
    run_test(&opts("342_list_nub_by.eu"));
}

/// update-value, set-value, update-value-or and alter-value merge a
/// single-key block: order, missing keys, metadata, duplicate keys,
/// sentinel values and laziness (eu-1jfqn).
#[test]
pub fn test_343_update_value_merge() {
    run_test(&opts("343_update_value_merge.eu"));
}

/// eu-fz2co: `filter`, `concat`, `group-consecutive-by` and `uniq` skip a
/// long run (rejected elements, empty sublists, duplicates) in constant stack
/// and heap. `filter` and `concat` were folds whose step returned the folded
/// tail for a skipped element, nesting one update frame per skip;
/// `group-consecutive-by` recursed once per element. The `*-run` targets'
/// `constant-stack` validator checks `max-stack` (about 32,000 before the
/// fix); here each large run, four times its small twin, must not need more
/// heap. The `*-kept` and `group`/`uniq` pairs start with a kept element or a
/// group of its own, so the rest that walks the run is a thunk: built in a
/// frame that also held the run's start, it kept the run alive as it went.
/// The `*-walk` and `*-chain` pairs consume the result with a strict
/// tail-recursive walk, or a second `filter`, which holds each cell while it
/// forces the cell's tail: a cell is a closure over the frame it was built
/// in, so it must be built in a frame that does not reach the walked input,
/// in both prelude modes (the old `uniq`, `group-consecutive map(head)`,
/// fails `uniq-walk`).
#[test]
pub fn test_345_filter_constant_stack() {
    let file = "345_filter_constant_stack.eu";
    // Both prelude modes: the default (the blob, where one is built) and the
    // source prelude, whose inliner sees the prelude's helpers differently.
    for mode in [None, Some("--source-prelude")] {
        let label = mode.unwrap_or("default prelude");
        let flags: Vec<&str> = mode.into_iter().collect();
        for shape in [
            "filter",
            "concat",
            "filter-kept",
            "group",
            "uniq",
            "uniq-distinct",
            "filter-walk",
            "filter-chain",
            "uniq-walk",
            "concat-walk",
            "concat-chain",
        ] {
            let small = stat(file, &format!("{shape}-small"), &flags, "Peak Blocks");
            let large = stat(file, &format!("{shape}-large"), &flags, "Peak Blocks");
            assert!(
                large <= small + 256,
                "{shape} ({label}): peak heap grew with the skipped run: {small} blocks \
                 for the small run, {large} for one four times as long (eu-fz2co)"
            );
        }
        // The stack bounds and laziness checks, in this mode.
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg("test");
        cmd.args(mode);
        cmd.arg(format!("tests/harness/{file}"));
        // A hang guard only: this takes about a minute on a debug binary
        // with no prelude blob, and ran past the 300 s this used to be
        // under a parallel `cargo test` with CPU burners (eu-5zqwo).
        let deadline = std::time::Duration::from_secs(1800);
        let out = run_with_deadline(cmd, deadline).unwrap_or_else(|| {
            panic!(
                "eu test {file} ({label}) did not finish within {}s",
                deadline.as_secs()
            )
        });
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            out.status.success() && stdout.contains("PASS") && !stdout.contains("FAIL"),
            "{file} failed ({label}):\n{stdout}{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
}

/// A failing `nth` call that is the left operand of `+` is labelled at the
/// call, not the operator (eu-5qt7x).
#[test]
pub fn test_error_434_operand_call_nth_left() {
    run_error_test(&error_opts("434_operand_call_nth_left.eu"));
}

/// A failing `nth` call that is the right operand of `-` is labelled at the
/// call, not the operator (eu-5qt7x).
#[test]
pub fn test_error_435_operand_call_nth_right() {
    run_error_test(&error_opts("435_operand_call_nth_right.eu"));
}

/// A failing pipeline `arr.get` call that is the left operand of `+` is
/// labelled at the whole call, not the operator nor its callable's `arr`, in
/// both prelude modes (eu-5qt7x).
#[test]
pub fn test_error_436_operand_call_array_get_left() {
    run_error_test(&error_opts("436_operand_call_array_get_left.eu"));
}

/// A failing `arr.get` call that is the right operand of `*` is labelled at
/// the call, not the operator (eu-5qt7x).
#[test]
pub fn test_error_437_operand_call_array_get_right() {
    run_error_test(&error_opts("437_operand_call_array_get_right.eu"));
}

/// A failing `nth` call that is an operand of `<` is labelled at the call,
/// not the operator (eu-5qt7x).
#[test]
pub fn test_error_438_operand_call_nth_comparison() {
    run_error_test(&error_opts("438_operand_call_nth_comparison.eu"));
}

/// A second colon after a declaration whose body is still empty (`x: : 1`)
/// is a parse error at the stray colon, not a parser panic (eu-pken2).
#[test]
pub fn test_error_440_stray_colon_after_empty_body() {
    run_error_test(&error_opts("440_stray_colon_after_empty_body.eu"));
}

/// The stray colon of 440 inside a block literal is a parse error too
/// (eu-pken2).
#[test]
pub fn test_error_441_stray_colon_in_block() {
    run_error_test(&error_opts("441_stray_colon_in_block.eu"));
}

/// A backtick straight after a declaration with an empty body reports the
/// empty body instead of panicking the parser (eu-pken2).
#[test]
pub fn test_error_442_backtick_after_empty_body() {
    run_error_test(&error_opts("442_backtick_after_empty_body.eu"));
}

/// The continuation stack and the collector's working memory count against
/// `--heap-limit-mib` (eu-rskpd). Under 180 MiB a deep `foldr`'s heap blocks
/// fit, so without that accounting the run succeeded while the process grew
/// far past the limit; now it stops with the heap-limit error. Measured on
/// the debug binary: every limit from 140 to 240 MiB tells the two apart in
/// both prelude modes (without the accounting the run succeeds from 120 MiB
/// with the source prelude and 140 MiB with the blob; with it, it fails up
/// to 240 MiB). Above 240 MiB both succeed; at 160 MiB a reviewer saw both
/// fail on another machine, so 180 is the middle of the window, not an edge.
///
/// It is the slowest error fixture by far, as it collects repeatedly near
/// its limit: about 30 s on a debug binary with ten times as many runnable
/// threads as CPUs, and it ran past the default 120 s deadline under a
/// parallel `cargo test` with CPU burners (eu-5zqwo). The deadline only
/// stops a run that never ends, so it gets a longer one.
#[test]
pub fn test_error_439_off_heap_memory_heap_limit() {
    let limits = tester::ErrorTestLimits {
        heap_limit_mib: 180,
        deadline: std::time::Duration::from_secs(900),
    };
    let opt = error_opts("439_off_heap_memory_heap_limit.eu");
    let exit_code = tester::error_test_with_binary_and_limits(eu_binary(), &opt, &limits).unwrap();
    assert_eq!(exit_code, 0);
}

/// A numbered anaphor makes a function of that many parameters, so a large
/// number is an error, not an allocation of its size (eu-tdelk).
#[test]
pub fn test_error_502_anaphor_number_out_of_range() {
    run_error_test(&error_opts("502_anaphor_number_out_of_range.eu"));
}

/// The limit on an anaphor's number holds in a string (eu-tdelk).
#[test]
pub fn test_error_503_string_anaphor_number_out_of_range() {
    run_error_test(&error_opts("503_string_anaphor_number_out_of_range.eu"));
}

/// So does it for a number too large for an integer (eu-tdelk).
#[test]
pub fn test_error_525_string_anaphor_number_past_integer() {
    run_error_test(&error_opts("525_string_anaphor_number_past_integer.eu"));
}

/// A negative anaphor in a string is an error, not a panic (eu-tdelk).
#[test]
pub fn test_error_504_string_anaphor_number_negative() {
    run_error_test(&error_opts("504_string_anaphor_number_negative.eu"));
}

/// A format width past the most Rust's formatting takes is an error, not a
/// panic (eu-tdelk).
#[test]
pub fn test_error_505_format_width_out_of_range() {
    run_error_test(&error_opts("505_format_width_out_of_range.eu"));
}

/// So is a precision, even one too large for an integer (eu-tdelk).
#[test]
pub fn test_error_506_format_precision_out_of_range() {
    run_error_test(&error_opts("506_format_precision_out_of_range.eu"));
}

#[test]
pub fn test_error_592_format_fraction_as_integer() {
    run_error_test(&error_opts("592_format_fraction_as_integer.eu"));
}

#[test]
pub fn test_error_593_format_negative_as_unsigned() {
    run_error_test(&error_opts("593_format_negative_as_unsigned.eu"));
}

#[test]
pub fn test_error_594_format_unknown_flag() {
    run_error_test(&error_opts("594_format_unknown_flag.eu"));
}

#[test]
pub fn test_error_595_format_length_modifier() {
    run_error_test(&error_opts("595_format_length_modifier.eu"));
}

#[test]
pub fn test_error_596_format_text_as_number() {
    run_error_test(&error_opts("596_format_text_as_number.eu"));
}

#[test]
pub fn test_error_597_format_flag_without_meaning() {
    run_error_test(&error_opts("597_format_flag_without_meaning.eu"));
}

#[test]
pub fn test_error_598_format_checked_for_any_value() {
    run_error_test(&error_opts("598_format_checked_for_any_value.eu"));
}

#[test]
pub fn test_error_599_format_several_characters_as_one() {
    run_error_test(&error_opts("599_format_several_characters_as_one.eu"));
}

/// An epoch time past the last year is an error, not a panic (eu-tdelk).
#[test]
pub fn test_error_507_epoch_timestamp_out_of_range() {
    run_error_test(&error_opts("507_epoch_timestamp_out_of_range.eu"));
}

/// A value nested too deeply to copy from a worker is an error
/// (eu-tdelk).
#[test]
pub fn test_error_510_par_map_value_too_deep() {
    run_error_test(&error_opts("510_par_map_value_too_deep.eu"));
}

/// One level less than 510 is copied. In a process of its own, for the stack
/// `eu` gives itself.
#[test]
pub fn test_par_map_value_at_the_nesting_limit() {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = dir.path().join("deep.eu");
    let text = "list(x): [x]\nblock(x): { a: x }\ndeep(w): iterate(w, 1) nth(10000)\n\
                r: [list, block] par-map(deep) count\n";
    std::fs::write(&file, text).unwrap();
    let output = std::process::Command::new(eu_binary())
        .args(["--heap-limit-mib", "2048"])
        .arg(&file)
        .bounded_output();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(output.status.code(), Some(0), "{stderr}");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "---\nr: 2\n");
}

/// A git import whose commit `git` would read as an option is refused before
/// anything runs (eu-tdelk).
#[test]
pub fn test_error_511_git_commit_is_an_option() {
    run_error_test(&error_opts("511_git_commit_is_an_option.eu"));
}

/// A list built in one intrinsic call stops soon after it outgrows the heap
/// limit, though nothing collects until the call returns (eu-tdelk).
#[test]
pub fn test_error_508_list_result_over_heap_limit() {
    let limits = tester::ErrorTestLimits {
        heap_limit_mib: 16,
        deadline: std::time::Duration::from_secs(60),
    };
    let opt = error_opts("508_list_result_over_heap_limit.eu");
    let exit_code = tester::error_test_with_binary_and_limits(eu_binary(), &opt, &limits).unwrap();
    assert_eq!(exit_code, 0);
}

/// An array larger than the whole heap limit is refused before it is
/// allocated (eu-tdelk).
#[test]
pub fn test_error_509_array_over_heap_limit() {
    let limits = tester::ErrorTestLimits {
        heap_limit_mib: 16,
        deadline: std::time::Duration::from_secs(60),
    };
    let opt = error_opts("509_array_over_heap_limit.eu");
    let exit_code = tester::error_test_with_binary_and_limits(eu_binary(), &opt, &limits).unwrap();
    assert_eq!(exit_code, 0);
}

/// An intrinsic that allocates each part of its result itself, not through
/// the list builder, stops at the limit too (eu-tdelk).
#[test]
pub fn test_error_530_unstack_over_heap_limit() {
    let limits = tester::ErrorTestLimits {
        heap_limit_mib: 16,
        deadline: std::time::Duration::from_secs(60),
    };
    let opt = error_opts("530_unstack_over_heap_limit.eu");
    let exit_code = tester::error_test_with_binary_and_limits(eu_binary(), &opt, &limits).unwrap();
    assert_eq!(exit_code, 0);
}

/// Run `source` in a process of its own under a heap limit, with `files`
/// beside it: `(exit code, stdout, stderr)`.
fn run_with_heap_limit(
    limit_mib: usize,
    source: &str,
    files: &[(&str, &str)],
    envs: &[(&str, &str)],
) -> (Option<i32>, String, String) {
    let dir = tempfile::tempdir().expect("tempdir");
    for (name, text) in files.iter().chain(&[("limited.eu", source)]) {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let output = std::process::Command::new(eu_binary())
        .args(["--heap-limit-mib", &limit_mib.to_string(), "limited.eu"])
        .current_dir(dir.path())
        .envs(envs.iter().copied())
        .bounded_output();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    )
}

/// Many calls whose results each fit the heap limit, and are dropped at once,
/// fit it together: garbage left by earlier calls is not counted against a
/// later one, but collected (eu-tdelk). The calls are too few in ticks to
/// reach a poll between them.
#[test]
pub fn test_garbage_of_earlier_calls_fits_the_heap_limit() {
    let calls = vec!["f(s)"; 40].join(", ");
    let letters = format!(
        "s: \"{}\"\nf(t): (t str.letters nil?) then(1, 0)\nr: [{calls}] foldl(+, 0)\n",
        "abcde".repeat(3000)
    );
    let indices: String = ["a", "b", "c", "d", "e"]
        .iter()
        .enumerate()
        .map(|(i, name)| {
            format!(
                "{name}: arr.zeros[{}, 1] arr.indices head head\n",
                60_000 + i
            )
        })
        .collect::<String>()
        + "r: a + b + c + d + e\n";
    let par_map = "mk(n): range(0, 3000)\nr: range(0, 40) par-map(mk) map(head) foldl(+, 0)\n";
    for (limit, source) in [
        (48, letters.as_str()),
        (72, indices.as_str()),
        (100, par_map),
    ] {
        let (code, stdout, stderr) = run_with_heap_limit(limit, source, &[], &[]);
        assert_eq!(code, Some(0), "{limit} MiB, {source:.40}: {stderr}");
        assert!(stdout.contains("r: 0"), "{limit} MiB: {stdout}");
    }
}

/// A string larger than the heap limit is an error, not a panic (eu-tdelk).
#[test]
pub fn test_string_over_heap_limit_is_an_error() {
    let big = "x".repeat(17 << 20);
    let source = "{ import: \"t=text@big.txt\" }\nr: t = \"x\"\n";
    let (code, _, stderr) = run_with_heap_limit(16, source, &[("big.txt", &big)], &[]);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(
        stderr.contains("heap limit exceeded: a single value needs 18 MiB"),
        "{stderr}"
    );
}

/// `par-map` results that do not fit the parent's heap limit are reported as
/// that, not as a damaged arena, and the map is not run again (eu-tdelk).
/// The parent collects as it rebuilds them, so it stops at the limit rather than
/// at twice it (eu-xind0.24). How much is live then differs with and without a
/// prelude blob.
/// `EU_PP_STRICT` makes any fault in the parallel path an error of its own.
#[cfg(unix)]
#[test]
pub fn test_par_map_result_over_heap_limit_says_so() {
    let source = "mk(n): \"{n}\" repeat take(300)\n\
                  r: range(0, 400) par-map(mk) map(head) count\n";
    let envs = [("EU_PP_STRICT", "1"), ("EU_PP_WORKERS", "3")];
    let (code, _, stderr) = run_with_heap_limit(16, source, &[], &envs);
    assert_eq!(code, Some(1), "{stderr}");
    assert!(
        stderr.contains("MiB is needed after garbage collection, against a heap limit of 16 MiB"),
        "{stderr}"
    );
}

/// An io loop whose steps never reach a 500-tick poll: each io sub-run's
/// end-of-run collection must make the heap-limit check (eu-oaz72.91).
/// Without it the run collects at every step and never stops, so the
/// deadline fails it.
#[test]
pub fn test_error_487_io_loop_heap_limit_at_run_end() {
    let limits = tester::ErrorTestLimits {
        heap_limit_mib: 1,
        deadline: std::time::Duration::from_secs(60),
    };
    let opt = error_opts("487_io_loop_heap_limit_at_run_end.eu");
    let exit_code = tester::error_test_with_binary_and_limits(eu_binary(), &opt, &limits).unwrap();
    assert_eq!(exit_code, 0);
}

/// The limit on how deeply a type nests holds for the type as written, not for
/// what `eu` makes of it: a type rendered with more brackets, or with its
/// aliases expanded, is still read. Past the limit an alias is reported, as an
/// annotation is (eu-92f0m.11).
#[test]
pub fn test_types_near_the_nesting_limit() {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    let lists = |n: usize, of: &str| format!("{}{of}{}", "[".repeat(n), "]".repeat(n));
    // `A0` is 999 lists deep, and each alias after it 999 more.
    let aliases = |n: usize| {
        let entries: Vec<_> = (0..n)
            .map(|i| match i {
                0 => format!("A0: \"{}\"", lists(999, "number")),
                _ => format!("A{i}: \"{}\"", lists(999, &format!("A{}", i - 1))),
            })
            .collect();
        format!("{{ types: {{ {} }} }}\n\n", entries.join(" "))
    };
    let spec = |ty: &str| format!("t: s\"{ty}\"\nr: 1 match?(t as-spec)\n");
    // Rendered with brackets round each `any?`.
    let partials = format!("{}any{}", "[any → ".repeat(320), "?]".repeat(320));

    file("arrows.eu", &spec(&format!("{}a?", "a → ".repeat(998))));
    file("partials.eu", &spec(&partials));
    file(
        "annotation.eu",
        &format!("` {{ type: s\"{partials}\" }}\nx: \"no list\"\n"),
    );
    file(
        "round-trip.eu",
        &(aliases(2).replacen('{', "{ import: \"reflect.eu\"", 1)
            + "t: s\"A1\"\nr: (t to-data from-data) = t\n"),
    );
    file("expanded.eu", &(aliases(2) + &spec("A1")));
    // Brackets that only group, in a string made at run time.
    file(
        "from-data.eu",
        "{ import: \"reflect.eu\" }\n\n\
         brackets(c): repeat(c) take(200000) str.join-on(\"\")\n\
         open: brackets(\"(\")\nclose: brackets(\")\")\n\
         r: from-data([:t-var, \"{open}a{close}\"])\n",
    );
    file("too-deep-expanded.eu", &(aliases(3) + &spec("A2")));
    file(
        "too-deep-alias.eu",
        &format!(
            "{{ types: {{ Foo: \"{}\" }} }}\n\n` {{ type: \"Foo\" }}\nx: 1\n",
            lists(1_000, "number")
        ),
    );
    // Aliases expanded in a `type:` annotation: within the limit the type is
    // still checked, past it the annotation is ignored with a warning.
    let annotated = |n: usize| aliases(n) + &format!("` {{ type: \"A{}\" }}\nx: 1\n", n - 1);
    file("annotated.eu", &annotated(2));
    file("too-deep-annotated.eu", &annotated(2_000));
    // The old spelling `Dict(T)` has a warning of its own, which must not
    // take the place of the one that says the annotation is ignored.
    file(
        "too-deep-dict.eu",
        &(aliases(2_000) + "` { type: \"Dict(A1999)\" }\nx: {}\n"),
    );

    // Arguments, exit code, stdout, and parts of stderr (none: no stderr).
    let cases: [(&[&str], i32, &str, &[&str]); 11] = [
        (&["arrows.eu", "-e", "r"], 0, "---\nfalse\n", &[]),
        (&["partials.eu", "-e", "r"], 0, "---\nfalse\n", &[]),
        (
            &["check", "--strict", "annotation.eu"],
            1,
            "",
            &["expression type does not match annotation"],
        ),
        (&["round-trip.eu", "-e", "r"], 0, "---\ntrue\n", &[]),
        (&["expanded.eu", "-e", "r"], 0, "---\nfalse\n", &[]),
        (
            &["from-data.eu", "-e", "r"],
            1,
            "",
            &["from-data: invalid type string", "type nested too deeply"],
        ),
        (
            &["too-deep-expanded.eu", "-e", "r"],
            1,
            "",
            &[
                "more than 2000 levels, once its aliases are expanded",
                "too-deep-expanded.eu:3:4",
            ],
        ),
        (
            &["check", "--strict", "too-deep-alias.eu"],
            1,
            "",
            &["more than 1000 levels", "too-deep-alias.eu:1:17"],
        ),
        (
            &["check", "--strict", "annotated.eu"],
            1,
            "",
            &["expression type does not match annotation"],
        ),
        (
            &["too-deep-annotated.eu", "-e", "x"],
            0,
            "---\n1\n",
            &[
                "more than 2000 levels, once its aliases are expanded",
                "too-deep-annotated.eu:3:3",
            ],
        ),
        (
            &["too-deep-dict.eu", "-e", "x"],
            0,
            "---\n{}\n",
            &[
                "more than 2000 levels, once its aliases are expanded",
                "too-deep-dict.eu:3:3",
            ],
        ),
    ];
    for (args, code, stdout, stderr) in cases {
        let output = std::process::Command::new(eu_binary())
            .current_dir(dir.path())
            .args(args)
            .bounded_output();
        let err = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(code), "{args:?}:\n{err}");
        assert_eq!(String::from_utf8_lossy(&output.stdout), stdout, "{args:?}");
        assert_eq!(err.is_empty(), stderr.is_empty(), "{args:?}:\n{err}");
        for part in stderr {
            assert!(err.contains(part), "{args:?}: no {part:?} in:\n{err}");
        }
    }
}

/// Unit metadata is in scope of the prelude and of the inputs before it, and
/// a prelude named as an input only supplies names, whether the prelude is
/// compiled in or loaded from source (eu-onsdr, eu-92f0m.14).
///
/// From source, metadata using `+` stopped with "unresolved variable", and a
/// prelude named last was rendered. The type check merges the prelude in
/// both configurations, so it read `+` in metadata as an ordinary name and
/// counted a sum of 6,000 terms as nested over 10,000 levels deep.
#[test]
pub fn test_unit_metadata_and_named_prelude_in_both_prelude_modes() {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    let sum = |terms: usize| format!("{}\n", vec!["1"; terms].join(" + "));
    file("bare.eu", "1 + 2\n");
    file("long.eu", &sum(6_000));
    file("too-long.eu", &sum(10_100));
    file("meta.eu", "{ title: \"t\" num: 1 + 2 }\nx: 1\n");
    file("lib.eu", "base: 5\n");
    file("uses-lib.eu", "{ num: base }\nx: 1\n");
    file("sum.eu", "x: 1 + 2\n");
    file("k.yaml", "k: 1\n");
    // The literal alias holds beside a computed entry, so `total` mismatches.
    file(
        "alias.eu",
        "{ types: { Count: \"number\" Doc: \"a\" str.of } }\n\
         ` { type: \"Count\" }\ntotal: \"nope\"\n",
    );
    // `Tag` is a string the metadata uses, not an alias it declares.
    file("tag.eu", "Tag: \"number\"\n");
    file(
        "uses-tag.eu",
        "{ types: { Count: \"number\" Doc: Tag } }\n\
         ` { type: \"Tag\" }\ntotal: \"nope\"\n",
    );
    // An import inside `types:` declares aliases, beside a computed entry or
    // not, and also when the file is an input as well.
    file("shared.eu", "Count: \"number\"\n");
    let import = |entry: &str| {
        format!(
            "{{ types: {{ {{ import: \"shared.eu\" }} {entry} }} }}\n\
             ` {{ type: \"Count\" }}\ntotal: \"nope\"\n"
        )
    };
    file("import.eu", &import("Other: Count"));
    file("import-computed.eu", &import("Doc: Count str.of"));
    // So does a block that another is applied to.
    file(
        "applied.eu",
        "{ types: { Count: \"number\" }.{ Doc: Count str.of } }\n\
         ` { type: \"Count\" }\ntotal: \"nope\"\n",
    );
    let mismatch = "expected number, found \"nope\"";
    let leading = "the expression at the start of this file is taken as metadata";
    // A deprecated name is reported in metadata as it is elsewhere.
    file("old.eu", "` { deprecated: \"use new\" }\nold(x): x\n");
    file("uses-old.eu", "{ n: { m: old(3) } }\nx: 1\n");

    // Arguments, exit code, stdout, and a part of stderr (empty: no stderr).
    let cases: [(&[&str], i32, &str, &str); 17] = [
        (&["bare.eu"], 0, "---\n{}\n", leading),
        (&["check", "long.eu"], 0, "", leading),
        (&["too-long.eu"], 1, "", "expression nested too deeply"),
        (&["meta.eu"], 0, "---\nx: 1\n", ""),
        (&["check", "--strict", "alias.eu"], 1, "", mismatch),
        (&["check", "--strict", "import.eu"], 1, "", mismatch),
        (
            &["check", "--strict", "import-computed.eu"],
            1,
            "",
            mismatch,
        ),
        (
            &["check", "--strict", "shared.eu", "import-computed.eu"],
            1,
            "",
            mismatch,
        ),
        (&["check", "--strict", "applied.eu"], 1, "", mismatch),
        (
            &["check", "--strict", "old.eu", "uses-old.eu"],
            1,
            "",
            "'old' is deprecated: use new",
        ),
        (
            &["check", "--strict", "tag.eu", "uses-tag.eu"],
            1,
            "",
            "unknown type 'Tag'",
        ),
        (&["lib.eu", "uses-lib.eu"], 0, "---\nx: 1\n", ""),
        (&["k.yaml", "resource:prelude"], 0, "---\nk: 1\n", ""),
        (&["sum.eu", "resource:prelude"], 0, "---\nx: 3\n", ""),
        (&["resource:prelude", "k.yaml"], 0, "---\nk: 1\n", ""),
        (
            &["sum.eu", "resource:prelude", "-e", "x + 1"],
            0,
            "---\n4\n",
            "",
        ),
        (&["-Q", "sum.eu", "resource:prelude"], 0, "---\nx: 3\n", ""),
    ];
    for (args, code, stdout, stderr) in cases {
        for source_prelude in ["0", "1"] {
            let output = std::process::Command::new(eu_binary())
                .current_dir(dir.path())
                .env("EU_SOURCE_PRELUDE", source_prelude)
                .args(args)
                .bounded_output();
            let err = String::from_utf8_lossy(&output.stderr);
            let case = format!("{args:?} with EU_SOURCE_PRELUDE={source_prelude}");
            assert_eq!(output.status.code(), Some(code), "{case}:\n{err}");
            assert_eq!(String::from_utf8_lossy(&output.stdout), stdout, "{case}");
            if stderr.is_empty() {
                assert!(err.is_empty(), "{case}:\n{err}");
            } else {
                assert!(err.contains(stderr), "{case}:\n{err}");
            }
        }
    }
}

/// `--collect-as` works with the prelude compiled in, where it is not among
/// the units to merge; it panicked (eu-92f0m.12).
#[test]
pub fn test_collect_as() {
    let dir = tempfile::tempdir().expect("tempdir");
    let file = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    file("a.eu", "x: 1 inc\n");
    file("b.yaml", "y: 8\n");
    file("mini.eu", "twice(n): __MUL(n, 2)\n");
    file("c.eu", "{ prelude: \"mini.eu\" }\nz: twice(4)\n");

    let cases: [(&str, &[&str], &str); 8] = [
        (
            "list",
            &["-c", "in", "a.eu", "b.yaml"],
            "---\nin:\n  - x: 2\n  - y: 8\n",
        ),
        (
            "with an evaluand",
            &[
                "--collect-as",
                "in",
                "a.eu",
                "b.yaml",
                "-e",
                "in map(keys) count",
            ],
            "---\n2\n",
        ),
        (
            "named",
            &["-c", "in", "--name-inputs", "a.eu", "b.yaml"],
            "---\nin:\n  a.eu:\n    x: 2\n  b.yaml:\n    y: 8\n",
        ),
        (
            "prelude selection",
            &["-c", "in", "c.eu"],
            "---\nin:\n  - z: 8\n",
        ),
        (
            "prelude selection with no default",
            &["-Q", "-c", "in", "c.eu"],
            "---\nin:\n  - z: 8\n",
        ),
        (
            "the prelude itself collected",
            &[
                "-c",
                "in",
                "b.yaml",
                "resource:prelude",
                "-e",
                "6 (in second lookup(:inc))",
            ],
            "---\n7\n",
        ),
        (
            "the prelude itself collected with no default",
            &[
                "-Q",
                "-c",
                "in",
                "b.yaml",
                "resource:prelude",
                "-e",
                "__LOOKUP(:y, __HEAD(in))",
            ],
            "---\n8\n",
        ),
        (
            "the prelude itself collected beside a prelude selection",
            &[
                "-Q",
                "-c",
                "in",
                "c.eu",
                "resource:prelude",
                "-e",
                "__LOOKUP(:z, __HEAD(in))",
            ],
            "---\n8\n",
        ),
    ];
    for (name, args, expected) in cases {
        let output = std::process::Command::new(eu_binary())
            .args(args)
            .current_dir(dir.path())
            .stdin(std::process::Stdio::null())
            .bounded_output();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(0), "{name}: {stderr}");
        assert_eq!(String::from_utf8_lossy(&output.stdout), expected, "{name}");
    }
}

/// Linear algebra: rref, rref-tol and solve on known systems (eu-zgpj0).
#[test]
pub fn test_344_linalg() {
    run_test(&opts("344_linalg.eu"));
}

/// A sum of 10,001 terms: `test_nested_too_deeply` has the other shapes.
#[test]
pub fn test_error_488_nested_too_deeply() {
    run_error_test(&error_opts("488_nested_too_deeply.eu"));
}

/// An expression nested past the depth limit is a located error, not a stack
/// overflow (eu-92f0m.7). The programs are generated, as each would be tens of
/// kilobytes of one repeated term.
#[test]
pub fn test_nested_too_deeply() {
    const LEVELS: usize = 30_000;
    // Each program declares `r` as `open` repeated, `1`, then `close`
    // repeated, and must report the given line and column: the operator,
    // operand or bracket at which the limit is passed.
    let cases = [
        ("sum", "1 + ", "", "1:40002"),
        ("right-associative", "1 ‖ ", "", "1:40006"),
        ("prefix", "∸ ", "", "1:20004"),
        ("pipeline", "", " inc", "1:40002"),
        ("parens", "(", ")", "1:10004"),
        ("unclosed parens", "(", "", "1:10004"),
        ("lists", "[", "]", "1:10004"),
        ("blocks", "{a: ", "}", "1:40004"),
        ("calls", "inc(", ")", "1:40007"),
    ];
    for (name, open, close, location) in cases {
        let source = format!("r: {}1{}\n", open.repeat(LEVELS), close.repeat(LEVELS));
        assert_nested_too_deeply(name, &source, location);
    }

    // At the limit, and one level past it. When that level is the expression
    // as a whole, the error is at its start, not at something wrapped around
    // it. Long sums make up the depth: 10,000 brackets or steps take too long
    // here. A monadic block is one level itself, and two for each step.
    let sum = |terms: usize| format!("{}1", "1 + ".repeat(terms - 1));
    let list = |terms| format!("r: {}{}{}\n", "[".repeat(100), sum(terms), "]".repeat(100));
    let steps: String = (0..49).map(|i| format!("a{i}: 1\n")).collect();
    let monadic = |terms| format!("r: {{ :let\n{steps}a49: {}\n}}.a0\n", sum(terms));
    assert_not_nested_too_deeply("sum at the limit", &format!("r: {}\n", sum(10_000)));
    assert_not_nested_too_deeply("list at the limit", &list(9_900));
    assert_not_nested_too_deeply("monadic block at the limit", &monadic(9_899));
    let source = format!("r: {}\n", sum(10_001));
    assert_nested_too_deeply("sum just too deep", &source, "1:40002");
    assert_nested_too_deeply("list just too deep", &list(9_901), "1:4");
    assert_nested_too_deeply("monadic block just too deep", &monadic(9_900), "1:4");

    // Each step of a monadic block is nested inside the one before.
    let steps: String = (0..LEVELS).map(|i| format!("a{i}: 1\n")).collect();
    let source = format!("r: {{ :let\n{steps}}}.a0\n");
    assert_nested_too_deeply("monadic block", &source, "5001:1");

    // So is each list in a step's pattern: 102 levels a step.
    let (open, close) = ("[".repeat(100), "]".repeat(100));
    let steps: String = (0..100)
        .map(|i| format!("{open}a{i}{close}: 1\n"))
        .collect();
    let source = format!("r: {{ :let\n{steps}}}.a0\n");
    assert_nested_too_deeply("patterns in a monadic block", &source, "100:1");
}

/// Run `eu` with `args` on a file holding `source`.
fn run_on_generated_source(name: &str, source: &str, args: &[&str]) -> std::process::Output {
    let slug = name.replace(' ', "-");
    let file = format!("eu-nested-{}-{slug}.eu", std::process::id());
    let path = std::env::temp_dir().join(file);
    std::fs::write(&path, source).unwrap();
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(args).arg(&path);
    let output = run_with_deadline(cmd, std::time::Duration::from_secs(120));
    std::fs::remove_file(&path).unwrap();
    output.unwrap_or_else(|| panic!("{name}: no result within 120 s"))
}

/// `source` gets through the pass that applies the limit. It is not run, as
/// the passes after that take too long on it.
fn assert_not_nested_too_deeply(name: &str, source: &str) {
    let output = run_on_generated_source(name, source, &["dump", "cooked"]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let shown: String = stderr.chars().take(400).collect();
    assert_eq!(output.status.code(), Some(0), "{name}: {shown}");
}

fn assert_nested_too_deeply(name: &str, source: &str, location: &str) {
    let output = run_on_generated_source(name, source, &[]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    // A line is tens of kilobytes long, so show only the start of each.
    let shown: Vec<String> = stderr
        .lines()
        .map(|l| l.chars().take(200).collect())
        .collect();
    assert_eq!(output.status.code(), Some(1), "{name}: {shown:#?}");
    assert!(
        stderr.contains("expression nested too deeply: more than 10000 levels"),
        "{name}: {shown:#?}"
    );
    assert!(
        stderr.contains(&format!(".eu:{location}\n")),
        "{name}: expected {location} in {shown:#?}"
    );
}

/// A list nested past the output limit when it is evaluated:
/// `test_output_nested_too_deeply` has the other formats.
#[test]
pub fn test_error_489_output_nested_too_deeply() {
    run_error_test(&error_opts("489_output_nested_too_deeply.eu"));
}

/// A block that contains itself, in the default format.
#[test]
pub fn test_error_490_output_contains_itself() {
    run_error_test(&error_opts("490_output_contains_itself.eu"));
}

/// The same, with no target selected: no unrelated declaration is blamed.
#[test]
pub fn test_error_491_output_nested_no_target() {
    run_error_test(&error_opts("491_output_nested_no_target.eu"));
}

/// A type more than 1,000 levels deep is refused: one of 200,000 overflowed
/// the native stack (eu-92f0m.11).
#[test]
pub fn test_error_492_type_nested_too_deeply() {
    run_error_test(&error_opts("492_type_nested_too_deeply.eu"));
}

/// Imported data more than 10,000 levels deep is refused at the place in its
/// file, not by a parser that has overflowed the stack (eu-szq54).
#[test]
pub fn test_error_493_import_nested_too_deeply() {
    run_error_test(&error_opts("493_import_nested_too_deeply.eu"));
}

/// The binds of monadic blocks inside each other count together. Each block
/// was limited alone, so what they made was built before it was refused, which
/// was slow here and overflowed the stack of the WASM build (eu-szq54).
#[test]
pub fn test_error_494_nested_binds_too_deep() {
    run_error_test(&error_opts("494_nested_binds_too_deep.eu"));
}

/// Every format that builds the value before writing it takes 10,000 levels of
/// lists and blocks and refuses one more, where unlimited nesting overflowed
/// the stack or ran out of memory (eu-92f0m.10).
#[test]
pub fn test_output_nested_too_deeply() {
    // Besides those `nest` makes there is one more level: the unit's own
    // block, or in html, which renders `r`, the innermost attribute block.
    const LEVELS: usize = 9_999;
    let list = "[acc]";
    let cases: [(&str, &[&str], &str); 7] = [
        ("yaml", &[], list),
        ("json", &[], list),
        ("toml", &[], list),
        ("edn", &[], list),
        ("eu", &[], list),
        ("edn", &[], "{a: acc}"),
        ("html", &["-e", "r"], "[:b, {}, acc]"),
    ];
    std::thread::scope(|scope| {
        for (format, args, wrap) in cases {
            scope.spawn(move || {
                let at_limit = render_nested(format, args, wrap, LEVELS);
                assert_eq!(at_limit.0, Some(0), "{format} {wrap}: {}", at_limit.1);
                let past_limit = render_nested(format, args, wrap, LEVELS + 1);
                assert_eq!(past_limit.0, Some(1), "{format} {wrap}: {}", past_limit.1);
                assert!(
                    past_limit.1.contains("the value is nested too deeply"),
                    "{format} {wrap}: {}",
                    past_limit.1
                );
            });
        }
    });
}

/// Render `1` wrapped `levels` times, returning the exit code and stderr.
fn render_nested(format: &str, args: &[&str], wrap: &str, levels: usize) -> (Option<i32>, String) {
    let slug = if wrap.starts_with('{') {
        "block"
    } else {
        "list"
    };
    let file = format!("eu-out-{}-{format}-{slug}-{levels}.eu", std::process::id());
    let path = std::env::temp_dir().join(file);
    let source =
        format!("nest(n, acc): (n = 0) then(acc, nest(n - 1, {wrap}))\nr: nest({levels}, 1)\n");
    std::fs::write(&path, source).unwrap();
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["-x", format]).args(args).arg(&path);
    let output = run_with_deadline(cmd, std::time::Duration::from_secs(120));
    std::fs::remove_file(&path).unwrap();
    let output = output.unwrap_or_else(|| panic!("{format} {wrap}: no result within 120 s"));
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    (output.status.code(), stderr)
}

/// The values YAML aliases stand for are counted, not only the text.
#[test]
pub fn test_error_531_yaml_too_many_aliased_values() {
    run_error_test(&error_opts("531_yaml_too_many_aliased_values.eu"));
}

/// More arguments than the engine can count are refused, with the limit
/// stated. `173_direct_app_dispatch.eu` tests calls that just fit.
#[test]
pub fn test_error_540_too_many_call_arguments() {
    run_error_test(&error_opts("540_too_many_call_arguments.eu"));
}

#[test]
pub fn test_error_541_too_many_parameters() {
    run_error_test(&error_opts("541_too_many_parameters.eu"));
}

#[test]
pub fn test_error_542_partial_application_too_many_pending() {
    run_error_test(&error_opts("542_partial_application_too_many_pending.eu"));
}

#[test]
pub fn test_error_543_partial_application_too_many_supplied() {
    run_error_test(&error_opts("543_partial_application_too_many_supplied.eu"));
}

#[test]
pub fn test_error_544_running_sum_overflow() {
    run_error_test(&error_opts("544_running_sum_overflow.eu"));
}

#[test]
pub fn test_error_545_float_overflow() {
    run_error_test(&error_opts("545_float_overflow.eu"));
}

#[test]
pub fn test_error_546_negative_power_of_zero() {
    run_error_test(&error_opts("546_negative_power_of_zero.eu"));
}

#[test]
pub fn test_error_547_transpose_ragged_rows() {
    run_error_test(&error_opts("547_transpose_ragged_rows.eu"));
}

#[test]
pub fn test_error_548_local_time_skipped() {
    run_error_test(&error_opts("548_local_time_skipped.eu"));
}

#[test]
pub fn test_error_549_date_seconds_out_of_range() {
    run_error_test(&error_opts("549_date_seconds_out_of_range.eu"));
}

#[test]
pub fn test_error_550_pp_array_not_serialisable() {
    run_error_test(&error_opts("550_pp_array_not_serialisable.eu"));
}

#[test]
pub fn test_error_551_shift_left_overflow() {
    run_error_test(&error_opts("551_shift_left_overflow.eu"));
}

#[test]
pub fn test_error_552_array_too_many_dimensions() {
    run_error_test(&error_opts("552_array_too_many_dimensions.eu"));
}

#[test]
pub fn test_error_553_array_of_too_many_dimensions() {
    run_error_test(&error_opts("553_array_of_too_many_dimensions.eu"));
}

#[test]
pub fn test_error_554_array_stack_too_many_dimensions() {
    run_error_test(&error_opts("554_array_stack_too_many_dimensions.eu"));
}

#[test]
pub fn test_error_555_dict_equality_evaluates_values() {
    run_error_test(&error_opts("555_dict_equality_evaluates_values.eu"));
}

#[test]
pub fn test_error_566_colon_in_list() {
    run_error_test(&error_opts("566_colon_in_list.eu"));
}

#[test]
pub fn test_error_567_unterminated_list() {
    run_error_test(&error_opts("567_unterminated_list.eu"));
}

#[test]
pub fn test_error_568_unterminated_list_argument() {
    run_error_test(&error_opts("568_unterminated_list_argument.eu"));
}

#[test]
pub fn test_error_569_unterminated_string_quote_only() {
    run_error_test(&error_opts("569_unterminated_string_quote_only.eu"));
}

#[test]
pub fn test_error_570_unterminated_symbol() {
    run_error_test(&error_opts("570_unterminated_symbol.eu"));
}

#[test]
pub fn test_error_571_unterminated_cstring_escaped_quote() {
    run_error_test(&error_opts("571_unterminated_cstring_escaped_quote.eu"));
}

#[test]
pub fn test_error_572_number_without_decimals() {
    run_error_test(&error_opts("572_number_without_decimals.eu"));
}

#[test]
pub fn test_error_600_stream_imported_twice() {
    run_error_test(&error_opts("600_stream_imported_twice.eu"));
}

#[test]
pub fn test_error_556_integer_literal_too_large() {
    run_error_test(&error_opts("556_integer_literal_too_large.eu"));
}

#[test]
pub fn test_error_557_negative_integer_literal_too_large() {
    run_error_test(&error_opts("557_negative_integer_literal_too_large.eu"));
}

#[test]
pub fn test_error_558_json_integer_too_large() {
    run_error_test(&error_opts("558_json_integer_too_large.eu"));
}

#[test]
pub fn test_error_559_yaml_hex_integer_too_large() {
    run_error_test(&error_opts("559_yaml_hex_integer_too_large.eu"));
}

#[test]
pub fn test_error_573_jsonl_integer_too_large() {
    run_error_test(&error_opts("573_jsonl_integer_too_large.eu"));
}

#[test]
pub fn test_error_574_edn_integer_too_large() {
    run_error_test(&error_opts("574_edn_integer_too_large.eu"));
}

#[test]
pub fn test_error_630_toml_list_at_top() {
    run_error_test(&error_opts("630_toml_list_at_top.eu"));
}

#[test]
pub fn test_error_631_jsonl_two_values() {
    run_error_test(&error_opts("631_jsonl_two_values.eu"));
}

#[test]
pub fn test_error_575_toml_integer_too_large() {
    run_error_test(&error_opts("575_toml_integer_too_large.eu"));
}

#[test]
pub fn test_error_576_jsonl_stream_integer_too_large() {
    run_error_test(&error_opts("576_jsonl_stream_integer_too_large.eu"));
}

/// Sorting does not depend on the order of its input: a list already in order,
/// or in reverse, takes no more than a few times the ticks of a shuffled one.
/// Taking the first element as a pivot made each cost the square or more.
#[test]
pub fn test_071_sorted_input_is_not_slow() {
    let ticks = |binding| ticks_for_binding("071_sorting_lists.eu", binding);
    let shuffled = ticks("sort-shuffled");
    for binding in ["sort-ascending", "sort-descending"] {
        let sorted = ticks(binding);
        assert!(
            sorted < shuffled * 2,
            "{binding} took {sorted} ticks, a shuffled list {shuffled}"
        );
    }
    let double = ticks("sort-twice-as-many");
    assert!(
        double < shuffled * 3,
        "twice the list took {double} ticks, against {shuffled}"
    );
}

/// The checker types the value of a bind once, so binds nested in the value
/// of a bind do not each double the time.
#[test]
pub fn test_check_nested_binds_in_time() {
    let mut source = "io.return(1)".to_string();
    for i in 0..60 {
        source = format!("{{ :io r{i}: {source} }}.r{i}");
    }
    let path = std::env::temp_dir().join(format!("eu-binds-{}.eu", std::process::id()));
    std::fs::write(&path, format!("x: {source}\n")).unwrap();
    let mut cmd = std::process::Command::new(eu_binary());
    cmd.args(["check", "--strict"]).arg(&path);
    let output = run_with_deadline(cmd, std::time::Duration::from_secs(120));
    std::fs::remove_file(&path).unwrap();
    let output = output.expect("eu check finishes within 120 s");
    assert!(output.status.success(), "{output:?}");
}

/// Every command that reads a file refuses one that is too long, before
/// reading it. The file has a length but no contents.
#[cfg(unix)]
#[test]
pub fn test_a_file_that_is_too_long_is_refused() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("long.eu");
    let file = std::fs::File::create(&path).unwrap();
    file.set_len((1 << 30) + 1).unwrap();
    for command in ["run", "check", "fmt", "doc"] {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.arg(command).arg(&path);
        let output = run_with_deadline(cmd, std::time::Duration::from_secs(120)).unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "{command}");
        assert!(
            stderr.contains("longer than 1024 MiB"),
            "{command}: {stderr}"
        );
    }
}

/// `eu explain` says what a run would do and evaluates nothing.
#[test]
pub fn test_explain_does_not_evaluate() {
    let path = "tests/harness/errors/009_panic.eu";
    let run = |args: &[&str]| {
        let mut cmd = std::process::Command::new(eu_binary());
        cmd.args(args).arg(path);
        run_with_deadline(cmd, std::time::Duration::from_secs(120)).expect("eu finishes")
    };
    assert!(
        !run(&["run"]).status.success(),
        "the fixture fails when run"
    );
    let explained = run(&["explain"]);
    let stdout = String::from_utf8_lossy(&explained.stdout);
    assert!(explained.status.success(), "{explained:?}");
    assert!(
        stdout.contains("Eucalypt will evaluate the inputs"),
        "{stdout}"
    );
    assert!(stdout.contains(path), "{stdout}");
}

#[test]
pub fn test_typecheck_240_metadata_wrong_values() {
    run_typecheck_test("240_metadata_wrong_values.eu");
}

#[test]
pub fn test_typecheck_241_metadata_near_misses() {
    run_typecheck_test("241_metadata_near_misses.eu");
}

#[test]
pub fn test_typecheck_242_metadata_of_your_own() {
    run_typecheck_test("242_metadata_of_your_own.eu");
}

#[test]
pub fn test_typecheck_243_deprecated_false() {
    run_typecheck_test("243_deprecated_false.eu");
}

#[test]
pub fn test_typecheck_244_leading_comparison() {
    run_typecheck_test("244_leading_comparison.eu");
}

#[test]
pub fn test_typecheck_245_leading_list() {
    run_typecheck_test("245_leading_list.eu");
}

#[test]
pub fn test_typecheck_246_leading_blocks() {
    run_typecheck_test("246_leading_blocks.eu");
}

#[test]
pub fn test_typecheck_247_leading_expression_in_block() {
    run_typecheck_test("247_leading_expression_in_block.eu");
}

#[test]
pub fn test_typecheck_248_leading_metadata_accepted() {
    run_typecheck_test("248_leading_metadata_accepted.eu");
}

#[test]
pub fn test_typecheck_249_leading_monadic_result() {
    run_typecheck_test("249_leading_monadic_result.eu");
}

#[test]
pub fn test_typecheck_251_deprecated_messages() {
    run_typecheck_test("251_deprecated_messages.eu");
}

#[test]
pub fn test_356_data_import_details() {
    run_test(&opts("356_data_import_details.eu"));
}

#[test]
pub fn test_358_import_rules() {
    run_test(&opts("358_import_rules.eu"));
}

#[test]
pub fn test_357_written_forms() {
    run_test(&opts("357_written_forms.eu"));
}

#[test]
pub fn test_error_560_yaml_several_documents() {
    run_error_test(&error_opts("560_yaml_several_documents.eu"));
}

#[test]
pub fn test_error_561_yaml_infinity() {
    run_error_test(&error_opts("561_yaml_infinity.eu"));
}

#[test]
pub fn test_error_562_nested_past_yaml_parser() {
    run_error_test(&error_opts("562_nested_past_yaml_parser.eu"));
}

#[test]
pub fn test_error_563_malformed_jsonl_import() {
    run_error_test(&error_opts("563_malformed_jsonl_import.eu"));
}

#[test]
pub fn test_typecheck_252_monad_type_in_any_string() {
    run_typecheck_test("252_monad_type_in_any_string.eu");
}

/// A library that two inputs import is desugared for each of them, but a
/// mistake in its metadata is one mistake.
#[test]
pub fn test_metadata_mistake_in_shared_import_warns_once() {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("lib.eu"), "` { precedance: 3 }\nq: 1\n").unwrap();
    std::fs::write(dir.path().join("in1.eu"), "{ import: \"lib.eu\" }\na: q\n").unwrap();
    std::fs::write(dir.path().join("in2.eu"), "{ import: \"lib.eu\" }\nb: q\n").unwrap();
    for args in [
        &["check", "in1.eu", "in2.eu"][..],
        &["in1.eu", "in2.eu"][..],
    ] {
        let output = std::process::Command::new(eu_binary())
            .args(args)
            .current_dir(dir.path())
            .bounded_output();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(
            stderr.matches("'precedance'").count(),
            1,
            "{args:?}: {stderr}"
        );
    }
}

/// `eu doc` marks as deprecated just what `eu` warns about, with the same
/// message, however the metadata is written.
#[test]
pub fn test_doc_and_check_agree_on_deprecation() {
    let metadata = [
        "{ doc: \"D\" deprecated: true }",
        "{ doc: \"D\" deprecated: false }",
        "{ doc: \"D\" deprecated: (false) }",
        "{ doc: \"D\" deprecated: (true) }",
        "{ doc: \"D\" deprecated: null }",
        "{ doc: \"D\" deprecated: 3 }",
        "{ doc: \"D\" deprecated: [1] }",
        "{ doc: \"D\" deprecated: {a: 1} }",
        "{ doc: \"D\" deprecated: 1 + 2 }",
        "{ doc: \"D\" deprecated: \"m\" }",
        "{ doc: \"D\" deprecated: (\"m\") }",
        "{ doc: \"D\" deprecated: r\"m\" }",
        "{ doc: \"D\" deprecated: c\"m \\\"q\\\"\" }",
        "{ doc: \"D\" deprecated: s\"m\" }",
        "{ doc: \"D\" deprecated: :m }",
        "{ doc: \"D\" deprecated: \"m {{n}}\" }",
        "{ doc: \"D\" deprecated: r\"m {{n}}\" }",
        "{ doc: \"D\" deprecated: \"m {n}\" }",
        "{ doc: \"D\" replaced-by: \"m\" }",
        "{ doc: \"D\" replaced-by: r\"m\" }",
        "{ doc: \"D\" replaced-by: c\"m\" }",
        "{ doc: \"D\" replaced-by: s\"m\" }",
        "{ doc: \"D\" replaced-by: (:m) }",
        "{ doc: \"D\" replaced-by: n }",
        "{ doc: \"D\" deprecated: false replaced-by: \"m\" }",
        "{ doc: \"D\" deprecated: 3 replaced-by: \"m\" }",
        "{ doc: \"D\" 'deprecated': true }",
        "{ doc: \"D\" 'replaced-by': \"m\" }",
        "({ doc: \"D\" deprecated: true })",
        "(({ doc: \"D\" replaced-by: \"m\" }))",
        ":deprecated",
        "(:deprecated)",
    ];
    let mut source = "n: 1\n".to_string();
    for (i, entry) in metadata.iter().enumerate() {
        source.push_str(&format!("` {entry}\nold{i}(x): x\nuse{i}: old{i}(1)\n"));
    }
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("a.eu"), source).unwrap();
    let run = |command: &str| {
        std::process::Command::new(eu_binary())
            .args([command, "a.eu"])
            .current_dir(dir.path())
            .bounded_output()
    };
    let check = String::from_utf8_lossy(&run("check").stderr).to_string();
    let doc = String::from_utf8_lossy(&run("doc").stdout).to_string();

    let mut deprecated = 0;
    for (i, entry) in metadata.iter().enumerate() {
        let warned = check
            .split_once(&format!("'old{i}' is deprecated"))
            .map(|(_, rest)| {
                rest.lines()
                    .next()
                    .unwrap_or_default()
                    .trim_end_matches("\u{1b}[0m")
            });
        let section = doc
            .split_once(&format!("`old{i}("))
            .map(|(_, rest)| rest.split("\n### ").next().unwrap_or_default())
            .unwrap_or_else(|| panic!("old{i} is not in: {doc}"));
        let marked = section.lines().find(|line| line.contains("Deprecated"));
        assert_eq!(
            warned.is_some(),
            marked.is_some(),
            "{entry}: {warned:?} {marked:?}"
        );
        if let (Some(warned), Some(marked)) = (warned, marked) {
            deprecated += 1;
            let expected = if entry.contains("replaced-by") {
                "**Deprecated.** Use `m` instead.".to_string()
            } else if let Some(message) = warned.strip_prefix(": ") {
                format!("**Deprecated:** {message}")
            } else {
                "**Deprecated.**".to_string()
            };
            assert_eq!(marked, expected, "{entry}: {warned:?}");
        }
    }
    assert_eq!(deprecated, 23);
}

#[test]
pub fn test_typecheck_253_metadata_in_parentheses() {
    run_typecheck_test("253_metadata_in_parentheses.eu");
}

/// Test 264: `first`, `second`, `key` and `value` given as functions over pairs
#[test]
pub fn test_typecheck_264_projections_over_pairs() {
    run_typecheck_test("264_projections_over_pairs.eu");
}

/// Test 254: a list, whose length its type does not say, given for a tuple
#[test]
pub fn test_typecheck_254_list_where_tuple_wanted() {
    run_typecheck_test("254_list_where_tuple_wanted.eu");
}

/// Test 256: calls and annotations take the same lists for tuples and prefix lists,
/// and a type variable widens to take in lists of different lengths
#[test]
pub fn test_typecheck_256_list_lengths() {
    run_typecheck_test("256_list_lengths.eu");
}

#[test]
pub fn test_typecheck_257_dot_lookup_on_non_block() {
    run_typecheck_test("257_dot_lookup_on_non_block.eu");
}

#[test]
pub fn test_typecheck_258_lens_composition() {
    run_typecheck_test("258_lens_composition.eu");
}

/// A number where a string function takes a string: an error that says so, with a code and a place.
#[test]
pub fn test_error_601_wrong_argument_string() {
    run_error_test(&error_opts("601_wrong_argument_string.eu"));
}

/// A function where a string function takes a string: an error that says so, with a code and a place.
#[test]
pub fn test_error_602_wrong_argument_string_function() {
    run_error_test(&error_opts("602_wrong_argument_string_function.eu"));
}

/// A number in a list of strings: an error that says so, with a code and a place.
#[test]
pub fn test_error_603_wrong_argument_string_list() {
    run_error_test(&error_opts("603_wrong_argument_string_list.eu"));
}

/// A string where a symbol names the format: an error that says so, with a code and a place.
#[test]
pub fn test_error_604_wrong_argument_symbol() {
    run_error_test(&error_opts("604_wrong_argument_symbol.eu"));
}

/// A number where a date-time is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_605_wrong_argument_datetime() {
    run_error_test(&error_opts("605_wrong_argument_datetime.eu"));
}

/// A string where a number is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_606_wrong_argument_code_point() {
    run_error_test(&error_opts("606_wrong_argument_code_point.eu"));
}

/// A string where a bitwise function takes a number: an error that says so, with a code and a place.
#[test]
pub fn test_error_607_wrong_argument_bitwise() {
    run_error_test(&error_opts("607_wrong_argument_bitwise.eu"));
}

/// A number where a set is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_608_wrong_argument_set() {
    run_error_test(&error_opts("608_wrong_argument_set.eu"));
}

/// A list where a dict is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_609_wrong_argument_dict() {
    run_error_test(&error_opts("609_wrong_argument_dict.eu"));
}

/// A list where an array is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_610_wrong_argument_array() {
    run_error_test(&error_opts("610_wrong_argument_array.eu"));
}

/// A list where a vec is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_611_wrong_argument_vec() {
    run_error_test(&error_opts("611_wrong_argument_vec.eu"));
}

/// A list where a vec index is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_612_wrong_argument_vec_index() {
    run_error_test(&error_opts("612_wrong_argument_vec_index.eu"));
}

/// A string in a list of numbers: an error that says so, with a code and a place.
#[test]
pub fn test_error_613_wrong_argument_number_list() {
    run_error_test(&error_opts("613_wrong_argument_number_list.eu"));
}

/// A number where a list of numbers is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_614_wrong_argument_not_a_list() {
    run_error_test(&error_opts("614_wrong_argument_not_a_list.eu"));
}

/// A function where a graph's size is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_615_wrong_argument_graph() {
    run_error_test(&error_opts("615_wrong_argument_graph.eu"));
}

/// A number where a random number stream is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_616_wrong_argument_random_stream() {
    run_error_test(&error_opts("616_wrong_argument_random_stream.eu"));
}

/// A function where a list is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_617_wrong_argument_head() {
    run_error_test(&error_opts("617_wrong_argument_head.eu"));
}

/// A random integer below 0 cannot be drawn: the bound is refused, not taken as 1.
#[test]
pub fn test_error_618_random_int_bound_zero() {
    run_error_test(&error_opts("618_random_int_bound_zero.eu"));
}

/// The bound of a random integer is refused, not rounded, when it is a fraction.
#[test]
pub fn test_error_619_random_int_bound_fraction() {
    run_error_test(&error_opts("619_random_int_bound_fraction.eu"));
}

/// Nothing can be chosen from an empty list, and the error says that.
#[test]
pub fn test_error_620_random_choice_empty() {
    run_error_test(&error_opts("620_random_choice_empty.eu"));
}

/// A vec where a string function takes a string.
#[test]
pub fn test_error_621_wrong_argument_vec_for_string() {
    run_error_test(&error_opts("621_wrong_argument_vec_for_string.eu"));
}

/// A vec where a list of numbers is taken.
#[test]
pub fn test_error_622_wrong_argument_vec_for_list() {
    run_error_test(&error_opts("622_wrong_argument_vec_for_list.eu"));
}

/// A set where a date-time is taken.
#[test]
pub fn test_error_623_wrong_argument_set_for_datetime() {
    run_error_test(&error_opts("623_wrong_argument_set_for_datetime.eu"));
}

/// An array where true or false is taken.
#[test]
pub fn test_error_624_wrong_argument_array_for_boolean() {
    run_error_test(&error_opts("624_wrong_argument_array_for_boolean.eu"));
}

/// A bound over the largest integer is refused, and the error gives the limit.
#[test]
pub fn test_error_625_random_int_bound_too_large() {
    run_error_test(&error_opts("625_random_int_bound_too_large.eu"));
}

/// A number where type data is taken: an error that says so, with a code and a place.
#[test]
pub fn test_error_626_wrong_argument_type_data() {
    run_error_test(&error_opts("626_wrong_argument_type_data.eu"));
}

/// A datetime literal, whose box has an unevaluated content, where type data is
/// taken: the same error as any other value.
#[test]
pub fn test_error_627_wrong_argument_datetime_for_type_data() {
    run_error_test(&error_opts("627_wrong_argument_datetime_for_type_data.eu"));
}

/// Type data where text is made: an error that calls it type data.
#[test]
pub fn test_error_641_type_data_as_text() {
    run_error_test(&error_opts("641_type_data_as_text.eu"));
}

/// `elements` of something that is not a block names both types.
#[test]
pub fn test_error_651_elements_of_a_list() {
    run_error_test(&error_opts("651_elements_of_a_list.eu"));
}

/// So does a function built on `elements`, given a native value.
#[test]
pub fn test_error_652_keys_of_a_set() {
    run_error_test(&error_opts("652_keys_of_a_set.eu"));
}

/// The error is at the call, not where its argument was written.
#[test]
pub fn test_error_653_keys_of_a_date_from_elsewhere() {
    run_error_test(&error_opts("653_keys_of_a_date_from_elsewhere.eu"));
}

/// Nor where its argument was computed.
#[test]
pub fn test_error_654_values_of_a_computed_list() {
    run_error_test(&error_opts("654_values_of_a_computed_list.eu"));
}

/// A `.` lookup that worked is not blamed in a note.
#[test]
pub fn test_error_655_elements_of_a_looked_up_number() {
    run_error_test(&error_opts("655_elements_of_a_looked_up_number.eu"));
}

/// The same where the location is borrowed from the trace.
#[test]
pub fn test_error_656_map_values_of_a_looked_up_number() {
    run_error_test(&error_opts("656_map_values_of_a_looked_up_number.eu"));
}

/// A `.` lookup that failed inside a section still is.
#[test]
pub fn test_error_657_section_lookup_on_a_number() {
    run_error_test(&error_opts("657_section_lookup_on_a_number.eu"));
}

/// An error in one declaration is not blamed on another.
#[test]
pub fn test_error_658_failure_beside_another_declaration() {
    run_error_test(&error_opts("658_failure_beside_another_declaration.eu"));
}

/// A section that is never applied is not blamed in a note.
#[test]
pub fn test_error_659_map_values_with_a_section() {
    run_error_test(&error_opts("659_map_values_with_a_section.eu"));
}

/// Nor is a `.` lookup of the result of the call that failed.
#[test]
pub fn test_error_660_elements_then_a_lookup() {
    run_error_test(&error_opts("660_elements_then_a_lookup.eu"));
}

/// Nor is a lone anaphor, when another argument is the function at fault.
#[test]
pub fn test_error_661_function_beside_a_lone_anaphor() {
    run_error_test(&error_opts("661_function_beside_a_lone_anaphor.eu"));
}

/// A clause, which has no type of its own, is named too.
#[test]
pub fn test_error_662_keys_of_a_clause() {
    run_error_test(&error_opts("662_keys_of_a_clause.eu"));
}

/// `//=!` on an expression that has a value (eu-oaz72.89).
#[test]
pub fn test_error_689_expect_error_but_value() {
    run_error_test(&error_opts("689_expect_error_but_value.eu"));
}

/// `//=!` on an expression that raises an error other than the one expected
/// (eu-oaz72.89).
#[test]
pub fn test_error_690_expect_error_but_another() {
    run_error_test(&error_opts("690_expect_error_but_another.eu"));
}

/// A value that failed inside `//=!` raises its own error when it is used
/// again, located where it was raised (eu-oaz72.89).
#[test]
pub fn test_error_691_failed_value_read_again() {
    run_error_test(&error_opts("691_failed_value_read_again.eu"));
}

/// A stream whose malformed record was caught by `//=!` raises the same error
/// when it is read again, rather than going on past the record. An assertion
/// that failed inside `//=!` is not reported (eu-oaz72.89).
#[test]
pub fn test_error_692_failed_stream_read_again() {
    run_error_test(&error_opts("692_failed_stream_read_again.eu"));
}

#[test]
pub fn test_360_loop_state_retention() {
    run_test(&opts("360_loop_state_retention.eu"));
}

/// eu-awt2c: the value a built-in returns keeps nothing of the call that made
/// it, so a loop whose state it is needs no more heap than `state-add`, whose
/// state was always flat. Before the fix every other loop peaked at between
/// 1,690 and 7,675 blocks for 100,000 steps, against 1,033.
#[test]
pub fn test_360_loop_keeps_only_its_last_state() {
    let file = "360_loop_state_retention.eu";
    let peak = |shape: &str| stat(file, &format!("state-{shape}"), &[], "Peak Blocks");
    let flat = peak("add");
    for shape in [
        "modulo",
        "bit-and",
        "array-get",
        "upper",
        "text",
        "join",
        "format",
        "code-points",
        "symbol",
        "datetime",
        "not",
        "equal",
    ] {
        let blocks = peak(shape);
        assert!(
            blocks <= flat + 256,
            "state-{shape}: the loop peaked at {blocks} blocks, and `state-add` \
             at {flat}: each state keeps the one before it (eu-awt2c)"
        );
    }
}

/// `seq` forces the call of a built-in, not only the box round its result
/// (eu-awt2c).
#[test]
pub fn test_error_650_seq_forces_a_remainder() {
    run_error_test(&error_opts("650_seq_forces_a_remainder.eu"));
}

#[test]
pub fn test_error_580_duplicate_key() {
    run_error_test(&error_opts("580_duplicate_key.eu"));
}

#[test]
pub fn test_error_581_duplicate_function() {
    run_error_test(&error_opts("581_duplicate_function.eu"));
}

#[test]
pub fn test_error_582_duplicate_parameter() {
    run_error_test(&error_opts("582_duplicate_parameter.eu"));
}

#[test]
pub fn test_error_583_duplicate_parameter_in_pattern() {
    run_error_test(&error_opts("583_duplicate_parameter_in_pattern.eu"));
}

#[test]
pub fn test_error_584_duplicate_operand() {
    run_error_test(&error_opts("584_duplicate_operand.eu"));
}

#[test]
pub fn test_error_585_duplicate_bracket_parameter() {
    run_error_test(&error_opts("585_duplicate_bracket_parameter.eu"));
}

#[test]
pub fn test_error_586_duplicate_monadic_name() {
    run_error_test(&error_opts("586_duplicate_monadic_name.eu"));
}

#[test]
pub fn test_error_587_function_in_monadic_block() {
    run_error_test(&error_opts("587_function_in_monadic_block.eu"));
}

#[test]
pub fn test_error_588_monad_with_dotted_names() {
    run_error_test(&error_opts("588_monad_with_dotted_names.eu"));
}

#[test]
pub fn test_error_589_nested_block_anaphora() {
    run_error_test(&error_opts("589_nested_block_anaphora.eu"));
}

#[test]
pub fn test_error_590_nested_block_anaphora_first() {
    run_error_test(&error_opts("590_nested_block_anaphora_first.eu"));
}

#[test]
pub fn test_error_591_nested_block_anaphora_in_lookup() {
    run_error_test(&error_opts("591_nested_block_anaphora_in_lookup.eu"));
}

#[test]
pub fn test_error_628_block_key_calculated() {
    run_error_test(&error_opts("628_block_key_calculated.eu"));
}

#[test]
pub fn test_error_629_nested_block_anaphora_in_pattern() {
    run_error_test(&error_opts("629_nested_block_anaphora_in_pattern.eu"));
}

#[test]
pub fn test_359_one_of_each_name() {
    run_test(&opts("359_one_of_each_name.eu"));
}

#[test]
pub fn test_365_destructuring_declarations() {
    run_test(&io_opts("365_destructuring_declarations.eu"));
}

#[test]
pub fn test_error_680_pattern_names_repeated() {
    run_error_test(&error_opts("680_pattern_names_repeated.eu"));
}

#[test]
pub fn test_error_681_pattern_name_beside_key() {
    run_error_test(&error_opts("681_pattern_name_beside_key.eu"));
}

#[test]
pub fn test_error_682_pattern_name_repeated_in_steps() {
    run_error_test(&error_opts("682_pattern_name_repeated_in_steps.eu"));
}

#[test]
pub fn test_error_683_pattern_with_literal() {
    run_error_test(&error_opts("683_pattern_with_literal.eu"));
}

#[test]
pub fn test_error_684_parameter_pattern_with_literal() {
    run_error_test(&error_opts("684_parameter_pattern_with_literal.eu"));
}

#[test]
pub fn test_error_685_pattern_as_target() {
    run_error_test(&error_opts("685_pattern_as_target.eu"));
}

#[test]
pub fn test_error_686_target_in_value_taken_apart() {
    run_error_test(&error_opts("686_target_in_value_taken_apart.eu"));
}

#[test]
pub fn test_error_687_pattern_as_monad() {
    run_error_test(&error_opts("687_pattern_as_monad.eu"));
}

#[test]
pub fn test_error_688_field_missing_from_value_taken_apart() {
    run_error_test(&error_opts("688_field_missing_from_value_taken_apart.eu"));
}

#[test]
pub fn test_error_693_nested_block_anaphora_in_monadic_block() {
    run_error_test(&error_opts("693_nested_block_anaphora_in_monadic_block.eu"));
}

#[test]
pub fn test_error_694_io_read_missing_file() {
    run_error_test(&io_error_opts("694_io_read_missing_file.eu"));
}

#[test]
pub fn test_error_695_io_read_directory() {
    run_error_test(&io_error_opts("695_io_read_directory.eu"));
}

#[test]
pub fn test_error_696_io_read_not_utf8() {
    run_error_test(&io_error_opts("696_io_read_not_utf8.eu"));
}

#[test]
pub fn test_error_697_io_walk_file() {
    run_error_test(&io_error_opts("697_io_walk_file.eu"));
}

#[test]
pub fn test_error_698_io_ls_list_path() {
    run_error_test(&io_error_opts("698_io_ls_list_path.eu"));
}

#[test]
pub fn test_error_699_io_glob_bad_pattern() {
    run_error_test(&io_error_opts("699_io_glob_bad_pattern.eu"));
}

#[test]
pub fn test_error_700_io_read_file_not_permitted() {
    run_error_test(&error_opts("700_io_read_file_not_permitted.eu"));
}

#[test]
pub fn test_typecheck_260_destructuring_declarations() {
    run_typecheck_test("260_destructuring_declarations.eu");
}

#[test]
pub fn test_typecheck_265_function_compared_with_value() {
    run_typecheck_test("265_function_compared_with_value.eu");
}

#[test]
pub fn test_typecheck_266_function_comparison_no_warning() {
    run_typecheck_test("266_function_comparison_no_warning.eu");
}
