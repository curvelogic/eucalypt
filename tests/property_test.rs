#![cfg(not(target_arch = "wasm32"))]
//! Property-based tests for eucalypt — verifying structural invariants
//! across randomly generated inputs.
//!
//! Tests are organised into four groups:
//!
//! - **Group 1**: Round-trip and idempotence (formatter, source rendering)
//! - **Group 2**: Type-system invariants (reflexivity, transitivity, symmetry)
//! - **Group 3**: GC invariants (allocation + evaluation under GC verification)
//! - **Group 4**: Binding passes (scope splitting and merging)
//!
//! Run with `cargo test --test property_test`.
//! For deeper runs: `PROPTEST_CASES=10000 cargo test --test property_test`.
//!
//! The GC properties exercise the verifier enabled by `EU_GC_VERIFY=1`;
//! set that env var when running locally to activate GC assertions.

use eucalypt::core::expr::{BlockMap, Expr, Primitive, RcExpr};
use eucalypt::core::typecheck::subtype::{is_consistent, is_subtype};
use eucalypt::core::typecheck::types::{Kind, Type, TypeVarId};
use eucalypt::syntax::export::format::{format_source, FormatterConfig};

use proptest::collection::vec as pvec;
use proptest::prelude::*;

// ── Configuration ─────────────────────────────────────────────────────────────

/// Proptest configuration driven by PROPTEST_CASES (default 256).
fn config() -> ProptestConfig {
    let cases = std::env::var("PROPTEST_CASES")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(256);
    ProptestConfig::with_cases(cases)
}

// ── Group 2: Type generators ──────────────────────────────────────────────────

/// Generate a leaf type (no recursive structure).
fn leaf_type() -> BoxedStrategy<Type> {
    prop_oneof![
        Just(Type::Number),
        Just(Type::String),
        Just(Type::Symbol),
        Just(Type::Bool),
        Just(Type::Null),
        Just(Type::Any),
        Just(Type::Top),
        Just(Type::Never),
        Just(Type::Set),
        Just(Type::Vec),
        // Literal types
        "[a-z]{1,5}".prop_map(Type::LiteralSymbol),
        "[a-z]{1,5}".prop_map(Type::LiteralString),
        // Star-kinded type variable
        "[a-z]{1,3}".prop_map(|s| Type::Var(TypeVarId(s), Kind::Star)),
    ]
    .boxed()
}

/// Generate an arbitrary `Type` with bounded depth to prevent blow-up.
fn arb_type_at(depth: u32) -> BoxedStrategy<Type> {
    if depth == 0 {
        return leaf_type();
    }

    let d = depth - 1;
    prop_oneof![
        // Leaves are heavily weighted at every level
        4 => leaf_type(),
        // Homogeneous containers
        1 => arb_type_at(d).prop_map(Type::list),
        1 => arb_type_at(d).prop_map(Type::non_empty),
        1 => arb_type_at(d).prop_map(Type::block),
        // Partial (T | ExecutionError)
        1 => arb_type_at(d).prop_map(Type::nullable),
        1 => arb_type_at(d).prop_map(Type::fallible),
        // Function type
        1 => (arb_type_at(d), arb_type_at(d))
                .prop_map(|(a, b)| Type::Function(Box::new(a), Box::new(b))),
        // Union of 2–3 types
        1 => pvec(arb_type_at(d), 2..=3).prop_map(Type::Union),
    ]
    .boxed()
}

/// Generate arbitrary `Type` values up to depth 4.
fn arb_type() -> BoxedStrategy<Type> {
    arb_type_at(4)
}

// ── Transitivity chain generator ──────────────────────────────────────────────

/// Generate a chain `(A, B, C)` where `A <: B` and `B <: C` both hold.
///
/// This avoids the `prop_assume!` filter-rejection problem by constructing
/// valid chains directly.
fn arb_transitivity_chain() -> BoxedStrategy<(Type, Type, Type)> {
    // Strategy: pick B, then construct A <: B and B <: C using known-good forms.
    arb_type()
        .prop_flat_map(|b| {
            let a_strategy = {
                let b2 = b.clone();
                prop_oneof![
                    // Never <: B
                    Just(Type::Never),
                    // B <: B (reflexive)
                    Just(b2.clone()),
                    // LiteralString <: String (if B is String)
                    "[a-z]{1,5}".prop_map(Type::LiteralString),
                    // LiteralSymbol <: Symbol (if B is Symbol)
                    "[a-z]{1,5}".prop_map(Type::LiteralSymbol),
                ]
            };
            let c_strategy = {
                let b3 = b.clone();
                prop_oneof![
                    // B <: Top
                    Just(Type::Top),
                    // B <: B (reflexive)
                    Just(b3.clone()),
                    // B <: B | X
                    arb_type().prop_map(move |x| Type::Union(vec![b3.clone(), x])),
                    // B <: Any
                    Just(Type::Any),
                ]
            };
            (a_strategy, Just(b), c_strategy)
        })
        .boxed()
}

// ── Group 1: Source generators ────────────────────────────────────────────────

/// Generate a eucalypt number literal.
fn arb_number_source() -> BoxedStrategy<String> {
    prop_oneof![
        (-1000i64..=1000i64).prop_map(|n| n.to_string()),
        (0.0f64..=1000.0f64).prop_map(|f| format!("{f:.3}")),
    ]
    .boxed()
}

/// Generate content safe to embed in a eucalypt double-quoted string.
fn arb_safe_string_content() -> BoxedStrategy<String> {
    "[a-zA-Z0-9 _-]{0,20}".prop_map(|s| s).boxed()
}

/// Generate a valid eucalypt identifier.
fn arb_ident_source() -> BoxedStrategy<String> {
    "[a-z][a-z0-9-]{0,6}".prop_map(|s| s).boxed()
}

/// Generate a simple valid eucalypt literal expression (one value).
fn arb_literal_source() -> BoxedStrategy<String> {
    prop_oneof![
        arb_number_source(),
        arb_safe_string_content().prop_map(|s| format!("\"{s}\"")),
        "[a-z][a-z0-9-]{0,8}".prop_map(|s| format!(":{s}")),
        Just("true".to_string()),
        Just("false".to_string()),
        Just("null".to_string()),
    ]
    .boxed()
}

/// Generate a binary operator.
fn arb_operator() -> BoxedStrategy<&'static str> {
    prop_oneof![
        Just("+"),
        Just("-"),
        Just("*"),
        Just("/"),
        Just("="),
        Just("!="),
        Just("<"),
        Just(">"),
        Just("<="),
        Just(">="),
        Just("++"),
    ]
    .boxed()
}

/// Generate an operator section like `(+ 1)` or `(* 2)`.
fn arb_section_source() -> BoxedStrategy<String> {
    (arb_operator(), arb_number_source())
        .prop_map(|(op, n)| format!("({op} {n})"))
        .boxed()
}

/// Generate an expression anaphor like `(_ + 1)`.
fn arb_anaphora_source() -> BoxedStrategy<String> {
    (arb_operator(), arb_number_source())
        .prop_map(|(op, n)| format!("(_ {op} {n})"))
        .boxed()
}

/// Generate a function call expression like `f(x)` or `f(x, y)`.
/// Note: NO whitespace before `(` — `f(x)` is a call, `f (x)` is catenation.
fn arb_call_source() -> BoxedStrategy<String> {
    (arb_ident_source(), pvec(arb_literal_source(), 1..=3))
        .prop_map(|(name, args)| format!("{name}({})", args.join(", ")))
        .boxed()
}

/// Generate an infix operator expression like `1 + 2`.
fn arb_infix_source() -> BoxedStrategy<String> {
    (arb_literal_source(), arb_operator(), arb_literal_source())
        .prop_map(|(l, op, r)| format!("({l} {op} {r})"))
        .boxed()
}

/// Generate a lookup expression like `.key`.
fn arb_lookup_source() -> BoxedStrategy<String> {
    arb_ident_source().prop_map(|key| format!(".{key}")).boxed()
}

/// Generate a catenation expression like `xs map(f)`.
fn arb_catenation_source() -> BoxedStrategy<String> {
    (
        arb_literal_source(),
        arb_ident_source(),
        arb_literal_source(),
    )
        .prop_map(|(receiver, func, arg)| format!("({receiver} {func}({arg}))"))
        .boxed()
}

/// Generate a depth-limited expression for source-level testing.
fn arb_expr_source_at(depth: u32) -> BoxedStrategy<String> {
    if depth == 0 {
        return arb_literal_source();
    }

    prop_oneof![
        4 => arb_literal_source(),
        1 => arb_infix_source(),
        1 => arb_section_source(),
        1 => arb_anaphora_source(),
        1 => arb_call_source(),
        1 => arb_lookup_source(),
        1 => arb_catenation_source(),
    ]
    .boxed()
}

/// Generate a binding whose value may be a richer expression.
fn arb_rich_binding_source() -> BoxedStrategy<String> {
    (arb_ident_source(), arb_expr_source_at(1))
        .prop_map(|(key, val)| format!("{key}: {val}\n"))
        .boxed()
}

/// Generate a block with richer bindings (including operators, calls, lookups).
fn arb_rich_block_source() -> BoxedStrategy<String> {
    pvec(arb_rich_binding_source(), 1..=5)
        .prop_map(|decls| decls.join(""))
        .boxed()
}

// ── Group 2: Type system property tests ──────────────────────────────────────

proptest! {
    #![proptest_config(config())]

    /// Every type is a subtype of itself.
    #[test]
    fn prop_subtyping_reflexivity(t in arb_type()) {
        prop_assert!(
            is_subtype(&t, &t),
            "is_subtype(T, T) must hold, but failed for {:?}", t
        );
    }

    /// Consistency is symmetric: `T ~ U` iff `U ~ T`.
    #[test]
    fn prop_consistency_symmetry(s in arb_type(), t in arb_type()) {
        let forward = is_consistent(&s, &t);
        let backward = is_consistent(&t, &s);
        prop_assert_eq!(
            forward, backward,
            "is_consistent must be symmetric: {:?} ~ {:?} = {}, {:?} ~ {:?} = {}",
            s, t, forward, t, s, backward
        );
    }

    /// Subtyping is transitive: A <: B and B <: C implies A <: C.
    ///
    /// The chain (A, B, C) is constructed so that A <: B and B <: C are known
    /// to hold by construction, avoiding the filter-rejection problem.
    #[test]
    fn prop_subtyping_transitivity((a, b, c) in arb_transitivity_chain()) {
        // A <: B should hold by construction — verify the precondition.
        prop_assume!(is_subtype(&a, &b));
        // B <: C should hold by construction — verify the precondition.
        prop_assume!(is_subtype(&b, &c));

        prop_assert!(
            is_subtype(&a, &c),
            "transitivity failed: {:?} <: {:?} and {:?} <: {:?}, but NOT {:?} <: {:?}",
            a, b, b, c, a, c
        );
    }
}

// ── Group 1: Formatter property tests ────────────────────────────────────────

proptest! {
    #![proptest_config(config())]

    /// `eu fmt` is idempotent: `format_source(format_source(s)) == format_source(s)`.
    ///
    /// Every generated source is a valid program, so one the formatter
    /// refuses is a failure rather than a case to skip.
    #[test]
    fn prop_fmt_idempotence(source in arb_rich_block_source()) {
        let cfg = FormatterConfig::new(80, 4, false);
        let first = format_source(&source, &cfg).map_err(|e| {
            TestCaseError::fail(format!("format_source failed: {e}\nsource: {source:?}"))
        })?;
        let second = format_source(&first, &cfg).map_err(|e| {
            TestCaseError::fail(format!(
                "second format_source failed: {e}\nsource: {source:?}\nfirst: {first:?}"
            ))
        })?;
        prop_assert_eq!(
            first, second,
            "eu fmt is not idempotent on: {:?}", source
        );
    }
}

// ── W5p2: RcExpr generators and round-trip properties ────────────────────────
//
// Generates simple core expressions (literals, lists, blocks), renders them
// to eucalypt source strings, and verifies that the rendered source is
// parseable and that re-formatting it is idempotent (render → format ≡
// render → format → format).

/// Render a `Primitive` value as eucalypt source text.
fn render_primitive(p: &Primitive) -> String {
    match p {
        Primitive::Str(s) => {
            // Escape backslashes and double-quotes for embedding in a
            // double-quoted string literal.
            let escaped = s.replace('\\', "\\\\").replace('"', "\\\"");
            format!("\"{escaped}\"")
        }
        Primitive::Sym(s) => format!(":{s}"),
        Primitive::Num(n) => n.to_string(),
        Primitive::Bool(b) => (if *b { "true" } else { "false" }).to_string(),
        Primitive::Null => "null".to_string(),
        Primitive::TypeData(s) => {
            let escaped = s.replace('\\', "\\\\").replace('"', "\\\"");
            format!("s\"{escaped}\"")
        }
    }
}

/// Render a depth-limited `RcExpr` as eucalypt source text.
///
/// Only the subset generated by `arb_rc_expr_at` is handled (literals, lists,
/// blocks).  Anything else is rendered as `null`.
fn render_rc_expr(expr: &RcExpr) -> String {
    match &*expr.inner {
        Expr::Literal(_, p) => render_primitive(p),
        Expr::List(_, items) => {
            let inner: Vec<String> = items.iter().map(render_rc_expr).collect();
            format!("[{}]", inner.join(", "))
        }
        Expr::Block(_, block_map) => {
            if block_map.is_empty() {
                return "{}".to_string();
            }
            let entries: Vec<String> = block_map
                .iter()
                .map(|(k, v)| format!("{k}: {}", render_rc_expr(v)))
                .collect();
            format!("{{ {} }}", entries.join("\n"))
        }
        // Fallback: render as null for any unsupported variant.
        _ => "null".to_string(),
    }
}

/// Generate a leaf `RcExpr` — one of the primitive literal types.
fn arb_rc_literal() -> BoxedStrategy<RcExpr> {
    prop_oneof![
        (-1000i64..=1000i64).prop_map(|n| RcExpr::from(Expr::Literal(
            eucalypt::common::sourcemap::Smid::default(),
            Primitive::Num(serde_json::Number::from(n)),
        ))),
        "[a-zA-Z0-9 _-]{0,20}".prop_map(|s| RcExpr::from(Expr::Literal(
            eucalypt::common::sourcemap::Smid::default(),
            Primitive::Str(s),
        ))),
        "[a-z][a-z0-9-]{0,8}".prop_map(|s| RcExpr::from(Expr::Literal(
            eucalypt::common::sourcemap::Smid::default(),
            Primitive::Sym(s),
        ))),
        proptest::bool::ANY.prop_map(|b| RcExpr::from(Expr::Literal(
            eucalypt::common::sourcemap::Smid::default(),
            Primitive::Bool(b),
        ))),
        Just(RcExpr::from(Expr::Literal(
            eucalypt::common::sourcemap::Smid::default(),
            Primitive::Null,
        ))),
    ]
    .boxed()
}

/// Generate a valid eucalypt identifier (for use as a block key).
fn arb_key() -> BoxedStrategy<String> {
    "[a-z][a-z0-9-]{0,6}".prop_map(|s| s).boxed()
}

/// Generate an arbitrary `RcExpr` up to the given depth.
///
/// Depth-limited to prevent exponential blow-up.  At depth 0, only literals
/// are generated.
fn arb_rc_expr_at(depth: u32) -> BoxedStrategy<RcExpr> {
    if depth == 0 {
        return arb_rc_literal();
    }

    let d = depth - 1;
    prop_oneof![
        // Leaves are heavily weighted at every level.
        4 => arb_rc_literal(),
        // List of sub-expressions.
        1 => pvec(arb_rc_expr_at(d), 0..=4).prop_map(|items| RcExpr::from(Expr::List(
            eucalypt::common::sourcemap::Smid::default(),
            items,
        ))),
        // Block with generated keys and sub-expression values.
        1 => pvec((arb_key(), arb_rc_expr_at(d)), 0..=4).prop_map(|entries| {
            let block_map: BlockMap<RcExpr> = entries.into_iter().collect();
            RcExpr::from(Expr::Block(
                eucalypt::common::sourcemap::Smid::default(),
                block_map,
            ))
        }),
    ]
    .boxed()
}

/// Generate arbitrary `RcExpr` values up to depth 3.
fn arb_rc_expr() -> BoxedStrategy<RcExpr> {
    arb_rc_expr_at(3)
}

proptest! {
    #![proptest_config(config())]

    /// Round-trip: an `RcExpr` rendered to eucalypt source, then formatted,
    /// produces output identical to formatting it a second time
    /// (`format(render(e)) == format(format(render(e)))`).
    ///
    /// This verifies that the rendered source is parseable by the formatter
    /// and that the formatter is idempotent on it.
    #[test]
    fn prop_rc_expr_render_parse_round_trip(expr in arb_rc_expr()) {
        let source = format!("x: {}\n", render_rc_expr(&expr));
        let cfg = FormatterConfig::new(80, 2, false);

        let first = format_source(&source, &cfg).map_err(|e| {
            TestCaseError::fail(format!("format_source failed: {e}\nsource: {source:?}"))
        })?;

        let second = match format_source(&first, &cfg) {
            Ok(s) => s,
            Err(e) => {
                return Err(TestCaseError::fail(format!(
                    "second format_source failed: {e}\nsource: {source:?}\nfirst: {first:?}"
                )));
            }
        };

        prop_assert_eq!(
            first, second,
            "render-parse round-trip not idempotent for rendered source: {:?}",
            source
        );
    }
}

// ── Group 3: GC invariants ────────────────────────────────────────────────────
//
// These tests run generated programs through the full eucalypt evaluation
// pipeline.  When EU_GC_VERIFY=1 (set in the GC-verified CI job), any reachable
// object missed by the mark phase causes a panic that proptest catches and shrinks.
//
// In CI the GC-verified job sets EU_GC_VERIFY=2 automatically.

#[cfg(all(not(target_arch = "wasm32"), not(target_os = "windows")))]
mod gc_properties {
    use super::*;
    use eucalypt::driver::statistics::Statistics;
    use eucalypt::driver::statistics::Timings;
    use eucalypt::driver::{eval, options::EucalyptOptions, prepare, source::SourceLoader};
    use eucalypt::syntax::input::Input;
    use proptest::collection::btree_map;
    use serde_json::{json, Value};
    use std::str::FromStr;

    /// Evaluate a program and return its output, read back from JSON.
    ///
    /// A GC panic propagates out and proptest catches it. An error is a
    /// failure too: every program generated here is a correct one.
    fn eval_source(source: &str) -> Result<serde_json::Value, String> {
        let dir = tempfile::tempdir().map_err(|e| e.to_string())?;
        let path = dir.path().join("prop.eu");
        std::fs::write(&path, source).map_err(|e| e.to_string())?;
        let input = Input::from_str(&path.to_string_lossy()).map_err(|e| e.to_string())?;

        let opt = EucalyptOptions::default()
            .with_explicit_inputs(vec![input])
            .build();

        let mut loader = SourceLoader::new(vec![]);
        let mut timings = Timings::default();
        prepare::prepare(&opt, &mut loader, &mut timings).map_err(|e| e.to_string())?;

        let mut stats = Statistics::default();
        let mut out: Vec<u8> = Vec::new();
        let mut err_buf: Vec<u8> = Vec::new();
        let exit = {
            let mut executor = eval::Executor::from(loader);
            executor.capture_output(Box::new(&mut out), Box::new(&mut err_buf));
            executor
                .execute(&opt, &mut stats, "json".to_string())
                .map_err(|e| e.to_string())?
        };
        if exit.is_some_and(|code| code != 0) {
            return Err(String::from_utf8_lossy(&err_buf).into_owned());
        }
        serde_json::from_slice(&out)
            .map_err(|e| format!("{e} in output {:?}", String::from_utf8_lossy(&out)))
    }

    /// Whether two values are the same, comparing numbers by value: eucalypt
    /// may write a whole float as an integer.
    fn same(a: &Value, b: &Value) -> bool {
        match (a, b) {
            (Value::Number(a), Value::Number(b)) => a.as_f64() == b.as_f64(),
            (Value::Array(a), Value::Array(b)) => {
                a.len() == b.len() && a.iter().zip(b).all(|(a, b)| same(a, b))
            }
            (Value::Object(a), Value::Object(b)) => {
                a.len() == b.len() && a.iter().all(|(k, v)| b.get(k).is_some_and(|w| same(v, w)))
            }
            _ => a == b,
        }
    }

    /// `source` evaluates to `expected`.
    ///
    /// `expected` is written out and read back first: the JSON reader may be
    /// out in a float's last digit, so both sides go through it once.
    fn check(source: &str, expected: &Value) -> Result<(), TestCaseError> {
        let expected: &Value = &serde_json::from_str(&expected.to_string())
            .map_err(|e| TestCaseError::fail(e.to_string()))?;
        let actual = eval_source(source)
            .map_err(|e| TestCaseError::fail(format!("{e}\nprogram:\n{source}")))?;
        prop_assert!(
            same(&actual, expected),
            "expected {expected}, got {actual}\nprogram:\n{source}"
        );
        Ok(())
    }

    /// GC-specific configuration: fewer cases since each spawns the full pipeline.
    fn gc_config() -> ProptestConfig {
        let cases = std::env::var("PROPTEST_GC_CASES")
            .ok()
            .and_then(|s| s.parse().ok())
            .unwrap_or(64);
        ProptestConfig::with_cases(cases)
    }

    proptest! {
        #![proptest_config(gc_config())]

        /// Literals evaluate to themselves.
        #[test]
        fn prop_gc_literal((source, expected) in arb_literal()) {
            check(&format!("x: {source}\n"), &json!({ "x": expected }))?;
        }

        /// Lists evaluate to their items, in order.
        #[test]
        fn prop_gc_list(items in pvec(arb_literal(), 0..=6)) {
            let (sources, values): (Vec<_>, Vec<_>) = items.into_iter().unzip();
            check(
                &format!("x: [{}]\n", sources.join(", ")),
                &json!({ "x": values }),
            )?;
        }

        /// Blocks evaluate to their declarations.
        #[test]
        fn prop_gc_block(entries in btree_map("k[a-z0-9-]{0,6}", arb_literal(), 1..=5)) {
            let source: String = entries
                .iter()
                .map(|(key, (source, _))| format!("{key}: {source}\n"))
                .collect();
            let expected: serde_json::Map<String, Value> = entries
                .into_iter()
                .map(|(key, (_, value))| (key, value))
                .collect();
            check(&source, &Value::Object(expected))?;
        }

        /// Function application and operators give the right answers. These
        /// exercise closures, application nodes and continuation frames, the
        /// constructs most likely to trigger GC bugs.
        #[test]
        fn prop_gc_application((source, expected) in arb_application()) {
            check(&source, &json!({ "result": expected }))?;
        }
    }

    /// A number's source and value.
    fn arb_number() -> BoxedStrategy<(String, f64)> {
        arb_number_source()
            .prop_map(|source| {
                let value = source.parse().expect("a number literal");
                (source, value)
            })
            .boxed()
    }

    /// A literal's source and the JSON it evaluates to.
    fn arb_literal() -> BoxedStrategy<(String, Value)> {
        prop_oneof![
            arb_number().prop_map(|(source, value)| (source, json!(value))),
            arb_safe_string_content().prop_map(|s| (format!("\"{s}\""), json!(s))),
            "[a-z][a-z0-9-]{0,8}".prop_map(|s| (format!(":{s}"), json!(s))),
            any::<bool>().prop_map(|b| (b.to_string(), json!(b))),
            Just(("null".to_string(), Value::Null)),
        ]
        .boxed()
    }

    /// Programs of function application, operators, `map`, `filter` and
    /// `foldl`, with the value of their `result`.
    fn arb_application() -> BoxedStrategy<(String, Value)> {
        let numbers = |max| {
            pvec(arb_number(), 1..=max).prop_map(|ns| {
                let (sources, values): (Vec<_>, Vec<f64>) = ns.into_iter().unzip();
                (sources.join(", "), values)
            })
        };
        prop_oneof![
            (arb_number(), arb_number())
                .prop_map(|((a, x), (b, y))| (format!("result: {a} + {b}\n"), json!(x + y))),
            numbers(8).prop_map(|(list, ns)| (
                format!("result: [{list}] map(+ 1)\n"),
                json!(ns.iter().map(|n| n + 1.0).collect::<Vec<_>>())
            )),
            numbers(8).prop_map(|(list, ns)| (
                format!("result: [{list}] filter(> 0)\n"),
                json!(ns.iter().filter(|n| **n > 0.0).collect::<Vec<_>>())
            )),
            (arb_number(), arb_number()).prop_map(|((a, x), (b, y))| (
                format!("` :suppress\nf(x): x + 1\nresult: f({a}) + f({b})\n"),
                json!((x + 1.0) + (y + 1.0))
            )),
            numbers(6).prop_map(|(list, ns)| (
                format!("result: [{list}] foldl(+, 0)\n"),
                json!(ns.iter().fold(0.0, |sum, n| sum + n))
            )),
        ]
        .boxed()
    }
}

// ── Group 4: Binding passes ───────────────────────────────────────────────────

/// Splitting scopes into dependency groups and merging nested ones must leave
/// every reference meaning the binding it meant before, however often a name is
/// shadowed or repeated (eu-xind0.1).
mod binding_passes {
    use super::*;
    use eucalypt::common::sourcemap::Smid;
    use eucalypt::core::binding::{BoundVar, CoreBinding, Scope, Var};
    use eucalypt::core::dependency::split_letrecs;
    use eucalypt::core::expr::LetType;
    use eucalypt::core::reflatten::reflatten;

    /// The shape of a program: references are picks among whatever is in scope.
    #[derive(Debug, Clone)]
    enum Shape {
        Leaf,
        Ref(prop::sample::Index),
        List(Vec<Shape>),
        Lam(Vec<usize>, Box<Shape>),
        Let(Vec<(usize, Shape)>, Box<Shape>, LetType),
    }

    /// Few enough names that most scopes shadow one another.
    const NAMES: [&str; 3] = ["a", "b", "c"];

    fn arb_shape() -> impl Strategy<Value = Shape> {
        let leaf = prop_oneof![
            1 => Just(Shape::Leaf),
            4 => any::<prop::sample::Index>().prop_map(Shape::Ref),
        ];
        let name = || 0..NAMES.len();
        let let_type = prop_oneof![
            5 => Just(LetType::OtherLet),
            1 => Just(LetType::DefaultBlockLet),
        ];
        leaf.prop_recursive(6, 48, 4, move |inner| {
            prop_oneof![
                2 => pvec(inner.clone(), 0..4).prop_map(Shape::List),
                1 => (pvec(name(), 1..3), inner.clone())
                    .prop_map(|(params, body)| Shape::Lam(params, Box::new(body))),
                5 => (pvec((name(), inner.clone()), 1..4), inner, let_type.clone())
                    .prop_map(|(bindings, body, t)| Shape::Let(bindings, Box::new(body), t)),
            ]
        })
    }

    /// Build the expression, with every reference bound by position and every
    /// leaf a different number.
    fn build(shape: &Shape, scopes: &mut Vec<Vec<usize>>, next: &mut i64) -> RcExpr {
        let s = Smid::default();
        let mut leaf = || {
            *next += 1;
            RcExpr::from(Expr::Literal(s, Primitive::Num((*next).into())))
        };
        match shape {
            Shape::Leaf => leaf(),
            Shape::Ref(pick) => {
                let visible: Vec<(usize, usize)> = scopes
                    .iter()
                    .rev()
                    .enumerate()
                    .flat_map(|(scope, names)| (0..names.len()).map(move |b| (scope, b)))
                    .collect();
                if visible.is_empty() {
                    return leaf();
                }
                let (scope, binder) = visible[pick.index(visible.len())];
                let name = NAMES[scopes[scopes.len() - 1 - scope][binder]];
                RcExpr::from(Expr::Var(
                    s,
                    Var::Bound(BoundVar {
                        scope: scope as u32,
                        binder: binder as u32,
                        name: Some(name.to_string()),
                    }),
                ))
            }
            Shape::List(items) => RcExpr::from(Expr::List(
                s,
                items.iter().map(|i| build(i, scopes, next)).collect(),
            )),
            Shape::Lam(params, body) => {
                scopes.push(params.clone());
                let body = build(body, scopes, next);
                scopes.pop();
                let pattern = params.iter().map(|n| NAMES[*n].to_string()).collect();
                RcExpr::from(Expr::Lam(s, false, Scope { pattern, body }))
            }
            Shape::Let(bindings, body, let_type) => {
                scopes.push(bindings.iter().map(|(n, _)| *n).collect());
                let pattern = bindings
                    .iter()
                    .map(|(n, rhs)| {
                        CoreBinding::new(NAMES[*n].to_string(), build(rhs, scopes, next))
                    })
                    .collect();
                let body = build(body, scopes, next);
                scopes.pop();
                RcExpr::from(Expr::Let(s, Scope { pattern, body }, *let_type))
            }
        }
    }

    enum Entry<'a> {
        Binding(&'a RcExpr),
        Param(usize, usize),
    }

    struct Env<'a> {
        entries: Vec<Entry<'a>>,
        outer: Option<&'a Env<'a>>,
    }

    /// What a program evaluates to, by following references to the bindings
    /// they are bound to, up to `fuel` of them on any path.
    fn meaning(expr: &RcExpr, env: Option<&Env>, lams: usize, fuel: usize) -> String {
        match &*expr.inner {
            Expr::Literal(_, Primitive::Num(n)) => n.to_string(),
            Expr::Var(_, Var::Bound(bv)) => {
                let mut env = env.expect("reference to no scope");
                for _ in 0..bv.scope {
                    env = env.outer.expect("reference to no scope");
                }
                match env.entries[bv.binder as usize] {
                    Entry::Param(lam, i) => format!("p{lam}.{i}"),
                    Entry::Binding(_) if fuel == 0 => "…".to_string(),
                    Entry::Binding(rhs) => meaning(rhs, Some(env), lams, fuel - 1),
                }
            }
            Expr::List(_, items) => {
                let items: Vec<String> =
                    items.iter().map(|i| meaning(i, env, lams, fuel)).collect();
                format!("[{}]", items.join(" "))
            }
            Expr::Lam(_, _, scope) => {
                let entries = (0..scope.pattern.len())
                    .map(|i| Entry::Param(lams, i))
                    .collect();
                let env = Env {
                    entries,
                    outer: env,
                };
                format!("λ({})", meaning(&scope.body, Some(&env), lams + 1, fuel))
            }
            Expr::Let(_, scope, _) => {
                let entries = scope
                    .pattern
                    .iter()
                    .map(|b| Entry::Binding(&b.expr))
                    .collect();
                let env = Env {
                    entries,
                    outer: env,
                };
                meaning(&scope.body, Some(&env), lams, fuel)
            }
            other => panic!("not generated: {other:?}"),
        }
    }

    fn observe(expr: &RcExpr) -> String {
        meaning(expr, None, 0, 5)
    }

    proptest! {
        #![proptest_config(config())]

        #[test]
        fn passes_keep_what_references_mean(shape in arb_shape()) {
            let program = build(&shape, &mut vec![], &mut 0);
            let expected = observe(&program);

            let split = split_letrecs(&program);
            prop_assert_eq!(&observe(&split), &expected, "after splitting");
            prop_assert_eq!(&observe(&reflatten(&program)), &expected, "after merging");
            prop_assert_eq!(&observe(&reflatten(&split)), &expected, "after both");
            prop_assert_eq!(&split_letrecs(&program), &split, "splitting twice");
        }
    }
}
