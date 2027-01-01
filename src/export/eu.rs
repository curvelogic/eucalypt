//! Eucalypt-syntax export
//!
//! Renders eucalypt values back to eucalypt source syntax.  The key
//! difference from JSON is that `Primitive::Sym` renders as `:name`
//! rather than `"name"`.  Output is pretty-printed with the `pretty`
//! crate.

use crate::common::prettify::intersperse_rc;
use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;
use crate::syntax::rowan::lex;
use pretty::RcDoc;
use std::io::Write;

use super::error::RenderError;
use super::table::{one_per_key, AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};

/// A eucalypt value tree, built up by `TableAccumulator` during export
#[derive(Clone, Debug, PartialEq)]
pub enum EuValue {
    Null,
    Bool(bool),
    Sym(String),
    Str(String),
    Num(serde_json::Number),
    ZonedDateTime(chrono::DateTime<chrono::FixedOffset>),
    Array(Vec<EuValue>),
    Block(Vec<(String, EuValue)>),
}

impl AsKey<String> for EuValue {
    fn as_key(&self) -> String {
        match self {
            EuValue::Sym(s) | EuValue::Str(s) => s.clone(),
            // Rejected by `unacceptable` before reaching here; fall back to
            // the value's own rendering rather than aborting should another
            // route arrive (eu-1z503).
            other => render_eu_value(other).unwrap_or_else(|_| "?".to_string()),
        }
    }
}

impl FromPrimitive for EuValue {
    fn from_primitive(_metadata: RenderMetadata, primitive: &Primitive) -> Self {
        match primitive {
            Primitive::Null => EuValue::Null,
            Primitive::Bool(b) => EuValue::Bool(*b),
            Primitive::Sym(s) => EuValue::Sym(s.clone()),
            Primitive::Str(s) => EuValue::Str(s.clone()),
            Primitive::Num(n) => EuValue::Num(n.clone()),
            Primitive::ZonedDateTime(dt) => EuValue::ZonedDateTime(*dt),
        }
    }
}

impl FromVec<EuValue> for EuValue {
    fn from_vec(_metadata: RenderMetadata, slice: Vec<EuValue>) -> Self {
        EuValue::Array(slice)
    }
}

impl FromPairs<String, EuValue> for EuValue {
    fn from_pairs(_metadata: RenderMetadata, pairs: Vec<(String, EuValue)>) -> Self {
        EuValue::Block(one_per_key(pairs, String::clone))
    }
}

/// Whether `name` is read as a name without quotes around it.
pub fn is_plain_name(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(lex::is_normal_start) && chars.all(lex::is_normal_continuation)
}

/// `name` as it is written where it is declared, quoted if need be.
///
/// A name that starts with `λ` needs no quotes yet, but gives a warning
/// without them.
pub fn declared_name(name: &str) -> String {
    if is_plain_name(name) && !lex::is_reserved_for_lambda(name) {
        name.to_string()
    } else {
        format!("'{name}'")
    }
}

/// A string literal that is read as `s`.
///
/// It is a plain string if one can hold the text, as it has no escapes, and a
/// c-string otherwise. A plain string doubles its braces, which makes it a
/// string pattern to the parser; `patterns` says whether that will do.
pub fn string_literal(s: &str, patterns: bool) -> String {
    let c_string = s.contains(|c: char| {
        matches!(c, '"' | '\\') || c.is_control() || (!patterns && matches!(c, '{' | '}'))
    });
    if !c_string {
        return format!("\"{}\"", s.replace('{', "{{").replace('}', "}}"));
    }
    let mut out = String::with_capacity(s.len() + 3);
    out.push_str("c\"");
    for c in s.chars() {
        match c {
            '"' | '\\' | '{' | '}' => {
                out.push('\\');
                out.push(c);
            }
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if c.is_control() => out.push_str(&format!("\\x{:02x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

/// Escape and quote a string as a eucalypt string literal.
fn eu_quote_str(s: &str) -> String {
    string_literal(s, true)
}

/// A number literal that is read as `n`: a literal has no exponent.
pub fn number_literal(n: &serde_json::Number) -> String {
    match n.as_f64() {
        Some(f) if n.is_f64() => {
            let digits = format!("{f}");
            if digits.contains('.') {
                digits
            } else {
                format!("{digits}.0")
            }
        }
        _ => n.to_string(),
    }
}

/// A symbol, by an intrinsic if its name has a quote, which no literal can
/// hold.
fn eu_symbol(name: &str) -> String {
    if is_plain_name(name) {
        format!(":{name}")
    } else if name.contains('\'') {
        format!("__SYM({})", eu_quote_str(name))
    } else {
        format!(":'{name}'")
    }
}

/// The names for constants that keys of the blocks around a value hide.
///
/// `true`, `false` and `null` are ordinary names, so inside
/// `{ true: 1 }` the name `true` is `1`.
#[derive(Clone, Copy, Default)]
struct Hidden {
    r#true: bool,
    r#false: bool,
    null: bool,
}

impl Hidden {
    fn within(self, pairs: &[(String, EuValue)]) -> Self {
        let has = |name: &str| pairs.iter().any(|(k, _)| k == name);
        Hidden {
            r#true: self.r#true || has("true"),
            r#false: self.r#false || has("false"),
            null: self.null || has("null"),
        }
    }
}

/// Separate and group `docs` between `open` and `close`, with `gap` inside
/// them when everything fits on a line.
fn bracketed(
    open: &'static str,
    docs: Vec<RcDoc<'static>>,
    gap: RcDoc<'static>,
    close: &'static str,
) -> RcDoc<'static> {
    let body = intersperse_rc(docs, RcDoc::text(",").append(RcDoc::line()));
    RcDoc::text(open)
        .append(gap.clone().append(body).nest(2))
        .append(gap)
        .append(RcDoc::text(close))
        .group()
}

/// Convert an `EuValue` to a `pretty` document for rendering.
fn eu_to_doc(val: &EuValue, hidden: Hidden) -> RcDoc<'static> {
    let constant = |name: &'static str, intrinsic: &'static str, is_hidden: bool| {
        RcDoc::text(if is_hidden { intrinsic } else { name })
    };
    match val {
        EuValue::Null => constant("null", "__NULL", hidden.null),
        EuValue::Bool(true) => constant("true", "__TRUE", hidden.r#true),
        EuValue::Bool(false) => constant("false", "__FALSE", hidden.r#false),
        EuValue::Sym(s) => RcDoc::text(eu_symbol(s)),
        EuValue::Str(s) => RcDoc::text(eu_quote_str(s)),
        EuValue::Num(n) => RcDoc::text(number_literal(n)),
        EuValue::ZonedDateTime(dt) => RcDoc::text(format!("t\"{}\"", super::iso8601(dt))),
        EuValue::Array(items) if items.is_empty() => RcDoc::text("[]"),
        EuValue::Array(items) => bracketed(
            "[",
            items.iter().map(|v| eu_to_doc(v, hidden)).collect(),
            RcDoc::line_(),
            "]",
        ),
        EuValue::Block(pairs) if pairs.is_empty() => RcDoc::text("{}"),
        // No quoted name can hold a quote, so the block is made from pairs
        EuValue::Block(pairs) if pairs.iter().any(|(k, _)| k.contains('\'')) => {
            let docs = pairs
                .iter()
                .map(|(k, v)| {
                    RcDoc::text(format!("[{}, ", eu_symbol(k)))
                        .append(eu_to_doc(v, hidden))
                        .append(RcDoc::text("]"))
                })
                .collect();
            bracketed("__BLOCK([", docs, RcDoc::line_(), "])")
        }
        EuValue::Block(pairs) => {
            let hidden = hidden.within(pairs);
            let docs = pairs
                .iter()
                .map(|(k, v)| {
                    RcDoc::text(format!("{}: ", declared_name(k))).append(eu_to_doc(v, hidden))
                })
                .collect();
            bracketed("{", docs, RcDoc::line(), "}")
        }
    }
}

/// Render an `EuValue` as a eucalypt-syntax string.
fn render_eu_value(val: &EuValue) -> Result<String, RenderError> {
    let doc = eu_to_doc(val, Hidden::default());
    let mut buf = Vec::new();
    doc.render(80, &mut buf)
        .map_err(|e| RenderError::Serialisation(format!("failed to render eu value: {e}")))?;
    String::from_utf8(buf)
        .map_err(|e| RenderError::Serialisation(format!("eu output is not valid UTF-8: {e}")))
}

/// Emitter for eucalypt-syntax output (`-x eu`)
pub struct EuEmitter<'a> {
    accum: TableAccumulator<String, EuValue>,
    out: &'a mut (dyn Write + 'a),
}

impl<'a> EuEmitter<'a> {
    pub fn new(out: &'a mut (dyn Write + 'a)) -> Self {
        EuEmitter {
            accum: Default::default(),
            out,
        }
    }
}

impl Emitter for EuEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "eu"
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        // eucalypt block keys are names, so anything that is not a symbol or
        // a string cannot be written back as eucalypt source that re-parses.
        super::unrepresentable_key("eucalypt block", self.accum.expecting_key(), event)
            .or_else(|| super::nested_too_deeply(self.accum.depth(), event))
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        if let Some(result) = self.accum.result() {
            writeln!(self.out, "{}", render_eu_value(result)?)?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::prettify::on_small_stack;

    /// A document nested once per item overflowed the stack when freed
    /// (eu-sll1u).
    #[test]
    fn long_list_on_a_small_stack() {
        on_small_stack(|| {
            let items = (0..40_000).map(|i: i32| EuValue::Num(i.into())).collect();
            let out = render_eu_value(&EuValue::Array(items)).expect("renders");
            assert!(out.ends_with("39999\n]"));
        });
    }

    #[test]
    fn long_block_on_a_small_stack() {
        on_small_stack(|| {
            let pairs = (0..40_000)
                .map(|i: i32| (format!("k{i}"), EuValue::Num(i.into())))
                .collect();
            let out = render_eu_value(&EuValue::Block(pairs)).expect("renders");
            assert!(out.ends_with("k39999: 39999\n}"));
        });
    }

    /// `eu` reads `-x eu` output back as the value that was written.
    #[cfg(not(target_arch = "wasm32"))] // proptest is not built for WASM
    mod round_trip {
        use super::*;
        use crate::core::expr::{Expr, Primitive as Literal, RcExpr};
        use crate::core::{binding::Var, desugar::Desugarer};
        use crate::syntax::parser::parse_expression;
        use codespan_reporting::files::SimpleFiles;
        use proptest::prelude::*;
        use std::collections::HashMap;

        const TEXT: &str = "[a{}\"'\\\\\n\t\u{1}\u{85} é:]{0,6}";

        fn value() -> impl Strategy<Value = EuValue> {
            let leaf = prop_oneof![
                Just(EuValue::Null),
                any::<bool>().prop_map(EuValue::Bool),
                any::<i64>().prop_map(|n| EuValue::Num(n.into())),
                any::<u64>().prop_map(|n| EuValue::Num(n.into())),
                any::<f64>()
                    .prop_filter_map("finite", serde_json::Number::from_f64)
                    .prop_map(EuValue::Num),
                TEXT.prop_map(EuValue::Str),
                TEXT.prop_map(EuValue::Sym),
                (0i64..4_000_000_000, -12i32..12).prop_map(|(secs, hours)| {
                    let offset = chrono::FixedOffset::east_opt(hours * 3600).unwrap();
                    let time = chrono::DateTime::from_timestamp(secs, 0).unwrap();
                    EuValue::ZonedDateTime(time.with_timezone(&offset))
                }),
            ];
            let key = prop_oneof![
                TEXT,
                prop_oneof![Just("true"), Just("false"), Just("null")].prop_map(String::from)
            ];
            leaf.prop_recursive(4, 30, 4, move |inner| {
                prop_oneof![
                    proptest::collection::vec(inner.clone(), 0..4).prop_map(EuValue::Array),
                    proptest::collection::btree_map(key.clone(), inner, 0..4)
                        .prop_map(|m| EuValue::Block(m.into_iter().collect())),
                ]
            })
        }

        /// The value that `expr` stands for.
        fn evaluate(expr: &RcExpr) -> Result<EuValue, String> {
            let intrinsic = |name: &str| match name {
                "TRUE" => Ok(EuValue::Bool(true)),
                "FALSE" => Ok(EuValue::Bool(false)),
                "NULL" => Ok(EuValue::Null),
                _ => Err(format!("unexpected intrinsic {name}")),
            };
            match &*expr.inner {
                Expr::Literal(_, Literal::Num(n)) => Ok(EuValue::Num(n.clone())),
                Expr::Literal(_, Literal::Str(s)) => Ok(EuValue::Str(s.clone())),
                Expr::Literal(_, Literal::Sym(s)) => Ok(EuValue::Sym(s.clone())),
                Expr::List(_, items) => {
                    let items: Result<_, _> = items.iter().map(evaluate).collect();
                    Ok(EuValue::Array(items?))
                }
                Expr::Let(_, scope, _) => scope
                    .pattern
                    .iter()
                    .map(|b| Ok((b.name.clone(), evaluate(&b.expr)?)))
                    .collect::<Result<_, _>>()
                    .map(EuValue::Block),
                Expr::Block(_, entries) if entries.is_empty() => Ok(EuValue::Block(vec![])),
                // The prelude's names; one that a block hides is `Bound`
                Expr::Var(_, Var::Free(name)) | Expr::Name(_, name) => {
                    intrinsic(&name.trim_start_matches("__").to_uppercase())
                }
                Expr::Intrinsic(_, name) => intrinsic(name),
                Expr::App(_, f, args) => apply(f, args),
                Expr::Soup(_, items, _) => match items.as_slice() {
                    [one] => evaluate(one),
                    // A call, before operators are resolved
                    [f, _, args] => match &*args.inner {
                        Expr::ArgTuple(_, args) => apply(f, args),
                        _ => Err(format!("unexpected {expr:?}")),
                    },
                    _ => Err(format!("unexpected {expr:?}")),
                },
                other => Err(format!("unexpected {other:?}")),
            }
        }

        fn apply(f: &RcExpr, args: &[RcExpr]) -> Result<EuValue, String> {
            let name = match &*f.inner {
                Expr::Var(_, Var::Free(name)) | Expr::Name(_, name) => name.as_str(),
                Expr::Intrinsic(_, name) => name.as_str(),
                other => return Err(format!("unexpected function {other:?}")),
            };
            match (name.trim_start_matches("__"), evaluate(&args[0])?) {
                ("SYM", EuValue::Str(s)) => Ok(EuValue::Sym(s)),
                ("ZDT.PARSE", EuValue::Str(s)) => chrono::DateTime::parse_from_rfc3339(&s)
                    .map(EuValue::ZonedDateTime)
                    .map_err(|e| e.to_string()),
                // A string with braces in it is a pattern
                ("JOIN", EuValue::Array(parts)) => parts
                    .into_iter()
                    .map(|part| match part {
                        EuValue::Str(s) => Ok(s),
                        _ => Err("not a string".to_string()),
                    })
                    .collect::<Result<_, _>>()
                    .map(EuValue::Str),
                ("BLOCK", EuValue::Array(pairs)) => pairs
                    .into_iter()
                    .map(|pair| match pair {
                        EuValue::Array(pair) => match pair.as_slice() {
                            [EuValue::Sym(k), v] => Ok((k.clone(), v.clone())),
                            _ => Err("not a pair".to_string()),
                        },
                        _ => Err("not a pair".to_string()),
                    })
                    .collect::<Result<_, _>>()
                    .map(EuValue::Block),
                (name, _) => Err(format!("unexpected call of {name}")),
            }
        }

        proptest! {
            #[test]
            fn output_reads_back(value in value()) {
                let text = render_eu_value(&value).expect("renders");
                let mut files = SimpleFiles::new();
                let id = files.add("output".to_string(), text.clone());
                let (ast, errors) = parse_expression(&files, id);
                prop_assert!(errors.is_empty(), "{errors:?}\n{text}");
                let contents = HashMap::new();
                let mut source_map = crate::common::sourcemap::SourceMap::new();
                let core = Desugarer::new(&contents, &mut source_map)
                    .translate_simple(id, &ast)
                    .map_err(|e| TestCaseError::fail(format!("{e}\n{text}")))?;
                let read = evaluate(&core)
                    .map_err(|e| TestCaseError::fail(format!("{e}\n{text}")))?;
                prop_assert_eq!(read, value, "{}", text);
            }
        }
    }
}
