//! Eucalypt-syntax export
//!
//! Renders eucalypt values back to eucalypt source syntax.  The key
//! difference from JSON is that `Primitive::Sym` renders as `:name`
//! rather than `"name"`.  Output is pretty-printed with the `pretty`
//! crate.

use crate::common::prettify::intersperse_rc;
use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;
use pretty::RcDoc;
use std::io::Write;

use super::error::RenderError;
use super::table::{AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};

/// A eucalypt value tree, built up by `TableAccumulator` during export
#[derive(Clone)]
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
        EuValue::Block(pairs)
    }
}

/// Escape and quote a string as a eucalypt string literal.
///
/// Eucalypt uses JSON-compatible string syntax, so we delegate to
/// `serde_json` for correct escaping.
fn eu_quote_str(s: &str) -> String {
    serde_json::to_string(s).unwrap_or_else(|_| format!("{s:?}"))
}

/// Convert an `EuValue` to a `pretty` document for rendering.
fn eu_to_doc(val: &EuValue) -> RcDoc<'static> {
    match val {
        EuValue::Null => RcDoc::text("null"),
        EuValue::Bool(b) => RcDoc::text(if *b { "true" } else { "false" }),
        EuValue::Sym(s) => RcDoc::text(format!(":{s}")),
        EuValue::Str(s) => RcDoc::text(eu_quote_str(s)),
        EuValue::Num(n) => RcDoc::text(format!("{n}")),
        EuValue::ZonedDateTime(dt) => RcDoc::text(eu_quote_str(&format!("{dt}"))),
        EuValue::Array(items) => {
            if items.is_empty() {
                return RcDoc::text("[]");
            }
            let docs: Vec<RcDoc<'static>> = items.iter().map(eu_to_doc).collect();
            let body = intersperse_rc(docs, RcDoc::text(",").append(RcDoc::line()));
            RcDoc::text("[")
                .append(RcDoc::line_().append(body).append(RcDoc::line_()).nest(2))
                .append(RcDoc::text("]"))
                .group()
        }
        EuValue::Block(pairs) => {
            if pairs.is_empty() {
                return RcDoc::text("{}");
            }
            let docs: Vec<RcDoc<'static>> = pairs
                .iter()
                .map(|(k, v)| {
                    RcDoc::text(format!("{k}:"))
                        .append(RcDoc::space())
                        .append(eu_to_doc(v))
                })
                .collect();
            let body = intersperse_rc(docs, RcDoc::text(",").append(RcDoc::line()));
            // In flat mode: `{ k: v, ... }` (spaces inside braces).
            // In break mode: `{\n  k: v,\n  ...\n}` (indented entries).
            RcDoc::text("{")
                .append(RcDoc::line())
                .append(body)
                .nest(2)
                .append(RcDoc::line())
                .append(RcDoc::text("}"))
                .group()
        }
    }
}

/// Render an `EuValue` as a eucalypt-syntax string.
fn render_eu_value(val: &EuValue) -> Result<String, RenderError> {
    let doc = eu_to_doc(val);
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
}
