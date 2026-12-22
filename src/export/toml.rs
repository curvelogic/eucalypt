//! TOML export

use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;
use std::io::Write;

use std::str::FromStr;
use toml::{
    value::{Datetime, Table},
    Value,
};

use super::error::RenderError;
use super::table::{AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};
use super::INTEGER_RANGE_NOTES;

/// Describe why `n` cannot be carried as a TOML integer, or `None` if it can.
///
/// TOML integers are signed 64-bit by specification, so a JSON-sourced `u64`
/// above `i64::MAX` has no TOML integer representation. This is the single
/// predicate behind both `TomlEmitter::unrepresentable` (which rejects such a
/// value at the emit intrinsic, with a source location) and the fallback in
/// `from_primitive` below, so the two can never disagree.
fn toml_integer_overflow(n: &serde_json::Number) -> Option<Rejection> {
    match n.as_u64() {
        Some(u) if !n.is_i64() => Some(
            Rejection::new(format!(
                "the integer {u} is above {}, the largest integer a TOML \
                 integer can carry",
                i64::MAX
            ))
            .with_notes(INTEGER_RANGE_NOTES),
        ),
        _ => None,
    }
}

/// Describe why `primitive` cannot be carried in TOML, or `None` if it can.
///
/// TOML has no null: the exporter used to render one as an empty string, so
/// `{ a: null b: "" }` came out as two identical `""` values that no reader
/// could tell apart, and neither could be distinguished from a genuine
/// empty string on re-import. Reporting it is consistent with the treatment
/// of out-of-range integers (eu-1tkk.7.20) and with the project's position
/// on silent export data loss (eu-odkp): the caller decides what a null
/// should become, rather than the exporter guessing (eu-1tkk.7.28).
fn toml_unrepresentable(primitive: &Primitive) -> Option<Rejection> {
    match primitive {
        Primitive::Null => Some(
            Rejection::new("TOML has no null; every key must have a value").with_notes([
                "give the key a value the format can carry, or drop it from \
                 the block before rendering",
                "'yaml' and 'json' output both have a null, and 'edn' renders \
                 it as 'nil'",
            ]),
        ),
        Primitive::Num(n) => toml_integer_overflow(n),
        _ => None,
    }
}

impl AsKey<String> for Value {
    fn as_key(&self) -> String {
        // Rejected by `unacceptable` before reaching here; fall back to the
        // value's own rendering rather than aborting should another route
        // arrive (eu-1z503).
        self.as_str()
            .map(|s| s.to_string())
            .unwrap_or_else(|| self.to_string())
    }
}

impl FromPrimitive for Value {
    fn from_primitive(_metadata: RenderMetadata, primitive: &Primitive) -> Self {
        match primitive {
            // Rejected by `unrepresentable` before reaching here. The empty
            // string is retained only as a can't-happen fallback; it is not
            // a representation of null (eu-1tkk.7.28).
            Primitive::Null => Value::String("".to_string()),
            Primitive::Bool(b) => Value::Boolean(*b),
            Primitive::Sym(s) => Value::String(s.clone()),
            Primitive::Str(s) => Value::String(s.clone()),
            Primitive::Num(n) => {
                if toml_integer_overflow(n).is_some() {
                    // Unreachable through the emit intrinsics, which reject
                    // this value via `unrepresentable` before it gets here.
                    // Should another route reach it, keep the exact digits
                    // rather than rounding to a float or aborting the whole
                    // process (eu-1tkk.7.20).
                    Value::String(n.to_string())
                } else if let Some(i) = n.as_i64() {
                    Value::Integer(i)
                } else if let Some(f) = n.as_f64() {
                    Value::Float(f)
                } else {
                    Value::String(n.to_string())
                }
            }
            Primitive::ZonedDateTime(dt) => {
                let rfc3339 = dt.to_rfc3339();
                // `to_rfc3339` always produces a form TOML's Datetime parses,
                // so the fallback is unreachable; carry the timestamp as a
                // string rather than aborting if that ever stops holding.
                match Datetime::from_str(rfc3339.as_str()) {
                    Ok(d) => Value::Datetime(d),
                    Err(_) => Value::String(rfc3339),
                }
            }
        }
    }
}

impl FromVec<Value> for Value {
    fn from_vec(_metadata: RenderMetadata, slice: Vec<Value>) -> Self {
        Value::Array(slice)
    }
}

impl FromPairs<String, Value> for Value {
    fn from_pairs(_metadata: RenderMetadata, pairs: Vec<(String, Value)>) -> Self {
        Value::Table(pairs.into_iter().collect())
    }
}

/// Whether `value` is a non-empty list of blocks and nothing else, the only
/// list TOML can write as `[[key]]` sections.
fn is_array_of_tables(value: &Value) -> bool {
    value
        .as_array()
        .is_some_and(|items| !items.is_empty() && items.iter().all(Value::is_table))
}

/// Write a key, quoting it unless it is a valid bare key.
fn push_key(out: &mut String, key: &str) {
    let bare = !key.is_empty()
        && key
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_');
    if bare {
        out.push_str(key);
    } else {
        out.push_str(&Value::String(key.to_string()).to_string());
    }
}

/// Write `items` between commas, each by `push`.
fn push_separated<T>(
    out: &mut String,
    items: impl IntoIterator<Item = T>,
    push: impl Fn(&mut String, T),
) {
    for (i, item) in items.into_iter().enumerate() {
        if i > 0 {
            out.push_str(", ");
        }
        push(out, item);
    }
}

/// Write `value` as it appears to the right of an `=`: a block is an inline
/// table.
fn push_inline(out: &mut String, value: &Value) {
    match value {
        Value::Array(items) => {
            out.push('[');
            push_separated(out, items, push_inline);
            out.push(']');
        }
        Value::Table(table) if table.is_empty() => out.push_str("{}"),
        Value::Table(table) => {
            out.push_str("{ ");
            push_separated(out, table, |out, (key, value)| {
                push_key(out, key);
                out.push_str(" = ");
                push_inline(out, value);
            });
            out.push_str(" }");
        }
        scalar => out.push_str(&scalar.to_string()),
    }
}

/// Write a section header, after a blank line if `spaced`.
fn push_header(out: &mut String, spaced: bool, path: &[&str], open: &str, close: &str) {
    if spaced {
        out.push('\n');
    }
    out.push_str(open);
    for (i, key) in path.iter().enumerate() {
        if i > 0 {
            out.push('.');
        }
        push_key(out, key);
    }
    out.push_str(close);
    out.push('\n');
}

/// Write the contents of the section at `path`: first the entries that fit
/// after an `=`, since a section header would claim any that followed it,
/// then the arrays of tables, then the tables. A blank line separates each
/// section from an earlier entry of the same table, as in the `toml` crate.
fn push_section<'a>(out: &mut String, path: &mut Vec<&'a str>, table: &'a Table) {
    let mut spaced = false;
    for (key, value) in table {
        if !value.is_table() && !is_array_of_tables(value) {
            push_key(out, key);
            out.push_str(" = ");
            push_inline(out, value);
            out.push('\n');
            spaced = true;
        }
    }
    for (key, value) in table {
        if let (true, Value::Array(items)) = (is_array_of_tables(value), value) {
            path.push(key);
            for item in items.iter().filter_map(Value::as_table) {
                push_header(out, spaced, path, "[[", "]]");
                spaced = true;
                push_section(out, path, item);
            }
            path.pop();
        }
    }
    for (key, value) in table {
        if let Value::Table(inner) = value {
            path.push(key);
            // A table holding only sections needs no header of its own.
            let only_sections = !inner.is_empty()
                && inner
                    .iter()
                    .all(|(_, v)| v.is_table() || is_array_of_tables(v));
            if !only_sections {
                push_header(out, spaced, path, "[", "]");
            }
            push_section(out, path, inner);
            spaced = true;
            path.pop();
        }
    }
}

/// Render `value` as TOML.
///
/// The `toml` crate's own serialiser has no inline tables, so a list holding
/// a block beside anything else made it panic or write text that is not TOML
/// (eu-agmfe). Everything it writes correctly comes out the same here.
fn render_toml(value: &Value) -> String {
    let mut out = String::new();
    match value {
        Value::Table(table) => push_section(&mut out, &mut vec![], table),
        // Not a document, but the text a value has within one.
        other => push_inline(&mut out, other),
    }
    out
}

/// Currently basic TOML emitter (no tags yet) for bootstrapping
pub struct TomlEmitter<'a> {
    accum: TableAccumulator<String, Value>,
    out: &'a mut (dyn Write + 'a),
}

impl<'a> TomlEmitter<'a> {
    pub fn new(out: &'a mut (dyn Write + 'a)) -> Self {
        TomlEmitter {
            accum: Default::default(),
            out,
        }
    }
}

impl Emitter for TomlEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "TOML"
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        super::unrepresentable_key("TOML", self.accum.expecting_key(), event)
            .or_else(|| super::nested_too_deeply(self.accum.depth(), event))
    }

    fn unrepresentable(&self, primitive: &Primitive) -> Option<Rejection> {
        toml_unrepresentable(primitive)
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        if let Some(result) = self.accum.result() {
            writeln!(self.out, "{}", render_toml(result))?;
        }
        Ok(())
    }
}

#[cfg(all(test, not(target_arch = "wasm32")))] // proptest is not built for WASM
mod tests {
    use super::*;
    use proptest::prelude::*;

    fn scalar() -> impl Strategy<Value = Value> + Clone {
        prop_oneof![
            any::<bool>().prop_map(Value::Boolean),
            any::<i64>().prop_map(Value::Integer),
            (-1.0e9..1.0e9).prop_map(Value::Float),
            "[a-z\"\\\\\n\t é]{0,6}".prop_map(Value::String),
            Just(Value::Datetime(
                Datetime::from_str("2026-01-02T03:04:05+01:00").expect("a TOML datetime"),
            )),
        ]
    }

    fn table(inner: impl Strategy<Value = Value>) -> impl Strategy<Value = Value> {
        prop::collection::vec(("[a-c .\"]{0,2}", inner), 0..4)
            .prop_map(|pairs| Value::Table(pairs.into_iter().collect()))
    }

    /// Any value: lists mix blocks, lists and scalars freely.
    fn any_value() -> impl Strategy<Value = Value> {
        scalar().prop_recursive(4, 24, 4, |inner| {
            prop_oneof![
                prop::collection::vec(inner.clone(), 0..4).prop_map(Value::Array),
                table(inner),
            ]
        })
    }

    /// A list is all scalars, all lists of those, or all blocks: the values
    /// the `toml` crate writes correctly.
    fn plain_value() -> impl Strategy<Value = Value> {
        let flat = prop::collection::vec(scalar(), 0..4).prop_map(Value::Array);
        let nested = prop::collection::vec(flat.clone(), 0..3).prop_map(Value::Array);
        prop_oneof![scalar(), flat, nested].prop_recursive(4, 24, 4, |inner| {
            prop_oneof![
                table(inner.clone()),
                prop::collection::vec(table(inner), 1..3).prop_map(Value::Array),
            ]
        })
    }

    proptest! {
        #[test]
        fn every_block_reads_back(value in table(any_value())) {
            let text = render_toml(&value);
            let read: Value = toml::from_str(&text)
                .map_err(|e| TestCaseError::fail(format!("{e}\n{text}")))?;
            prop_assert_eq!(read, value, "{}", text);
        }

        #[test]
        fn plain_blocks_render_as_the_crate_does(value in table(plain_value())) {
            prop_assert_eq!(render_toml(&value), value.to_string());
        }
    }
}
