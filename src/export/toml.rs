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

/// Write a string between double quotes, on one line. The `toml` crate picks
/// one of four forms by what the string holds.
fn push_string(out: &mut String, s: &str) {
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\u{8}' => out.push_str("\\b"),
            '\t' => out.push_str("\\t"),
            '\n' => out.push_str("\\n"),
            '\u{c}' => out.push_str("\\f"),
            '\r' => out.push_str("\\r"),
            c if c.is_ascii_control() => out.push_str(&format!("\\u{:04X}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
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
        push_string(out, key);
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
        Value::String(s) => push_string(out, s),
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
/// section from an earlier entry of the same table.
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

/// Render `table` as TOML.
///
/// The `toml` crate's own serialiser is not used: version 0.5 had no inline
/// tables, so it panicked or wrote text that is not TOML for a list holding a
/// block beside anything else (eu-agmfe), and later versions choose other
/// string forms and another layout, which would change existing output.
fn render_toml(table: &Table) -> String {
    let mut out = String::new();
    push_section(&mut out, &mut vec![], table);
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

    /// Refuse anything but a block at the top: a TOML document is a table.
    fn not_a_document(&self, event: &Event) -> Option<Rejection> {
        if self.accum.depth() > 0 {
            return None;
        }
        let found = match event {
            Event::OutputSequenceStart(_) => "a list",
            Event::OutputScalar(_, primitive) => match primitive {
                Primitive::Null => "null",
                Primitive::Bool(_) => "a boolean",
                Primitive::Sym(_) => "a symbol",
                Primitive::Str(_) => "a string",
                Primitive::Num(_) => "a number",
                Primitive::ZonedDateTime(_) => "a date-time",
            },
            _ => return None,
        };
        Some(
            Rejection::new(format!(
                "a TOML document needs a block at the top, not {found}"
            ))
            .with_notes([
                "give the value a name, as in '{ value: … }'",
                "every other format but 'html' can write it as it is",
            ]),
        )
    }
}

impl Emitter for TomlEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "TOML"
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        self.not_a_document(event)
            .or_else(|| super::unrepresentable_key("TOML", self.accum.expecting_key(), event))
            .or_else(|| super::nested_too_deeply(self.accum.depth(), event))
    }

    fn unrepresentable(&self, primitive: &Primitive) -> Option<Rejection> {
        // `unacceptable` refuses any scalar at the top.
        if self.accum.depth() == 0 {
            return None;
        }
        toml_unrepresentable(primitive)
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        // `unacceptable` has refused any other value.
        if let Some(Value::Table(table)) = self.accum.result() {
            writeln!(self.out, "{}", render_toml(table))?;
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
            "[a-z'\"\\\\\n\t\r\u{0}\u{1f}\u{7f}\u{85} é]{0,6}".prop_map(Value::String),
            Just(Value::Datetime(
                Datetime::from_str("2026-01-02T03:04:05+01:00").expect("a TOML datetime"),
            )),
        ]
    }

    fn entries(inner: impl Strategy<Value = Value>) -> impl Strategy<Value = Table> {
        prop::collection::vec(("[a-c .\"]{0,2}", inner), 0..4)
            .prop_map(|pairs| pairs.into_iter().collect())
    }

    fn table(inner: impl Strategy<Value = Value>) -> impl Strategy<Value = Value> {
        entries(inner).prop_map(Value::Table)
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

    /// What `value` is refused as at the top of a document, if it is.
    fn refused(value: Event) -> Option<String> {
        let mut out = Vec::new();
        let mut emitter = TomlEmitter::new(&mut out);
        emitter.stream_start().expect("written to memory");
        emitter.doc_start().expect("written to memory");
        if let Event::OutputScalar(_, primitive) = &value {
            assert_eq!(emitter.unrepresentable(primitive), None);
        }
        emitter.unacceptable(&value).map(|r| r.reason)
    }

    #[test]
    fn only_a_block_is_a_document() {
        let scalar = |p| Event::OutputScalar(RenderMetadata::empty(), p);
        let when = chrono::DateTime::parse_from_rfc3339("2026-01-02T03:04:05Z").expect("a time");
        for (value, found) in [
            (scalar(Primitive::Null), "null"),
            (scalar(Primitive::Bool(true)), "a boolean"),
            (scalar(Primitive::Sym("a".into())), "a symbol"),
            (scalar(Primitive::Str("a".into())), "a string"),
            (scalar(Primitive::Num(1.into())), "a number"),
            (scalar(Primitive::Num(u64::MAX.into())), "a number"),
            (scalar(Primitive::ZonedDateTime(when)), "a date-time"),
            (
                Event::OutputSequenceStart(RenderMetadata::empty()),
                "a list",
            ),
        ] {
            assert_eq!(
                refused(value),
                Some(format!(
                    "a TOML document needs a block at the top, not {found}"
                ))
            );
        }
        assert_eq!(
            refused(Event::OutputBlockStart(RenderMetadata::empty())),
            None
        );
    }

    proptest! {
        #[test]
        fn every_block_reads_back(value in entries(any_value())) {
            let text = render_toml(&value);
            let read: Table = toml::from_str(&text)
                .map_err(|e| TestCaseError::fail(format!("{e}\n{text}")))?;
            prop_assert_eq!(read, value, "{}", text);
        }
    }
}
