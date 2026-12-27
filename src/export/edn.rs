//! EDN export

use super::error::RenderError;
use super::table::{AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};
use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;
use edn_format::{emit_str, Keyword, Value};
use num_bigint::BigInt;
use ordered_float::OrderedFloat;
use std::io::Write;

impl AsKey<Value> for Value {
    fn as_key(&self) -> Value {
        self.clone()
    }
}

impl FromPrimitive for Value {
    fn from_primitive(_metadata: RenderMetadata, primitive: &Primitive) -> Self {
        match primitive {
            Primitive::Null => Value::Nil,
            Primitive::Bool(b) => Value::Boolean(*b),
            // Written as a keyword, any other text would read back as
            // something else: `:hello world` is a keyword and a symbol.
            Primitive::Sym(s) if is_keyword_name(s) => Value::Keyword(Keyword::from_name(s)),
            Primitive::Sym(s) => Value::String(s.clone()),
            Primitive::Str(s) => Value::String(s.clone()),
            Primitive::Num(n) => {
                if let Some(i) = n.as_i64() {
                    Value::Integer(i)
                } else if let Some(u) = n.as_u64() {
                    // An unsigned integer above i64::MAX. `as_f64` would
                    // accept it and quietly round — 9999999999999999999
                    // exported as 10000000000000000000 — so use EDN's
                    // arbitrary-precision integer, which emits the exact
                    // digits with an `N` suffix (eu-1tkk.7.23).
                    Value::BigInt(BigInt::from(u))
                } else if let Some(f) = n.as_f64() {
                    Value::Float(OrderedFloat(f))
                } else {
                    // serde_json::Number is always PosInt/NegInt/Float, and
                    // all three are covered above; keep the digits rather
                    // than aborting should that ever change.
                    Value::String(n.to_string())
                }
            }
            Primitive::ZonedDateTime(dt) => Value::Inst(*dt),
        }
    }
}

impl FromVec<Value> for Value {
    fn from_vec(_metadata: RenderMetadata, slice: Vec<Value>) -> Self {
        Value::Vector(slice)
    }
}

impl FromPairs<Value, Value> for Value {
    fn from_pairs(_metadata: RenderMetadata, pairs: Vec<(Value, Value)>) -> Self {
        Value::Map(pairs.into_iter().collect())
    }
}

/// Whether `:` and then `name` reads back as one keyword in the reader that
/// eucalypt uses. EDN also allows a `:` or `#` inside a keyword, which that
/// reader does not, and does not allow one to start with a number, which that
/// reader does.
fn is_keyword_name(name: &str) -> bool {
    let is_part = |part: &str| {
        let constituent = |c: char| c.is_alphanumeric() || ".*+!-_?$%&=<>".contains(c);
        !part.is_empty() && part.chars().all(constituent)
    };
    // What is either side of a `/` must be a symbol, not a number.
    let is_symbol = |part: &str| {
        let unsigned = part.trim_start_matches(['+', '-', '.']);
        is_part(part) && !unsigned.starts_with(char::is_numeric)
    };
    match name.split_once('/') {
        Some((prefix, rest)) => is_symbol(prefix) && is_symbol(rest),
        None => is_part(name),
    }
}

/// Emitter for EDN
pub struct EdnEmitter<'a> {
    accum: TableAccumulator<Value, Value>,
    out: &'a mut (dyn Write + 'a),
}

impl<'a> EdnEmitter<'a> {
    pub fn new(out: &'a mut (dyn Write + 'a)) -> Self {
        EdnEmitter {
            accum: Default::default(),
            out,
        }
    }
}

impl Emitter for EdnEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "EDN"
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        super::nested_too_deeply(self.accum.depth(), event)
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        if let Some(result) = self.accum.result() {
            writeln!(self.out, "{}", emit_str(result))?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use edn_format::parse_str;

    fn written(symbol: &str) -> String {
        let symbol = Primitive::Sym(symbol.to_string());
        emit_str(&Value::from_primitive(RenderMetadata::empty(), &symbol))
    }

    #[test]
    fn a_symbol_reads_back_as_one_value() {
        let units = [
            "a", "é", "1", "+", ".", "/", ":", " ", "}", "\"", ";", ",", "-", "#", "\\", "\n",
        ];
        for a in units {
            for b in units {
                for c in units {
                    for symbol in [format!("{a}{b}{c}"), format!("a{a}{b}{c}")] {
                        let text = written(&symbol);
                        let read = parse_str(&format!("[{text} 1]")).unwrap();
                        let Value::Vector(items) = &read else {
                            panic!("{text} read as {read:?}");
                        };
                        assert_eq!(items.len(), 2, "{text}");
                        match &items[0] {
                            Value::Keyword(_) => {
                                assert_eq!(emit_str(&items[0]), format!(":{symbol}"))
                            }
                            item => assert_eq!(item, &Value::String(symbol.clone())),
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn ordinary_symbols_are_keywords() {
        for symbol in [
            "a", "to-list", "empty?", "ns/name", "ω", "1", "0.5", "a.b", "+",
        ] {
            assert_eq!(written(symbol), format!(":{symbol}"));
        }
        assert_eq!(written("hello world"), "\"hello world\"");
        assert_eq!(written(""), "\"\"");
    }
}
