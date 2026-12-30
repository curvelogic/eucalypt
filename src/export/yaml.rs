//! YAML export
use crate::common::integer::float_text;
use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;

use std::io::Write;

use super::error::RenderError;
use super::table::{AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};
use super::yaml_writer::Yaml;
use super::INTEGER_RANGE_NOTES;

/// Describe why `n` cannot be carried as a YAML integer, or `None` if it can.
///
/// Many YAML readers hold an integer in 64 signed bits, so a JSON-sourced
/// `u64` above `i64::MAX` is not written as one.
fn yaml_integer_overflow(n: &serde_json::Number) -> Option<Rejection> {
    match n.as_u64() {
        Some(u) if !n.is_i64() => Some(
            Rejection::new(format!(
                "the integer {u} is above {}, the largest integer a YAML \
                 integer scalar can carry",
                i64::MAX
            ))
            .with_notes(INTEGER_RANGE_NOTES),
        ),
        _ => None,
    }
}

impl AsKey<Yaml> for Yaml {
    fn as_key(&self) -> Yaml {
        self.clone()
    }
}

impl FromPrimitive for Yaml {
    fn from_primitive(metadata: RenderMetadata, primitive: &Primitive) -> Self {
        let tag = metadata.tag().clone();
        match primitive {
            Primitive::Null => Yaml::plain(tag, "~"),
            Primitive::Bool(b) => Yaml::plain(tag, b.to_string()),
            Primitive::Sym(s) | Primitive::Str(s) => Yaml::string(tag, s),
            // An integer above `i64::MAX` is rejected via `unrepresentable`
            // before it gets here. Should another route ever reach this, its
            // digits are written out, so no data is lost (eu-1tkk.7.20).
            Primitive::Num(n) => match n.as_f64() {
                Some(f) if n.is_f64() => Yaml::plain(tag, float_text(f)),
                _ => Yaml::plain(tag, n.to_string()),
            },
            // Plain, so that it is read back as a date-time
            Primitive::ZonedDateTime(dt) => Yaml::plain(tag, super::iso8601(dt)),
        }
    }
}

impl FromVec<Yaml> for Yaml {
    fn from_vec(metadata: RenderMetadata, v: Vec<Yaml>) -> Self {
        Yaml::list(metadata.tag().clone(), v)
    }
}

impl FromPairs<Yaml, Yaml> for Yaml {
    fn from_pairs(metadata: RenderMetadata, pairs: Vec<(Yaml, Yaml)>) -> Self {
        Yaml::block(metadata.tag().clone(), pairs)
    }
}

/// Writes render events as a YAML document
pub struct YamlEmitter<'a> {
    accum: TableAccumulator<Yaml, Yaml>,
    out: &'a mut (dyn Write + 'a),
}

impl<'a> YamlEmitter<'a> {
    pub fn new(out: &'a mut (dyn Write + 'a)) -> Self {
        YamlEmitter {
            accum: Default::default(),
            out,
        }
    }
}

impl Emitter for YamlEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "YAML"
    }

    fn unrepresentable(&self, primitive: &Primitive) -> Option<Rejection> {
        match primitive {
            Primitive::Num(n) => yaml_integer_overflow(n),
            _ => None,
        }
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        super::nested_too_deeply(self.accum.depth(), event)
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        if let Some(result) = self.accum.result() {
            writeln!(self.out, "{}", result.document())?;
        }
        Ok(())
    }
}
