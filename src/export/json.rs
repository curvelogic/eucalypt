//! JSON export

use crate::eval::emit::{Emitter, Event, Rejection, RenderMetadata};
use crate::eval::primitive::Primitive;
use std::io::Write;

use super::error::RenderError;
use super::table::{AsKey, FromPairs, FromPrimitive, FromVec, TableAccumulator};

impl AsKey<String> for serde_json::Value {
    fn as_key(&self) -> String {
        // Rejected by `unacceptable` before reaching here; fall back to the
        // value's own rendering rather than aborting should another route
        // arrive (eu-1z503).
        self.as_str()
            .map(|s| s.to_string())
            .unwrap_or_else(|| self.to_string())
    }
}

impl FromPrimitive for serde_json::Value {
    fn from_primitive(_metadata: RenderMetadata, primitive: &Primitive) -> Self {
        match primitive {
            Primitive::Null => serde_json::Value::Null,
            Primitive::Bool(b) => serde_json::Value::Bool(*b),
            Primitive::Sym(s) => serde_json::Value::String(s.clone()),
            Primitive::Str(s) => serde_json::Value::String(s.clone()),
            Primitive::Num(n) => serde_json::Value::Number(n.clone()),
            Primitive::ZonedDateTime(dt) => serde_json::Value::String(super::iso8601(dt)),
        }
    }
}

impl FromVec<serde_json::Value> for serde_json::Value {
    fn from_vec(_metadata: RenderMetadata, slice: Vec<serde_json::Value>) -> Self {
        serde_json::Value::Array(slice)
    }
}

impl FromPairs<String, serde_json::Value> for serde_json::Value {
    fn from_pairs(_metadata: RenderMetadata, pairs: Vec<(String, serde_json::Value)>) -> Self {
        serde_json::Value::Object(pairs.into_iter().collect())
    }
}

/// Currently basic JSON emitter (no tags yet) for bootstrapping
pub struct JsonEmitter<'a> {
    accum: TableAccumulator<String, serde_json::Value>,
    out: &'a mut (dyn Write + 'a),
}

impl<'a> JsonEmitter<'a> {
    pub fn new(out: &'a mut (dyn Write + 'a)) -> Self {
        JsonEmitter {
            accum: Default::default(),
            out,
        }
    }
}

impl Emitter for JsonEmitter<'_> {
    fn format_name(&self) -> &'static str {
        "JSON"
    }

    fn unacceptable(&self, event: &Event) -> Option<Rejection> {
        super::unrepresentable_key("JSON object", self.accum.expecting_key(), event)
            .or_else(|| super::nested_too_deeply(self.accum.depth(), event))
    }

    fn emit(&mut self, event: Event) -> Result<(), RenderError> {
        self.accum.consume(event);
        if let Some(result) = self.accum.result() {
            let rendered = serde_json::to_string_pretty(&result).map_err(|e| {
                RenderError::Serialisation(format!("failed to serialise JSON: {e}"))
            })?;
            writeln!(self.out, "{rendered}")?;
        }
        Ok(())
    }
}
