//! Structured JSON diagnostic schema (shared types).
//!
//! This is the serde-serialisable contract for a structured JSON diagnostic:
//! level, code, message, primary position, labels, notes, and curated trace.
//! Under `--error-format json` every diagnostic `eu` reports, a warning as
//! well as an error, is one [`JsonDiagnostic`] on a line of its own (JSON
//! Lines), built by [`JsonDiagnostic::from_diagnostic`]. The invariant gate
//! reads the schema back.

use crate::common::sourcemap::SourceMap;
use codespan_reporting::{
    diagnostic::{Diagnostic, LabelStyle, Severity},
    files::{Files, SimpleFiles},
};
use serde::{Deserialize, Serialize};

/// A source position resolved for user-facing output. `in_user_file` is the
/// single most load-bearing field for the invariant gate: it distinguishes a
/// location in code the user wrote from one in the prelude/synthetic machinery.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct JsonPos {
    /// Display path, e.g. "config.eu" or "[prelude]". `None` for a locationless (synthetic) Smid.
    pub file: Option<String>,
    pub line: Option<u32>,
    pub column: Option<u32>,
    /// True iff `file` resolves to a user (non-resource) source. False for prelude/synthetic.
    pub in_user_file: bool,
}

impl JsonPos {
    /// Resolve a `(file_id, byte_offset)` pair, setting `in_user_file` via
    /// the same [`SourceMap::is_user_file`] the human path uses (never
    /// re-derived).
    pub fn resolve(
        file_id: usize,
        start: usize,
        files: &SimpleFiles<String, String>,
        source_map: &SourceMap,
    ) -> Self {
        let (line, column) = match files.location(file_id, start) {
            Ok(loc) => (Some(loc.line_number as u32), Some(loc.column_number as u32)),
            Err(_) => (None, None),
        };
        JsonPos {
            file: files.name(file_id).ok(),
            line,
            column,
            in_user_file: source_map.is_user_file(file_id),
        }
    }

    /// A locationless position (synthetic Smid / no source span).
    pub fn synthetic() -> Self {
        JsonPos {
            file: None,
            line: None,
            column: None,
            in_user_file: false,
        }
    }
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "kebab-case")]
pub enum FrameKind {
    User, // a frame in user source
    /// A named library combinator the user invoked (nth, head, lookup, +),
    /// declared `blame: :boundary` in the prelude and classified by
    /// `SourceMap::classify_frame` (eu-1tkk.7.12).
    Boundary,
    Transparent, // library plumbing (map/fold internals); normally curated out
    /// A frame in user source that library machinery *entered*, rather than
    /// one that called into the failing code — a demand site (eu-1tkk.7.34).
    ///
    /// Identified positionally on the raw pending-call stack: the innermost
    /// user frame with one or more library frames *outside* it (further from
    /// the failure) was not reached by the user calling anything — a
    /// combinator such as `filter` or `map` invoked it as a callback while
    /// forcing a lazily built value. Under laziness that demand can land in
    /// an entirely different declaration from the one that built the value,
    /// so the location has no causal relation to the failure and must never
    /// become the primary label. It stays in the rendered trace, where
    /// "this was forced here" is genuine context.
    ///
    /// Produced only by `eval::error::curate_stack_trace`;
    /// `SourceMap::classify_frame` works from a `Smid` alone and so can
    /// never return it.
    Force,
}

impl FrameKind {
    /// Does this frame sit in source the user wrote?
    ///
    /// True for [`FrameKind::User`] and [`FrameKind::Force`]: both name a
    /// location in the user's own file, and they differ only in whether the
    /// location is eligible to become the primary label. Invariants about
    /// "the trace reaches user code" must use this rather than an equality
    /// test against `User`, or they silently weaken when a trace's only user
    /// anchor happens to be a force site.
    pub fn is_user_source(&self) -> bool {
        matches!(self, FrameKind::User | FrameKind::Force)
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct JsonFrame {
    pub name: Option<String>, // user-facing frame name (e.g. "nth", "map", or a binding name)
    pub pos: JsonPos,
    pub kind: FrameKind,
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct JsonLabel {
    pub pos: JsonPos,
    pub message: String,
    pub primary: bool,
}

#[derive(Debug, Clone, Copy, Serialize, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum JsonLevel {
    Error,
    Warning,
}

#[derive(Debug, Clone, Serialize, Deserialize, PartialEq)]
pub struct JsonDiagnostic {
    pub level: JsonLevel,
    /// Stable error code, e.g. "EU-EVAL-TYPE" (Task 4). `None` until a code is assigned.
    pub code: Option<String>,
    pub message: String,
    /// The primary label's position (duplicated out for the gate's convenience).
    pub primary: JsonPos,
    pub labels: Vec<JsonLabel>,
    pub notes: Vec<String>,
    /// Curated, outermost-first. Empty is legal (some errors have no trace).
    pub trace: Vec<JsonFrame>,
}

impl JsonDiagnostic {
    /// The JSON form of a diagnostic, with the message, code, labels and
    /// notes the human renderer would print. `trace` starts empty: only an
    /// execution error has one.
    pub fn from_diagnostic(
        diagnostic: &Diagnostic<usize>,
        files: &SimpleFiles<String, String>,
        source_map: &SourceMap,
    ) -> Self {
        let labels: Vec<JsonLabel> = diagnostic
            .labels
            .iter()
            .map(|label| JsonLabel {
                pos: JsonPos::resolve(label.file_id, label.range.start, files, source_map),
                message: label.message.clone(),
                primary: label.style == LabelStyle::Primary,
            })
            .collect();

        // Synthetic when there is no primary label, e.g. a suppressed
        // non-user-file assertion primary.
        let primary = labels
            .iter()
            .find(|l| l.primary)
            .map(|l| l.pos.clone())
            .unwrap_or_else(JsonPos::synthetic);

        JsonDiagnostic {
            level: match diagnostic.severity {
                Severity::Bug | Severity::Error => JsonLevel::Error,
                Severity::Warning | Severity::Note | Severity::Help => JsonLevel::Warning,
            },
            code: diagnostic.code.clone(),
            message: diagnostic.message.clone(),
            primary,
            labels,
            notes: diagnostic.notes.clone(),
            trace: vec![],
        }
    }

    /// A diagnostic with no position in any source.
    pub fn unlocated(level: JsonLevel, message: impl Into<String>) -> Self {
        JsonDiagnostic {
            level,
            code: None,
            message: message.into(),
            primary: JsonPos::synthetic(),
            labels: vec![],
            notes: vec![],
            trace: vec![],
        }
    }

    /// The diagnostic as one line of JSON, without the newline.
    pub fn to_line(&self) -> String {
        // Through `Value`, so that keys are in the same (sorted) order in
        // every line.
        let mut value = serde_json::to_value(self).expect("failed to serialise diagnostic as JSON");
        value.sort_all_objects();
        value.to_string()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn roundtrips_through_json() {
        let d = JsonDiagnostic {
            level: JsonLevel::Error,
            code: Some("EU-EVAL-TYPE".into()),
            message: "type mismatch: expected number, found string".into(),
            primary: JsonPos {
                file: Some("x.eu".into()),
                line: Some(3),
                column: Some(9),
                in_user_file: true,
            },
            labels: vec![JsonLabel {
                pos: JsonPos {
                    file: Some("x.eu".into()),
                    line: Some(3),
                    column: Some(9),
                    in_user_file: true,
                },
                message: "here".into(),
                primary: true,
            }],
            notes: vec!["use 'num' to convert".into()],
            trace: vec![JsonFrame {
                name: Some("nth".into()),
                pos: JsonPos {
                    file: Some("[prelude]".into()),
                    line: Some(1380),
                    column: Some(22),
                    in_user_file: false,
                },
                kind: FrameKind::Boundary,
            }],
        };
        let s = serde_json::to_string(&d).unwrap();
        let back: JsonDiagnostic = serde_json::from_str(&s).unwrap();
        assert_eq!(d, back);
        assert!(s.contains("\"in_user_file\""));
    }
}
