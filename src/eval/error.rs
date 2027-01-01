//! Execution errors
use crate::common::depth::{MAX_EXPECTATION_DEPTH, MAX_PARALLEL_DEPTH};
use crate::common::diagnostic_json::FrameKind;
use crate::common::evidence::{self, LabelSource};
use crate::common::sourcemap::{compress_cycles, HasSmid, Smid, SourceMap};
use crate::eval::bytecode::PAP_MAX_ARITY;
use crate::eval::emit::Rejection;
use crate::eval::stg::tags::DataConstructor;
use crate::eval::types::IntrinsicType;
use codespan_reporting::diagnostic::Diagnostic;
use codespan_reporting::files::SimpleFiles;
use serde_json::Number;
use std::convert::TryFrom;
use std::io;
use std::sync::Arc;
use thiserror::Error;

use super::stg::compiler::CompileError;

/// Trace length budget shared by the curated human/JSON trace and the
/// objective invariant gate (design spec §5.2 invariant (v), which `git show
/// 0.16.4:docs/superpowers/specs/2026-07-21-diagnostics-overhaul-design.md`
/// shows,
/// `tests/diagnostics_invariants.rs::TRACE_BUDGET`) — centralised here so
/// the two cannot drift apart (eu-1tkk.7.12).
pub const TRACE_BUDGET: usize = 12;

/// The curated trace: the raw (innermost-first) stack/env trace after
/// classify → drop transparent → collapse recursion → keep user+boundary →
/// budget (design spec §4.3, eu-1tkk.7.12). The raw, uncurated trace remains
/// available behind `--debug-trace`.
#[derive(Debug, Clone, Default)]
pub struct CuratedTrace {
    /// Curated frames, innermost-first (matching the raw trace's order):
    /// `User` and `Boundary` only, `Transparent` frames dropped,
    /// consecutive repeats (recursion) collapsed to one representative
    /// occurrence, truncated to `budget`.
    pub frames: Vec<(Smid, FrameKind)>,
    /// The nearest user call-site Smid in the curated trace (the first
    /// `User` frame, i.e. nearest to the point of failure) — the
    /// boundary-rephrasing primary-reassignment target.
    pub primary: Option<Smid>,
    /// How many raw frames were dropped as `Transparent` (debug/diagnostic
    /// use only; not rendered by default).
    pub dropped_transparent: usize,
}

/// How a trace frame will present itself to a reader: the name it is
/// labelled with and the `file:line:col` it resolves to.
///
/// The VM's raw trace already suppresses a frame whose `Smid` equals its
/// predecessor's, but distinct `Smid`s can still denote the same rendered
/// frame — a call's callee node and the call node itself share a start
/// position and an enclosing declaration name, and differ only in how far
/// the span extends (eu-1tkk.7.38). Two such frames print as the same line
/// twice, which reads as spurious recursion.
type FramePosition = (Option<usize>, Option<u32>, Option<String>);

fn frame_position(source_map: &SourceMap, smid: Smid) -> Option<FramePosition> {
    let info = source_map.source_info_for_smid(smid)?;
    Some((
        info.file,
        info.span.map(|s| s.start().into()),
        info.annotation.clone(),
    ))
}

/// Curate a raw (innermost-first) trace: classify every Smid via
/// [`SourceMap::classify_frame`], drop `Transparent` frames entirely,
/// drop a frame that would render identically to the one before it,
/// collapse consecutive repeats (recursion) via the generalised
/// [`compress_cycles`], keep `User` and `Boundary` frames, and truncate to
/// `budget` (design spec §4.3, eu-1tkk.7.12).
///
/// Dropping `Transparent` frames can never remove a `User` frame, so
/// `curate_trace(...).primary` always agrees with searching the raw trace
/// directly for the first user-file Smid — curation changes *presentation*
/// (what a reader sees), not *primary-location selection* (which was
/// already correct, eu-1tkk.7.8). The same holds of the identical-position
/// collapse: it keeps the innermost of the run, so the first `User` frame
/// is the one that was already going to be chosen.
pub fn curate_trace(raw: &[Smid], source_map: &SourceMap, budget: usize) -> CuratedTrace {
    curate(raw, source_map, budget, false)
}

/// Curate a raw *pending-call stack* trace: [`curate_trace`], plus the
/// demand-site rule that only makes sense on a call stack (eu-1tkk.7.34).
///
/// A stack trace's claim to outrank the env trace for primary blame
/// (eu-1tkk.7.8) is that its innermost user frame is the *call site* nearest
/// the failure. That claim holds only while the user frame actually called
/// into the failing code. When one or more library frames sit *outside* it —
/// further from the failure, i.e. later in this innermost-first sequence —
/// the user frame was not reached by the user calling anything: a combinator
/// such as `filter`, `map` or `foldl` invoked it as a callback while forcing
/// a lazily built value.
///
/// Under laziness that demand can land in a completely different declaration
/// from the one that built the value, so the location is causally unrelated
/// to the failure. The frame is labelled [`FrameKind::Force`] and the trace
/// reports no primary candidate at all: every remaining stack frame is
/// further from the failure still and reached it through the same library
/// machinery, so none of them is a call into the failing code either. Blame
/// then falls to the env trace — the lexical scope of the code that actually
/// failed.
///
/// The rule is deliberately not applied to the env trace, which is a lexical
/// scope chain rather than a call chain: "outside" there means "enclosing
/// scope", where an intervening library frame carries no such implication.
pub fn curate_stack_trace(raw: &[Smid], source_map: &SourceMap, budget: usize) -> CuratedTrace {
    curate(raw, source_map, budget, true)
}

fn curate(
    raw: &[Smid],
    source_map: &SourceMap,
    budget: usize,
    demand_site_rule: bool,
) -> CuratedTrace {
    // Classify the raw sequence before dropping anything: the demand-site
    // rule below is positional, and the library frames it looks for are
    // exactly the `Transparent` ones curation is about to discard.
    let raw_classified: Vec<(Smid, FrameKind)> = raw
        .iter()
        .map(|&smid| (smid, source_map.classify_frame(smid)))
        .collect();

    // The innermost user frame, when library machinery entered it rather than
    // the user calling into anything — held as an index into the *raw*
    // sequence, not as a flag consumed by the first surviving frame.
    //
    // That is what makes this rule and the identical-position collapse below
    // commute (eu-1tkk.7.34 x eu-1tkk.7.38): the collapse reads only Smids,
    // the demotion writes only kinds, and both are keyed to the raw sequence,
    // so neither can perturb the other and their order here is immaterial. A
    // `demoted` accumulator would instead mark whichever `User` frame happened
    // to survive rendering — a different question, and one that answers wrongly
    // the moment a collapse drops the demand site while `demand_site` still
    // suppresses the primary. `classify_frame` makes a user-file Smid always
    // `User`, so every frame before this one is a `Boundary` in a resource file
    // and so differs in `FramePosition`'s file component; the collapse cannot
    // reach the demand site today. Keying to the index keeps this correct if
    // that ever stops being true.
    let demand_site: Option<usize> = demand_site_rule
        .then(|| {
            raw_classified
                .iter()
                .position(|(_, kind)| *kind == FrameKind::User)
                .filter(|&i| {
                    raw_classified[i + 1..]
                        .iter()
                        .any(|(_, kind)| *kind != FrameKind::User)
                })
        })
        .flatten();

    let mut dropped_transparent = 0usize;
    let mut previous_position: Option<FramePosition> = None;
    let classified: Vec<(Smid, FrameKind)> = raw_classified
        .into_iter()
        .enumerate()
        .filter_map(|(i, (smid, kind))| {
            if kind == FrameKind::Transparent {
                dropped_transparent += 1;
                return None;
            }
            let position = frame_position(source_map, smid);
            if position.is_some() && position == previous_position {
                return None;
            }
            previous_position = position;
            // Only the innermost user frame is the demand site itself; user
            // frames outside it are ordinary (if more distant) call sites and
            // keep their kind, so the rendered trace still reads as a call
            // chain with one frame marked as the point of forcing.
            if Some(i) == demand_site {
                return Some((smid, FrameKind::Force));
            }
            Some((smid, kind))
        })
        .collect();

    let collapsed: Vec<(Smid, FrameKind)> = compress_cycles(&classified)
        .into_iter()
        .flat_map(|run| run.pattern)
        .collect();

    let primary = if demand_site.is_some() {
        None
    } else {
        collapsed
            .iter()
            .find(|(_, kind)| *kind == FrameKind::User)
            .map(|(smid, _)| *smid)
    };

    let frames = collapsed.into_iter().take(budget).collect();

    CuratedTrace {
        frames,
        primary,
        dropped_transparent,
    }
}

/// Curate the stack (pending-call) trace, then recover the named boundary
/// combinator from the env (lexical-scope) trace when the stack trace alone
/// does not carry one (design spec §4.3: the boundary is "kept as a named
/// secondary" while the primary is the user call site, eu-1tkk.7.12).
///
/// A combinator that raises its own error at its edge — `nth` panicking with
/// `index N out of range for list of length M` rather than letting its
/// internal recursion leak `tail of empty list` — pushes no *pending call*
/// frame of its own: by the time it raises, the call has been entered, so
/// the boundary appears in the env trace (the lexical scope enclosing the
/// failure), not the stack trace. Without this recovery the user would see
/// their own call site but lose the "in 'nth'" naming.
///
/// The recovery is deliberately conditional on the curated stack trace
/// already containing a `User` frame: the boundary is context *for* a user
/// anchor, so with no anchor to attach it to there is nothing to name, and
/// emitting a lone prelude frame would replace an honest empty trace with a
/// misleading one.
pub fn curate_trace_with_env(
    stack: &[Smid],
    env: &[Smid],
    source_map: &SourceMap,
    budget: usize,
) -> CuratedTrace {
    let mut curated = curate_stack_trace(stack, source_map, budget);

    let has_user = curated.frames.iter().any(|(_, k)| k.is_user_source());
    let has_boundary = curated
        .frames
        .iter()
        .any(|(_, k)| *k == FrameKind::Boundary);
    if !has_user || has_boundary {
        return curated;
    }

    if let Some(&(smid, kind)) = curate_trace(env, source_map, budget)
        .frames
        .iter()
        .find(|(_, k)| *k == FrameKind::Boundary)
    {
        // Insert innermost-first, matching the raw trace convention, so the
        // formatter's reversal renders it as the outermost-read context line.
        curated.frames.insert(0, (smid, kind));
        curated.frames.truncate(budget);
    }

    curated
}

/// Format a type mismatch error message, including the actual value when available.
fn format_type_mismatch(
    expected: &IntrinsicType,
    actual: &IntrinsicType,
    value: &Option<String>,
) -> String {
    match value {
        Some(v) => format!("type mismatch: expected {expected}, found {actual} {v}"),
        None => format!("type mismatch: expected {expected}, found {actual}"),
    }
}

/// Generate contextual help notes for type mismatch errors
fn type_mismatch_notes(
    expected: &IntrinsicType,
    actual: &IntrinsicType,
    ev: &Evidence,
) -> Vec<String> {
    use IntrinsicType::*;
    match (expected, actual) {
        (Array, List(_)) => vec!["to make an array from a list, use 'arr.of'".to_string()],
        (Vec, List(_)) => vec!["to make a vec from a list, use 'vec.of'".to_string()],
        (Set, List(_)) => vec!["to make a set from a list, use 'set.of'".to_string()],
        (Number, Record(_)) => vec![
            "blocks (structured values) cannot be used in arithmetic".to_string(),
            "did you mean to access a specific field? use 'block.field' to extract a value \
             before applying arithmetic"
                .to_string(),
        ],
        (Number, String) => {
            let mut notes =
                vec!["to convert a string to a number, use 'num', e.g. 's num'".to_string()];
            if ev.line_has_operator("+") {
                notes.push(
                    "to concatenate strings, use string interpolation or 'str.join-on' \
                     instead of '+'"
                        .to_string(),
                );
            }
            notes
        }
        (String, Number) => vec!["to convert a number to a string, use 'str.of' or \
             string interpolation"
            .to_string()],
        (Number, List(_)) => {
            let mut notes =
                vec!["arithmetic operators like '+' work on numbers, not lists".to_string()];
            if ev.line_has_operator("+") {
                notes.push(
                    "to concatenate two lists, use 'append(xs, ys)' or the '++' operator"
                        .to_string(),
                );
            }
            notes
        }
        (Symbol, String) => vec![
            "a symbol was expected but a string was passed; \
             add a colon prefix to make it a symbol: ':yaml' not \"yaml\", \
             ':key' not \"key\""
                .to_string(),
            "symbols (`:name`) and strings (`\"name\"`) are distinct in eucalypt; \
             functions like 'render-as', 'has', 'lookup-or' take symbol arguments"
                .to_string(),
        ],
        _ => vec![],
    }
}

/// The 'str'-as-converter note for a number, shown when the source uses a
/// bare `str` (eu-oaz72.28).
const STR_NAMESPACE_NUMBER_NOTE: &str = "note: 'str' is a namespace of string functions, \
     not a type conversion function; to convert a number to a string use 'str.of(x)' or \
     string interpolation";

/// The 'str'-as-converter note for a string, shown when the source uses a
/// bare `str` (eu-oaz72.28).
const STR_NAMESPACE_STRING_NOTE: &str = "note: 'str' is a namespace of string functions, \
     not a type conversion function; use 'str.of(x)' or string interpolation to convert \
     values to strings";

/// The notes for a native of type `found` where a value with one of the data
/// tags `expected` was wanted: for a scalar, those for the same scalar boxed.
fn native_mismatch_notes(found: &IntrinsicType, expected: &[u8], ev: &Evidence) -> Vec<String> {
    let boxed = match found {
        IntrinsicType::Number => DataConstructor::BoxedNumber,
        IntrinsicType::String => DataConstructor::BoxedString,
        IntrinsicType::Symbol => DataConstructor::BoxedSymbol,
        IntrinsicType::ZonedDateTime => DataConstructor::BoxedZdt,
        _ => return vec![],
    };
    data_tag_mismatch_notes(boxed.tag(), expected, ev)
}

/// Generate contextual help notes for data tag mismatch errors
fn data_tag_mismatch_notes(actual: u8, expected: &[u8], ev: &Evidence) -> Vec<String> {
    let is_list =
        actual == DataConstructor::ListCons.tag() || actual == DataConstructor::ListNil.tag();
    let is_string = actual == DataConstructor::BoxedString.tag();
    let is_number = actual == DataConstructor::BoxedNumber.tag();
    let is_block = actual == DataConstructor::Block.tag();
    let is_symbol = actual == DataConstructor::BoxedSymbol.tag();
    let is_null = actual == DataConstructor::Unit.tag();
    let expects_block = expected.contains(&DataConstructor::Block.tag());
    let expects_number = expected.contains(&DataConstructor::BoxedNumber.tag());
    let expects_string = expected.contains(&DataConstructor::BoxedString.tag());
    let expects_symbol = expected.contains(&DataConstructor::BoxedSymbol.tag());

    if is_null {
        return vec![
            "a null value was found where a non-null value was expected".to_string(),
            "use 'null?(value)' to check for null before passing to functions that require a value"
                .to_string(),
        ];
    }

    if (is_list || is_number || is_string) && expects_block && !ev.has_lookup() {
        // The '.' notes need a '.' lookup in the source (eu-oaz72.28);
        // the 'str' note has its own evidence.
        if is_number && ev.uses_bare("str") {
            vec![STR_NAMESPACE_NUMBER_NOTE.to_string()]
        } else if is_string && ev.uses_bare("str") {
            vec![STR_NAMESPACE_STRING_NOTE.to_string()]
        } else {
            vec![]
        }
    } else if is_list && expects_block {
        vec![
            "the '.' operator performs key lookup on blocks, not lists".to_string(),
            "for lists, use pipeline functions: 'xs count' (length), 'xs head' (first element), \
             'xs tail' (rest), 'xs !! 0' (nth element, 0-indexed)"
                .to_string(),
        ]
    } else if is_list && expects_number && expects_string {
        // The STR intrinsic (used for string interpolation) expects a scalar type.
        // A list was passed where a scalar was required — likely in string interpolation.
        vec![
            "lists cannot be used directly in string interpolation or string conversion"
                .to_string(),
            "to render a list as a string, use 'render-as', \
             e.g. 'my_list render-as(:json)' or 'my_list render-as(:yaml)'"
                .to_string(),
            "to join a list of strings with a separator, use 'str.join-on', \
             e.g. 'items str.join-on(\", \")'"
                .to_string(),
            "to extract a field from every item in a list of blocks, \
             use 'map', e.g. 'records map(.name)' or 'map(.name, records)'"
                .to_string(),
        ]
    } else if is_list && expects_number {
        let mut notes =
            vec!["arithmetic operators like '+' work on numbers, not lists".to_string()];
        if ev.line_has_operator("+") {
            notes.push(
                "to concatenate two lists, use 'append(xs, ys)' or the '++' operator".to_string(),
            );
        }
        notes
    } else if is_number && expects_block {
        let mut notes = vec![
            "the '.' operator performs key lookup on blocks; \
             numbers do not have fields"
                .to_string(),
            "to apply a function to a number, use pipeline catenation, \
             e.g. 'x abs' or 'x negate' instead of 'x.abs'"
                .to_string(),
        ];
        if ev.uses_bare("str") {
            notes.push(STR_NAMESPACE_NUMBER_NOTE.to_string());
        }
        notes
    } else if is_string && expects_block {
        let mut notes = vec![
            "the '.' operator performs key lookup on blocks; \
             strings do not have fields"
                .to_string(),
            "to apply string functions, use pipeline catenation, \
             e.g. 'x str.to-upper' or 'str.to-lower(x)' instead of 'x.upper'"
                .to_string(),
        ];
        if ev.uses_bare("str") {
            notes.push(STR_NAMESPACE_STRING_NOTE.to_string());
        }
        notes
    } else if is_block && expects_number && expects_string {
        // Block found where a scalar value was expected — this typically happens when
        // a block is passed to string interpolation or a scalar conversion function.
        vec![
            "blocks (structured values) cannot be used as scalar values in string interpolation or conversion functions".to_string(),
            "to include a block in a string, render it to a format: e.g. 'block render-as(:json)'".to_string(),
            "to extract a specific field from the block, use 'block.field' before passing it to a string operation".to_string(),
        ]
    } else if is_block && expects_number {
        vec![
            "blocks (structured values) cannot be used in arithmetic".to_string(),
            "did you mean to access a specific field? use 'block.field' to extract a value \
             before applying arithmetic"
                .to_string(),
        ]
    } else if is_string && expects_number {
        let mut notes =
            vec!["to convert a string to a number, use 'num', e.g. 's num'".to_string()];
        if ev.line_has_operator("+") {
            notes.push(
                "to concatenate strings, use string interpolation or 'str.join-on' \
                 instead of '+'"
                    .to_string(),
            );
        }
        notes
    } else if is_number && expects_string {
        vec!["to convert a number to a string, use 'str.of' or string interpolation".to_string()]
    } else if is_string && expects_symbol {
        vec![
            "a symbol was expected but a string was passed; \
             add a colon prefix: ':yaml' not \"yaml\", ':key' not \"key\""
                .to_string(),
            "symbols (`:name`) and strings (`\"name\"`) are distinct in eucalypt; \
             functions like 'render-as', 'has', 'lookup-or' take symbol arguments"
                .to_string(),
        ]
    } else if is_symbol && expects_string {
        vec![
            "a symbol (`:name`) was found where a string was expected".to_string(),
            "to convert a symbol to a string, use 'str.of', e.g. `str.of(:name)` \
             gives the string `\"name\"`"
                .to_string(),
        ]
    } else {
        vec![]
    }
}

/// Compute the Levenshtein edit distance between two strings.
///
/// This is a simple dynamic programming implementation suitable for
/// short identifier names in error messages.
pub fn levenshtein_distance(a: &str, b: &str) -> usize {
    let a_len = a.len();
    let b_len = b.len();

    if a_len == 0 {
        return b_len;
    }
    if b_len == 0 {
        return a_len;
    }

    // Use a single row with rolling update to save memory
    let mut prev_row: Vec<usize> = (0..=b_len).collect();
    let mut curr_row = vec![0; b_len + 1];

    for (i, a_ch) in a.chars().enumerate() {
        curr_row[0] = i + 1;
        for (j, b_ch) in b.chars().enumerate() {
            let cost = if a_ch == b_ch { 0 } else { 1 };
            curr_row[j + 1] = (prev_row[j] + cost)
                .min(prev_row[j + 1] + 1)
                .min(curr_row[j] + 1);
        }
        std::mem::swap(&mut prev_row, &mut curr_row);
    }

    prev_row[b_len]
}

/// Find similar names from a list of candidates, ranked by edit distance.
///
/// Returns up to `max_suggestions` candidates with edit distance at most
/// `max_distance`. Results are sorted by distance (closest first).
pub fn suggest_similar(
    target: &str,
    candidates: &[String],
    max_suggestions: usize,
    max_distance: usize,
) -> Vec<String> {
    let mut scored: Vec<(usize, &String)> = candidates
        .iter()
        .map(|c| (levenshtein_distance(target, c), c))
        .filter(|(d, _)| *d > 0 && *d <= max_distance)
        .collect();

    scored.sort_by_key(|(d, _)| *d);
    scored
        .into_iter()
        .take(max_suggestions)
        .map(|(_, name)| name.clone())
        .collect()
}

/// Format a "did you mean?" hint from a list of suggestions.
pub fn format_suggestions(suggestions: &[String]) -> Option<String> {
    if suggestions.is_empty() {
        return None;
    }
    let quoted: Vec<String> = suggestions.iter().map(|s| format!("'{s}'")).collect();
    Some(format!("similar keys: {}", quoted.join(", ")))
}

/// Format a lookup failure message, including suggestions or available keys
fn format_lookup_failure(key: &str, suggestions: &[String], available: &[String]) -> String {
    let mut msg = format!("key '{key}' not found in block");
    if let Some(hint) = format_suggestions(suggestions) {
        msg.push_str(&format!("\n  help: {hint}"));
    } else if !available.is_empty() {
        // No close matches — show the full set of available keys (capped at 8)
        let shown: Vec<String> = available.iter().take(8).map(|s| format!("'{s}'")).collect();
        let suffix = if available.len() > 8 {
            format!(" (and {} more)", available.len() - 8)
        } else {
            String::new()
        };
        msg.push_str(&format!(
            "\n  help: available keys: {}{}",
            shown.join(", "),
            suffix
        ));
    }
    msg
}

/// Generate contextual notes for lookup failure errors.
///
/// Recognises common Python/Ruby string method names used as block keys and
/// suggests the correct eucalypt equivalents in the `str` namespace.
fn lookup_failure_notes(key: &str, suggestions: &[String]) -> Vec<String> {
    // Only produce extra notes when there are no edit-distance suggestions,
    // i.e. the key is genuinely unknown and not a near-miss of an existing key.
    if !suggestions.is_empty() {
        return vec![];
    }
    match key {
        "upper" | "toUpper" | "toUpperCase" | "toupper" => {
            vec!["to convert a string to upper case, use 'str.to-upper', \
             e.g. 'text str.to-upper'"
                .to_string()]
        }
        "lower" | "toLower" | "toLowerCase" | "tolower" => {
            vec!["to convert a string to lower case, use 'str.to-lower', \
             e.g. 'text str.to-lower'"
                .to_string()]
        }
        "replace" | "sub" | "gsub" => vec![
            "use 'str.replace(pattern, replacement, s)' to replace all regex matches, \
             e.g. 'text str.replace(\"foo\", \"bar\")'"
                .to_string(),
        ],
        "strip" | "trim" | "rstrip" | "lstrip" => vec!["to remove surrounding whitespace from a \
             string, use 'str.trim', e.g. 'text str.trim'"
            .to_string()],
        "startswith" | "starts_with" | "startsWith" | "hasPrefix" => vec![
            "use 'str.starts-with?(re, s)' to test if a string starts with a pattern, \
             e.g. 'text str.starts-with?(\"prefix\")'"
                .to_string(),
        ],
        "endswith" | "ends_with" | "endsWith" | "hasSuffix" => vec![
            "use 'str.ends-with?(re, s)' to test if a string ends with a pattern, \
             e.g. 'text str.ends-with?(\"suffix\")'"
                .to_string(),
        ],
        "find" | "index" | "indexOf" | "indexof" => {
            vec!["eucalypt has no string 'find'/'index' function; \
             to extract a substring use 'str.extract(re, s)' with a capture group, \
             e.g. 'text str.extract(\"(pattern)\")'"
                .to_string()]
        }
        "encode" | "decode" => vec!["to encode a string as base64 use 'str.base64-encode', \
             to decode use 'str.base64-decode'"
            .to_string()],
        "format" | "sprintf" | "printf" => {
            vec!["to format a value as a string, use 'str.format', \
             e.g. 'x str.format(\"%.2f\")' for two decimal places"
                .to_string()]
        }
        "contains?" | "contains" | "includes?" | "includes" => vec![
            "use 'str.contains?(pattern, s)' to test if a string contains a pattern, \
             e.g. 'text str.contains?(\"word\")'"
                .to_string(),
            "note: 'str.contains?' uses a regular expression, so special \
             characters like '.', '+', '*' must be escaped with '\\'"
                .to_string(),
        ],
        "replace-all" | "substitute" => vec![
            "use 'str.replace(pattern, replacement, s)' to replace all regex matches, \
             e.g. 'text str.replace(\"foo\", \"bar\")'"
                .to_string(),
        ],
        "substring" | "substr" => vec!["eucalypt has no substring function; \
             use 'str.extract(re)' with a capturing regex to extract a portion of a string"
            .to_string()],
        "reverse" => vec!["eucalypt has no built-in string reverse function; \
             use 'str.letters' to get individual characters, then 'reverse' the list, \
             then 'str.join-on(\"\")'"
            .to_string()],
        "to-string" | "to_string" | "toString" => vec![
            "to convert a value to a string, use 'str.of', e.g. `str.of(42)`, \
             or string interpolation: `\"{42}\"`"
                .to_string(),
        ],
        "pad" | "pad-left" | "pad-right" | "rpad" | "lpad" | "padStart" | "padEnd" => vec![
            "to pad a string, use 'str.format' with a printf width specifier, \
             e.g. `42 str.format(\"%10d\")` for right-padding"
                .to_string(),
        ],
        _ => vec![],
    }
}

/// The `NotValue` context for a function application where a primitive
/// value was expected. Shared by the raise site and every reader of it, so
/// rewording it cannot silently disable a note (eu-oaz72.133).
pub const NOT_VALUE_FUNCTION_APPLICATION: &str = "a function application";

/// Format a "not a value" error message when a non-value expression is found
/// where a primitive value was expected.
fn format_not_value(context: &str) -> String {
    match context {
        NOT_VALUE_FUNCTION_APPLICATION => {
            "expected a primitive value but found an unevaluated function application\n  \
             help: this often means a function received fewer arguments than it needs, \
             producing a partial application instead of a result\n  \
             help: check that all functions in the pipeline receive the correct number of \
             arguments — e.g. 'add(x, y)' needs two args but 'xs map(add)' applies 'add' \
             to each element with only one arg"
                .to_string()
        }
        "a data constructor (e.g. block or list)" | "a data constructor" => {
            "expected a primitive value but found a structured value (block or list)\n  \
             help: to extract a field from a block, use '.field' notation; \
             to extract an element from a list, use 'head' or 'nth(n, list)'"
                .to_string()
        }
        "a boolean (true)" | "a boolean (false)" => {
            "expected a primitive number, string, or symbol but found a boolean\n  \
             help: use 'if(condition, then_value, else_value)' to convert a boolean to a value\n  \
             help: eucalypt booleans cannot be used in arithmetic or as strings directly"
                .to_string()
        }
        "a list" => "expected a primitive value but found a list\n  \
             help: to access elements, use 'head' (first element) or 'xs !! n' (nth element)\n  \
             help: to convert a list of strings to a single string, use 'str.join-on'"
            .to_string(),
        "a block" => "expected a primitive value but found a block\n  \
             help: to extract a field, use '.field' notation, e.g. 'block.field'"
            .to_string(),
        "type data" => "expected a primitive value but found type data".to_string(),
        c if !c.is_empty() => {
            format!(
                "expected a primitive value but found {c}\n  \
                 help: this can occur when a function or structured value appears \
                 where a primitive (number, string, etc.) was expected"
            )
        }
        _ => "expected a value but found an unevaluated expression\n  \
              help: this can occur when a function or structured value appears \
              where a primitive (number, string, etc.) was expected"
            .to_string(),
    }
}

/// The source evidence available to gate a hint (eu-oaz72.28): the line
/// under the diagnostic's primary label, or nothing when no source text is
/// available. A hint that guesses at a cause is shown only when its
/// evidence is present.
struct Evidence<'a>(Option<LabelSource<'a>>);

impl Evidence<'_> {
    /// The labelled line contains the operator `op`.
    fn line_has_operator(&self, op: &str) -> bool {
        self.0.as_ref().is_some_and(|s| s.line_has_operator(op))
    }

    /// The labelled line contains `word` as a whole identifier.
    fn line_has_word(&self, word: &str) -> bool {
        self.0.as_ref().is_some_and(|s| s.line_has_word(word))
    }

    /// The labelled line uses `name` bare — as a name not followed by
    /// `.` — as in `str(x)`, `x str` or `x.str`, but not `str.of`.
    fn uses_bare(&self, name: &str) -> bool {
        self.0
            .as_ref()
            .is_some_and(|s| evidence::uses_bare(s.line, name))
    }

    /// The labelled value is looked up with '.': `x.name`, `"abc".upper`,
    /// or `[1, 2]` followed by `.name` on a continuation line. A namespace
    /// call elsewhere on the line, such as `str.of`, is not evidence.
    fn has_lookup(&self) -> bool {
        self.0.as_ref().is_some_and(LabelSource::is_looked_up)
    }
}

/// The note stating the parse of a pipeline step (eu-oaz72.29), for an
/// error raised at an infix-operator expression that cook made, without
/// parentheses in the source, the function operand of a catenation:
/// `c nth(i) = 2` read as `c (nth(i) = 2)`.
///
/// Shown only for an error raised at that operator's own location (never
/// one borrowed from a trace) and only for the two failures that parse
/// produces: the operator's result is called (`NotCallable`), or the
/// operator receives a function, the step's partial application, as an
/// operand (`UnexpectedFunction`, `CannotReturnFunToCase`, or `NotValue`
/// for a function application).
fn catenation_operand_note(
    inner: &ExecutionError,
    source_map: &SourceMap,
    files: &SimpleFiles<String, String>,
) -> Option<String> {
    let shape = match inner {
        ExecutionError::NotCallable(..)
        | ExecutionError::UnexpectedFunction(..)
        | ExecutionError::CannotReturnFunToCase(..) => true,
        ExecutionError::NotValue(_, context) => context == NOT_VALUE_FUNCTION_APPLICATION,
        _ => false,
    };
    if !shape {
        return None;
    }
    let info = source_map.source_info_for_smid(inner.smid())?;
    let (file, span) = (info.file?, info.span?);
    if !source_map.is_user_file(file) {
        return None;
    }
    // Only an operand blamed by its own location (eu-oaz72.121, and
    // eu-oaz72.151 for case scrutinees) is found from the step head;
    // every other error is raised at the operator.
    let by_head = || {
        let (ExecutionError::UnexpectedFunction(..) | ExecutionError::CannotReturnFunToCase(..)) =
            inner
        else {
            return None;
        };
        let source: &str = codespan_reporting::files::Files::source(files, file).ok()?;
        source_map.catenation_operand_by_head(file, span, source)
    };
    let operand = source_map.catenation_operand(file, span).or_else(by_head)?;
    evidence::catenation_note(operand, source_map, files)
}

/// Generate notes for "not callable" errors (eu-oaz72.28).
///
/// Every note here is either a fact about the value that was called or is
/// shown only when the source under the error's label gives evidence for
/// it.
fn not_callable_notes(actual_type: &str, ev: &Evidence) -> Vec<String> {
    let mut notes = vec![];
    if actual_type == "list" {
        notes.push(
            "lists are not callable; to access elements by index use 'nth(index, list)' \
             or pipeline form 'list nth(index)'"
                .to_string(),
        );
        notes.push(
            "for the first element use 'list head'; for the rest use 'list tail'".to_string(),
        );
    }
    let label = ev.0.as_ref().map_or("", |s| s.text().trim());
    if evidence::is_operator(label) {
        notes.push(format!(
            "note: the value called here is the result of '{label}'"
        ));
    } else if let Some(source) = ev.0.as_ref() {
        // A literal called because it follows another expression: `x 5`.
        if evidence::is_literal(label) && evidence::ends_with_value(source.before()) {
            notes.push(format!(
                "note: '{label}' follows another expression with no operator between \
                 them, so it is called with that expression as its argument \
                 (catenation: 'x f' means 'f(x)')"
            ));
        }
    }
    if matches!(actual_type, "true" | "false")
        && (ev.line_has_word("and") || ev.line_has_word("or"))
    {
        notes.push(
            "note: 'and' and 'or' are ordinary functions in eucalypt, not infix logical \
             operators; use '&&' and '||' for logical conjunction and disjunction"
                .to_string(),
        );
    }
    notes
}

/// Generate contextual notes for `UnexpectedFunction` errors: a function
/// value (an unsaturated lambda or a partial application) found where a
/// non-function value was expected. Deliberately does not suggest
/// `block.field` — the value is a function, never a block (eu-1tkk.7.9).
///
/// The hint assumes an under-applied call, so it is not shown where the
/// lone-anaphor note explains the function instead: an argument that is
/// the identity function is not missing arguments (eu-oaz72.141).
fn unexpected_function_notes() -> Vec<String> {
    vec![
        "a function value cannot be used directly here; it must first be called with \
          all of its remaining arguments"
            .to_string(),
    ]
}

/// The note stating that an argument is a lone anaphor (eu-oaz72.132),
/// for an error whose primary label is a juxtaposed call that cook gave
/// an argument consisting of one expression anaphor and nothing else:
/// `nth(_)` passes `nth` the identity function.
///
/// Shown only when the error says a function arrived where a value was
/// wanted, and only when the label is exactly that call or one of its
/// lone anaphors (the identity function blamed at its own location,
/// eu-sylbt).
fn lone_anaphor_note(
    inner: &ExecutionError,
    primary: Option<(usize, codespan::Span)>,
    source_map: &SourceMap,
    files: &SimpleFiles<String, String>,
) -> Option<String> {
    let shape = match inner {
        ExecutionError::TypeMismatch(_, detail) => {
            matches!(detail.1, IntrinsicType::Function(..))
        }
        ExecutionError::UnexpectedFunction(..) | ExecutionError::CannotReturnFunToCase(..) => true,
        ExecutionError::NotValue(_, context) => context == "a function application",
        // A function passed as a dict key: `ks map(dict.get-in-or(d, 0, _))`
        // (eu-fnhjw). Which anaphors it can be is settled below.
        ExecutionError::BadDictKey(_, _, function) => function.is_some(),
        // A function given as a set or vec element: `xs map(set.add(_, s))`
        // (eu-sskt1).
        ExecutionError::InvalidElement(_, detail) => detail.2.is_some(),
        _ => false,
    };
    if !shape {
        return None;
    }
    let (file, span) = primary?;
    let call = source_map
        .lone_anaphor_call(file, span)
        .or_else(|| source_map.lone_anaphor_call_by_anaphor(file, span))?;
    // An argument that failed because it is some other function is not the
    // anaphor's fault: `(+ 1) map-keys(_)` (eu-xind0.9). The function's own
    // location is by now the error's, if it is in a user file
    // (`blame_operand`).
    if let ExecutionError::UnexpectedFunction(location, _, operand) = inner {
        let function = if operand.is_valid() {
            *operand
        } else {
            *location
        };
        if !call
            .anaphors
            .iter()
            .any(|(_, anaphor)| source_map.lone_anaphor_annotation(*anaphor) == Some(function))
        {
            return None;
        }
    }
    let source: &str = codespan_reporting::files::Files::source(files, file).ok()?;
    let text = |smid: Smid| -> Option<String> {
        let info = source_map.source_info_for_smid(smid)?;
        if info.file? != file {
            return None;
        }
        let span = info.span?;
        let text = source.get(span.start().to_usize()..span.end().to_usize())?;
        // On one line, token by token, so whitespace inside a string is
        // kept even when the call spans lines, and comments are dropped.
        Some(crate::common::evidence::one_line(text))
    };
    // A rejected dict key or set element is one argument only: keep the
    // anaphor whose identity function is the rejected value, so another
    // argument that evaluated to a function is not blamed on an anaphor
    // (eu-fnhjw, eu-sskt1). Each such identity function carries an
    // annotation of its own, a copy of the call's location that no other
    // value has.
    let rejected = match inner {
        ExecutionError::BadDictKey(_, _, function) => *function,
        ExecutionError::InvalidElement(_, detail) => detail.2,
        _ => None,
    };
    let lone: Vec<(usize, Smid)> = match rejected {
        Some(function) => call
            .anaphors
            .iter()
            .filter(|(_, anaphor)| source_map.lone_anaphor_annotation(*anaphor) == Some(function))
            .copied()
            .collect(),
        None => call.anaphors.clone(),
    };
    if lone.is_empty() {
        return None;
    }
    let whole = text(call.call)?;
    let anaphors = lone
        .iter()
        .map(|(_, smid)| text(*smid).map(|t| format!("'{t}'")))
        .collect::<Option<Vec<_>>>()?;
    let positions: Vec<String> = lone.iter().map(|(i, _)| (i + 1).to_string()).collect();
    let and = |items: &[String]| match items {
        [] => String::new(),
        [one] => one.clone(),
        [init @ .., last] => format!("{} and {last}", init.join(", ")),
    };
    let fact = match (call.arity, anaphors.len()) {
        (1, _) => format!(
            "{} is the whole argument, so the argument is the identity function",
            anaphors[0]
        ),
        (_, 1) => format!(
            "{} is the whole of argument {}, so that argument is the identity function",
            anaphors[0], positions[0]
        ),
        _ => format!(
            "{} are the whole of arguments {}, so each of those arguments is the identity \
             function",
            and(&anaphors),
            and(&positions)
        ),
    };
    let bounds = if call.arity == 1 {
        "parentheses"
    } else {
        "commas and parentheses"
    };
    Some(format!(
        "note: in '{whole}', {fact}: an expression anaphor's scope ends at the {bounds} round it"
    ))
}

/// Longest string value, in characters, quoted in a "not callable" error.
const CALLED_STRING_LIMIT: usize = 40;

/// The most contract violations an error lists, each in a note of its own.
const MAX_VIOLATION_NOTES: usize = 20;

/// Render a called string for a "not callable" error: quoted, and truncated
/// past [`CALLED_STRING_LIMIT`] characters (eu-cro39).
pub fn describe_called_string(text: &str) -> String {
    let mut shown: String = text.chars().take(CALLED_STRING_LIMIT).collect();
    if text.chars().nth(CALLED_STRING_LIMIT).is_some() {
        shown.push('…');
    }
    format!("{shown:?}")
}

/// Format a "not callable" error message with the actual type of value found
///
/// When the value itself is known (`value`, already rendered) the message
/// names it: "tried to call the number -1 as a function" (eu-cro39).
fn format_not_callable(actual_type: &str, value: Option<&str>) -> String {
    if actual_type.is_empty() {
        "tried to call a value that is not a function".to_string()
    } else if let Some(value) = value {
        format!(
            "tried to call the {actual_type} {value} as a function\n  \
             help: only functions and blocks can be called with arguments"
        )
    } else {
        format!(
            "tried to call a {actual_type} as a function\n  \
             help: only functions and blocks can be called with arguments"
        )
    }
}

/// Format a "lookup on a function" error message: `.key` syntax was used on
/// a value that evaluated to a function rather than a block.
///
/// `key` is `None` from the dispatch loop, which does not have the symbol
/// pool to resolve the key's name (see `return_fun` in the bytecode machine).
fn format_lookup_on_function(key: Option<&str>) -> String {
    match key {
        Some(key) => format!(
            "cannot look up key '{key}' on a function value\n  \
             help: '.' looks up keys in blocks; the value before '.' must be a block, not a function\n  \
             help: if the function returns a block when called, call it first, \
             e.g. 'f(x).{key}' instead of 'f.{key}'"
        ),
        None => "cannot look up a key on a function value\n  \
             help: '.' looks up keys in blocks; the value before '.' must be a block, not a function\n  \
             help: if the function returns a block when called, call it first, \
             e.g. 'f(x).key' instead of 'f.key'"
            .to_string(),
    }
}

/// Format a "function where value expected" error message.
///
/// This error typically occurs when operator precedence causes a
/// function (e.g. a partially applied operator) to be passed where a
/// scalar value was expected. The most common trigger is the low
/// precedence of catenation (juxtaposition) in expressions like
/// `xs head + 1` which parses as `xs (head + 1)` rather than the
/// intended `(xs head) + 1`.
fn format_cannot_return_fun(expected_tags: &[u8]) -> String {
    let msg = if expected_tags.is_empty() {
        "type mismatch: received a function where a value was expected".to_string()
    } else {
        format!(
            "type mismatch: received a function where {} was expected",
            display_expected_tags(expected_tags)
        )
    };
    msg
}

/// Format the error for a native of type `found` where a value with one of
/// the data tags `expected` was wanted.
fn format_native_mismatch(found: &IntrinsicType, expected: &[u8]) -> String {
    if expected.is_empty() {
        format!(
            "type mismatch: received {} where a block or list was expected",
            crate::eval::stg::support::with_article(found)
        )
    } else {
        format!(
            "type mismatch: expected {}, found {found}",
            display_expected_tags(expected)
        )
    }
}

/// Format a division by zero error message with the operation context
fn format_division_by_zero(operation: &str) -> String {
    if operation.is_empty() {
        "division by zero".to_string()
    } else {
        format!(
            "division by zero in {operation}\n  \
             help: the divisor evaluated to zero"
        )
    }
}

/// Format an unknown format error message listing valid export formats
fn format_unknown_format(name: &str) -> String {
    format!(
        "unknown export format '{name}'\n  \
         help: supported formats are: yaml, json, toml, text, edn, html"
    )
}

/// Format a bad format string error message with help about valid specifiers
fn format_bad_format_string(detail: &str) -> String {
    format!(
        "bad format string: {detail}\n  \
         help: a format is %, then flags (-, 0, +), a width and a .precision \
         if wanted, then one of d i u x X o b e E f F g G c s, as in %d or %8.2f; %% is a percent sign"
    )
}

/// The message for [`ExecutionError::InvalidElement`]. Set elements may
/// also be lists of elements (design note OPEN 8); vec elements may not.
fn format_invalid_element(collection: &IntrinsicType, found: &str) -> String {
    let allowed = if *collection == IntrinsicType::Set {
        "numbers, strings, symbols, booleans or null, or lists of them"
    } else {
        "numbers, strings, symbols, booleans or null"
    };
    format!("{found} cannot be a {collection} element: {collection} elements must be {allowed}")
}

/// Format a bad timezone string error message
fn format_bad_timezone(tz: &str) -> String {
    format!(
        "unrecognised time zone '{tz}'\n  \
         help: use an IANA timezone name (e.g. 'Europe/London', 'America/New_York') \
         or a UTC offset string (e.g. '+0100', '-0530', 'UTC')"
    )
}

/// The indefinite article for a kind of value.
fn article(kind: &str) -> &'static str {
    if kind.starts_with(['a', 'e', 'i', 'o', 'I']) {
        "an"
    } else {
        "a"
    }
}

/// Format a bad datetime components error with a hint about valid ranges
fn format_bad_datetime_components(
    y: &Number,
    m: &Number,
    d: &Number,
    h: &Number,
    min: &Number,
    s: &Number,
    tz: &str,
) -> String {
    // Try to identify which component is out of range
    let hint = if m.as_u64().is_some_and(|v| v == 0 || v > 12) {
        format!("month {m} is out of range; months are numbered 1–12")
    } else if d.as_u64().is_some_and(|v| v == 0 || v > 31) {
        format!("day {d} is out of range; days are numbered 1–31 (depending on month)")
    } else if h.as_u64().is_some_and(|v| v > 23) {
        format!("hour {h} is out of range; valid hours are 0–23")
    } else if min.as_u64().is_some_and(|v| v > 59) {
        format!("minute {min} is out of range; valid minutes are 0–59")
    } else if s.as_f64().is_some_and(|v| !(0.0..60.0).contains(&v)) {
        format!("second {s} is out of range; valid seconds are from 0 up to, but not including, 60")
    } else {
        format!(
            "the combination ({y}, {m}, {d}) does not form a valid calendar date \
             (e.g. February has at most 29 days)"
        )
    };
    format!(
        "invalid date/time components: {hint}\n  \
         help: cal.zdt takes (year, month, day, hour, minute, second, timezone), \
         e.g. cal.zdt(2023, 1, 15, 10, 30, 0, \"UTC\")\n  \
         note: given components were ({y}, {m}, {d}, {h}, {min}, {s}, {tz})"
    )
}

/// Render a number for an error message without losing digits.
///
/// `Display` for `f64` (and `serde_json::Number`) prints the shortest
/// digits that round-trip, so the exactly-representable float 2^63 appears
/// as `9223372036854776000` or `9.223372036854776e18`. Floats of magnitude
/// 2^53 or more (all of them whole) are printed with their exact decimal
/// digits instead; smaller values keep the usual rendering.
pub fn exact_number(n: &Number) -> String {
    match n.as_f64() {
        Some(f) if !n.is_i64() && !n.is_u64() && f.abs() >= 2f64.powi(53) => exact_f64(f),
        _ => n.to_string(),
    }
}

/// As [`exact_number`], for a bare `f64`.
pub fn exact_f64(f: f64) -> String {
    if f.is_finite() && f.abs() >= 2f64.powi(53) {
        format!("{f:.0}")
    } else {
        format!("{f}")
    }
}

/// As [`display_number`], for a bare `f64`.
pub fn display_f64(f: f64) -> String {
    if f.is_finite() && f.abs() >= 2f64.powi(126) {
        Number::from_f64(f).map_or_else(|| format!("{f:e}"), |n| n.to_string())
    } else {
        exact_f64(f)
    }
}

/// Like [`exact_number`] but keeps the compact scientific form for
/// magnitudes of 2^126 and above, where a full digit string would be
/// unreadably long and the exact value adds nothing.
pub fn display_number(n: &Number) -> String {
    match n.as_f64() {
        Some(f) if !n.is_i64() && !n.is_u64() && f.abs() >= 2f64.powi(126) => n.to_string(),
        _ => exact_number(n),
    }
}

/// Convert a data tag number to a human-readable type name for error messages
fn display_data_tag(tag: u8) -> String {
    match DataConstructor::try_from(tag) {
        Ok(dc) => dc.to_string(),
        Err(()) => format!("unknown type (tag {tag})"),
    }
}

/// Format expected tags as a human-readable list
fn display_expected_tags(tags: &[u8]) -> String {
    let names: Vec<String> = tags.iter().map(|t| display_data_tag(*t)).collect();
    match names.len() {
        0 => "unknown".to_string(),
        1 => names[0].clone(),
        _ => {
            let (last, rest) = names.split_last().unwrap();
            format!("{} or {}", rest.join(", "), last)
        }
    }
}

#[derive(Debug, Clone, Error)]
pub enum ExecutionError {
    /// wrapped, env trace, stack trace and last-known source location
    /// (boxed together to keep this variant — constructed on every VM
    /// error-propagation step — pointer-sized rather than carrying two
    /// inline `Vec`s). See [`ExecutionError::last_annotation`] and
    /// [`ExecutionError::inner_annotation`] for what the third and fourth
    /// elements are for.
    #[error("{0}")]
    Traced(Box<ExecutionError>, Box<(Vec<Smid>, Vec<Smid>, Smid, Smid)>),
    #[error("allocation error")]
    AllocationError,
    /// The heap still in use after a collection exhausts the
    /// `--heap-limit-mib` limit: `(MiB in use, limit MiB)`, where in use
    /// is the live data (eu-oaz72.4) or the blocks held (eu-oaz72.73),
    /// either with the memory held off the heap added (eu-rskpd): the
    /// continuation stacks, which are still in use, and the working memory
    /// and evacuation reserve the next collection will need, estimated
    /// from this one. The message therefore says the memory is needed
    /// after the collection, not that it is all still in use.
    #[error(
        "heap limit exceeded: {0} MiB is needed after garbage collection, \
         against a heap limit of {1} MiB (raise --heap-limit-mib, or use 0 for no limit)"
    )]
    HeapLimitExceeded(usize, usize),
    /// One intrinsic call took the heap past what its limit allows before
    /// a collection could run (`HeapError::CallOverLimit`):
    /// `(held MiB, limit MiB)`.
    #[error(
        "heap limit exceeded: {1} MiB is held while one function builds its result, \
         against a heap limit of {2} MiB (raise --heap-limit-mib, or use 0 for no limit)"
    )]
    HeapLimitExceededInCall(Smid, usize, usize),
    /// One object is larger than the whole heap limit
    /// (`HeapError::LargerThanLimit`): `(object MiB, limit MiB)`.
    #[error(
        "heap limit exceeded: a single value needs {1} MiB, \
         against a heap limit of {2} MiB (raise --heap-limit-mib, or use 0 for no limit)"
    )]
    ValueLargerThanHeapLimit(Smid, usize, usize),
    #[error("expected {1} received {2}")]
    ArityMismatch(Smid, usize, usize),
    #[error("binding missing from environment")]
    NotFound(Smid),
    #[error("empty environment")]
    EmptyEnvironment,
    #[error("bad index {0} into environment")]
    BadEnvironmentIndex(usize),
    #[error("bad index {0} into globals")]
    BadGlobalIndex(usize),
    #[error("{}", format_bad_format_string(.1))]
    BadFormatString(Smid, String),
    #[error("found free var {1}")]
    FreeVar(Smid, String),
    #[error("code not valid for execution")]
    InvalidCode(Smid),
    #[error("{}", format_lookup_failure(&.1.0, &.1.1, &.1.2))]
    LookupFailure(Smid, Box<(String, Vec<String>, Vec<String>)>),
    #[error("{}", format_type_mismatch(&.1.0, &.1.1, &.1.2))]
    TypeMismatch(Smid, Box<(IntrinsicType, IntrinsicType, Option<String>)>),
    #[error("unknown intrinsic {1}")]
    UnknownIntrinsic(Smid, String),
    #[error("{}", format_not_callable(.1, .2.as_deref()))]
    NotCallable(Smid, String, Option<String>),
    /// A literal `.key` lookup was performed on a value that evaluated to a
    /// function rather than a block.
    ///
    /// Distinct from `NotCallable` (raised for `f(x)` call syntax on a
    /// non-callable value): this is the opposite mistake — `.` syntax was
    /// used, which performs a key lookup and requires a block, but the
    /// receiver evaluated to a function/lambda instead. Reporting this via
    /// `NotCallable` with `actual_type = "function"` previously produced the
    /// self-contradictory "tried to call a function as a function"
    /// (eu-m93j).
    #[error("{}", format_lookup_on_function(.1.as_deref()))]
    LookupOnFunction(Smid, Option<String> /* key name, if resolvable */),
    /// A function value (an unsaturated lambda or a partial application)
    /// was found where a non-function value (e.g. a number or string) was
    /// expected.
    ///
    /// Function values have no data-constructor tag, so before this variant
    /// existed the fallback path defaulted to reporting them as a `block`
    /// (`NoBranchForDataTag` with a synthetic `Block` tag), which produced a
    /// self-contradictory message and a misdirecting `did you mean
    /// block.field?` hint for a value that was never a block (eu-1tkk.7.9).
    #[error("type mismatch: expected {1}, found a function")]
    ///
    /// The third field is the function operand's own annotation (the
    /// under-applied call as written), which replaces the machine's register
    /// as the primary location when it lies in a user file (eu-oaz72.121);
    /// invalid when the operand has none.
    UnexpectedFunction(
        Smid,
        &'static str, /* expected kind, e.g. "number" */
        Smid,
    ),
    #[error("{}", format_not_value(.1))]
    NotValue(Smid, String),
    /// A value that cannot be stored in a set or vec was given as an
    /// element (to `set.of`, `set.add`, `set.remove` or `vec.of`).
    ///
    /// Carries the collection type (`Set` or `Vec`) and a description of
    /// the rejected element, e.g. "a list". The message names the element
    /// as the problem, so a set given as a set element no longer reads as
    /// the contradictory "expected set, found set" (eu-oaz72.74).
    ///
    /// `.1.2` is, when the element is a function, the function's own
    /// annotation: where it was written, so a lone-anaphor note can tell
    /// which argument it came from (eu-sskt1).
    #[error("{}", format_invalid_element(&.1.0, &.1.1))]
    InvalidElement(Smid, Box<(IntrinsicType, String, Option<Smid>)>),
    #[error("bad regex: {}\n  help: the pattern '{}' is not a valid regular expression", .1.1, .1.0)]
    BadRegex(Smid, Box<(String, String)>),
    #[error("{}", format_bad_datetime_components(&.1.0, &.1.1, &.1.2, &.1.3, &.1.4, &.1.5, &.1.6))]
    BadDateTimeComponents(
        Smid,
        Box<(Number, Number, Number, Number, Number, Number, String)>,
    ),
    /// A local time that a named zone's clocks skip: `(local time, zone)`.
    #[error("the time {} does not exist in {}: the clocks go forward past it\n  help: give a time after the change, or an offset such as '+0100' in place of the zone", .1.0, .1.1)]
    SkippedLocalTime(Smid, Box<(String, String)>),
    #[error("{}", format_bad_timezone(.1))]
    BadTimeZone(Smid, String),
    #[error("bad timestamp ({1})")]
    BadTimestamp(Smid, Number),
    #[error("bad datetime format '{1}': not a recognised ISO 8601 datetime string\n  help: expected a format like '2024-01-15T09:30:00+00:00' or '2024-01-15'")]
    BadDateTimeString(Smid, String),
    /// A value that a printf-style format cannot write, with what the
    /// format needs
    #[error("bad value for a format: {1}")]
    BadValueForFormat(Smid, String),
    #[error("bad number format: {1}")]
    BadNumberFormat(Smid, String),
    #[error("could not format {} with {}", .1.1, .1.0)]
    FormatError(Smid, Box<(String, Number)>),
    #[error("expected scalar value")]
    NotScalar(Smid),
    /// A function applied to only some of its arguments, with more of them
    /// supplied, or more left to come, than a partial application can hold.
    #[error(
        "this partial application supplies {1} and leaves {2} of {} arguments, but the limit \
         is {PAP_MAX_ARITY} of each",
        .1 + .2
    )]
    PartialApplicationTooLarge(Smid, usize /* supplied */, usize /* pending */),
    /// An IO action spec field (`io.exec`, `io.shell`) or an element of a
    /// list-valued field has no scalar rendering, so it cannot become part
    /// of the command line (eu-2f4c1). `.1` is `(action, what, found)`, e.g.
    /// `("io.exec", "argument 1", "a block")`.
    #[error(
        "{}: {} must be a string, number, symbol, boolean or null, found {}",
        .1.0, .1.1, .1.2
    )]
    IoSpecNotScalar(Smid, Box<(String, String, String)>),
    /// A value cannot be carried by the requested output format.
    ///
    /// `.1` names the format ("YAML", "TOML"); `.2` is the emitter's
    /// rejection, carrying both the reason and its remediation notes.
    #[error("cannot represent this value in {1} output: {}", .2.reason)]
    UnrepresentableValue(Smid, String, Box<Rejection>),
    /// The document's shape is not one the requested output format accepts.
    ///
    /// Distinct from `UnrepresentableValue`: there every individual value is
    /// fine and one of them is out of range, whereas here the format demands
    /// a particular structure (html needs hiccup markup) that the document
    /// does not have.
    #[error("cannot render this document as {1}: {}", .2.reason)]
    UnrenderableShape(Smid, String, Box<Rejection>),
    /// Writing rendered output failed.
    ///
    /// Genuine failures only — a full disk, a read-only target, a serialiser
    /// that could not encode the document. A closed pipe is
    /// `OutputStreamClosed` instead, because that is not a failure
    /// (eu-1tkk.7.25).
    #[error("failed writing output: {1}")]
    OutputWriteFailed(Smid, String),
    /// The consumer of our output stopped reading (EPIPE).
    ///
    /// Carries no `Smid` and is never rendered as a diagnostic: `eu … | head`
    /// closing the pipe is normal, so the driver exits 0 silently on this.
    #[error("output stream closed by the reader")]
    OutputStreamClosed,
    /// A value could not cross the process-parallelism boundary: it is not
    /// serialisable data (a function, IO action, or an opaque value), or a
    /// live impure streaming import is in flight at the `par-*` call site.
    /// The boxed tuple is `(combinator_name, value_kind)`.
    #[error("{}: cannot serialise {} {} across the parallel boundary", .1.0, article(&.1.1), .1.1)]
    NotSerialisable(Smid, Box<(String, String)>),
    /// A value handed to or from a `par-*` combinator (named) has more levels
    /// of lists, blocks and metadata than the codec takes.
    #[error("{1}: the value is nested too deeply: more than {MAX_PARALLEL_DEPTH} levels of lists and blocks")]
    ParallelValueTooDeep(Smid, String),
    /// A `//=!` was reached with too many evaluations waiting on it. Those of
    /// other `//=!`s count, and so do those of any built-in that evaluates
    /// what it is given while it runs.
    #[error("'//=!' is nested too deeply: more than {MAX_EXPECTATION_DEPTH} evaluations are waiting on this one")]
    ExpectationsTooDeep(Smid),
    #[error("{}", format_unknown_format(.0))]
    UnknownFormat(String),
    /// The intrinsic catalogue has more entries than an intrinsic index can
    /// address: `(count, limit)`. Raised when a runtime is built, before any
    /// wrapper is compiled (eu-4verz).
    #[error("the intrinsic catalogue has {0} entries but an intrinsic index can address only {1}\n  help: widen `IntrinsicIndex` in src/eval/intrinsics.rs")]
    IntrinsicCatalogueTooLarge(usize, usize),
    #[error("cannot combine numbers ({}, {}) into same numeric domain\n  help: this can happen when mixing integer and floating-point arithmetic in ways that lose precision", display_number(.1), display_number(.2))]
    NumericDomainError(Smid, Number, Number),
    #[error("result of ({})^({}) is not a real number\n  help: raising a negative base to a fractional exponent yields a complex result; use a non-negative base or an integer exponent", display_number(.1), display_number(.2))]
    ComplexResult(Smid, Number, Number),
    #[error("numeric overflow: result of operating on {} and {} is out of range\n  help: the result exceeds the representable range for this numeric type", display_number(.1), display_number(.2))]
    NumericRangeError(Smid, Number, Number),
    #[error("{}", format_division_by_zero(.1))]
    DivisionByZero(Smid, String),
    #[error("expected branch continuation")]
    ExpectedBranchContinuation,
    #[error("type mismatch: expected {}, found {}", display_expected_tags(.2), display_data_tag(*.1))]
    NoBranchForDataTag(Smid, u8, Vec<u8>),
    /// `NoBranchForDataTag` where the value found is held as a native: a set
    /// or a vec, say, or a number just computed. The type found and the data
    /// tags expected.
    #[error("{}", format_native_mismatch(&.1.0, &.1.1))]
    NoBranchForNative(Smid, Box<(IntrinsicType, Vec<u8>)>),
    /// The third field is the function's own annotation, used as the
    /// primary location when it lies in a user file (eu-oaz72.151), as for
    /// `UnexpectedFunction`; invalid when the function has none.
    #[error("{}", format_cannot_return_fun(.1))]
    CannotReturnFunToCase(Smid, Vec<u8>, Smid),
    /// Internal runtime error — shown as-is, without any "panic:" prefix.
    ///
    /// Use `UserPanic` when the error originates from the user's `panic()`
    /// function so that the "panic:" label appears in the diagnostic.
    #[error("{1}")]
    Panic(Smid, String),
    /// The program gave a built-in something it cannot use, or a stream it
    /// reads holds text that does not parse. The string is the complete
    /// message. Not for a fault in the engine, which is a `Panic`.
    #[error("{1}")]
    InvalidInput(Smid, String),
    /// Error raised by a call to the `panic("msg")` intrinsic.
    ///
    /// Displays with the "panic: " prefix by default, so a user sees their
    /// explicit call to `panic()` reflected in the error message. But the
    /// prelude raises its own errors through this same intrinsic (e.g.
    /// `nth`'s out-of-range check), so `to_diagnostic` suppresses the
    /// prefix whenever the call site's Smid does not resolve to a user file
    /// (eu-1tkk.7.33) — see the `UserPanic` handling there.
    #[error("panic: {1}")]
    UserPanic(Smid, String),
    /// A structural contract applied with `ensure` rejected its data.
    ///
    /// Carries the `ensure` call site, a headline (the violation count and
    /// the type the data failed) and one rendered line per violation. The
    /// lines become diagnostic notes; the *structured* report they were
    /// rendered from is what `validate` returns.
    ///
    /// Deliberately an `ExecutionError` and not a `TypeWarning`: it happens
    /// during evaluation, it is not advisory, it is not suppressible by
    /// `--suppress-type-warnings`, and it aborts the program.
    #[error("contract violation: {}", .1.0)]
    ContractViolation(Smid, Box<(String, Vec<String>)>),
    #[error("parse-as({}): {}", .1.0, .1.1)]
    ParseError(Smid, Box<(String, String)>),
    #[error("version requirement not satisfied: eucalypt {} does not satisfy '{}'", .1.0, .1.1)]
    VersionRequirementFailed(Smid, Box<(String, String)>),
    #[error("IO operations are not permitted; use the --allow-io (-I) flag to enable")]
    IoNotAllowed(Smid),
    #[error("io.fail: {1}")]
    IoFail(Smid, String),
    #[error("io.shell-with: command timed out after {1} seconds")]
    IoTimeout(Smid, u64),
    #[error("io.shell-with: command execution error: {1}")]
    IoCommandError(Smid, String),
    /// A file action (`io.read-file`, `io.stat`, `io.ls`, `io.walk`,
    /// `io.glob`) that could not be done. `.1` begins with the action's name.
    #[error("{1}")]
    IoFile(Smid, String),
    #[error("str.base64-decode: {1}")]
    InvalidBase64(Smid, String),
    #[error("str.base64-decode: decoded bytes are not valid UTF-8: {1}")]
    InvalidBase64Utf8(Smid, String),
    /// A code-point intrinsic (`str.from-code-points`, `ch.of-code-point`,
    /// `ch.code-point`) received an argument outside its domain. The string
    /// is the complete message after the "invalid code point: " prefix
    /// (eu-oaz72.25).
    #[error("invalid code point: {1}")]
    InvalidCodePoint(Smid, String),
    #[error("assertion failed: expected {}, got {}", .1.1, .1.0)]
    AssertionFailed(Smid, Box<(String, String)>),
    #[error("shift amount {1} is out of range: must be between 0 and 63 for 64-bit integers")]
    BitshiftRangeError(Smid, i64),
    #[error("unknown render format '{1}'\n  help: supported formats for render-as are: :yaml, :json, :toml, :text, :edn, :html")]
    UnknownRenderFormat(Smid, String),
    #[error("cannot compare incompatible types with '{1}': operands must both be numbers, strings, symbols, or datetimes")]
    ComparisonTypeMismatch(Smid, String),
    #[error("machine did not terminate after {0} steps")]
    DidntTerminate(usize),
    #[error("infinite loop detected: binding refers to itself")]
    BlackHole(Smid),
    #[error(transparent)]
    Compile(#[from] CompileError),
    /// Shared, so that the error can be cloned.
    #[error(transparent)]
    Io(Arc<io::Error>),
    #[error("expected label on stack")]
    ExpectedLabel,
    #[error("expected closure on stack")]
    ExpectedClosure,
    #[error("array bounds error: index {index} out of bounds for array of length {length}")]
    ArrayBoundsError { index: usize, length: usize },
    #[error("bitwise operations require integer arguments ({1})")]
    BitwiseIntegerRequired(Smid, String),
    /// `mulmod`, `powmod` or `modinv` received an argument outside its
    /// domain (a non-integer, a modulus <= 0, a negative exponent) or
    /// `modinv` was asked for an inverse that does not exist. The string
    /// is the complete message after the "modular arithmetic: " prefix,
    /// including any help line (eu-oaz72.24).
    #[error("modular arithmetic: {1}")]
    ModularArithmetic(Smid, String),
    /// `ln`, `log2`, `log10`, `exp`, `sqrt` or `ilog` received an argument
    /// outside its domain, or `exp` overflowed. The string is the complete
    /// message, including any help line (eu-v7mdj).
    #[error("{1}")]
    MathFunction(Smid, String),
    #[error("array index out of bounds: coordinates {1:?} are outside the array bounds")]
    ArrayNdIndexOutOfBounds(Smid, Vec<usize>),
    #[error("array shape mismatch: {1}")]
    ArrayShapeMismatch(Smid, String),
    /// A value of the wrong kind where an array function needs a number
    /// element or an array: the string is the complete message, naming
    /// the function and the element's index.
    #[error("{1}")]
    ArrayElement(Smid, String),
    /// An array function's axis, index or list argument out of range for
    /// the array it is applied to (no shapes compared): the string is the
    /// complete message, naming the function.
    #[error("{1}")]
    ArrayArgument(Smid, String),
    /// A negative coordinate, axis, index or dimension of an array, or index
    /// of a vec: `(function and what, value)`, e.g. `("arr.slice index", -1)`.
    #[error("{} {} must be non-negative", .1, display_f64(*.2))]
    NegativeIndex(Smid, String, f64),
    #[error("{} {} must be an integer", .1, display_f64(*.2))]
    NonIntegerIndex(Smid, String, f64),
    /// `vec.nth` of an index past the end of the vec: `(index, length)`.
    #[error("vec.nth index {} out of range for vec of length {2}", display_f64(*.1))]
    VecIndexOutOfRange(Smid, f64, usize),
    /// A bound that no random integer is below, or that is not an integer.
    #[error("random.int bound must be a whole number greater than 0 and less than 2^64, found {}", display_number(.1))]
    RandomIntBound(Smid, Number),
    /// A number of nodes no graph may have: `(function, number given,
    /// maximum)`.
    #[error(
        "{}: the number of nodes must be a whole number from 0 to {}, found {}",
        .1.0, .1.2, display_f64(.1.1)
    )]
    GraphNodeCount(Smid, Box<(String, f64, usize)>),
    /// An array shape whose element count exceeds what one array can
    /// hold: `(function, shape, maximum element count)`.
    #[error("{1}: array shape {2} has too many elements — an array holds at most {3} elements")]
    ArrayTooLarge(Smid, String, String, usize),
    /// An array shape with too many dimensions: `(function, dimensions
    /// given, maximum)`.
    #[error("{1}: an array may have at most {3} dimensions, found {2}")]
    ArrayTooManyDimensions(Smid, String, usize, usize),
    /// An empty array shape (some dimension zero) whose other dimensions
    /// multiply to more sub-arrays than one array may have: `(function,
    /// shape, maximum product)`. Rendering such an array with the zero
    /// last would emit that many empty sequences, and since `arr.transpose`
    /// does not re-validate the shape it can move a leading zero last, so
    /// the bound holds wherever the zero is.
    #[error("{1}: empty array shape {2} has too many sub-arrays — the dimensions of an empty array other than 0 may multiply to at most {3}")]
    ArrayEmptyShapeTooLarge(Smid, String, String, usize),
    #[error("list index out of bounds: index {1} is beyond the end of the list")]
    ListIndexOutOfBounds(Smid, usize),
    /// `dict.get` of a key the dict does not hold; `.1` renders the key.
    #[error("key {1} not found in dict")]
    DictKeyNotFound(Smid, String),
    /// A value that cannot be a dict key; `.1` says what it is and why.
    /// `.2` is, when the value is a function, the function's own
    /// annotation: where it was written (eu-fnhjw).
    #[error("invalid dict key: {1}")]
    BadDictKey(Smid, String, Option<Smid>),
    /// A `dict.of` element that is not a two-element `[key, value]` list;
    /// `.1` describes it.
    #[error("invalid dict entry: expected a [key, value] pair, found {1}")]
    BadDictPair(Smid, String),
    /// A dict reached an emitter directly rather than through the render
    /// wrapper, which renders dicts as mappings (design note §8). Not
    /// expected from a user program.
    #[error("cannot render a dict")]
    DictNotRenderable(Smid),
    /// A dict being rendered holds a list key, which no output format's
    /// mapping key can represent; `.1` renders the key.
    #[error("cannot render dict key {1}: rendered mapping keys are strings, numbers or symbols")]
    DictKeyNotRenderable(Smid, String),
    /// A dict being rendered holds two keys that render as the same mapping
    /// key: `(first key, second key, rendered key)`.
    #[error("dict keys {1} and {2} both render as mapping key '{3}'")]
    DictRenderKeyCollision(Smid, String, String, String),
    /// `dict.min`, `dict.max`, `dict.pop-min` or `dict.pop-max` (named by
    /// `.1`) of a dict with no entries.
    #[error("{1} of an empty dict")]
    EmptyDict(Smid, String),
    /// `set.min`, `set.max`, `set.pop-min` or `set.pop-max` (named by
    /// `.1`) of a set with no elements.
    #[error("{1} of an empty set")]
    EmptySet(Smid, String),
    /// `dict.to-block` of a dict with a key that cannot name a block entry
    /// (a list key); `.1` renders the key.
    #[error("dict key {1} cannot be a block key")]
    DictKeyNotBlockKey(Smid, String),
    /// `dict.to-block` of a dict with two keys that name the same block
    /// entry: `(first key, second key, entry name)`.
    #[error("dict keys {1} and {2} both name block key '{3}'")]
    DictBlockKeyCollision(Smid, String, String, String),
    #[error("head requires a list, found {1}")]
    HeadOfNonList(Smid, String),
    #[error("tail requires a list, found {1}")]
    TailOfNonList(Smid, String),
    #[error("head of empty list")]
    HeadOfEmptyList(Smid),
    #[error("tail of empty list")]
    TailOfEmptyList(Smid),
    /// The program was interrupted by SIGINT (Ctrl-C).
    #[error("interrupted")]
    Interrupted,
}

impl ExecutionError {
    /// Give a heap limit error the location `smid`. The allocator that raises
    /// one has no location, so the intrinsic dispatch, which has the call's,
    /// adds it here. An error that is located already keeps its own: it came
    /// from a call nested in this one.
    pub fn locate_heap_limit(mut self, smid: Smid) -> Self {
        if let ExecutionError::HeapLimitExceededInCall(s, ..)
        | ExecutionError::ValueLargerThanHeapLimit(s, ..) = &mut self
        {
            if !s.is_valid() {
                *s = smid;
            }
        }
        self
    }

    /// Whether this is the heap limit stopping the program, through whichever
    /// check, possibly within a trace.
    pub fn is_heap_limit(&self) -> bool {
        match self {
            ExecutionError::HeapLimitExceeded(..)
            | ExecutionError::HeapLimitExceededInCall(..)
            | ExecutionError::ValueLargerThanHeapLimit(..) => true,
            ExecutionError::Traced(inner, ..) => inner.is_heap_limit(),
            _ => false,
        }
    }

    /// The message, as a diagnostic shows it. `is_user` says whether a location
    /// is in the user's own program: only there does a message from `panic`
    /// keep its prefix (`to_diagnostic`).
    pub fn shown_message(&self, is_user: impl Fn(Smid) -> bool) -> String {
        match self {
            ExecutionError::Traced(inner, ..) => inner.shown_message(is_user),
            ExecutionError::UserPanic(smid, message) if !is_user(*smid) => message.clone(),
            other => other.to_string(),
        }
    }

    /// Whether this is an error in what the program computes, which a test
    /// can expect with `//=!`. The rest stop a run whatever it computes: the
    /// memory or the steps ran out, someone interrupted it, its reader went
    /// away, or the engine itself is at fault.
    pub fn is_program_error(&self) -> bool {
        match self {
            ExecutionError::Traced(inner, ..) => inner.is_program_error(),
            ExecutionError::AllocationError
            | ExecutionError::HeapLimitExceeded(..)
            | ExecutionError::HeapLimitExceededInCall(..)
            | ExecutionError::ValueLargerThanHeapLimit(..)
            | ExecutionError::DidntTerminate(..)
            | ExecutionError::Interrupted
            | ExecutionError::ExpectationsTooDeep(..)
            | ExecutionError::OutputStreamClosed
            | ExecutionError::NotFound(..)
            | ExecutionError::EmptyEnvironment
            | ExecutionError::BadEnvironmentIndex(..)
            | ExecutionError::BadGlobalIndex(..)
            | ExecutionError::FreeVar(..)
            | ExecutionError::InvalidCode(..)
            | ExecutionError::UnknownIntrinsic(..)
            | ExecutionError::IntrinsicCatalogueTooLarge(..)
            | ExecutionError::ExpectedLabel
            | ExecutionError::ExpectedClosure
            | ExecutionError::ArrayBoundsError { .. }
            | ExecutionError::Compile(..)
            | ExecutionError::Panic(..) => false,
            _ => true,
        }
    }
}

impl From<io::Error> for ExecutionError {
    fn from(e: io::Error) -> Self {
        ExecutionError::Io(Arc::new(e))
    }
}

impl From<super::memory::heap::HeapError> for ExecutionError {
    fn from(e: super::memory::heap::HeapError) -> Self {
        match e {
            super::memory::heap::HeapError::OutOfMemory { .. } => ExecutionError::AllocationError,
            super::memory::heap::HeapError::InvalidAllocationSize { .. } => {
                ExecutionError::AllocationError
            }
            super::memory::heap::HeapError::LargerThanLimit {
                requested_size,
                limit_bytes,
            } => ExecutionError::ValueLargerThanHeapLimit(
                Smid::default(),
                requested_size.div_ceil(1_048_576),
                limit_bytes / 1_048_576,
            ),
            super::memory::heap::HeapError::CallOverLimit {
                held_bytes,
                limit_bytes,
            } => ExecutionError::HeapLimitExceededInCall(
                Smid::default(),
                held_bytes.div_ceil(1_048_576),
                limit_bytes / 1_048_576,
            ),
            super::memory::heap::HeapError::BlockAllocationFailed { .. } => {
                ExecutionError::AllocationError
            }
        }
    }
}

impl HasSmid for ExecutionError {
    fn smid(&self) -> Smid {
        match self {
            ExecutionError::Traced(e, _) => e.smid(),
            ExecutionError::ArityMismatch(s, _, _) => *s,
            ExecutionError::NotFound(s) => *s,
            ExecutionError::FreeVar(s, _) => *s,
            ExecutionError::InvalidCode(s) => *s,
            ExecutionError::LookupFailure(s, _) => *s,
            ExecutionError::TypeMismatch(s, _) => *s,
            ExecutionError::UnknownIntrinsic(s, _) => *s,
            ExecutionError::NotCallable(s, ..) => *s,
            ExecutionError::LookupOnFunction(s, _) => *s,
            ExecutionError::UnexpectedFunction(s, _, _) => *s,
            ExecutionError::NotValue(s, _) => *s,
            ExecutionError::InvalidElement(s, _) => *s,
            ExecutionError::NotScalar(s) => *s,
            ExecutionError::PartialApplicationTooLarge(s, _, _) => *s,
            ExecutionError::IoSpecNotScalar(s, _) => *s,
            ExecutionError::UnrepresentableValue(s, _, _) => *s,
            ExecutionError::UnrenderableShape(s, _, _) => *s,
            ExecutionError::OutputWriteFailed(s, _) => *s,
            ExecutionError::OutputStreamClosed => Smid::default(),
            ExecutionError::NoBranchForDataTag(s, _, _) => *s,
            ExecutionError::NoBranchForNative(s, _) => *s,
            ExecutionError::CannotReturnFunToCase(s, _, _) => *s,
            ExecutionError::BlackHole(s) => *s,
            ExecutionError::Panic(s, _) => *s,
            ExecutionError::InvalidInput(s, _) => *s,
            ExecutionError::ExpectationsTooDeep(s) => *s,
            ExecutionError::UserPanic(s, _) => *s,
            ExecutionError::ContractViolation(s, _) => *s,
            ExecutionError::ParseError(s, _) => *s,
            ExecutionError::VersionRequirementFailed(s, _) => *s,
            ExecutionError::InvalidBase64(s, _) => *s,
            ExecutionError::InvalidBase64Utf8(s, _) => *s,
            ExecutionError::InvalidCodePoint(s, _) => *s,
            ExecutionError::AssertionFailed(s, _) => *s,
            ExecutionError::BitshiftRangeError(s, _) => *s,
            ExecutionError::UnknownRenderFormat(s, _) => *s,
            ExecutionError::ComparisonTypeMismatch(s, _) => *s,
            ExecutionError::Compile(compile_error) => compile_error.smid(),
            ExecutionError::ArrayNdIndexOutOfBounds(s, _) => *s,
            ExecutionError::ArrayShapeMismatch(s, _) => *s,
            ExecutionError::ArrayElement(s, _) => *s,
            ExecutionError::ArrayArgument(s, _) => *s,
            ExecutionError::NegativeIndex(s, _, _) => *s,
            ExecutionError::VecIndexOutOfRange(s, _, _) => *s,
            ExecutionError::RandomIntBound(s, _) => *s,
            ExecutionError::NonIntegerIndex(s, _, _) => *s,
            ExecutionError::GraphNodeCount(s, _) => *s,
            ExecutionError::ArrayTooLarge(s, _, _, _) => *s,
            ExecutionError::ArrayTooManyDimensions(s, _, _, _) => *s,
            ExecutionError::ArrayEmptyShapeTooLarge(s, _, _, _) => *s,
            ExecutionError::IoNotAllowed(s) => *s,
            ExecutionError::IoFail(s, _) => *s,
            ExecutionError::IoTimeout(s, _) => *s,
            ExecutionError::IoCommandError(s, _) => *s,
            ExecutionError::IoFile(s, _) => *s,
            ExecutionError::ListIndexOutOfBounds(s, _) => *s,
            ExecutionError::DictKeyNotFound(s, _) => *s,
            ExecutionError::BadDictKey(s, _, _) => *s,
            ExecutionError::BadDictPair(s, _) => *s,
            ExecutionError::DictNotRenderable(s) => *s,
            ExecutionError::DictKeyNotRenderable(s, _) => *s,
            ExecutionError::DictRenderKeyCollision(s, _, _, _) => *s,
            ExecutionError::EmptyDict(s, _) => *s,
            ExecutionError::EmptySet(s, _) => *s,
            ExecutionError::DictKeyNotBlockKey(s, _) => *s,
            ExecutionError::DictBlockKeyCollision(s, _, _, _) => *s,
            ExecutionError::HeadOfNonList(s, _) => *s,
            ExecutionError::TailOfNonList(s, _) => *s,
            ExecutionError::HeadOfEmptyList(s) => *s,
            ExecutionError::TailOfEmptyList(s) => *s,
            ExecutionError::BadDateTimeString(s, _) => *s,
            ExecutionError::BadRegex(s, _) => *s,
            ExecutionError::BadFormatString(s, _) => *s,
            ExecutionError::BadTimeZone(s, _) => *s,
            ExecutionError::BadTimestamp(s, _) => *s,
            ExecutionError::BadValueForFormat(s, _) => *s,
            ExecutionError::BadNumberFormat(s, _) => *s,
            ExecutionError::FormatError(s, _) => *s,
            ExecutionError::NumericDomainError(s, _, _) => *s,
            ExecutionError::ComplexResult(s, _, _) => *s,
            ExecutionError::NumericRangeError(s, _, _) => *s,
            ExecutionError::DivisionByZero(s, _) => *s,
            ExecutionError::BadDateTimeComponents(s, _) => *s,
            ExecutionError::SkippedLocalTime(s, _) => *s,
            ExecutionError::BitwiseIntegerRequired(s, _) => *s,
            ExecutionError::ModularArithmetic(s, _) => *s,
            ExecutionError::MathFunction(s, _) => *s,
            ExecutionError::NotSerialisable(s, _) => *s,
            ExecutionError::ParallelValueTooDeep(s, _) => *s,
            ExecutionError::HeapLimitExceededInCall(s, ..) => *s,
            ExecutionError::ValueLargerThanHeapLimit(s, ..) => *s,
            _ => Smid::default(),
        }
    }
}

impl ExecutionError {
    /// Whether this error is raised from internal machinery that has no
    /// annotation of its own, such as the render wrapper. The machine's last
    /// annotation is then whatever user code ran last, unrelated to the
    /// failure, so the diagnostic never falls back to it: no location is
    /// better than a wrong one (eu-oaz72.21).
    fn raised_by_internal_machinery(&self) -> bool {
        matches!(
            self,
            ExecutionError::DictKeyNotRenderable(..)
                | ExecutionError::DictRenderKeyCollision(..)
                | ExecutionError::UnrenderableShape(..)
        )
    }

    /// Build the diagnostic without access to source text: hints that need
    /// evidence from the source (eu-oaz72.28) are omitted.
    pub fn to_diagnostic(&self, source_map: &SourceMap) -> Diagnostic<usize> {
        self.diagnostic_impl(source_map, None)
    }

    /// Build the diagnostic, reading `files` for the source evidence that
    /// gates some hints (eu-oaz72.28).
    pub fn to_diagnostic_with_source(
        &self,
        source_map: &SourceMap,
        files: &SimpleFiles<String, String>,
    ) -> Diagnostic<usize> {
        self.diagnostic_impl(source_map, Some(files))
    }

    /// This error with its operand's own location as primary, when it
    /// carries one in a user file; `None` otherwise (eu-oaz72.121).
    fn blame_operand(&self, source_map: &SourceMap) -> Option<ExecutionError> {
        match self {
            ExecutionError::Traced(e, trace) => e
                .blame_operand(source_map)
                .map(|e| ExecutionError::Traced(Box::new(e), trace.clone())),
            ExecutionError::UnexpectedFunction(_, kind, operand) => {
                let file = source_map.source_info_for_smid(*operand)?.file?;
                source_map
                    .is_user_file(file)
                    .then_some(ExecutionError::UnexpectedFunction(
                        *operand,
                        kind,
                        Smid::default(),
                    ))
            }
            ExecutionError::CannotReturnFunToCase(_, expected, operand) => {
                let file = source_map.source_info_for_smid(*operand)?.file?;
                source_map.is_user_file(file).then(|| {
                    ExecutionError::CannotReturnFunToCase(
                        *operand,
                        expected.clone(),
                        Smid::default(),
                    )
                })
            }
            _ => None,
        }
    }

    fn diagnostic_impl(
        &self,
        source_map: &SourceMap,
        files: Option<&SimpleFiles<String, String>>,
    ) -> Diagnostic<usize> {
        use codespan_reporting::diagnostic::Label;

        // Blame the operand itself when it was written in a user file
        // (eu-oaz72.121): the operator it was handed to is only where the
        // machine noticed.
        if let Some(rebound) = self.blame_operand(source_map) {
            return rebound.diagnostic_impl(source_map, files);
        }

        // Delegate CompileError to its own diagnostic
        if let ExecutionError::Compile(e) = self {
            return match files {
                Some(files) => e.to_diagnostic_with_source(source_map, files),
                None => e.to_diagnostic(source_map),
            };
        }
        let mut diag = source_map.diagnostic(self);
        if let Some(code) = self.code() {
            diag = diag.with_code(code);
        }
        // Unwrap Traced to get at the inner error for note generation
        let (inner, env_trace, stack_trace, last_annotation, inner_annotation) = match self {
            ExecutionError::Traced(e, trace) => (
                e.as_ref(),
                trace.0.as_slice(),
                trace.1.as_slice(),
                trace.2,
                trace.3,
            ),
            other => (
                other,
                [].as_slice(),
                [].as_slice(),
                Smid::default(),
                Smid::default(),
            ),
        };

        // An error raised by internal machinery (a dict render error, from
        // the render wrapper) never falls back to the machine's last
        // annotation, which is unrelated to it.
        let last_annotation = if inner.raised_by_internal_machinery() {
            Smid::default()
        } else {
            last_annotation
        };

        // Determine the best primary source location:
        // - Prefer a user-file location (the call site in user code) over a
        //   prelude/resource location (the site of the failure inside a library)
        //   or a metadata-only (locationless/synthetic) Smid. This is a general
        //   rule, not special-cased to any one error variant (eu-1tkk.7.8):
        //   a prelude or synthetic Smid is never the primary when a user-file
        //   Smid is available anywhere.
        // - If the error's own Smid already points to a user file, use that.
        // - Otherwise, search the *stack* trace (the actual pending call chain —
        //   nearest call sites) before the *environment* trace (the lexical
        //   scope chain of the erroring closure — definition sites) for the
        //   first user-file Smid. A call site is normally more actionable for
        //   blame than a definition site (eu-1tkk.7.8): re-examined from the
        //   prior env-trace-first order, which promoted definition sites.
        // - As a last resort — no user-file Smid anywhere — fall back to any
        //   Smid with a file location (may be prelude), but only tentatively:
        //   see the unconditional user-file filter below, which clears this
        //   fallback back out to `None` rather than show a misleading
        //   prelude/synthetic location as if it were precise.
        let error_info = source_map.source_info(inner);
        let error_has_user_file = error_info
            .and_then(|info| info.file)
            .map(|fid| source_map.is_user_file(fid))
            .unwrap_or(false);

        // `UserPanic` is raised by the same `panic()` intrinsic whether the
        // call originates in the user's own program or inside a prelude
        // function (e.g. `nth`'s out-of-range check, `lib/prelude.eu`). The
        // "panic: " prefix is only meaningful when the user wrote the
        // `panic(...)` call themselves — showing it for a library-raised
        // error makes an ordinary diagnostic (e.g. an out-of-range index)
        // read as a crash. Drop the prefix whenever the call site is not in
        // a user file (eu-1tkk.7.33).
        if let ExecutionError::UserPanic(_, message) = inner {
            if !error_has_user_file {
                diag.message = message.clone();
            }
        }

        let primary_file_span: Option<(usize, codespan::Span)> = if error_has_user_file {
            error_info.and_then(|info| info.file.zip(info.span))
        } else {
            // Try to find a user-file location in the traces: nearest pending
            // call site (stack trace) first, then lexical/definition scope
            // (env trace) as a fallback. Routed through `curate_trace` (the
            // Phase 2 classifier, eu-1tkk.7.12) rather than
            // `first_user_source_smid` directly: dropping `Transparent`
            // frames can never remove a `User` frame, so the two agree on
            // every input — but this keeps a single classification path for
            // "nearest user call-site", rather than two independent
            // implementations that could silently drift apart.
            let user_smid = curate_stack_trace(stack_trace, source_map, TRACE_BUDGET)
                .primary
                // A user annotation whose code is the code raising, beneath
                // the innermost user frame, is nearer the failure than that
                // frame: the failing call of an operand (`nth(5, xs) + 1`), which
                // annotates its call site but pushes no frame of its own,
                // where the frame is the operator's (eu-5qt7x). It replaces
                // only a stack-trace primary, so a demand site (no primary)
                // still falls to the env trace.
                .map(|frame| {
                    if inner_annotation.is_valid()
                        && source_map.classify_frame(inner_annotation) == FrameKind::User
                    {
                        inner_annotation
                    } else {
                        frame
                    }
                })
                .or_else(|| curate_trace(env_trace, source_map, TRACE_BUDGET).primary)
                // Last resort before giving up on a user-file primary: the
                // machine's last-known source location (see
                // `ExecutionError::last_annotation`). Errors raised from
                // unannotated synthetic code — an intrinsic's deferred
                // argument check — have no Smid of their own and no user
                // frame pending on the stack, but the user's program was
                // demonstrably *somewhere* moments earlier. Consulted only
                // here, after both traces, so it can never displace a real
                // frame; and it is filtered to user files by the classifier
                // just like any other candidate.
                .or_else(|| {
                    (last_annotation.is_valid()
                        && source_map.classify_frame(last_annotation) == FrameKind::User)
                        .then_some(last_annotation)
                });

            if let Some(smid) = user_smid {
                source_map
                    .source_info_for_smid(smid)
                    .and_then(|info| info.file.zip(info.span))
            } else {
                // No user-file location; fall back to the error's own Smid or
                // any location in the traces (handles rare all-library scenarios).
                error_info
                    .and_then(|info| info.file.zip(info.span))
                    .or_else(|| {
                        let smid = source_map
                            .first_source_smid(stack_trace)
                            .or_else(|| source_map.first_source_smid(env_trace))?;
                        source_map
                            .source_info_for_smid(smid)
                            .and_then(|info| info.file.zip(info.span))
                    })
            }
        };

        // Suppress a non-user-file primary label, for every error variant.
        //
        // The traces often contain only prelude frames (deep library
        // recursion, or a `//=` wrapper body's internal evaluation). Showing
        // a prelude location as the primary error site is confusing — it
        // looks precise but is not user-actionable. If no user-file location
        // can be found anywhere (error's own Smid, stack trace, env trace),
        // it is less misleading to show no primary label than to show
        // prelude/synthetic internals as if they were the culprit
        // (eu-1tkk.7.8; previously special-cased to `AssertionFailed` only).
        let primary_file_span =
            primary_file_span.filter(|(file, _)| source_map.is_user_file(*file));

        // Apply the primary label.  We clear any label that source_map.diagnostic()
        // may have set (which could be a prelude location) and replace it with the
        // best location determined above.
        if let Some((file, span)) = primary_file_span {
            diag.labels.clear();
            diag.labels.push(Label::primary(file, span));
        } else {
            // No user-file location found: clear any prelude label that
            // source_map.diagnostic() may have placed, so the diagnostic
            // shows only the error message without a confusing prelude pointer.
            diag.labels.clear();
        }

        // Add secondary labels from the env trace for call-chain context.
        //
        // We collect env trace entries that have real source locations and differ
        // from the primary label (to avoid redundant markers).  Limited to 3
        // secondary labels to keep output readable.
        //
        // Without a user-file primary label, skip secondary labels entirely:
        // they would only show prelude internals, which adds noise rather
        // than insight (eu-1tkk.7.8; previously special-cased to
        // `AssertionFailed` only).
        let show_secondary = primary_file_span.is_some();

        {
            let mut secondary_labels: Vec<Label<usize>> = vec![];
            let mut seen_spans: Vec<(usize, codespan::Span)> = vec![];

            // Skip the first env_trace entry if it matches the fallback primary (already shown)
            for &smid in env_trace.iter() {
                if !show_secondary || secondary_labels.len() >= 3 {
                    break;
                }
                // Curate the secondary-label channel too (design spec §4.3,
                // eu-1tkk.7.12): a secondary label renders a source excerpt
                // with a "called from here" marker, which is only useful
                // when the reader can act on the line it points at. Pointing
                // it into the prelude — `map` recursing on its own tail, or
                // the inner recursion of a combinator that raises at its own
                // edge — excerpts library internals the user did not write
                // and cannot change. The named boundary combinator is not
                // lost: `curate_trace_with_env` carries it into the
                // `while evaluating (outermost first):` note as `in 'nth'`,
                // which is where §4.3's worked example puts it.
                if source_map.classify_frame(smid) != FrameKind::User {
                    continue;
                }
                let info = match source_map.source_info_for_smid(smid) {
                    Some(i) => i,
                    None => continue,
                };
                let (file, span) = match (info.file, info.span) {
                    (Some(f), Some(s)) => (f, s),
                    _ => continue,
                };

                // Skip if same as primary label
                if let Some((pf, ps)) = primary_file_span {
                    if file == pf && span == ps {
                        continue;
                    }
                }

                // Skip duplicates
                if seen_spans.iter().any(|&(f, s)| f == file && s == span) {
                    continue;
                }
                seen_spans.push((file, span));

                // Build the secondary label message
                let msg = if let Some(ann) = &info.annotation {
                    use crate::common::sourcemap::intrinsic_display_name;
                    if let Some(display) = intrinsic_display_name(ann) {
                        format!("in '{display}'")
                    } else {
                        "called from here".to_string()
                    }
                } else {
                    "called from here".to_string()
                };

                secondary_labels.push(Label::secondary(file, span).with_message(msg));
            }

            if !secondary_labels.is_empty() {
                diag = diag.with_labels(secondary_labels);
            }
        }

        // Diagnostic trace dump: when EU_ERROR_TRACE_DUMP is set, emit all
        // available source locations as notes so we can study what information
        // is available at error time.
        if std::env::var("EU_ERROR_TRACE_DUMP").is_ok() {
            let mut dump = vec![
                "--- ERROR TRACE DUMP ---".to_string(),
                format!("sourcemap entries: {}", source_map.len()),
                // Zero-based, like every `smid=` below (`Smid::get()`):
                // an entry inside this range is real; one below it is
                // foreign (eu-cq9ne).
                match source_map.len() {
                    0 => format!(
                        "real smid indices: (none) (reserved foreign indices below {})",
                        source_map.foreign_floor()
                    ),
                    len => format!(
                        "real smid indices: {}..={} (reserved foreign indices below {})",
                        source_map.foreign_floor(),
                        source_map.foreign_floor() + len - 1,
                        source_map.foreign_floor()
                    ),
                },
            ];

            // Error's own Smid
            let error_smid = inner.smid();
            dump.push(format!(
                "error smid: {}",
                Self::format_smid_detail(error_smid, source_map)
            ));

            // Whether the error's own Smid points to a user file
            dump.push(format!("error_has_user_file: {error_has_user_file}"));
            dump.push(format!(
                "primary_file_span: {:?}",
                primary_file_span.map(|(f, s)| (f, s.start(), s.end()))
            ));

            // Environment trace
            if env_trace.is_empty() {
                dump.push("env_trace: (empty)".to_string());
            } else {
                dump.push(format!("env_trace ({} entries):", env_trace.len()));
                for (i, smid) in env_trace.iter().enumerate() {
                    dump.push(format!(
                        "  [{i}] {}",
                        Self::format_smid_detail(*smid, source_map)
                    ));
                }
            }

            // Stack trace
            if stack_trace.is_empty() {
                dump.push("stack_trace: (empty)".to_string());
            } else {
                dump.push(format!("stack_trace ({} entries):", stack_trace.len()));
                for (i, smid) in stack_trace.iter().enumerate() {
                    dump.push(format!(
                        "  [{i}] {}",
                        Self::format_smid_detail(*smid, source_map)
                    ));
                }
            }

            dump.push("--- END TRACE DUMP ---".to_string());
            diag = diag.with_notes(dump);
        }

        let ev = Evidence(files.and_then(|f| LabelSource::of(&diag, f)));
        let catenation = files.and_then(|f| catenation_operand_note(inner, source_map, f));
        let lone_anaphor =
            files.and_then(|f| lone_anaphor_note(inner, primary_file_span, source_map, f));
        let mut notes = match inner {
            ExecutionError::TypeMismatch(_, detail) => {
                type_mismatch_notes(&detail.0, &detail.1, &ev)
            }
            // One note per violation, up to a limit. The lines were rendered in
            // eucalypt by `lib/contract.eu`, so the presentation is changeable
            // there.
            ExecutionError::ContractViolation(_, detail) => {
                let mut notes: Vec<String> =
                    detail.1.iter().take(MAX_VIOLATION_NOTES).cloned().collect();
                let unlisted = detail.1.len() - notes.len();
                if unlisted > 0 {
                    notes.push(format!("and {unlisted} more"));
                }
                notes
            }
            ExecutionError::NoBranchForDataTag(_, actual, expected) => {
                data_tag_mismatch_notes(*actual, expected, &ev)
            }
            ExecutionError::NoBranchForNative(_, detail)
                if detail.1.is_empty() || detail.1.contains(&DataConstructor::ListCons.tag()) =>
            {
                let is_string = detail.0 == IntrinsicType::String;
                let mut notes = vec![
                    "list operations such as 'head', 'tail', '++', 'map', 'filter' require \
                     list arguments"
                        .to_string(),
                ];
                if is_string && (ev.line_has_word("head") || ev.line_has_word("tail")) {
                    // This type description arises in two common scenarios:
                    // 1. The user passed an actual string to a list operation (e.g. '++').
                    // 2. The user called 'head' or 'tail' on an empty list — eucalypt
                    //    represents the empty-list sentinel internally as a string native,
                    //    so the error message mentions "string" even though the user wrote [].
                    notes.push(
                        "if you called 'head' or 'tail' on an empty list '[]', that is the \
                         likely cause — 'head' and 'tail' are only defined on non-empty lists"
                            .to_string(),
                    );
                    notes.push(
                        "guard against empty lists with 'nil?', e.g. \
                         'if(xs nil?, default, xs head)'"
                            .to_string(),
                    );
                } else if !is_string {
                    notes.push(
                        "check that the value is a list before applying list operations; \
                         use 'nil?' to test for an empty list"
                            .to_string(),
                    );
                }
                if is_string && ev.line_has_operator("++") {
                    notes.push(
                        "note: to concatenate strings, use string interpolation \
                         or 'str.join-on' on a list of strings; '++' is for list append"
                            .to_string(),
                    );
                }
                notes
            }
            ExecutionError::NoBranchForNative(_, detail) => {
                native_mismatch_notes(&detail.0, &detail.1, &ev)
            }
            ExecutionError::BlackHole(_) => {
                vec![
                    "a binding that references itself directly or indirectly creates an infinite loop"
                        .to_string(),
                    "use a function parameter instead of self-reference, or break the cycle"
                        .to_string(),
                ]
            }
            ExecutionError::PartialApplicationTooLarge(..) => vec![
                "pass the remaining arguments in the same call, or take some of them together \
                 in a list or block"
                    .to_string(),
            ],
            ExecutionError::BadNumberFormat(_, _) => {
                vec![
                    "valid number formats are: integers (e.g. 42), decimals (e.g. 3.14), and \
                     scientific notation (e.g. 1.5e10)"
                        .to_string(),
                    "use 'str.of' to convert numbers to strings; to convert strings to numbers use 'num'"
                        .to_string(),
                ]
            }
            ExecutionError::NotCallable(_, type_name, _) => not_callable_notes(type_name, &ev),
            // The generic hint assumes an under-applied call; where the
            // lone-anaphor note explains the function it is not shown.
            ExecutionError::UnexpectedFunction(..) if lone_anaphor.is_some() => vec![],
            ExecutionError::UnexpectedFunction(..) => unexpected_function_notes(),
            ExecutionError::LookupFailure(_, detail) => lookup_failure_notes(&detail.0, &detail.1),
            ExecutionError::CannotReturnFunToCase(_, expected_tags, _) => {
                let expects_bool = expected_tags.contains(&DataConstructor::BoolTrue.tag())
                    || expected_tags.contains(&DataConstructor::BoolFalse.tag());
                if expects_bool && ev.line_has_word("_") {
                    vec![
                        "if using '_' anaphora in a predicate, note that each '_' creates a \
                         separate parameter — '(_ > _ - 1)' is a two-argument function, not \
                         a one-argument predicate"
                            .to_string(),
                        "to reuse the same value, use '_0' (or '_1', '_2' for multiple \
                         parameters): '(_0 > _0 - 1)' correctly compares the argument to itself"
                            .to_string(),
                    ]
                } else {
                    vec![]
                }
            }
            ExecutionError::DictKeyNotFound(_, _) => {
                vec![
                    "use 'dict.get-or(k, default, d)' when the key may be absent, or test \
                     with 'dict.contains?(k, d)' first"
                        .to_string(),
                ]
            }
            ExecutionError::BadDictKey(..) => {
                vec![
                    "dict keys are numbers, strings, symbols, or lists of those (nested at \
                     most 32 deep)"
                        .to_string(),
                ]
            }
            ExecutionError::EmptyDict(_, _) => {
                vec!["test the dict with 'dict.empty?(d)' first".to_string()]
            }
            ExecutionError::EmptySet(_, _) => {
                vec!["test the set with 'set.empty?(s)' first".to_string()]
            }
            ExecutionError::DictKeyNotBlockKey(_, _) => {
                vec![
                    "block keys are symbols: 'dict.to-block' accepts string, symbol and \
                     number keys"
                        .to_string(),
                ]
            }
            ExecutionError::DictBlockKeyCollision(_, _, _, _) => {
                vec![
                    "a block holds each key once: 'dict.to-block' names an entry by a \
                     string key's text and a number key's rendered text, so keys such as \
                     \"x\" and :x, or 1 and \"1\", collide"
                        .to_string(),
                ]
            }
            ExecutionError::DictNotRenderable(_) => {
                vec![
                    "convert the dict to a list of [key, value] pairs with 'dict.to-list' \
                     before rendering it"
                        .to_string(),
                ]
            }
            ExecutionError::DictKeyNotRenderable(_, _) => {
                vec![
                    "a dict renders as a mapping, so its keys must be numbers, strings or \
                     symbols; render 'dict.to-list(d)' to output [key, value] pairs instead"
                        .to_string(),
                ]
            }
            ExecutionError::DictRenderKeyCollision(_, _, _, _) => {
                vec![
                    "a mapping holds each key once: a dict renders a string key as its text \
                     and a number key as its rendered text, so keys such as \"x\" and :x, or \
                     1 and \"1\", collide; render 'dict.to-list(d)' to output [key, value] \
                     pairs instead"
                        .to_string(),
                ]
            }
            ExecutionError::RandomIntBound(_, bound) if bound.as_f64() == Some(0.0) => {
                vec![
                    "if the call is to 'random.choice', its list is empty: test the list with \
                     'nil?' first"
                        .to_string(),
                ]
            }
            ExecutionError::ListIndexOutOfBounds(_, _) => {
                vec![
                    "use 'nth(n, list)' only when you know the list has at least n+1 elements"
                        .to_string(),
                    "check the list length with 'count' before indexing, or use pattern matching \
                     to handle empty or short lists safely"
                        .to_string(),
                ]
            }
            ExecutionError::HeadOfNonList(_, found) => {
                let mut notes = vec![];
                if found.starts_with('"') {
                    if ev.line_has_operator("++") {
                        notes.push(
                            "to concatenate strings, use string interpolation (e.g. \"{a}{b}\") \
                             or 'str.join-on', not '++' (which is for list append)"
                                .to_string(),
                        );
                    }
                    notes.push(
                        "to get individual characters of a string, use 'str.letters'".to_string(),
                    );
                } else if found == "number" || found.parse::<f64>().is_ok() {
                    notes.push("to create a list from a number, wrap it: '[n]'".to_string());
                }
                notes
            }
            ExecutionError::TailOfNonList(_, found) => {
                let mut notes = vec![];
                if found.starts_with('"') && ev.line_has_operator("++") {
                    notes.push(
                        "to concatenate strings, use string interpolation (e.g. \"{a}{b}\") \
                         or 'str.join-on', not '++' (which is for list append)"
                            .to_string(),
                    );
                }
                notes
            }
            ExecutionError::NotSerialisable(..) => vec![
                "only numbers, strings, symbols, booleans, null, dates and types, and lists and \
                 blocks of these, can be passed to or from a worker"
                    .to_string(),
            ],
            ExecutionError::BadDateTimeComponents(_, _) => {
                vec![
                    "valid ranges: year (any integer), month (1–12), day (1–28/29/30/31 \
                     depending on month), hour (0–23), minute (0–59), second (0 up to 60)"
                        .to_string(),
                ]
            }
            ExecutionError::BadTimeZone(_, _) => {
                vec![
                    "timezone must be a UTC offset string like '+0100', '-0530', or 'UTC'"
                        .to_string(),
                ]
            }
            ExecutionError::HeadOfEmptyList(_) | ExecutionError::TailOfEmptyList(_) => {
                vec![
                    "guard against empty lists with 'nil?', e.g. \
                     'if(xs nil?, default, xs head)'"
                        .to_string(),
                    "'head' and 'tail' are only defined on non-empty lists".to_string(),
                ]
            }
            // The emitter that refused supplies its own remediation, so
            // these two need no format knowledge here (eu-1tkk.7.28).
            ExecutionError::UnrepresentableValue(_, _, rejection)
            | ExecutionError::UnrenderableShape(_, _, rejection) => rejection.notes.clone(),
            _ => vec![],
        };
        if let Some(note) = catenation {
            notes.insert(0, note);
        }
        if let Some(note) = lone_anaphor {
            notes.insert(0, note);
        }
        if notes.is_empty() {
            diag
        } else {
            diag.with_notes(notes)
        }
    }

    /// Format a Smid with all available detail for trace dump diagnostics
    fn format_smid_detail(smid: Smid, source_map: &SourceMap) -> String {
        // `smid.get()` returns `None` for an invalid Smid; render that case
        // directly rather than indexing, so this debug helper can never panic
        // on an invalid Smid (eu-1tkk.7.10).
        let Some(index) = smid.get() else {
            return "invalid (no location)".to_string();
        };
        match source_map.source_info_for_smid(smid) {
            Some(info) => {
                let file_part = match info.file {
                    Some(f) => format!("file={f}"),
                    None => "file=none".to_string(),
                };
                let span_part = match info.span {
                    Some(span) => format!("span={}..{}", span.start(), span.end()),
                    None => "span=none".to_string(),
                };
                let ann_part = match &info.annotation {
                    Some(ann) => format!("ann=\"{ann}\""),
                    None => "ann=none".to_string(),
                };
                format!("smid={index} {file_part} {span_part} {ann_part}")
            }
            None => format!("smid={index} (no source info)"),
        }
    }

    /// Check whether this error represents an interrupt (SIGINT).
    ///
    /// Matches both bare `Interrupted` and `Traced(Interrupted, ...)`.
    pub fn is_interrupted(&self) -> bool {
        match self {
            ExecutionError::Interrupted => true,
            ExecutionError::Traced(inner, _) => inner.is_interrupted(),
            _ => false,
        }
    }

    /// Check whether this error is the output reader having stopped
    /// listening (EPIPE).
    ///
    /// Matches both the bare variant and `Traced(OutputStreamClosed, ...)`.
    /// The driver exits 0 silently on this: a broken pipe means the consumer
    /// has what it wanted, not that anything went wrong (eu-1tkk.7.25).
    pub fn is_output_stream_closed(&self) -> bool {
        match self {
            ExecutionError::OutputStreamClosed => true,
            ExecutionError::Traced(inner, _) => inner.is_output_stream_closed(),
            _ => false,
        }
    }

    /// Access environment trace if present
    pub fn env_trace(&self) -> Option<&[Smid]> {
        if let ExecutionError::Traced(_, trace) = self {
            Some(&trace.0)
        } else {
            None
        }
    }

    /// Access stack trace if present
    pub fn stack_trace(&self) -> Option<&[Smid]> {
        if let ExecutionError::Traced(_, trace) = self {
            Some(&trace.1)
        } else {
            None
        }
    }

    /// The last source location the machine was at before the raise, if the
    /// error was traced.
    ///
    /// An error can be raised from code that carries no annotation of its own
    /// — an intrinsic's deferred argument check, reached after the enclosing
    /// `force` has completed and restored a synthetic (library) annotation.
    /// The error's own Smid is then `Smid::default()` and the continuation
    /// stack may hold no user frame either, leaving the diagnostic with
    /// nothing to point at (eu-0lvf). This register records the most recent
    /// *valid* annotation the machine held, and is consulted **only** after
    /// the error's own Smid, the stack trace and the env trace have all
    /// failed to yield a user-file location — never in preference to a real
    /// frame, and never as a trace frame in its own right (it is not one).
    pub fn last_annotation(&self) -> Option<Smid> {
        if let ExecutionError::Traced(_, trace) = self {
            Some(trace.2)
        } else {
            None
        }
    }

    /// The last user-file annotation the machine wrote, when the code that
    /// wrote it is the code raising, beneath a user frame on its
    /// continuation stack, or `Smid::default()` when there is none
    /// (eu-5qt7x).
    ///
    /// A call that is an operand (`nth(5, xs) + 1`) annotates its call site
    /// when entered but pushes no frame, so the operator's pending frame is
    /// the innermost user frame on the stack while the call fails. This
    /// records the call site, and `to_diagnostic` prefers it to that frame
    /// as the primary location. Like `last_annotation` it is not a trace
    /// frame and never appears in the rendered trace.
    pub fn inner_annotation(&self) -> Option<Smid> {
        if let ExecutionError::Traced(_, trace) = self {
            Some(trace.3)
        } else {
            None
        }
    }

    /// The stable error code for this error, if one has been assigned.
    ///
    /// Codes are namespaced `EU-<AREA>-<SLUG>` (see `docs/reference/error-codes.md`).
    /// Phase 0 assigns a code only to the type-mismatch family exercised by the
    /// diagnostics JSON schema; other variants return `None` until deliberately
    /// catalogued — this is a pattern to extend, not a mandate to cover every
    /// variant immediately.
    pub fn code(&self) -> Option<&'static str> {
        match self {
            ExecutionError::Traced(inner, _) => inner.code(),
            ExecutionError::TypeMismatch(..) => Some("EU-EVAL-TYPE"),
            // Same message family as `TypeMismatch` ("type mismatch: expected
            // X, found Y") — added by eu-1tkk.7.9 to stop function values
            // being misreported as blocks, but the code allow-list was not
            // updated to follow (eu-1tkk.7.37).
            ExecutionError::UnexpectedFunction(..) => Some("EU-EVAL-TYPE"),
            // Also the same message family: `NoBranchForDataTag` is the
            // case-branch-dispatch counterpart of `TypeMismatch`, sharing its
            // "type mismatch: expected X, found Y" text and vocabulary
            // (`display_expected_tags`/`display_data_tag` use the same words —
            // "block", "list", "number", "string" — as `IntrinsicType`'s
            // `Display`). It fires for a `.field` lookup on a non-block
            // (`n.foo` where `n` is a number), a case/branch table with no arm
            // for the value's tag (e.g. a block passed to arithmetic), and —
            // empirically the most common trigger — a prelude/native
            // function's declared-argument-type check (`str.letters(42)`).
            // All three are ordinary "wrong type of value" mistakes a user
            // would recognise as a type mismatch (eu-1tkk.7.44).
            ExecutionError::NoBranchForDataTag(..) => Some("EU-EVAL-TYPE"),
            ExecutionError::NoBranchForNative(..) => Some("EU-EVAL-TYPE"),
            // The same mistake where the value found is a function: "type
            // mismatch: received a function where X was expected".
            ExecutionError::CannotReturnFunToCase(..) => Some("EU-EVAL-TYPE"),
            // A structured value where a number, string or symbol was needed.
            ExecutionError::NotValue(..) => Some("EU-EVAL-TYPE"),
            // Something other than a list given to `head` or `tail`.
            ExecutionError::HeadOfNonList(..) => Some("EU-EVAL-TYPE"),
            ExecutionError::TailOfNonList(..) => Some("EU-EVAL-TYPE"),
            // Values of two types, or of a type with no order, compared.
            ExecutionError::ComparisonTypeMismatch(..) => Some("EU-EVAL-TYPE"),
            // A value of the wrong type given as a dict key or entry.
            ExecutionError::BadDictKey(..) => Some("EU-EVAL-TYPE"),
            ExecutionError::BadDictPair(..) => Some("EU-EVAL-TYPE"),
            // A value of the wrong type given as a set or vec element.
            ExecutionError::InvalidElement(..) => Some("EU-EVAL-TYPE"),
            // A value of the wrong type given as an array element.
            ExecutionError::ArrayElement(..) => Some("EU-EVAL-TYPE"),
            // An IO spec value that cannot be rendered as a command-line
            // scalar (eu-2f4c1).
            ExecutionError::IoSpecNotScalar(..) => Some("EU-EVAL-TYPE"),
            ExecutionError::ContractViolation(..) => Some("EU-EVAL-CONTRACT"),
            ExecutionError::UnrepresentableValue(..) => Some("EU-RENDER-UNREPRESENTABLE"),
            ExecutionError::UnrenderableShape(..) => Some("EU-RENDER-SHAPE"),
            _ => None,
        }
    }
}

#[cfg(test)]
mod exact_number_tests {
    use super::*;

    fn num(f: f64) -> Number {
        Number::from_f64(f).unwrap()
    }

    #[test]
    fn two_pow_63_is_exact() {
        assert_eq!(exact_f64(2f64.powi(63)), "9223372036854775808");
        assert_eq!(exact_number(&num(2f64.powi(63))), "9223372036854775808");
    }

    #[test]
    fn threshold_edges() {
        assert_eq!(exact_f64(2f64.powi(53)), "9007199254740992");
        assert_eq!(exact_f64(-(2f64.powi(53))), "-9007199254740992");
        assert_eq!(exact_number(&num(-1.0)), "-1.0");
        assert_eq!(
            exact_number(&Number::from(i64::MIN)),
            "-9223372036854775808"
        );
    }

    #[test]
    fn beyond_i128_is_exact() {
        assert_eq!(
            exact_f64(2f64.powi(130)),
            "1361129467683753853853498429727072845824"
        );
    }

    #[test]
    fn display_keeps_scientific_above_2_pow_126() {
        let big = num(2f64.powi(1000));
        assert_eq!(display_number(&big), big.to_string());
        assert_eq!(display_number(&num(2f64.powi(63))), "9223372036854775808");
        assert_eq!(display_f64(2f64.powi(1000)), "1.0715086071862673e+301");
        assert_eq!(display_f64(-(2f64.powi(63))), "-9223372036854775808");
        assert_eq!(display_f64(0.5), "0.5");
    }
}

#[cfg(test)]
mod location_selection_tests {
    //! Unit tests for `to_diagnostic`'s location-selection logic
    //! (eu-1tkk.7.8), isolated from message/blame-vocabulary concerns by
    //! constructing a `SourceMap` and `ExecutionError::Traced` directly
    //! rather than running real eucalypt source through the pipeline.

    use super::*;
    use codespan::Span;
    use codespan_reporting::diagnostic::LabelStyle;
    use std::ops::Range;

    /// Find the primary label in a diagnostic's label list. `to_diagnostic`
    /// may also attach up to 3 secondary "called from here" labels from the
    /// env trace, so tests must not assume the primary is the only label.
    fn primary_label(
        diag: &Diagnostic<usize>,
    ) -> Option<&codespan_reporting::diagnostic::Label<usize>> {
        diag.labels.iter().find(|l| l.style == LabelStyle::Primary)
    }

    /// A `SourceMap` with one resource (prelude) file and one user file,
    /// plus the file ids to add Smids against.
    fn mk_source_map() -> (SourceMap, usize, usize) {
        let mut sm = SourceMap::new();
        let user_file = 0usize;
        let prelude_file = 1usize;
        sm.mark_resource_file(prelude_file);
        (sm, user_file, prelude_file)
    }

    /// When the error's own Smid and every Smid in both traces are
    /// prelude-only (the `hof_bad_arg` / `nth_out_of_range` / `swap_args`
    /// diagnostics-corpus pattern: a deep library-internal failure with no
    /// reachable user frame), the primary label must be suppressed rather
    /// than showing a prelude location as if it were the culprit.
    #[test]
    fn suppresses_prelude_primary_when_no_user_smid_anywhere() {
        let (mut sm, _user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let inner = ExecutionError::NoBranchForDataTag(prelude_smid, 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![prelude_smid],
                Smid::default(),
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        assert!(
            diag.labels.is_empty(),
            "expected no primary label when no user Smid exists anywhere in \
             the error's own Smid or either trace, got {:?}",
            diag.labels
        );
    }

    /// With no user Smid in either trace, the machine's last-known source
    /// location rescues the diagnostic (eu-0lvf's `str.fmt` / `str.of` shape:
    /// an intrinsic's deferred argument check raises from unannotated
    /// synthetic code, so the error has no Smid and nothing is pending on the
    /// stack). Before eu-og3u6 this worked only because the bytecode engine's
    /// live annotation register was leaking — the same leak that blamed the
    /// wrong declaration everywhere else.
    #[test]
    fn falls_back_to_last_annotation_when_no_trace_names_a_user_file() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let last = sm.add(user_file, Span::new(3u32, 7u32));
        let inner = ExecutionError::NoBranchForDataTag(Smid::default(), 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![prelude_smid],
                last,
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(primary.file_id, user_file);
        assert_eq!(primary.range, Range::from(Span::new(3u32, 7u32)));
    }

    /// The last-known location is a *last* resort and must never displace a
    /// real frame — the property that keeps the eu-0lvf rescue from
    /// reintroducing eu-og3u6 by another route. A user frame on the stack
    /// wins even though `last_annotation` also names a (different) user
    /// location.
    #[test]
    fn last_annotation_never_displaces_a_user_frame_from_a_trace() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let stack_user_smid = sm.add(user_file, Span::new(3u32, 7u32));
        let last = sm.add(user_file, Span::new(40u32, 44u32));
        let inner = ExecutionError::NoBranchForDataTag(Smid::default(), 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![stack_user_smid],
                last,
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(
            primary.range,
            Range::from(Span::new(3u32, 7u32)),
            "the stack trace's user frame must win over the last-known location"
        );
    }

    /// A prelude last-known location must not resurrect a prelude primary
    /// label: it goes through the same `FrameKind::User` filter as any other
    /// candidate, so an all-library failure still shows no primary.
    #[test]
    fn prelude_last_annotation_does_not_resurrect_a_prelude_primary() {
        let (mut sm, _user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let last = sm.add(prelude_file, Span::new(20u32, 24u32));
        let inner = ExecutionError::NoBranchForDataTag(Smid::default(), 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![prelude_smid],
                last,
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        assert!(
            diag.labels.is_empty(),
            "a prelude last-known location must not become a primary label, got {:?}",
            diag.labels
        );
    }

    /// A user-file Smid reachable via a trace must become the primary, even
    /// when the error's own Smid is prelude-only.
    #[test]
    fn prefers_user_smid_in_trace_over_prelude_own_smid() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let user_smid = sm.add(user_file, Span::new(3u32, 7u32));
        let inner = ExecutionError::NoBranchForDataTag(prelude_smid, 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((vec![], vec![user_smid], Smid::default(), Smid::default())),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(primary.file_id, user_file);
        assert_eq!(primary.range, Range::from(Span::new(3u32, 7u32)));
    }

    /// A failing call that is an operand annotates its call site but pushes
    /// no frame, so the operator's frame is the stack trace's innermost user
    /// frame. The machine's inner annotation (the call site) is nearer the
    /// failure and is the primary (eu-5qt7x).
    #[test]
    fn prefers_inner_annotation_over_stack_trace_operator_frame() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let operator_smid = sm.add(user_file, Span::new(20u32, 21u32));
        let call_smid = sm.add(user_file, Span::new(4u32, 18u32));
        let inner = ExecutionError::UserPanic(prelude_smid, "out of range".to_string());
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![operator_smid],
                call_smid,
                call_smid,
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(primary.file_id, user_file);
        assert_eq!(
            primary.range,
            Range::from(Span::new(4u32, 18u32)),
            "expected the operand call, not the operator, as the primary"
        );
    }

    /// The inner annotation replaces only a stack-trace primary: at a demand
    /// site (a user frame reached through library frames) the stack trace
    /// offers no primary and blame still falls to the env trace (eu-5qt7x).
    #[test]
    fn inner_annotation_does_not_override_a_demand_site() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let env_user_smid = sm.add(user_file, Span::new(0u32, 3u32));
        let demand_site_smid = sm.add(user_file, Span::new(30u32, 35u32));
        let call_smid = sm.add(user_file, Span::new(40u32, 45u32));
        let inner = ExecutionError::UserPanic(prelude_smid, "out of range".to_string());
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![env_user_smid],
                vec![demand_site_smid, prelude_smid],
                Smid::default(),
                call_smid,
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(primary.range, Range::from(Span::new(0u32, 3u32)));
    }

    /// When a user-file Smid is available in both the stack trace (the
    /// pending call chain — call sites) and the env trace (the lexical
    /// scope chain — definition sites) at *different* locations, the stack
    /// trace's call site must win. Re-examines the prior env-trace-first
    /// order, which promoted the lexical definition site over the call
    /// site (eu-1tkk.7.8).
    #[test]
    fn prefers_stack_trace_call_site_over_env_trace_definition_site() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let env_user_smid = sm.add(user_file, Span::new(0u32, 5u32));
        let stack_user_smid = sm.add(user_file, Span::new(20u32, 25u32));
        let inner = ExecutionError::NoBranchForDataTag(prelude_smid, 0, vec![1]);
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![env_user_smid],
                vec![stack_user_smid],
                Smid::default(),
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(
            primary.range,
            Range::from(Span::new(20u32, 25u32)),
            "expected the stack-trace (call site) Smid to be preferred over \
             the env-trace (definition site) Smid, got range {:?}",
            primary.range
        );
    }

    /// When the error's own Smid is already a user-file location, it is
    /// used directly without consulting either trace.
    #[test]
    fn uses_error_own_smid_when_already_user_file() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let own_smid = sm.add(user_file, Span::new(1u32, 2u32));
        let other_user_smid = sm.add(user_file, Span::new(50u32, 55u32));
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let inner = ExecutionError::NoBranchForDataTag(own_smid, 0, vec![1]);
        // Traces contain a *different* user Smid and a prelude Smid; the
        // error's own (already user-file) Smid must still win.
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![prelude_smid],
                vec![other_user_smid],
                Smid::default(),
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(primary.range, Range::from(Span::new(1u32, 2u32)));
    }

    /// Two consecutive frames that would render as the same
    /// `name at file:line:col` collapse to one, even though their `Smid`s
    /// differ (eu-1tkk.7.38). A call's callee node and the call node share
    /// a start position and a declaration name, differing only in extent,
    /// so without this a single call prints its frame twice.
    #[test]
    fn curate_trace_collapses_frames_that_render_identically() {
        let (mut sm, user_file, _prelude_file) = mk_source_map();
        let callee = sm.add_annotated(user_file, Span::new(10u32, 13u32), "result");
        let call = sm.add_annotated(user_file, Span::new(10u32, 20u32), "result");

        let curated = curate_trace(&[callee, call], &sm, TRACE_BUDGET);

        assert_eq!(curated.frames.len(), 1);
        assert_eq!(curated.frames[0].0, callee);
        assert_eq!(curated.primary, Some(callee));
    }

    /// The collapse is by *rendered position*, so two frames at genuinely
    /// different positions — even within the same declaration — are both
    /// kept.
    #[test]
    fn curate_trace_keeps_frames_at_different_positions() {
        let (mut sm, user_file, _prelude_file) = mk_source_map();
        let inner = sm.add_annotated(user_file, Span::new(10u32, 13u32), "result");
        let outer = sm.add_annotated(user_file, Span::new(30u32, 40u32), "result");

        let curated = curate_trace(&[inner, outer], &sm, TRACE_BUDGET);

        assert_eq!(curated.frames.len(), 2);
    }

    /// The demand-site rule (eu-1tkk.7.34).
    ///
    /// The stack trace's precedence over the env trace rests on its innermost
    /// user frame being the call site nearest the failure. When library frames
    /// sit *outside* that user frame — further from the failure — the user
    /// frame was not reached by the user calling anything: a combinator
    /// invoked it as a callback while forcing a lazily built value. The stack
    /// then carries no call site at all and blame falls to the env trace.
    ///
    /// This is the shape of `step-two`'s `> 0` being handed a thunk that
    /// `step-one` built: the `>` is correct code with no causal relation to
    /// the failure.
    #[test]
    fn a_library_entered_user_frame_does_not_win_the_primary() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let env_user_smid = sm.add(user_file, Span::new(0u32, 5u32));
        let demand_site_smid = sm.add(user_file, Span::new(20u32, 25u32));
        let inner = ExecutionError::NoBranchForDataTag(prelude_smid, 0, vec![1]);
        // Innermost-first: the user frame is nearest the failure, but a
        // library frame lies outside it.
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![env_user_smid],
                vec![demand_site_smid, prelude_smid],
                Smid::default(),
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(
            primary.range,
            Range::from(Span::new(0u32, 5u32)),
            "a user frame that library machinery entered is a demand site, not \
             a call site: blame belongs to the env trace, got range {:?}",
            primary.range
        );
    }

    /// The mirror image, which is why the rule tests for library frames
    /// *outside* the user frame rather than merely present.
    ///
    /// `result: [1, 2, 3] foldl(+, "zero")` puts the library frames *inside*
    /// the user's `foldl` call — the ordinary shape of user code calling into
    /// a combinator. That user frame is a genuine call site and must keep the
    /// primary.
    #[test]
    fn a_user_frame_that_called_into_a_library_keeps_the_primary() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let env_user_smid = sm.add(user_file, Span::new(0u32, 5u32));
        let call_site_smid = sm.add(user_file, Span::new(20u32, 25u32));
        let inner = ExecutionError::NoBranchForDataTag(prelude_smid, 0, vec![1]);
        // Innermost-first: library frames nearest the failure, user call site
        // outside them.
        let traced = ExecutionError::Traced(
            Box::new(inner),
            Box::new((
                vec![env_user_smid],
                vec![prelude_smid, call_site_smid],
                Smid::default(),
                Smid::default(),
            )),
        );

        let diag = traced.to_diagnostic(&sm);

        let primary = primary_label(&diag).expect("expected a primary label");
        assert_eq!(
            primary.range,
            Range::from(Span::new(20u32, 25u32)),
            "library frames inside the user frame are the normal call-into-a-\
             combinator shape and must not demote it, got range {:?}",
            primary.range
        );
    }

    /// A demand site stays in the rendered trace; only its eligibility for
    /// the primary label is withdrawn. Losing the frame entirely would drop
    /// the one piece of information laziness makes genuinely useful — where
    /// the value was forced.
    #[test]
    fn a_demand_site_is_kept_in_the_curated_trace_as_a_force_frame() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let demand_site_smid = sm.add(user_file, Span::new(20u32, 25u32));

        let curated = curate_stack_trace(&[demand_site_smid, prelude_smid], &sm, TRACE_BUDGET);

        assert_eq!(curated.primary, None, "a demand site is not a primary");
        assert!(
            curated
                .frames
                .iter()
                .any(|&(smid, kind)| smid == demand_site_smid && kind == FrameKind::Force),
            "the demand site must remain in the trace, labelled Force, got {:?}",
            curated.frames
        );
    }

    /// The rule belongs to the pending-call stack alone. The env trace is a
    /// lexical scope chain, where "outside" means "enclosing scope" and an
    /// intervening library frame implies nothing about who called whom — so
    /// `curate_trace` must leave its primary intact on the same input.
    #[test]
    fn the_demand_site_rule_does_not_apply_to_the_env_trace() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let prelude_smid = sm.add(prelude_file, Span::new(10u32, 12u32));
        let user_smid = sm.add(user_file, Span::new(20u32, 25u32));

        let curated = curate_trace(&[user_smid, prelude_smid], &sm, TRACE_BUDGET);

        assert_eq!(
            curated.primary,
            Some(user_smid),
            "the env trace keeps its innermost user frame as the primary"
        );
    }

    /// Gates the composition of the demand-site rule (eu-1tkk.7.34) with the
    /// identical-position collapse (eu-1tkk.7.38), which share one pass.
    ///
    /// `Force` must mark the frame the *detection* identified — the innermost
    /// user frame of the **raw** sequence — and not "the first `User` frame
    /// that survives the collapse". The two coincide on every fixture in the
    /// corpus, so nothing else in the suite distinguishes them; this pins the
    /// intended one directly.
    ///
    /// The trace here is the shape a lazy pipeline produces once a call node
    /// and its callee node carry distinct Smids: an inner user frame, a second
    /// frame rendering identically to it (collapsed away), a further user
    /// frame, and a library frame outside them all.
    #[test]
    fn force_marks_the_raw_demand_site_across_the_identical_position_collapse() {
        let (mut sm, user_file, prelude_file) = mk_source_map();
        let demand_site = sm.add_annotated(user_file, Span::new(10u32, 13u32), "step-two");
        let same_position = sm.add_annotated(user_file, Span::new(10u32, 20u32), "step-two");
        let outer_call = sm.add_annotated(user_file, Span::new(40u32, 45u32), "result");
        let library = sm.add(prelude_file, Span::new(0u32, 4u32));

        let curated = curate_stack_trace(
            &[demand_site, same_position, outer_call, library],
            &sm,
            TRACE_BUDGET,
        );

        assert_eq!(
            curated.primary, None,
            "a demand site suppresses the stack's primary candidate"
        );
        // The collapse drops `same_position`; `outer_call` and the library
        // frame survive alongside the demand site.
        assert_eq!(
            curated
                .frames
                .iter()
                .find(|(_, kind)| *kind == FrameKind::Force)
                .map(|(smid, _)| *smid),
            Some(demand_site),
            "Force must mark the raw innermost user frame, got {:?}",
            curated.frames
        );
        assert!(
            curated
                .frames
                .iter()
                .any(|&(smid, kind)| smid == outer_call && kind == FrameKind::User),
            "a user frame outside the demand site stays an ordinary call site, \
             got {:?}",
            curated.frames
        );
    }
}
