//! Carrying type-checker findings into the runtime errors they diagnose
//! (eu-1tkk.7.40).
//!
//! On an argument mistake the type-checker warning is often the best
//! diagnosis on screen — it names the offending argument and says what was
//! expected there — while the runtime error that follows describes the
//! failure in terms of the callee's internals. The two were previously
//! unconnected: the warnings were rendered and dropped before evaluation
//! began.
//!
//! # Why spans and not Smids
//!
//! The type checker on the evaluate path runs in a *separate*
//! [`SourceLoader`](crate::driver::source::SourceLoader) from the evaluator
//! (`run_type_checker` / `run_type_checker_from_blob_core` in
//! [`crate::driver::check`]), so it has its own `SourceMap` and its own file
//! database. A `Smid` from one is meaningless in the other, and so are file
//! ids. What *is* stable across the two is the source text itself, so a
//! warning is resolved to `(file name, byte span)` here, on the check side,
//! and matched against the resolved location of the runtime error later.
//!
//! # Matching is deliberately narrow
//!
//! Gradual typing makes warnings advisory, and citing the wrong one would be
//! worse than citing none. A link is made only when the runtime error's
//! primary label is *the very same call* the warning was raised against —
//! byte-identical span, same file, matched against either the callee
//! reference or the whole application. Nothing weaker (same line, same
//! declaration, same callee name) qualifies.
//!
//! # `--suppress-type-warnings`
//!
//! Under that flag the evaluate path does not run the checker at all (see
//! `src/bin/eu.rs`), so no links exist and errors render exactly as before.
//! Nothing here ever refers the reader to warning output: the argument span
//! and the expected/found text are carried into the error's own labels, so
//! the error stands on its own whether or not a warning was printed.

use codespan_reporting::files::{Files, SimpleFiles};

use crate::common::sourcemap::SourceMap;
use crate::core::typecheck::error::TypeWarning;

/// One type-checker finding about an argument, resolved to source coordinates.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ArgumentFinding {
    /// Name of the file the call appears in, as registered in the file database.
    file: String,
    /// Byte span of the callee reference (`nth` in `nth(xs, 0)`).
    call_head: (usize, usize),
    /// Byte span of the application node (the whole `nth(xs, 0)`).
    call_app: Option<(usize, usize)>,
    /// Byte span of the offending argument.
    arg: (usize, usize),
    /// The finding, in the same words the warning used: `expected X, found Y`.
    label: String,
}

/// A value that can never be called, passed where a function is expected,
/// resolved to source coordinates (eu-cro39).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UncallableFinding {
    /// Name of the file the operand appears in.
    file: String,
    /// Byte span of the operand.
    operand: (usize, usize),
    /// The function or operator the value was passed to.
    callee: String,
    /// The kind of value: `number`, `string`, `symbol`, `bool`, `null` or
    /// `datetime`.
    kind: &'static str,
    /// The literal's value, rendered as a "not callable" error renders the
    /// value it was given, when the operand is a literal.
    value: Option<String>,
    /// The section hint, when the operand is a parenthesised negative number.
    hint: Option<String>,
}

/// What a runtime "not callable" error is told about the operand its value
/// came from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UncallableOrigin {
    /// Byte span of the operand.
    pub operand: (usize, usize),
    /// The secondary label's message.
    pub label: String,
    /// The section hint, when the operand is a parenthesised negative number.
    pub hint: Option<String>,
}

/// The hint for a parenthesised negative number literal, `(-1)`, written
/// where a function is expected: it is the number, not a section (eu-cro39).
///
/// `literal` is the literal's value and `span` the literal's byte span in
/// `source`; the hint is given only when the literal is a negative number
/// with nothing but whitespace between it and an enclosing pair of
/// parentheses.
pub fn negative_literal_hint(literal: &str, source: &str, span: (usize, usize)) -> Option<String> {
    let magnitude = literal.strip_prefix('-')?;
    if !magnitude.starts_with(|c: char| c.is_ascii_digit()) || magnitude.parse::<f64>().is_err() {
        return None;
    }
    let before = source.get(..span.0)?.trim_end();
    let after = source.get(span.1..)?.trim_start();
    if !(before.ends_with('(') && after.starts_with(')')) {
        return None;
    }
    Some(format!(
        "({literal}) is the number {literal}; for the section write (- {magnitude}) or (_ - {magnitude})"
    ))
}

/// Type-checker findings retained for the duration of a run, indexed so that a
/// runtime error can recover the argument-level span for the call it blames.
#[derive(Debug, Clone, Default)]
pub struct TypeWarningLinks {
    findings: Vec<ArgumentFinding>,
    uncallable: Vec<UncallableFinding>,
}

impl TypeWarningLinks {
    /// Resolve argument-level type warnings against the check pass's own
    /// source map and file database.
    ///
    /// Warnings that are not argument mismatches, that carry no expected/found
    /// pair, or whose argument and call site cannot both be resolved to a span
    /// in the same user file are dropped — there is nothing to promote.
    pub fn build(
        warnings: &[TypeWarning],
        source_map: &SourceMap,
        files: &SimpleFiles<String, String>,
    ) -> Self {
        let mut findings = Vec::new();
        let mut uncallable = Vec::new();

        for warning in warnings {
            let Some(call_site) = warning.call_site else {
                continue;
            };
            let (Some(expected), Some(found)) = (&warning.expected, &warning.found) else {
                continue;
            };

            let resolve = |smid| {
                source_map
                    .source_info_for_smid(smid)
                    .and_then(|info| info.file.zip(info.span))
                    .map(|(file, span)| (file, (span.start().to_usize(), span.end().to_usize())))
            };

            let Some((arg_file, arg_span)) = resolve(warning.smid) else {
                continue;
            };

            // An uncallable operand needs only its own location in a user
            // file: the error it explains is blamed on a later call, not on
            // the call the operand was passed to (eu-cro39).
            if let Some(operand) = &warning.uncallable {
                if let (true, Ok(name)) = (source_map.is_user_file(arg_file), files.name(arg_file))
                {
                    uncallable.push(UncallableFinding {
                        file: name.clone(),
                        operand: arg_span,
                        callee: operand.callee.clone(),
                        kind: operand.kind,
                        value: operand
                            .literal
                            .as_deref()
                            .map(|literal| match operand.kind {
                                "string" => crate::eval::error::describe_called_string(literal),
                                _ => literal.to_string(),
                            }),
                        hint: operand.hint.clone(),
                    });
                }
            }
            let Some((head_file, head_span)) = resolve(call_site.head) else {
                continue;
            };

            // The argument and the call must be in one file, and that file
            // must be the user's — a warning about prelude internals is never
            // promoted into a user-facing error label.
            if arg_file != head_file || !source_map.is_user_file(arg_file) {
                continue;
            }

            let Ok(name) = files.name(arg_file) else {
                continue;
            };

            let app_span = resolve(call_site.app)
                .filter(|(file, _)| *file == arg_file)
                .map(|(_, span)| span);

            findings.push(ArgumentFinding {
                file: name.clone(),
                call_head: head_span,
                call_app: app_span,
                arg: arg_span,
                label: format!("expected {expected}, found {found}"),
            });
        }

        TypeWarningLinks {
            findings,
            uncallable,
        }
    }

    /// Whether any findings were retained.
    pub fn is_empty(&self) -> bool {
        self.findings.is_empty() && self.uncallable.is_empty()
    }

    /// The operand a runtime "not callable" error's value came from, if the
    /// checker found exactly one operand it can be (eu-cro39).
    ///
    /// `type_name` is the error's type name (`number`, or `true` / `false`
    /// for a boolean) and `value` the value it rendered, if any.  A finding
    /// qualifies only when its operand's literal — written in place, or the
    /// definition of the name written there — is the very value called, so
    /// an operand of unknown value, or a value the runtime cannot render (a
    /// symbol), is never cited.  Only a unique candidate is returned: two
    /// operands that could equally have supplied the value cite neither, for
    /// citing the wrong one would mislead.
    pub fn uncallable_origin(
        &self,
        type_name: &str,
        value: Option<&str>,
    ) -> Option<(String, UncallableOrigin)> {
        let (kind, value) = match type_name {
            "true" | "false" => ("bool", Some(type_name)),
            "null" => ("null", Some("null")),
            other => (other, value),
        };
        let mut candidates = self.uncallable.iter().filter(|f| {
            f.kind == kind
                && match (&f.value, value) {
                    (Some(literal), Some(called)) => literal == called,
                    _ => false,
                }
        });
        let found = candidates.next()?;
        if candidates.next().is_some() {
            return None;
        }
        let article = if kind.starts_with(['a', 'e', 'i', 'o', 'u']) {
            "an"
        } else {
            "a"
        };
        let kind_text = if kind == "bool" { "boolean" } else { kind };
        let label = format!(
            "{article} {kind_text}, passed to '{}' where a function is expected",
            found.callee
        );
        Some((
            found.file.clone(),
            UncallableOrigin {
                operand: found.operand,
                label,
                hint: found.hint.clone(),
            },
        ))
    }

    /// Argument spans and findings for the call located at `primary_span` in
    /// `file`, in source order and free of duplicates.
    ///
    /// A finding whose argument span *is* the primary span is dropped: the
    /// caret is already there, and a secondary label under it would only
    /// double up.
    pub fn findings_for_call(
        &self,
        file: &str,
        primary_span: (usize, usize),
    ) -> Vec<((usize, usize), String)> {
        let mut matches: Vec<((usize, usize), String)> = self
            .findings
            .iter()
            .filter(|f| {
                f.file == file
                    && (f.call_head == primary_span || f.call_app == Some(primary_span))
                    && f.arg != primary_span
            })
            .map(|f| (f.arg, f.label.clone()))
            .collect();

        matches.sort_by_key(|(span, _)| *span);
        matches.dedup();
        matches
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::sourcemap::{Smid, SourceMap};
    use crate::core::typecheck::error::{CallSite, UncallableOperand};

    /// Build a source map with three spans in one user file, returning the
    /// Smids for (callee, application, argument).
    fn fixture() -> (SourceMap, SimpleFiles<String, String>, Smid, Smid, Smid) {
        let mut files = SimpleFiles::new();
        let file = files.add("swap.eu".to_string(), "result: nth(xs, 0)\n".to_string());
        let mut source_map = SourceMap::new();
        let head = source_map.add(file, codespan::Span::new(8, 11));
        let app = source_map.add(file, codespan::Span::new(8, 18));
        let arg = source_map.add(file, codespan::Span::new(12, 14));
        (source_map, files, head, app, arg)
    }

    fn warning(arg: Smid, head: Smid, app: Smid) -> TypeWarning {
        TypeWarning::new("type mismatch calling 'nth'")
            .at(arg)
            .at_call(CallSite::new(head, app))
            .with_types("number", "[a]")
    }

    #[test]
    fn argument_finding_is_recovered_from_the_callee_span() {
        let (source_map, files, head, app, arg) = fixture();
        let links = TypeWarningLinks::build(&[warning(arg, head, app)], &source_map, &files);

        assert_eq!(
            links.findings_for_call("swap.eu", (8, 11)),
            vec![((12, 14), "expected number, found [a]".to_string())]
        );
    }

    #[test]
    fn argument_finding_is_recovered_from_the_application_span() {
        let (source_map, files, head, app, arg) = fixture();
        let links = TypeWarningLinks::build(&[warning(arg, head, app)], &source_map, &files);

        assert_eq!(
            links.findings_for_call("swap.eu", (8, 18)),
            vec![((12, 14), "expected number, found [a]".to_string())]
        );
    }

    #[test]
    fn a_different_call_in_the_same_file_never_matches() {
        let (source_map, files, head, app, arg) = fixture();
        let links = TypeWarningLinks::build(&[warning(arg, head, app)], &source_map, &files);

        // Overlapping but not identical, and a wholly unrelated span.
        assert!(links.findings_for_call("swap.eu", (8, 12)).is_empty());
        assert!(links.findings_for_call("swap.eu", (0, 6)).is_empty());
    }

    #[test]
    fn the_same_span_in_a_different_file_never_matches() {
        let (source_map, files, head, app, arg) = fixture();
        let links = TypeWarningLinks::build(&[warning(arg, head, app)], &source_map, &files);

        assert!(links.findings_for_call("other.eu", (8, 11)).is_empty());
    }

    #[test]
    fn warnings_without_a_call_site_are_not_retained() {
        let (source_map, files, _head, _app, arg) = fixture();
        let plain = TypeWarning::new("head of empty list")
            .at(arg)
            .with_types("[a]", "[]");
        let links = TypeWarningLinks::build(&[plain], &source_map, &files);

        assert!(links.is_empty());
    }

    /// A source map over `source` with one Smid per span, and the files.
    fn spans(
        source: &str,
        spans: &[(u32, u32)],
    ) -> (SourceMap, SimpleFiles<String, String>, Vec<Smid>) {
        let mut files = SimpleFiles::new();
        let file = files.add("compose.eu".to_string(), source.to_string());
        let mut source_map = SourceMap::new();
        let smids = spans
            .iter()
            .map(|(start, end)| source_map.add(file, codespan::Span::new(*start, *end)))
            .collect();
        (source_map, files, smids)
    }

    fn uncallable_warning(arg: Smid, call: Smid, literal: Option<&str>) -> TypeWarning {
        let hint = literal
            .filter(|l| l.starts_with('-'))
            .map(|l| format!("({l}) is the number {l}; for the section write (- 1) or (_ - 1)"));
        TypeWarning::new("type mismatch calling ';'")
            .at(arg)
            .at_call(CallSite::new(call, call))
            .with_types("b → c", "number")
            .with_uncallable(UncallableOperand {
                callee: ";".to_string(),
                kind: "number",
                literal: literal.map(str::to_string),
                hint,
            })
    }

    #[test]
    fn a_called_number_is_traced_to_its_literal_operand() {
        // f: (+ 1) ; (-1)
        let (source_map, files, smids) = spans("f: (+ 1) ; (-1)\n", &[(12, 14), (9, 10)]);
        let warning = uncallable_warning(smids[0], smids[1], Some("-1"));
        let links = TypeWarningLinks::build(&[warning], &source_map, &files);

        let (file, origin) = links.uncallable_origin("number", Some("-1")).unwrap();
        assert_eq!(file, "compose.eu");
        assert_eq!(origin.operand, (12, 14));
        assert_eq!(
            origin.label,
            "a number, passed to ';' where a function is expected"
        );
        assert_eq!(
            origin.hint.as_deref(),
            Some("(-1) is the number -1; for the section write (- 1) or (_ - 1)")
        );
    }

    #[test]
    fn a_literal_operand_of_another_value_or_kind_is_not_cited() {
        let (source_map, files, smids) = spans("f: (+ 1) ; (-1)\n", &[(12, 14), (9, 10)]);
        let warning = uncallable_warning(smids[0], smids[1], Some("-1"));
        let links = TypeWarningLinks::build(&[warning], &source_map, &files);

        assert!(links.uncallable_origin("number", Some("5")).is_none());
        assert!(links.uncallable_origin("string", Some("\"-1\"")).is_none());
    }

    #[test]
    fn two_operands_that_could_supply_the_value_cite_neither() {
        // g: inc ; 5   h: inc ; 5
        let (source_map, files, smids) = spans(
            "g: inc ; 5\nh: inc ; 5\n",
            &[(9, 10), (7, 8), (20, 21), (18, 19)],
        );
        let warnings = [
            uncallable_warning(smids[0], smids[1], Some("5")),
            uncallable_warning(smids[2], smids[3], Some("5")),
        ];
        let links = TypeWarningLinks::build(&warnings, &source_map, &files);

        assert!(links.uncallable_origin("number", Some("5")).is_none());
    }

    #[test]
    fn an_operand_of_unknown_value_is_never_cited() {
        // g: inc ; f(x) — a number, but which one is not known statically
        let (source_map, files, smids) = spans("g: inc ; f(x)\n", &[(9, 13), (7, 8)]);
        let warning = uncallable_warning(smids[0], smids[1], None);
        let links = TypeWarningLinks::build(&[warning], &source_map, &files);

        assert!(links.uncallable_origin("number", Some("1")).is_none());
        assert!(links.uncallable_origin("number", None).is_none());
    }

    #[test]
    fn the_section_hint_needs_a_parenthesised_negative_number() {
        assert!(negative_literal_hint("-1", "f: inc ; (-1)", (10, 12)).is_some());
        assert!(negative_literal_hint("-1", "f: inc ; ( -1 )", (11, 13)).is_some());
        assert!(negative_literal_hint("-1", "f: inc ; -1", (9, 11)).is_none());
        assert!(negative_literal_hint("5", "f: inc ; (5)", (10, 11)).is_none());
        assert!(negative_literal_hint("-a", "f: inc ; (-a)", (10, 12)).is_none());
        assert!(negative_literal_hint("-1e-7", "f: inc ; (-1e-7)", (10, 15)).is_some());
    }

    #[test]
    fn a_finding_on_the_primary_span_itself_is_dropped() {
        let (source_map, files, head, app, arg) = fixture();
        let links = TypeWarningLinks::build(&[warning(arg, head, app)], &source_map, &files);

        // Primary already sits on the argument — nothing to add.
        assert!(links.findings_for_call("swap.eu", (12, 14)).is_empty());
    }
}
