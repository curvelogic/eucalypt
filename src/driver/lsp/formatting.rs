//! LSP formatting integration.
//!
//! Wires up the existing `eu fmt` formatter via the LSP
//! `textDocument/formatting` and `textDocument/rangeFormatting`
//! requests.
//!
//! Full-document formatting reformats the entire file, returning a
//! single `TextEdit` replacing the full text.
//!
//! Range formatting identifies top-level declarations overlapping the
//! requested range and reformats only those declarations, returning
//! edits scoped to the affected ranges.

use lsp_types::{Range, TextEdit};
use rowan::ast::AstNode;
use rowan::{TextRange, TextSize};

use super::diagnostics::LineIndex;
use crate::syntax::export::format::{format_source, Formatter, FormatterConfig};

/// Format an entire document, returning edits to replace the full text.
///
/// Uses reformat mode for a clean, canonical layout. If the source has
/// parse errors or formatting produces no changes, returns an empty
/// edit list.
pub fn format_document(source: &str, options: &lsp_types::FormattingOptions) -> Vec<TextEdit> {
    let config = options_to_config(options);
    match format_source(source, &config) {
        Ok(formatted) if formatted != source => {
            vec![whole_document_edit(source, &formatted)]
        }
        _ => vec![],
    }
}

/// Format a range within a document.
///
/// Identifies top-level declarations overlapping the given range and
/// reformats each one individually. Declarations outside the range
/// are left untouched.
///
/// If the source has parse errors, returns an empty edit list.
pub fn format_range(
    source: &str,
    range: &Range,
    options: &lsp_types::FormattingOptions,
) -> Vec<TextEdit> {
    let parse = crate::syntax::rowan::parse_unit(source);
    if !parse.errors().is_empty() {
        return vec![];
    }

    let unit = parse.tree();
    super::diagnostics::debug_assert_lossless(source, unit.syntax());
    let config = options_to_config(options);
    let formatter = Formatter::new(config);

    let lines = LineIndex::new(source);
    let request_start = usize::from(lines.offset(&range.start));
    let request_end = usize::from(lines.offset(&range.end));

    let mut edits = Vec::new();

    for decl in unit.declarations() {
        let node_range = decl.syntax().text_range();
        let node_start = u32::from(node_range.start()) as usize;
        let node_end = u32::from(node_range.end()) as usize;

        // For overlap checking, extend to include trailing newline
        let check_end = if node_end < source.len() && source.as_bytes()[node_end] == b'\n' {
            node_end + 1
        } else {
            node_end
        };

        // Check overlap: declaration range intersects requested range
        if node_start >= request_end || check_end <= request_start {
            continue;
        }

        let original = &source[node_start..node_end];
        if let Ok(formatted) = formatter.format_declaration(&decl) {
            if formatted != original {
                edits.push(TextEdit {
                    range: lines.range(node_range),
                    new_text: formatted,
                });
            }
        }
    }

    edits
}

/// The widest indent the server formats with, whatever a client asks for: each
/// line's indent takes memory, and the output is laid out for 80 columns.
const MAX_INDENT: u32 = 16;

/// Build a `FormatterConfig` from LSP `FormattingOptions`.
fn options_to_config(options: &lsp_types::FormattingOptions) -> FormatterConfig {
    // If tabs were requested, this is still their visual width.
    let indent_size = options.tab_size.clamp(1, MAX_INDENT) as usize;
    FormatterConfig::new(80, indent_size, true)
}

/// Create a `TextEdit` replacing the entire document.
fn whole_document_edit(source: &str, formatted: &str) -> TextEdit {
    let whole = TextRange::up_to(TextSize::of(source));
    TextEdit {
        range: LineIndex::new(source).range(whole),
        new_text: formatted.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use lsp_types::{FormattingOptions, Position};

    fn end_of_document(source: &str) -> Position {
        whole_document_edit(source, "").range.end
    }

    fn default_options() -> FormattingOptions {
        FormattingOptions {
            tab_size: 2,
            insert_spaces: true,
            ..FormattingOptions::default()
        }
    }

    #[test]
    fn format_already_formatted_returns_empty() {
        let source = "x: 1\n";
        let edits = format_document(source, &default_options());
        assert!(edits.is_empty(), "no edits for already-formatted source");
    }

    #[test]
    fn indent_from_the_client_has_a_limit() {
        let item = |name: &str| format!("{name}: {}", "y".repeat(50));
        let source = &format!("x: {{ {}, {} }}\n", item("a"), item("b"));
        for (asked, used) in [(0, 1), (4, 4), (16, 16), (4_000_000_000, 16)] {
            let edits = format_document(
                source,
                &FormattingOptions {
                    tab_size: asked,
                    ..default_options()
                },
            );
            assert_eq!(
                edits[0].new_text,
                format!(
                    "x: {{\n{indent}{}\n{indent}{}\n}}\n",
                    item("a"),
                    item("b"),
                    indent = " ".repeat(used)
                ),
                "tab size {asked}"
            );
        }
    }

    /// `source` with `edits`, which are in document order, made.
    fn edited(source: &str, edits: &[TextEdit]) -> String {
        edits.iter().rev().fold(source.to_string(), |text, edit| {
            let change = lsp_types::TextDocumentContentChangeEvent {
                range: Some(edit.range),
                range_length: None,
                text: edit.new_text.clone(),
            };
            super::super::apply_content_change(&text, &change)
        })
    }

    #[test]
    fn format_adds_trailing_newline() {
        // The formatter normalises trailing whitespace; a missing
        // newline should produce an edit.
        let source = "x: 1";
        let edits = format_document(source, &default_options());
        assert_eq!(edited(source, &edits), "x: 1\n");
    }

    #[test]
    fn format_parse_error_returns_empty() {
        let source = "x: { y: 1\n";
        let edits = format_document(source, &default_options());
        assert!(edits.is_empty(), "no edits when source has parse errors");
    }

    #[test]
    fn end_of_document_empty() {
        let pos = end_of_document("");
        assert_eq!(pos.line, 0);
        assert_eq!(pos.character, 0);
    }

    #[test]
    fn end_of_document_single_line() {
        let pos = end_of_document("hello");
        assert_eq!(pos.line, 0);
        assert_eq!(pos.character, 5);
    }

    #[test]
    fn end_of_document_multi_line() {
        let pos = end_of_document("abc\ndef\n");
        assert_eq!(pos.line, 2);
        assert_eq!(pos.character, 0);
    }

    /// Apply a whole-document formatting response to `source`.
    fn apply_document_edits(source: &str, edits: &[TextEdit]) -> String {
        match edits {
            [] => source.to_string(),
            [edit] => {
                assert_eq!(edit.range.start, Position::new(0, 0));
                assert_eq!(edit.range.end, end_of_document(source));
                edit.new_text.clone()
            }
            _ => panic!("expected a single whole-document edit, got {edits:?}"),
        }
    }

    /// eu-oaz72.6: formatting a document that opens with a unit docstring
    /// keeps it unit metadata: the result parses, and formatting it again
    /// requests no edits.
    #[test]
    fn format_document_leading_docstring_parses_and_is_idempotent() {
        for source in [
            "\"doc\"\nx: 1\n",
            include_str!("../../../tests/harness/242_fmt_leading_docstring.eu"),
        ] {
            let formatted =
                apply_document_edits(source, &format_document(source, &default_options()));
            let errors = crate::syntax::rowan::parse_unit(&formatted)
                .errors()
                .clone();
            assert!(
                errors.is_empty(),
                "formatted output does not parse: {errors:?}\n{formatted}"
            );
            let first_item = formatted
                .lines()
                .find(|l| !l.is_empty() && !l.starts_with('#'));
            assert!(
                first_item.is_some_and(|l| l.starts_with('"')),
                "unit docstring is no longer the first item:\n{formatted}"
            );
            assert!(
                format_document(&formatted, &default_options()).is_empty(),
                "formatting is not idempotent:\n{formatted}"
            );
        }
    }

    #[test]
    fn options_to_config_respects_tab_size() {
        let mut opts = default_options();
        opts.tab_size = 4;
        let config = options_to_config(&opts);
        assert_eq!(config.indent_size, 4);
        assert!(config.reformat);
    }

    #[test]
    fn end_of_document_with_greek_letters() {
        // α is 2 bytes UTF-8, 1 UTF-16 code unit
        // "αβγ" has 3 chars = 3 UTF-16 code units (not 6 bytes)
        let pos = end_of_document("αβγ");
        assert_eq!(pos.line, 0);
        assert_eq!(pos.character, 3, "3 Greek letters = 3 UTF-16 code units");
    }

    #[test]
    fn end_of_document_with_emoji() {
        // 😀 is 4 bytes UTF-8, 2 UTF-16 code units (surrogate pair)
        let pos = end_of_document("😀x");
        assert_eq!(pos.line, 0);
        assert_eq!(pos.character, 3, "emoji (2 UTF-16 units) + x (1) = 3");
    }

    // ========================================================================
    // Range formatting tests
    // ========================================================================

    #[test]
    fn range_format_single_declaration() {
        // Second declaration has extra spaces; format range covering only it
        let source = "x: 1\ny:   2\n";
        let range = Range {
            start: Position {
                line: 1,
                character: 0,
            },
            end: Position {
                line: 1,
                character: 6,
            },
        };
        let edits = format_range(source, &range, &default_options());
        assert_eq!(edits.len(), 1, "should edit only one declaration");
        assert_eq!(edited(source, &edits), "x: 1\ny: 2\n");
    }

    #[test]
    fn range_format_leaves_other_declarations_untouched() {
        let source = "x:   1\ny:   2\nz:   3\n";
        // Range covers only line 1 (the y declaration)
        let range = Range {
            start: Position {
                line: 1,
                character: 0,
            },
            end: Position {
                line: 1,
                character: 6,
            },
        };
        let edits = format_range(source, &range, &default_options());
        assert_eq!(edited(source, &edits), "x:   1\ny: 2\nz:   3\n");
    }

    #[test]
    fn range_format_spanning_two_declarations() {
        let source = "x:   1\ny:   2\nz: 3\n";
        // Range spans lines 0-1 (x and y declarations)
        let range = Range {
            start: Position {
                line: 0,
                character: 0,
            },
            end: Position {
                line: 1,
                character: 6,
            },
        };
        let edits = format_range(source, &range, &default_options());
        assert_eq!(edited(source, &edits), "x: 1\ny: 2\nz: 3\n");
    }

    #[test]
    fn range_format_parse_error_returns_empty() {
        let source = "x: { y: 1\n";
        let range = Range {
            start: Position {
                line: 0,
                character: 0,
            },
            end: Position {
                line: 0,
                character: 10,
            },
        };
        let edits = format_range(source, &range, &default_options());
        assert!(edits.is_empty(), "no edits when source has parse errors");
    }

    #[test]
    fn range_format_already_formatted_returns_empty() {
        let source = "x: 1\ny: 2\n";
        let range = Range {
            start: Position {
                line: 0,
                character: 0,
            },
            end: Position {
                line: 1,
                character: 4,
            },
        };
        let edits = format_range(source, &range, &default_options());
        assert!(edits.is_empty(), "no edits for already-formatted source");
    }
}
