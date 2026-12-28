//! Compute selection ranges from the Rowan syntax tree.
//!
//! Selection ranges implement smart expand/contract selection using
//! Rowan's parent chain. Each syntax node maps to a selection range,
//! with its parent as the next expansion level.

use crate::syntax::rowan::kind::SyntaxNode;
use lsp_types::{Position, SelectionRange};
use rowan::TextSize;

use super::diagnostics::LineIndex;

/// Compute selection ranges for the given cursor positions.
///
/// For each position, walks from the deepest syntax node containing
/// that position up to the root, building a chain of selection ranges.
pub fn selection_ranges(
    source: &str,
    root: &SyntaxNode,
    positions: &[Position],
) -> Vec<SelectionRange> {
    let lines = &LineIndex::new(source);
    positions
        .iter()
        .map(|pos| selection_range_at(lines, root, pos))
        .collect()
}

/// Build the selection range chain for a single cursor position.
fn selection_range_at(lines: &LineIndex, root: &SyntaxNode, position: &Position) -> SelectionRange {
    let offset = position_to_tree_offset(lines.source, root, position);

    // Find the deepest node containing this offset
    let mut node = root.clone();
    loop {
        let child = node
            .children()
            .find(|child| child.text_range().contains_inclusive(offset));
        match child {
            Some(c) => node = c,
            None => break,
        }
    }

    // Build the selection range chain from deepest to root
    build_selection_chain(lines, &node)
}

/// Build a chain of selection ranges from a node up to the root.
fn build_selection_chain(lines: &LineIndex, node: &SyntaxNode) -> SelectionRange {
    let range = lines.range(node.text_range());

    let parent = node
        .parent()
        .map(|p| Box::new(build_selection_chain(lines, &p)));

    SelectionRange { range, parent }
}

/// Convert an LSP position (line, UTF-16 character) to a byte offset.
///
/// The LSP protocol specifies `Position.character` in UTF-16 code
/// units. This function walks the source counting UTF-16 units to
/// find the correct byte offset.
pub(super) fn position_to_offset(source: &str, position: &Position) -> TextSize {
    let line_index = LineIndex::new(source);
    line_index.utf16_position_to_byte_offset(position)
}

/// Convert an LSP position to a byte offset that is safe to use with the
/// syntax tree `root` (e.g. in `token_at_offset`).
///
/// The offset is clamped to the tree's text range. The parser is meant to
/// be lossless, so the tree normally spans the whole document, but rowan
/// panics ("Bad offset") on an offset outside the tree, and an LSP request
/// must never crash the server — a tree that is shorter than the document
/// (a parser bug, or a tree that is stale relative to the text) degrades
/// to a lookup at the tree's end instead.
pub(super) fn position_to_tree_offset(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
) -> TextSize {
    let range = root.text_range();
    position_to_offset(source, position).clamp(range.start(), range.end())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    #[test]
    fn selection_at_identifier() {
        let source = "x: 1\ny: 2\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();

        let pos = Position {
            line: 0,
            character: 0,
        };
        let ranges = selection_ranges(source, &root, &[pos]);
        assert_eq!(ranges.len(), 1);

        // The innermost range should be small (just the identifier or name node)
        let inner = &ranges[0];
        assert_eq!(inner.range.start.line, 0);
        // There should be a parent chain up to the root
        assert!(inner.parent.is_some());
    }

    #[test]
    fn selection_chain_grows_to_root() {
        let source = "x: { y: 1 }\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();

        // Position inside the inner block value
        let pos = Position {
            line: 0,
            character: 8,
        };
        let ranges = selection_ranges(source, &root, &[pos]);
        assert_eq!(ranges.len(), 1);

        // Count the chain depth
        let mut depth = 0;
        let mut current = Some(&ranges[0]);
        while let Some(r) = current {
            depth += 1;
            current = r.parent.as_deref();
        }
        // Should have several levels: token -> name/literal -> soup -> body -> decl -> block -> ... -> unit
        assert!(depth >= 3, "expected chain depth >= 3, got {depth}");
    }

    #[test]
    fn multiple_positions() {
        let source = "x: 1\ny: 2\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();

        let positions = vec![
            Position {
                line: 0,
                character: 0,
            },
            Position {
                line: 1,
                character: 0,
            },
        ];
        let ranges = selection_ranges(source, &root, &positions);
        assert_eq!(ranges.len(), 2);
    }

    #[test]
    fn position_to_offset_basic() {
        let source = "abc\ndef\nghi";
        assert_eq!(
            position_to_offset(
                source,
                &Position {
                    line: 0,
                    character: 0
                }
            ),
            TextSize::from(0)
        );
        assert_eq!(
            position_to_offset(
                source,
                &Position {
                    line: 1,
                    character: 0
                }
            ),
            TextSize::from(4)
        );
        assert_eq!(
            position_to_offset(
                source,
                &Position {
                    line: 2,
                    character: 2
                }
            ),
            TextSize::from(10)
        );
    }

    #[test]
    fn position_to_offset_with_greek_letters() {
        // "α: x" — α is 2 bytes UTF-8, 1 UTF-16 code unit
        // UTF-16 column 3 should map to byte offset 4 ('x')
        let source = "α: x";
        let offset = position_to_offset(
            source,
            &Position {
                line: 0,
                character: 3,
            },
        );
        assert_eq!(offset, TextSize::from(4));
    }

    /// Every LSP handler that maps a document position into the tree must
    /// cope with a tree shorter than the document (eu-oaz72.3): rowan
    /// panics with "Bad offset" on an offset beyond the tree's range.
    #[test]
    fn handlers_survive_tree_shorter_than_document() {
        use crate::driver::lsp::symbol_table::{SymbolSource, SymbolTable};

        let source = "x: 1\ny: x\nzzz: y\n";
        // Parse only a prefix, so the tree is shorter than `source`.
        let parse = parse_unit("x: 1\ny: x");
        let root = parse.syntax_node();
        assert!(usize::from(root.text_range().end()) < source.len());

        let uri = lsp_types::Url::parse("file:///test/file.eu").unwrap();
        let mut table = SymbolTable::new();
        table.add_from_unit(&parse.tree(), source, &uri, SymbolSource::Local);

        let resolver = super::super::resolve::Resolver::new(&root, &[], &table);
        let document = super::super::rename::Document {
            source,
            parse: &parse,
            imports: &[],
            prelude: &table,
        };

        for line in 0..4 {
            for character in 0..8 {
                let pos = Position { line, character };
                let _ = super::super::hover::hover(source, &root, &pos, &table, None);
                let _ = super::super::navigation::goto_definition(
                    source, &root, &pos, &uri, &table, &resolver,
                );
                let _ = super::super::completion::completions(source, &root, &pos, &table, None);
                let _ = super::super::highlight::document_highlights(source, &root, &pos);
                let _ = super::super::references::find_references(
                    source, &root, &pos, &uri, &resolver, true,
                );
                let _ = super::super::rename::prepare_rename(&document, &pos);
                let _ = super::super::rename::rename(&document, &pos, "w", &uri);
                let _ = selection_ranges(source, &root, &[pos]);
            }
        }
    }

    /// The eu-oaz72.3 repro, end to end: hover at line 2, character 1.
    #[test]
    fn hover_on_interpolation_whitespace_repro() {
        use crate::driver::lsp::symbol_table::{SymbolSource, SymbolTable};

        let source = "(M.\"\n⌈{}⌉: { :monad bind: b }\n`\n\"N\"\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();
        let uri = lsp_types::Url::parse("file:///test/file.eu").unwrap();
        let mut table = SymbolTable::new();
        table.add_from_unit(&parse.tree(), source, &uri, SymbolSource::Local);
        let pos = Position {
            line: 2,
            character: 1,
        };
        let _ = super::super::hover::hover(source, &root, &pos, &table, None);
        assert_eq!(usize::from(root.text_range().end()), source.len());
    }
}
