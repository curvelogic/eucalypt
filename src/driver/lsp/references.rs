//! Find references for the eucalypt LSP.
//!
//! Finds every name in the document that refers to the same thing as the
//! one at the cursor.

use crate::syntax::rowan::kind::SyntaxNode;
use lsp_types::{Location, Position, Url};

use super::diagnostics::LineIndex;
use super::resolve::{Resolver, Target};
use super::scope;
use super::selection::position_to_tree_offset;

/// Find all references to the symbol at the given cursor position.
///
/// Returns the places in the document that refer to what the name at the
/// position does, in order, or `None` if that is not known.  If
/// `include_declaration` is true, they include the place that defines it.
pub fn find_references(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
    uri: &Url,
    resolver: &Resolver,
    include_declaration: bool,
) -> Option<Vec<Location>> {
    let offset = position_to_tree_offset(source, root, position);
    let (name, _, resolution) = resolver.at(offset)?;
    let target = Some(resolution.target?);

    let mut ranges: Vec<rowan::TextRange> = resolver
        .all_named(&name)
        .into_iter()
        .filter(|(_, resolution)| resolution.target == target)
        .filter(|(token, _)| include_declaration || scope::binder(token).is_none())
        .map(|(token, _)| token.text_range())
        .collect();
    // The name of an import is in a string, so it is not among the tokens.
    if let Some(Target::Here(range)) = target {
        if include_declaration && !ranges.contains(&range) {
            ranges.insert(0, range);
        }
    }

    let lines = LineIndex::new(source);
    let locations: Vec<Location> = ranges
        .into_iter()
        .map(|range| Location {
            uri: uri.clone(),
            range: lines.range(range),
        })
        .collect();
    (!locations.is_empty()).then_some(locations)
}
