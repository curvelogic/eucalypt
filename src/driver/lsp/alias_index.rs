//! Type-alias reference tooling for the eucalypt LSP (§A7).
//!
//! Implements go-to-definition, references, hover, and rename for
//! type-alias names, which are written inside strings.  The approach is:
//!
//! 1. **`AliasIndex`** — a per-document map from alias name to every
//!    LSP range where it is *defined*: the name itself, as the string of a
//!    `type-def:` or a key of a `types:` block.
//!
//! 2. **References** — the strings that hold a type (a `type:`, a value in
//!    a `types:` block, and any `s"…"`) are parsed with
//!    [`parse_type_with_refs`], which gives the place of each alias.
//!
//! **Limitation (documented per spec §A7.2)**: this module handles only
//! *plain, unescaped* type strings.  A `type:` value built from a string
//! pattern (e.g. `"{{Person}} | {{Json}}"`) is ignored — tooling
//! degrades gracefully to no alias navigation, with no error.

use std::collections::HashMap;

use lsp_types::{Position, PrepareRenameResponse, Range, TextEdit, Url, WorkspaceEdit};

use crate::core::typecheck::parse::parse_type_with_refs;
use crate::syntax::rowan::ast::{
    AstToken, Block, Declaration, DeclarationKind, Element, HasSoup, NormalIdentifier, Soup, Unit,
};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::Parse;
use rowan::ast::AstNode;

use super::diagnostics::LineIndex;
use super::rename::{check_new_name, RenameRefused};
use super::selection::position_to_offset;

// ── AliasIndex ───────────────────────────────────────────────────────────────

/// Per-document index mapping alias names to their definition sites.
///
/// An alias may be defined in multiple places (e.g. the same name in a
/// `types:` block and via `type-def:`) — all sites are recorded so that
/// rename can update every one.
#[derive(Debug, Default)]
pub struct AliasIndex {
    /// alias name → all definition-site ranges in this document.
    definitions: HashMap<String, Vec<Range>>,
}

impl AliasIndex {
    /// Return the definition ranges for an alias, if any.
    fn definitions(&self, alias: &str) -> &[Range] {
        self.definitions
            .get(alias)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// Return the first (primary) definition range for an alias.
    pub fn primary_definition(&self, alias: &str) -> Option<Range> {
        self.definitions(alias).first().copied()
    }

    fn add(&mut self, name: String, definition: Range) {
        self.definitions.entry(name).or_default().push(definition);
    }
}

// ── Build the alias index ────────────────────────────────────────────────────

/// Walk the parsed unit and build an alias definition index.
///
/// Collects:
/// - `type-def: "Name"` on any declaration → the text of the string is the
///   definition site of `Name`.
/// - `types: { Name: "...", ... }` inside any metadata block → each
///   `Name` key's token range is the definition site of `Name`.
pub fn build_alias_index(source: &str, root: &SyntaxNode, uri: &Url) -> AliasIndex {
    let lines = &LineIndex::new(source);
    let _ = uri; // reserved for multi-file support
    let mut index = AliasIndex::default();

    // Walk all top-level and nested declarations via the Unit node.
    if let Some(unit) = Unit::cast(root.clone()) {
        if let Some(soup) = unit.meta().and_then(|m| m.soup()) {
            collect_from_types_metadata(lines, &soup, &mut index);
        }
        for decl in unit.declarations() {
            collect_from_declaration(lines, &decl, &mut index);
        }
    }

    index
}

/// Recursively collect alias definitions from a declaration and its children.
fn collect_from_declaration(lines: &LineIndex, decl: &Declaration, index: &mut AliasIndex) {
    // ── type-def: "Name" ────────────────────────────────────────────────
    //
    // The alias's name is written in the string. The declaration that
    // carries it has a name of its own.
    if let Some((name, name_range)) = extract_meta_string_value(decl, "type-def") {
        index.add(name, lines.range(name_range));
    }

    // ── types: { Name: "...", ... } ─────────────────────────────────────
    //
    // Walk the metadata soup for a `types:` block.  Each key declared
    // inside the block is a type-alias name; its definition site is the
    // range of the key token.
    if let Some(soup) = decl.meta().and_then(|m| m.soup()) {
        collect_from_types_metadata(lines, &soup, index);
    }

    // Recurse into block bodies (namespace blocks).
    if let Some(body) = decl.body() {
        if let Some(soup) = body.soup() {
            for element in soup.elements() {
                if let crate::syntax::rowan::ast::Element::Block(block) = element {
                    for child_decl in block.declarations() {
                        collect_from_declaration(lines, &child_decl, index);
                    }
                }
            }
        }
    }
}

/// Collect the alias definitions of a `types: { … }` in the metadata `soup`.
fn collect_from_types_metadata(lines: &LineIndex, soup: &Soup, index: &mut AliasIndex) {
    let blocks = |soup: &Soup| {
        let blocks: Vec<Block> = soup
            .elements()
            .filter_map(|e| match e {
                Element::Block(block) => Some(block),
                _ => None,
            })
            .collect();
        blocks
    };
    let is_types = |decl: &Declaration| {
        matches!(
            decl.head().map(|h| h.classify_declaration()),
            Some(DeclarationKind::Property(p)) if p.text() == "types"
        )
    };
    let types = blocks(soup)
        .into_iter()
        .flat_map(|block| block.declarations().filter(is_types).collect::<Vec<_>>())
        .filter_map(|decl| decl.body()?.soup());
    for alias_block in types.flat_map(|soup| blocks(&soup)) {
        for alias in alias_block.declarations() {
            collect_from_types_block_decl(lines, &alias, index);
        }
    }
}

/// Collect an alias definition from a declaration inside a `types:` block.
///
/// `decl` has the form `Name: "type string"`.  The definition site is the
/// range of the `Name` identifier token.
fn collect_from_types_block_decl(lines: &LineIndex, decl: &Declaration, index: &mut AliasIndex) {
    let Some(head) = decl.head() else { return };
    let DeclarationKind::Property(id) = head.classify_declaration() else {
        return;
    };
    let alias_name = normal_id_name(&id);
    let def_range = lines.range(normal_id_range(&id));
    index.add(alias_name, def_range);
}

/// Get the text content of a `NormalIdentifier`.
fn normal_id_name(id: &NormalIdentifier) -> String {
    match id {
        NormalIdentifier::UnquotedIdentifier(u) => u.text().to_string(),
        NormalIdentifier::SingleQuoteIdentifier(s) => {
            let text = s.text();
            text.strip_prefix('\'')
                .and_then(|t| t.strip_suffix('\''))
                .unwrap_or(text)
                .to_string()
        }
    }
}

/// Get the text range of a `NormalIdentifier` token.
fn normal_id_range(id: &NormalIdentifier) -> rowan::TextRange {
    match id {
        NormalIdentifier::UnquotedIdentifier(u) => u.syntax().text_range(),
        NormalIdentifier::SingleQuoteIdentifier(s) => s.syntax().text_range(),
    }
}

// ── Finding aliases in type strings ──────────────────────────────────────────

/// The type alias at a cursor position.
#[derive(Debug)]
pub struct AliasAtPosition {
    /// The alias's name.
    pub alias_name: String,
    /// LSP range of the name in the source document.
    pub range: Range,
}

/// Find the type alias at `position`: a reference inside a type string, or
/// the name where the alias is defined.
///
/// Returns `None` if the cursor is not on one, or if the string has escape
/// sequences, which break the mapping from its value to its text (§A7.2).
pub fn alias_at_position(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
    alias_index: &AliasIndex,
) -> Option<AliasAtPosition> {
    let defined = alias_index
        .definitions
        .iter()
        .flat_map(|(name, ranges)| ranges.iter().map(move |r| (name, *r)))
        .find(|(_, r)| r.start <= *position && *position <= r.end);
    if let Some((name, range)) = defined {
        return Some(AliasAtPosition {
            alias_name: name.clone(),
            range,
        });
    }

    let lines = &LineIndex::new(source);
    let cursor = usize::from(position_to_offset(source, position));
    alias_references_in_type_strings(root)
        .into_iter()
        .find(|(_, (start, end))| (*start..=*end).contains(&cursor))
        .map(|(alias_name, (start, end))| AliasAtPosition {
            alias_name,
            range: byte_range_to_lsp_range(lines, start, end),
        })
}

/// Every reference to a type alias in the type strings of the document,
/// with its byte range.
fn alias_references_in_type_strings(root: &SyntaxNode) -> Vec<(String, (usize, usize))> {
    let mut references = Vec::new();
    for token in root
        .descendants_with_tokens()
        .filter_map(|e| e.into_token())
    {
        // `s"…"` is a type wherever it is written.
        let quote = match token.kind() {
            SyntaxKind::S_STRING => "s\"",
            SyntaxKind::STRING if is_type_annotation_string(token.parent()) => "\"",
            _ => continue,
        };
        let content = token
            .text()
            .strip_prefix(quote)
            .and_then(|s| s.strip_suffix('"'));
        let Some(content) = content.filter(|c| !c.contains('\\')) else {
            continue;
        };
        let Ok((_, refs)) = parse_type_with_refs(content) else {
            continue;
        };
        let start = usize::from(token.text_range().start()) + quote.len();
        references.extend(
            refs.into_iter()
                .map(|r| (r.name, (start + r.span.0, start + r.span.1))),
        );
    }
    references
}

/// Whether a string token's parent `node` is in the value of a `type:` key,
/// or of an alias in a `types:` block, in declaration metadata.
fn is_type_annotation_string(node: Option<SyntaxNode>) -> bool {
    let Some(node) = node else { return false };
    let declaration = node
        .ancestors()
        .find(|n| n.kind() == SyntaxKind::DECLARATION);
    metadata_key(Some(node)).is_some_and(|key| key == "type")
        || metadata_key(declaration.and_then(|d| d.parent())).is_some_and(|key| key == "types")
}

/// The key whose value `node` is in, in the metadata of a declaration, block
/// or unit, taking the nearest key where blocks are nested.
pub(super) fn metadata_key(node: Option<SyntaxNode>) -> Option<String> {
    let body = node?
        .ancestors()
        .find(|n| n.kind() == SyntaxKind::DECL_BODY)?;
    let declaration = body.parent().filter(is_inside_metadata)?;
    match Declaration::cast(declaration)?
        .head()?
        .classify_declaration()
    {
        DeclarationKind::Property(prop) => Some(prop.text().to_string()),
        _ => None,
    }
}

/// Check whether `node` is inside metadata, of a declaration, block or unit.
fn is_inside_metadata(
    node: &rowan::SyntaxNode<crate::syntax::rowan::kind::EucalyptLanguage>,
) -> bool {
    let mut cur = node.parent();
    while let Some(n) = cur {
        if matches!(n.kind(), SyntaxKind::DECL_META | SyntaxKind::BLOCK_META) {
            return true;
        }
        cur = n.parent();
    }
    false
}

/// Convert a byte range in the source `lines` indexes to an LSP `Range`.
fn byte_range_to_lsp_range(lines: &LineIndex, start: usize, end: usize) -> Range {
    let position = |byte: usize| {
        let (line, character) = lines.offset_to_line_col(byte as u32);
        lsp_types::Position { line, character }
    };
    Range {
        start: position(start),
        end: position(end),
    }
}

/// Extract the text content of a plain string metadata field by key.
fn extract_meta_string_value(decl: &Declaration, key: &str) -> Option<(String, rowan::TextRange)> {
    let meta = decl.meta()?;
    let soup = meta.soup()?;

    for element in soup.elements() {
        if let crate::syntax::rowan::ast::Element::Block(block) = element {
            for inner_decl in block.declarations() {
                if let Some(head) = inner_decl.head() {
                    if let DeclarationKind::Property(prop) = head.classify_declaration() {
                        if prop.text() == key {
                            if let Some(body) = inner_decl.body() {
                                if let Some(body_soup) = body.soup() {
                                    for el in body_soup.elements() {
                                        if let crate::syntax::rowan::ast::Element::Lit(lit) = el {
                                            if let Some(
                                                crate::syntax::rowan::ast::LiteralValue::Str(s),
                                            ) = lit.value()
                                            {
                                                let range = s.syntax().text_range();
                                                let quote = rowan::TextSize::of('"');
                                                let content = rowan::TextRange::new(
                                                    range.start() + quote,
                                                    range.end() - quote,
                                                );
                                                return s.value().map(|v| (v.to_string(), content));
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    None
}

// ── Go-to-definition ─────────────────────────────────────────────────────────

/// Go-to-definition for an alias reference inside a `type:` string.
///
/// Returns the LSP location of the alias definition if the cursor is on
/// an alias reference and the alias is indexed.  Returns `None` otherwise
/// (caller falls through to ordinary identifier go-to-def).
pub fn goto_definition_for_alias(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
    alias_index: &AliasIndex,
    uri: &Url,
) -> Option<lsp_types::GotoDefinitionResponse> {
    let at = alias_at_position(source, root, position, alias_index)?;
    let def_range = alias_index.primary_definition(&at.alias_name)?;
    Some(lsp_types::GotoDefinitionResponse::Scalar(
        lsp_types::Location {
            uri: uri.clone(),
            range: def_range,
        },
    ))
}

// ── Hover ─────────────────────────────────────────────────────────────────────

/// Hover for an alias reference inside a `type:` string.
///
/// Shows the alias name and its resolved type (from the checker's alias
/// map, if available).  Returns `None` when the cursor is not on an alias
/// reference inside a type string.
pub fn hover_for_alias(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
    alias_index: &AliasIndex,
    alias_types: Option<&HashMap<String, crate::core::typecheck::types::Type>>,
) -> Option<lsp_types::Hover> {
    let at = alias_at_position(source, root, position, alias_index)?;

    // Only produce hover when the alias is indexed (i.e. defined in scope).
    alias_index.primary_definition(&at.alias_name)?;

    let resolved = alias_types
        .and_then(|m| m.get(&at.alias_name))
        .map(|ty| format!("\n\nResolved: `{ty}`"))
        .unwrap_or_default();

    let content = format!("**{}** — type alias{}", at.alias_name, resolved);

    Some(lsp_types::Hover {
        contents: lsp_types::HoverContents::Markup(lsp_types::MarkupContent {
            kind: lsp_types::MarkupKind::Markdown,
            value: content,
        }),
        range: Some(at.range),
    })
}

// ── References ────────────────────────────────────────────────────────────────

/// Every reference to the type alias at the cursor, and its definitions if
/// `include_declaration`.  `None` if the cursor is not on an alias.
pub fn alias_references(
    source: &str,
    root: &SyntaxNode,
    position: &Position,
    alias_index: &AliasIndex,
    uri: &Url,
    include_declaration: bool,
) -> Option<Vec<lsp_types::Location>> {
    let at = alias_at_position(source, root, position, alias_index)?;
    let mut ranges = references_to(source, root, &at.alias_name);
    if include_declaration {
        ranges.extend(alias_index.definitions(&at.alias_name));
    }
    ranges.sort_by_key(|r| (r.start, r.end));
    let locations = ranges.into_iter().map(|range| lsp_types::Location {
        uri: uri.clone(),
        range,
    });
    Some(locations.collect())
}

/// The LSP ranges of every reference to `alias_name`.
fn references_to(source: &str, root: &SyntaxNode, alias_name: &str) -> Vec<Range> {
    let lines = &LineIndex::new(source);
    alias_references_in_type_strings(root)
        .into_iter()
        .filter(|(name, _)| name == alias_name)
        .map(|(_, (start, end))| byte_range_to_lsp_range(lines, start, end))
        .collect()
}

// ── Rename ────────────────────────────────────────────────────────────────────

/// Rename a type alias across the document.
///
/// Edits the name where the alias is defined (the text of its `type-def:`
/// string, or its key in a `types:` block) and every reference to it in
/// a type string.  `Ok(None)` means that the position is not on an alias.
///
/// The rename is refused if it would be incomplete or ambiguous: if the
/// alias is defined twice or in another file, if it is named in a kind of
/// string that is not edited (§A7.2), or if the new name is taken or is
/// not a name for a type.
pub fn rename_alias(
    source: &str,
    parse: &Parse<Unit>,
    position: &Position,
    new_name: &str,
    alias_index: &AliasIndex,
    uri: &Url,
) -> Result<Option<WorkspaceEdit>, RenameRefused> {
    let root = &parse.syntax_node();
    let Some(at) = alias_at_position(source, root, position, alias_index) else {
        return Ok(None);
    };
    let ranges = alias_ranges(source, parse, &at.alias_name, alias_index)?;

    let new_name = new_name.trim();
    let is_type_name = matches!(
        parse_type_with_refs(new_name),
        Ok((_, refs)) if refs.len() == 1 && refs[0].span == (0, new_name.len())
    );
    if !is_type_name || check_new_name(new_name, false).is_err() {
        return Err(RenameRefused(format!(
            "`{new_name}` is not a valid name for a type"
        )));
    }
    if new_name != at.alias_name
        && (!type_strings_naming(root, new_name).is_empty()
            || !alias_index.definitions(new_name).is_empty())
    {
        return Err(RenameRefused(format!(
            "`{new_name}` is already used in this file"
        )));
    }

    let edits: Vec<TextEdit> = ranges
        .into_iter()
        .map(|range| TextEdit {
            range,
            new_text: new_name.to_string(),
        })
        .collect();
    Ok(Some(WorkspaceEdit {
        changes: Some(HashMap::from([(uri.clone(), edits)])),
        ..WorkspaceEdit::default()
    }))
}

/// Prepare to rename the type alias at `position`: its range and name, or
/// why [`rename_alias`] would refuse. `Ok(None)` means that the position is
/// not on an alias.
pub fn prepare_rename_alias(
    source: &str,
    parse: &Parse<Unit>,
    position: &Position,
    alias_index: &AliasIndex,
) -> Result<Option<PrepareRenameResponse>, RenameRefused> {
    let root = &parse.syntax_node();
    let Some(at) = alias_at_position(source, root, position, alias_index) else {
        return Ok(None);
    };
    alias_ranges(source, parse, &at.alias_name, alias_index)?;
    Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
        range: at.range,
        placeholder: at.alias_name,
    }))
}

/// Where the name of an alias is written: its definition, then every
/// reference. An error if there may be others, which a rename would miss.
fn alias_ranges(
    source: &str,
    parse: &Parse<Unit>,
    alias_name: &str,
    alias_index: &AliasIndex,
) -> Result<Vec<Range>, RenameRefused> {
    let root = &parse.syntax_node();
    let refuse = |reason: String| Err(RenameRefused(reason));
    if !parse.errors().is_empty() {
        return refuse("this file has syntax errors: correct them before renaming".to_string());
    }
    let definition = match alias_index.definitions(alias_name) {
        [definition] => definition,
        [] => {
            return refuse(format!(
                "`{alias_name}` is not defined in this file by a string or in `types:`, \
                 so it cannot be renamed here"
            ))
        }
        _ => {
            return refuse(format!(
                "`{alias_name}` is defined more than once in this file, \
                 so renaming it could change a different `{alias_name}`"
            ))
        }
    };
    let mut ranges = vec![*definition];
    ranges.extend(references_to(source, root, alias_name));
    let lines = LineIndex::new(source);
    let edited = |token: &SyntaxToken| {
        let range = lines.range(token.text_range());
        ranges
            .iter()
            .any(|r| range.start <= r.start && r.end <= range.end)
    };
    if let Some(missed) = type_strings_naming(root, alias_name)
        .iter()
        .find(|t| !edited(t))
    {
        return refuse(format!(
            "`{alias_name}` is also used in {}, which a rename cannot change",
            missed.text()
        ));
    }
    Ok(ranges)
}

/// The strings that name `alias` in what may be a type: any `s"…"`, and
/// any other string in metadata that is not documentation or an import.
fn type_strings_naming(root: &SyntaxNode, alias: &str) -> Vec<SyntaxToken> {
    root.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| may_be_type(t) && type_words(t.text()).any(|(word, _)| word == alias))
        .collect()
}

/// Whether a string in the file may name the type `name`.
pub(super) fn is_type_in_strings(root: &SyntaxNode, name: &str) -> bool {
    !type_strings_naming(root, name).is_empty()
}

/// Whether the name of `declaration` is that of a type as well:
/// `:type-def` and `:result-def`, or `true` as the value of either key, give
/// a type the name of the declaration.
pub(super) fn defines_type_by_name(declaration: &Declaration) -> bool {
    let Some(meta) = declaration.meta() else {
        return false;
    };
    let mut tokens = meta
        .syntax()
        .descendants_with_tokens()
        .filter_map(|e| e.into_token());
    tokens.any(|t| match t.kind() {
        SyntaxKind::SYMBOL => matches!(t.text(), ":type-def" | ":result-def"),
        SyntaxKind::UNQUOTED_IDENTIFIER => {
            t.text() == "true"
                && metadata_key(t.parent()).is_some_and(|k| k == "type-def" || k == "result-def")
        }
        _ => false,
    })
}

/// Whether `token` is a string that may be a type: any `s"…"`, and any
/// other string in metadata that is not documentation or an import.
pub(super) fn may_be_type(token: &SyntaxToken) -> bool {
    match token.kind() {
        SyntaxKind::S_STRING => true,
        SyntaxKind::STRING
        | SyntaxKind::C_STRING
        | SyntaxKind::RAW_STRING
        | SyntaxKind::T_STRING
        | SyntaxKind::STRING_LITERAL_CONTENT => metadata_key(token.parent())
            .is_some_and(|key| !matches!(key.as_str(), "doc" | "import")),
        _ => false,
    }
}

/// The names in the text of a type, each with the text after it. A name can
/// have hyphens in it (`Geo-Point`), but `Point->number` names `Point`.
pub(super) fn type_words(text: &str) -> impl Iterator<Item = (&str, &str)> {
    let mut rest = text;
    std::iter::from_fn(move || {
        let is_in_word = |c: char| c.is_alphanumeric() || c == '_' || c == '-';
        rest = rest.trim_start_matches(|c| !is_in_word(c) || c == '-');
        let end = rest
            .char_indices()
            .find(|(i, c)| !is_in_word(*c) || rest[*i..].starts_with("->"))
            .map_or(rest.len(), |(i, _)| i);
        let (word, after) = rest.split_at(end);
        rest = after;
        (!word.is_empty()).then_some((word, after))
    })
}

// ── Tests ────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;
    use lsp_types::{GotoDefinitionResponse, Location, Url};

    fn test_uri() -> Url {
        Url::parse("file:///test/file.eu").unwrap()
    }

    // ── parse_type_with_refs tests (§A7.1) ──────────────────────────────

    #[test]
    fn parse_type_with_refs_finds_alias_spans() {
        let (_, refs) = parse_type_with_refs("Person -> Json").unwrap();
        assert_eq!(refs.len(), 2);
        assert_eq!(refs[0].name, "Person");
        assert_eq!(refs[0].span, (0, 6));
        assert_eq!(refs[1].name, "Json");
        assert_eq!(refs[1].span, (10, 14));
    }

    #[test]
    fn parse_refs_with_inferred_return() {
        // eu-7c6er: a `result-def` annotation may end in `→ _`.
        let (_, refs) = parse_type_with_refs("Person → _").unwrap();
        assert_eq!(refs.len(), 1);
        assert_eq!(refs[0].name, "Person");
    }

    #[test]
    fn parse_type_with_refs_ignores_lowercase_vars() {
        let (_, refs) = parse_type_with_refs("a -> b -> string").unwrap();
        assert!(refs.is_empty(), "lowercase vars should not be recorded");
    }

    #[test]
    fn parse_type_with_refs_union_with_alias() {
        let (_, refs) = parse_type_with_refs("number | Person | string").unwrap();
        assert_eq!(refs.len(), 1);
        assert_eq!(refs[0].name, "Person");
        // "number | " = 9 chars; "Person" starts at 9
        assert_eq!(refs[0].span.0, 9);
        assert_eq!(refs[0].span.1, 15);
    }

    #[test]
    fn parse_type_with_refs_error_still_errors() {
        let result = parse_type_with_refs("number |");
        assert!(result.is_err(), "trailing pipe should still be an error");
    }

    // ── AliasIndex build tests ───────────────────────────────────────────

    #[test]
    fn build_alias_index_from_type_def() {
        let source = "` { type-def: \"Point\" }\npoint: { x: 1, y: 2 }\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();
        let uri = test_uri();
        let index = build_alias_index(source, &root, &uri);
        assert!(
            index.primary_definition("Point").is_some(),
            "Point should be indexed from type-def:"
        );
    }

    #[test]
    fn build_alias_index_from_types_block() {
        let source = "` { types: { Person: \"{ name: string }\" } }\npeople: []\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();
        let uri = test_uri();
        let index = build_alias_index(source, &root, &uri);
        assert!(
            index.primary_definition("Person").is_some(),
            "Person should be indexed from types: block"
        );
    }

    // ── Go-to-definition tests ───────────────────────────────────────────

    #[test]
    fn goto_definition_from_alias_reference() {
        // Alias defined via type-def:, referenced in a type: annotation.
        let source = concat!(
            "` { type-def: \"Point\" }\n",
            "point: { x: 1, y: 2 }\n",
            "` { type: \"Point -> number\" }\n",
            "get-x(p): p.x\n",
        );
        let parse = parse_unit(source);
        let root = parse.syntax_node();
        let uri = test_uri();
        let index = build_alias_index(source, &root, &uri);

        // Cursor on "Point" inside the `type:` string on line 2.
        // "` { type: \"" = 11 chars, then "Point" starts at col 11.
        let position = Position {
            line: 2,
            character: 11,
        };

        let result = goto_definition_for_alias(source, &root, &position, &index, &uri);
        assert_eq!(
            result,
            Some(GotoDefinitionResponse::Scalar(Location {
                uri: test_uri(),
                range: Range::new(Position::new(0, 15), Position::new(0, 20)),
            }))
        );
    }

    // ── Rename tests ─────────────────────────────────────────────────────

    /// Rename the alias at the first `at` in `source` and return the edits
    /// as (line, first column, new text), in document order.
    fn alias_edits(source: &str, at: &str, new: &str) -> Result<Vec<(u32, u32, String)>, String> {
        let parse = parse_unit(source);
        let index = build_alias_index(source, &parse.syntax_node(), &test_uri());
        let offset = source.find(at).expect("the text to rename at");
        let (line, character) = LineIndex::new(source).offset_to_line_col(offset as u32);
        let position = Position { line, character };
        let edit = rename_alias(source, &parse, &position, new, &index, &test_uri())
            .map_err(|RenameRefused(reason)| reason)?
            .expect("an alias at the position");
        let mut edits: Vec<_> = edit.changes.unwrap()[&test_uri()]
            .iter()
            .map(|e| {
                assert_eq!(e.range.start.line, e.range.end.line);
                (
                    e.range.start.line,
                    e.range.start.character,
                    e.new_text.clone(),
                )
            })
            .collect();
        edits.sort();
        Ok(edits)
    }

    fn edit(line: u32, character: u32) -> (u32, u32, String) {
        (line, character, "Coord".to_string())
    }

    #[test]
    fn rename_alias_updates_definition_and_references() {
        // The `type-def:` string is edited, and the declaration that
        // carries it, a name of its own, is not.
        let source = concat!(
            "` { type-def: \"Point\" }\n",
            "point: { x: 1, y: 2 }\n",
            "` { type: \"Point -> [Point]\" }\n",
            "f(p): [p]\n",
        );
        assert_eq!(
            alias_edits(source, "Point ->", "Coord"),
            Ok(vec![edit(0, 15), edit(2, 11), edit(2, 21)])
        );

        // A key in a `types:` block.
        let source = concat!(
            "` { types: { Point: \"number\" } }\n",
            "a: 1\n",
            "` { type: \"Point\" }\n",
            "b: 2\n",
        );
        assert_eq!(
            alias_edits(source, "Point\" }", "Coord"),
            Ok(vec![edit(0, 13), edit(2, 11)])
        );
    }

    #[test]
    fn rename_alias_refuses_an_incomplete_or_ambiguous_rename() {
        const TYPE_DEF: &str = "` { type-def: \"Point\" }\npoint: 1\n";
        const USE: &str = "` { type: \"Point -> any\" }\nf(p): p\n";
        let refusal = |parts: &[&str], new: &str| {
            alias_edits(&parts.concat(), "Point -> any", new).expect_err("the rename is refused")
        };

        for new in ["has space", "", "lower", "[A]", "A | B", "A.B"] {
            let reason = refusal(&[TYPE_DEF, USE], new);
            assert!(
                reason.contains("is not a valid name for a type"),
                "{new}: {reason}"
            );
        }
        let reason = refusal(&[USE], "Coord");
        assert!(reason.contains("not defined in this file"), "{reason}");
        let reason = refusal(&[TYPE_DEF, TYPE_DEF, USE], "Coord");
        assert!(reason.contains("more than once"), "{reason}");
        for other in [
            "` { type-def: \"Coord\" }\nc: 1\n",
            "` { type: \"[Coord]\" }\nc: 1\n",
            "` { types: { Coord: \"number\" } }\nc: 1\n",
        ] {
            let reason = refusal(&[TYPE_DEF, USE, other], "Coord");
            assert!(reason.contains("already used"), "{reason}");
        }
        let reason = refusal(
            &[TYPE_DEF, USE, "` { type: \"{{x: Point}}\" }\nc: 1\n"],
            "Coord",
        );
        assert!(reason.contains("is also used in"), "{reason}");
        // Any `s"…"` is a type, and so is a value in a `types:` block.
        for (edited, column) in [
            ("` { type: s\"[Point]\" }\nc: 1\n", 13),
            ("` { types: { Points: \"[Point]\" } }\nc: 1\n", 23),
            ("c: match?(s\"Point\")\n", 12),
        ] {
            assert_eq!(
                alias_edits(&[TYPE_DEF, USE, edited].concat(), "Point -> any", "Coord"),
                Ok(vec![edit(0, 15), edit(2, 11), edit(4, column)])
            );
        }

        // Documentation, or the path of an import, can mention the alias.
        for other in ["{ doc: \"A Point\" }", "{ import: \"Point.eu\" }"] {
            let source = format!("{TYPE_DEF}{USE}` {other}\nc: 1\n");
            assert!(alias_edits(&source, "Point -> any", "Coord").is_ok());
        }
    }

    #[test]
    fn rename_alias_reads_the_metadata_of_the_unit() {
        const USE: &str = "` { type: \"Point -> any\" }\nf(p): p\n";
        let source = format!("{{ types: {{ Point: \"number\" }} }}\n{USE}");
        assert_eq!(
            alias_edits(&source, "Point -> any", "Coord"),
            Ok(vec![edit(0, 11), edit(1, 11)])
        );
        let source = format!(
            "{{ types: {{ Points: \"[Point]\" }} }}\n` {{ type-def: \"Point\" }}\npoint: 1\n{USE}"
        );
        assert_eq!(
            alias_edits(&source, "Point -> any", "Coord"),
            Ok(vec![edit(0, 21), edit(1, 15), edit(3, 11)])
        );
    }

    #[test]
    fn rename_alias_takes_a_hyphen_as_part_of_a_name() {
        let source = concat!(
            "` { type-def: \"Geo-Point\" }\ng: 1\n",
            "` { type-def: \"Point\" }\np: 1\n",
            "` { type: \"Geo-Point -> Point\" }\nf(x): x\n",
            "c: match?(s\"[Geo-Point]\")\n",
        );
        assert_eq!(
            alias_edits(source, "Geo-Point ->", "Coord"),
            Ok(vec![edit(0, 15), edit(4, 11), edit(6, 13)])
        );
        assert_eq!(
            alias_edits(source, "Point\" }\nf", "Coord"),
            Ok(vec![edit(2, 15), edit(4, 24)])
        );
        let words = |text| type_words(text).map(|(word, _)| word).collect::<Vec<_>>();
        assert_eq!(
            words("Point->number|a-b→-c"),
            ["Point", "number", "a-b", "c"]
        );
        assert_eq!(words("->"), [""; 0]);
    }

    #[test]
    fn prepare_rename_alias_answers_as_rename_does() {
        let prepare = |source: &str| {
            let parse = parse_unit(source);
            let index = build_alias_index(source, &parse.syntax_node(), &test_uri());
            prepare_rename_alias(source, &parse, &Position::new(0, 13), &index)
        };
        let used = "` { type: \"[Point]\" } a: 1\n";
        assert_eq!(
            prepare(&format!("{used}` {{ type-def: \"Point\" }} b: 1\n")),
            Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: Range::new(Position::new(0, 12), Position::new(0, 17)),
                placeholder: "Point".to_string(),
            }))
        );
        let refusal = prepare(used).unwrap_err().0;
        assert!(refusal.contains("not defined in this file"), "{refusal}");
        assert_eq!(prepare("point: 1 + 2 + 3 + 4\n"), Ok(None));
    }

    // ── Graceful degradation tests ───────────────────────────────────────

    #[test]
    fn escaped_type_string_degrades_gracefully() {
        // A type string with escape sequences should not crash.
        let source = "` { type: \"number | \\\"literal\\\"\" }\nx: 42\n";
        let parse = parse_unit(source);
        let root = parse.syntax_node();
        // Cursor inside the escaped string.
        let position = Position {
            line: 0,
            character: 13,
        };
        let index = build_alias_index(source, &root, &test_uri());
        // Should return None gracefully, not panic.
        let result = alias_at_position(source, &root, &position, &index);
        assert!(
            result.is_none(),
            "escaped type strings should degrade gracefully"
        );
    }

    #[test]
    fn byte_range_to_lsp_range_utf16_column() {
        // U+2192 (→) is 3 UTF-8 bytes but 1 UTF-16 code unit.
        // In "number → MyType", MyType starts at byte 11 (6 + 1 + 3 + 1)
        // but at UTF-16 column 9 (6 + 1 + 1 + 1).
        let source = "number \u{2192} MyType";
        let start = source.find("MyType").unwrap();
        let end = start + "MyType".len();
        let range = byte_range_to_lsp_range(&LineIndex::new(source), start, end);
        assert_eq!(range.start.line, 0);
        assert_eq!(
            range.start.character, 9,
            "column must be counted in UTF-16 units, not UTF-8 bytes"
        );
        assert_eq!(range.end.character, 15);
    }
}
