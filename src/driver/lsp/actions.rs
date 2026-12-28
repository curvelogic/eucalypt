//! LSP code action provider.
//!
//! Provides quick-fix code actions for common issues:
//! - Suggest qualified prelude names for unresolved identifiers
//!   (e.g. `split` -> `str.split`)
//! - Replace deprecated names with their `replaced-by:` successor
//!
//! Provides structural editing code actions:
//! - Wrap as namespace (one declaration's value, or several declarations)
//! - Promote metadata (shorthand → block form)
//! - Add metadata field
//! - Demote metadata (single-field block → shorthand)
//! - Let-block toggle
//!
//! A structural action keeps what the program evaluates to, apart from the
//! change it names. It is not offered where that cannot be told.

use std::collections::{HashMap, HashSet};

use lsp_types::{CodeAction, CodeActionKind, Range, TextEdit, Url, WorkspaceEdit};
use rowan::ast::AstNode;
use rowan::TextRange;

use crate::common::sourcemap::SourceMap;
use crate::core::anaphora::BLOCK_ANAPHORA;
use crate::core::typecheck::error::TypeWarning;
use crate::syntax::rowan::ast::{
    Block, Declaration, DeclarationKind, DeclarationMetadata, Element, HasSoup, Unit,
};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};

use super::diagnostics::{debug_assert_lossless, LineIndex};
use super::metadata;
use super::rename;
use super::resolve::{Resolver, Target};
use super::scope;
use super::symbol_table::SymbolTable;

/// Compute code actions for the given range of a document.
pub fn code_actions(
    root: &SyntaxNode,
    range: &Range,
    lines: &LineIndex,
    uri: &Url,
    table: &SymbolTable,
    resolver: &Resolver,
    checked: Option<(&[TypeWarning], &SourceMap)>,
) -> Vec<CodeAction> {
    debug_assert_lossless(lines.source, root);
    let actions = &mut Actions {
        lines,
        uri,
        offered: Vec::new(),
    };

    if let Some((warnings, source_map)) = checked {
        collect_deprecation_fix_actions(actions, range, warnings, source_map);
    }
    for token in scope::all_names(root) {
        if actions.overlaps(token.text_range(), range) {
            collect_qualify_name_actions(actions, &token, table, resolver);
        }
    }
    for node in root.descendants() {
        if !actions.overlaps(node.text_range(), range) || is_in_metadata_or_head(&node) {
            continue;
        }
        if let Some(decl) = Declaration::cast(node.clone()) {
            collect_promote_metadata_actions(actions, &decl);
            collect_demote_metadata_actions(actions, &decl);
            collect_add_metadata_actions(actions, &decl);
        }
        if let Some(block) = Block::cast(node) {
            collect_let_block_toggle_actions(actions, &block, resolver);
        }
    }
    collect_wrap_actions(actions, root, range, resolver);

    std::mem::take(&mut actions.offered)
}

/// The actions found so far for one document.
struct Actions<'a> {
    lines: &'a LineIndex<'a>,
    uri: &'a Url,
    offered: Vec<CodeAction>,
}

/// A range to replace, and what with.
type Edit = (TextRange, String);

/// Text to put in before `offset`.
fn insertion(offset: rowan::TextSize, text: impl Into<String>) -> Edit {
    (TextRange::empty(offset), text.into())
}

impl Actions<'_> {
    /// Whether `node` and the range of the request have a line in common.
    fn overlaps(&self, node: TextRange, requested: &Range) -> bool {
        ranges_overlap(&self.lines.range(node), requested)
    }

    /// Offer a fix for a problem.
    fn fix(&mut self, title: String, edits: Vec<Edit>, is_preferred: bool) {
        self.offer(title, CodeActionKind::QUICKFIX, edits, Some(is_preferred));
    }

    /// Offer to write something in another way.
    fn rewrite(&mut self, title: impl Into<String>, edits: Vec<Edit>) {
        self.offer(title.into(), CodeActionKind::REFACTOR_REWRITE, edits, None);
    }

    fn offer(
        &mut self,
        title: String,
        kind: CodeActionKind,
        edits: Vec<Edit>,
        is_preferred: Option<bool>,
    ) {
        let edits = edits
            .into_iter()
            .map(|(range, new_text)| TextEdit {
                range: self.lines.range(range),
                new_text,
            })
            .collect();
        self.offered.push(CodeAction {
            title,
            kind: Some(kind),
            edit: Some(WorkspaceEdit {
                changes: Some(HashMap::from([(self.uri.clone(), edits)])),
                ..WorkspaceEdit::default()
            }),
            is_preferred,
            ..CodeAction::default()
        });
    }
}

// ── Wrap as namespace ──────────────────────────────────────────────────────────

/// Offer to wrap in a namespace, depending on the selection:
/// - one declaration `x: 1`: its value, as `x: { value: 1 }`, with
///   `x.value` for `x` elsewhere;
/// - several: all of them, as `my-ns: { … }`, with `my-ns.x` for `x`
///   elsewhere.
fn collect_wrap_actions(
    actions: &mut Actions,
    root: &SyntaxNode,
    range: &Range,
    resolver: &Resolver,
) {
    let Some(unit) = Unit::cast(root.clone()) else {
        return;
    };
    let declarations: Vec<Declaration> = unit.declarations().collect();
    let selected: Vec<Declaration> = declarations
        .iter()
        .filter(|decl| actions.overlaps(decl.syntax().text_range(), range))
        .cloned()
        .collect();
    match selected.as_slice() {
        [] => {}
        [decl] => wrap_value(actions, root, decl, resolver),
        _ => wrap_declarations(actions, root, &declarations, &selected, resolver),
    }
}

fn wrap_value(actions: &mut Actions, root: &SyntaxNode, decl: &Declaration, resolver: &Resolver) {
    let Some(name) = property_name(decl) else {
        return;
    };
    let Some(value) = decl
        .body()
        .and_then(|body| written(actions.lines, body.syntax().text_range()))
    else {
        return;
    };
    // A `type:` is that of the value as it is.
    if metadata::string(decl, "type").is_some() {
        return;
    }
    let Some(uses) = uses_of(root, &name, resolver) else {
        return;
    };
    let field = unused_name(root, "value");
    let indent = leading_indent(actions.lines.source, name.text_range().start().into());
    let mut edits = vec![insertion(value.start(), format!("{{\n{indent}  {field}: "))];
    edits.extend(
        uses.iter()
            .map(|used| insertion(used.end(), format!(".{field}"))),
    );
    edits.push(insertion(value.end(), format!("\n{indent}}}")));
    actions.rewrite("Wrap as namespace", edits);
}

fn wrap_declarations(
    actions: &mut Actions,
    root: &SyntaxNode,
    declarations: &[Declaration],
    selected: &[Declaration],
    resolver: &Resolver,
) {
    let (first, last) = (&selected[0], &selected[selected.len() - 1]);
    let whole = first
        .syntax()
        .text_range()
        .cover(last.syntax().text_range());
    let Some(whole) = written(actions.lines, whole) else {
        return;
    };

    // Moving one of two declarations of a name would uncover the other.
    let is_declared_once = |name: &SyntaxToken| {
        declarations
            .iter()
            .filter_map(|d| scope::declared_name(&d.head()?))
            .filter(|other| scope::name_text(other) == scope::name_text(name))
            .count()
            == 1
    };
    let namespace = unused_name(root, "my-ns");
    let mut edits = vec![insertion(whole.start(), format!("{namespace}: {{\n  "))];
    for decl in selected {
        // An operator could not be used outside the namespace.
        let is_named = decl.head().is_some_and(|h| {
            matches!(
                h.classify_declaration(),
                DeclarationKind::Property(_) | DeclarationKind::Function(..)
            )
        });
        let name = decl.head().and_then(|h| scope::declared_name(&h));
        let Some(name) = name.filter(|n| is_named && is_declared_once(n)) else {
            return;
        };
        let Some(uses) = uses_of(root, &name, resolver) else {
            return;
        };
        let outside = uses.iter().filter(|used| !whole.contains_range(**used));
        edits.extend(outside.map(|used| insertion(used.start(), format!("{namespace}."))));
    }

    // Indent every line that does not start inside a string.
    let source = actions.lines.source;
    for (at, _) in source.match_indices('\n') {
        let start = rowan::TextSize::from(at as u32 + 1);
        let is_blank = source[at + 1..].starts_with(['\n', '\r']);
        if start <= whole.start() || start >= whole.end() || is_blank {
            continue;
        }
        let in_string = root.token_at_offset(start).left_biased().is_some_and(|t| {
            t.text_range().end() > start && !matches!(t.kind(), SyntaxKind::WHITESPACE)
        });
        if !in_string {
            edits.push(insertion(start, "  "));
        }
    }
    edits.push(insertion(whole.end(), "\n}"));
    actions.rewrite("Wrap selection into namespace", edits);
}

/// The name of a declaration of a plain property.
fn property_name(decl: &Declaration) -> Option<SyntaxToken> {
    let head = decl.head()?;
    matches!(head.classify_declaration(), DeclarationKind::Property(_))
        .then(|| scope::declared_name(&head))
        .flatten()
}

/// The uses of the declaration of `name`: `None` if some cannot be told
/// from other names, or cannot be written with a dot.
fn uses_of(root: &SyntaxNode, name: &SyntaxToken, resolver: &Resolver) -> Option<Vec<TextRange>> {
    if rename::is_named_in_metadata(root, scope::name_text(name)?) {
        return None;
    }
    let declared = Some(Target::Here(name.text_range()));
    let mut uses = Vec::new();
    for (token, found) in resolver.all_named(scope::name_text(name)?) {
        if found.target != declared || token == *name {
            continue;
        }
        if !found.certain || scope::binder(&token).is_some() || is_part_of_monad(&token) {
            return None;
        }
        uses.push(token.text_range());
    }
    debug_assert!(uses
        .iter()
        .all(|used| root.text_range().contains_range(*used)));
    Some(uses)
}

/// Whether `token` may say how a monadic block is made, as in
/// `{ :monad bind: f return: g }`, which takes a plain name.
fn is_part_of_monad(token: &SyntaxToken) -> bool {
    token
        .parent_ancestors()
        .find_map(Declaration::cast)
        .and_then(|d| property_name(&d))
        .is_some_and(|key| matches!(key.text(), "bind" | "return" | "namespace" | "monad"))
}

/// `name`, or if the file has that name already, `name-2` and so on.
fn unused_name(root: &SyntaxNode, name: &str) -> String {
    let used: HashSet<String> = scope::all_names(root)
        .filter_map(|t| scope::name_text(&t).map(str::to_string))
        .collect();
    std::iter::once(name.to_string())
        .chain((2..).map(|n| format!("{name}-{n}")))
        .find(|candidate| !used.contains(candidate))
        .expect("there is always another number")
}

/// `range` without the white space at its ends; `None` if it has no more.
fn written(lines: &LineIndex, range: TextRange) -> Option<TextRange> {
    let text = &lines.source[range];
    let start = rowan::TextSize::of(&text[..text.len() - text.trim_start().len()]);
    let length = rowan::TextSize::of(text.trim());
    (!text.trim().is_empty()).then(|| TextRange::at(range.start() + start, length))
}

// ── Metadata ───────────────────────────────────────────────────────────────────

/// The one element that the metadata of a declaration is.
fn sole_element(meta: &DeclarationMetadata) -> Option<Element> {
    meta.soup()?.singleton()
}

/// The field that shorthand metadata, given as its text, stands for on
/// `decl` (see `normalise_metadata` in `core::metadata`).
fn expand_shorthand(shorthand: &str, decl: &Declaration) -> Option<(String, String)> {
    let Some(symbol) = shorthand.strip_prefix(':') else {
        return Some(("doc".to_string(), shorthand.to_string()));
    };
    let (key, value) = match symbol {
        "suppress" | "internal" => ("export", shorthand.to_string()),
        "trace" => ("trace", ":lazy".to_string()),
        "deprecated" | "type-def" | "result-def" => (symbol, "true".to_string()),
        "transparent" | "boundary" => ("blame", shorthand.to_string()),
        "target" => {
            let name = scope::declared_name(&decl.head()?)?;
            if name.kind() == SyntaxKind::OPERATOR_IDENTIFIER {
                return None;
            }
            ("target", format!(":{}", name.text()))
        }
        _ => ("target", shorthand.to_string()),
    };
    Some((key.to_string(), value))
}

/// Whether `element` is a symbol, or a string that needs no evaluation.
fn is_text_or_symbol(element: &Element) -> bool {
    match element {
        Element::Lit(lit) => lit.syntax().first_token().is_some_and(|token| {
            matches!(
                token.kind(),
                SyntaxKind::STRING
                    | SyntaxKind::C_STRING
                    | SyntaxKind::RAW_STRING
                    | SyntaxKind::SYMBOL
            )
        }),
        Element::StringPattern(pattern) => pattern.plain_value().is_some(),
        _ => false,
    }
}

/// The field that the metadata `element` is shorthand for on `decl`.
fn shorthand_field(element: &Element, decl: &Declaration) -> Option<(String, String)> {
    is_text_or_symbol(element)
        .then(|| expand_shorthand(&element.syntax().text().to_string(), decl))
        .flatten()
}

/// If the declaration has shorthand metadata, offer to promote it to
/// block form.
fn collect_promote_metadata_actions(actions: &mut Actions, decl: &Declaration) {
    let Some(element) = decl.meta().and_then(|m| sole_element(&m)) else {
        return;
    };
    if let Some((key, value)) = shorthand_field(&element, decl) {
        actions.rewrite(
            "Promote metadata to block form",
            vec![(
                element.syntax().text_range(),
                format!("{{ {key}: {value} }}"),
            )],
        );
    }
}

/// If the declaration has single-field block metadata that has a
/// shorthand, offer to demote it.
fn collect_demote_metadata_actions(actions: &mut Actions, decl: &Declaration) {
    let Some(Element::Block(block)) = decl.meta().and_then(|m| sole_element(&m)) else {
        return;
    };
    let mut tokens = block.syntax().descendants_with_tokens();
    if block.meta().is_some() || tokens.any(|t| t.kind() == SyntaxKind::COMMENT) {
        return;
    }
    let mut fields = block.declarations();
    let (Some(field), None) = (fields.next(), fields.next()) else {
        return;
    };
    let Some(key) = property_name(&field).filter(|_| field.meta().is_none()) else {
        return;
    };
    let value = field
        .body()
        .and_then(|b| b.soup())
        .and_then(|s| s.singleton());
    let Some(value) = value.filter(is_text_or_symbol) else {
        return;
    };
    let written = (key.text().to_string(), value.syntax().text().to_string());

    // Whichever shorthand stands for just this field.
    let is_string = written.1.ends_with('"');
    let candidates = [
        ":target".to_string(),
        written.1.clone(),
        format!(":{}", written.0),
    ];
    let shorthand = candidates
        .into_iter()
        .filter(|c| c.starts_with(':') || is_string)
        .find(|c| expand_shorthand(c, decl).as_ref() == Some(&written));
    if let Some(shorthand) = shorthand {
        actions.rewrite(
            "Demote metadata to shortcut form",
            vec![(block.syntax().text_range(), shorthand)],
        );
    }
}

/// The metadata fields that can be added, each with a value to edit.
const METADATA_FIELDS: [(&str, &str); 7] = [
    ("type", "\"<type>\""),
    ("doc", "\"<documentation>\""),
    ("target", ":my-target"),
    ("export", ":suppress"),
    ("monad", "\"<wrapper type>\""),
    ("format", ":json"),
    ("type-def", "\"<type alias>\""),
];

/// Offer to add a metadata field to a declaration that does not have it.
fn collect_add_metadata_actions(actions: &mut Actions, decl: &Declaration) {
    let Some(head) = decl.head() else {
        return;
    };
    let meta = decl.meta();
    for (field, value) in METADATA_FIELDS {
        let edit = match meta.as_ref().map(sole_element) {
            None => {
                let start = head.syntax().text_range().start();
                let indent = leading_indent(actions.lines.source, start.into());
                let metadata = match field {
                    "doc" | "target" | "export" => value.to_string(),
                    _ => format!("{{ {field}: {value} }}"),
                };
                insertion(start, format!("` {metadata}\n{indent}"))
            }
            Some(Some(Element::Block(block))) => {
                let Some(open) = block.open_brace().filter(|_| block.meta().is_none()) else {
                    return;
                };
                let mut keys = block.declarations().filter_map(|d| property_name(&d));
                if keys.any(|key| key.text() == field) {
                    continue;
                }
                let comma = if block.declarations().next().is_some() {
                    ","
                } else {
                    " "
                };
                insertion(open.text_range().end(), format!(" {field}: {value}{comma}"))
            }
            Some(Some(element)) => match shorthand_field(&element, decl) {
                Some((key, _)) if key == field => continue,
                Some((key, given)) => (
                    element.syntax().text_range(),
                    format!("{{ {key}: {given}, {field}: {value} }}"),
                ),
                None => return,
            },
            // Metadata that is worked out: there is nowhere to add to.
            Some(None) => return,
        };
        actions.rewrite(format!("Add `{field}:` metadata"), vec![edit]);
    }
}

/// Whether `node` is in the metadata of a declaration, block or unit, or in
/// a declaration's head, where a block is a pattern.
fn is_in_metadata_or_head(node: &SyntaxNode) -> bool {
    node.ancestors().any(|n| {
        matches!(
            n.kind(),
            SyntaxKind::DECL_META | SyntaxKind::BLOCK_META | SyntaxKind::DECL_HEAD
        )
    })
}

// ── Let-block toggle ───────────────────────────────────────────────────────────

/// Offer to toggle a block between a plain block and a `:let` one, which
/// binds its names one after another, where both mean the same.
fn collect_let_block_toggle_actions(actions: &mut Actions, block: &Block, resolver: &Resolver) {
    let Some(open) = block.open_brace() else {
        return;
    };
    let is_let = match block.meta() {
        None => false,
        Some(meta) => match meta.soup().and_then(|s| s.singleton()) {
            Some(Element::Lit(lit)) if lit.syntax().text() == ":let" => true,
            _ => return,
        },
    };
    // A `:let` block does not keep the metadata of what it declares, nor
    // `_`, and `•` in it does not make it a function.
    let is_lost = |declaration: &Declaration| {
        let name = property_name(declaration);
        declaration.meta().is_some() || name.is_some_and(|n| n.text() == "_")
    };
    let has_anaphor = scope::all_names(block.syntax())
        .any(|token| scope::name_text(&token).is_some_and(|n| BLOCK_ANAPHORA.is_anaphor(n)));
    if has_anaphor || block.declarations().any(|d| is_lost(&d)) || !binds_in_order(block, resolver)
    {
        return;
    }
    match block.meta() {
        Some(meta) if is_let => {
            let range = meta.syntax().text_range();
            actions.rewrite("Convert to plain block", vec![(range, String::new())]);
        }
        _ => {
            let end = open.text_range().end();
            let is_spaced =
                actions.lines.source[usize::from(end)..].starts_with(char::is_whitespace);
            let edit = insertion(end, if is_spaced { " :let" } else { " :let " });
            actions.rewrite("Convert to sequential let-block", vec![edit]);
        }
    }
}

/// Whether `block` has only properties, each with a name of its own, and
/// each uses the names only of those before it. The names of a plain block
/// and a `:let` block then refer to the same things.
fn binds_in_order(block: &Block, resolver: &Resolver) -> bool {
    let declarations: Vec<Declaration> = block.declarations().collect();
    let names: Option<Vec<SyntaxToken>> = declarations.iter().map(property_name).collect();
    let Some(names) = names.filter(|names| !names.is_empty()) else {
        return false;
    };
    let place = |name: &str| names.iter().position(|n| scope::name_text(n) == Some(name));
    names
        .iter()
        .enumerate()
        .all(|(i, name)| scope::name_text(name).and_then(place) == Some(i))
        && declarations.iter().enumerate().all(|(i, declaration)| {
            scope::all_names(declaration.syntax())
                .filter(|token| *token != names[i])
                .filter_map(|token| Some((place(scope::name_text(&token)?)?, token)))
                .all(|(bound, token)| {
                    let found = resolver.resolve(&token);
                    let here = Target::Here(names[bound].text_range());
                    match found.target {
                        Some(target) if target == here => bound < i && found.certain,
                        // Something in between, such as a parameter.
                        Some(Target::Here(other)) => {
                            block.syntax().text_range().contains_range(other)
                        }
                        // A field of something else.
                        None => true,
                        Some(Target::Elsewhere(..)) => false,
                    }
                })
        })
}

// ── Deprecation quick-fix ──────────────────────────────────────────────────────

/// For each deprecation warning with a `replaced-by` successor whose source
/// location overlaps `range`, emit a QUICKFIX action that substitutes the
/// deprecated name with the replacement.
fn collect_deprecation_fix_actions(
    actions: &mut Actions,
    range: &Range,
    warnings: &[TypeWarning],
    source_map: &SourceMap,
) {
    for warning in warnings {
        // Only process deprecation warnings that carry a replacement.
        // The note is always of the form "use 'X' instead".
        let replacement = match warning.notes.iter().find_map(|note| {
            note.strip_prefix("use '")
                .and_then(|s| s.strip_suffix("' instead"))
        }) {
            Some(r) => r,
            None => continue,
        };

        let span = source_map
            .source_info_for_smid(warning.smid)
            .and_then(|info| info.span);
        let Some(span) = span else {
            continue; // No source location — cannot offer a targeted fix
        };
        let warned = TextRange::new(u32::from(span.start()).into(), u32::from(span.end()).into());
        if !actions.overlaps(warned, range) {
            continue;
        }

        // Extract the deprecated name from the message: "'name' is deprecated…"
        let deprecated_name = warning
            .message
            .strip_prefix('\'')
            .and_then(|s| s.split_once('\''))
            .map(|(name, _)| name)
            .unwrap_or_default();

        actions.fix(
            format!("Replace '{deprecated_name}' with '{replacement}'"),
            vec![(warned, replacement.to_string())],
            true,
        );
    }
}

// ── Qualify names ──────────────────────────────────────────────────────────────

/// If nothing defines a name, but a prelude namespace has it, suggest the
/// qualified name.
fn collect_qualify_name_actions(
    actions: &mut Actions,
    token: &SyntaxToken,
    table: &SymbolTable,
    resolver: &Resolver,
) {
    let is_operator = token.kind() == SyntaxKind::OPERATOR_IDENTIFIER;
    let Some(name) = scope::name_text(token).filter(|_| !is_operator) else {
        return;
    };
    let found = resolver.resolve(token);
    if !found.certain || !matches!(found.target, Some(Target::Elsewhere(_, None))) {
        return;
    }
    let qualified = table.find_qualified_matches(name);
    let is_unique = qualified.len() == 1;
    for (qualified_name, _) in &qualified {
        actions.fix(
            format!("Replace with `{qualified_name}`"),
            vec![(token.text_range(), qualified_name.clone())],
            is_unique,
        );
    }
}

// ── Helpers ────────────────────────────────────────────────────────────────────

/// Check if two LSP ranges have a line in common.
fn ranges_overlap(a: &Range, b: &Range) -> bool {
    a.start.line <= b.end.line && b.start.line <= a.end.line
}

/// Extract the leading whitespace (indentation) at the line containing
/// the given byte offset.
fn leading_indent(source: &str, offset: usize) -> String {
    // Find the start of the line
    let line_start = source[..offset].rfind('\n').map(|i| i + 1).unwrap_or(0);
    let line = &source[line_start..];
    let indent_len = line.len() - line.trim_start().len();
    line[..indent_len].to_string()
}

#[cfg(test)]
mod tests {
    use super::super::testing::LspTestSession;

    /// Check that no action whose title starts with `title` is offered
    /// anywhere in `source`.
    #[track_caller]
    fn assert_not_offered(session: &mut LspTestSession, title: &str, source: &str) {
        session.open(source);
        let actions = session.all_code_actions();
        let found = actions.iter().find(|a| a.title.starts_with(title));
        assert!(found.is_none(), "{found:?} is offered for\n{source}");
    }

    #[test]
    fn a_name_that_something_defines_is_not_qualified() {
        let mut session = LspTestSession::new();
        for source in [
            "",
            "x: 1\ny: x\n",
            "split: 42\ny: split\n",
            "f(split): split\n",
            "f([h : split]): split\n",
            "f(o): o.split\n",
            "a: { split: 1 b: split }\n",
            "f(o): o.{ a: split }\n",
            "make(n): { part: n }\ny: part\n",
        ] {
            assert_not_offered(&mut session, "Replace with", source);
        }
    }

    #[test]
    fn a_value_is_not_wrapped_where_a_use_cannot_be_told() {
        let mut session = LspTestSession::new();
        for source in [
            "f(x): x\n",
            "(x +++ y): x\n",
            "x:\n",
            "` { type: \"number\" }\nx: 1\n",
            // A plain name is needed: in a string, a symbol or a monad.
            "{ parse-embed: \"x\" }\nx: 1\n",
            "{ parse-embed: :x }\nx: 1\n",
        ] {
            assert_not_offered(&mut session, "Wrap as namespace", source);
        }
        // The second `x` is a declaration, so it cannot become `x.value`.
        for source in ["x: 1\nf(p): p.(x + 1)\n", "x: 1\nx: 2\n"] {
            session.open(source);
            let titles = session.code_action_titles(0, 0, 0, 0);
            assert!(!titles.contains(&"Wrap as namespace".to_string()));
        }
    }

    #[test]
    fn declarations_are_not_wrapped_where_a_use_cannot_be_told() {
        let mut session = LspTestSession::new();
        for source in [
            "a: 1\n(x +++ y): x\nc: 1 +++ 2\n",
            "a: 1\nb: 2\nf(p): p.(a + b)\n",
            "a: 1\nb: 2\na: 3\n",
            "a: 1\na: 2\nb: a\n",
            "a: 1\na: 2\n",
            "a(x): x\na: 2\na: 3\n",
            "a(m, f): f(m)\nb(v): v\n⟦{}⟧: { :monad bind: a return: b }\n",
            "a(m, f): f(m)\nb: monad{bind: a, return: a}\nc: { :b d: 1 }\n",
        ] {
            session.open(source);
            for first in 0..2 {
                let titles = session.code_action_titles(first, 0, first + 1, 0);
                assert!(
                    !titles.contains(&"Wrap selection into namespace".to_string()),
                    "offered from line {first} of\n{source}"
                );
            }
        }
    }

    #[test]
    fn a_block_is_not_toggled_where_its_names_would_change() {
        let mut session = LspTestSession::new();
        for source in [
            // Uses of a later name, of the name itself, and of a function.
            "x: { a: b b: 1 }\n",
            "x: { a: a }\n",
            "x: { f(y): y }\n",
            "x: { a: 1 a: 2 }\n",
            // Names from outside the block, which it then has too.
            "a: 1\nx: { :let a: a + 1 }\n",
            "a: 1\nx: { :let b: a a: 2 }\n",
            "x: { :let a: 1 a: a + 1 }\n",
            "x: { :let a: head([1]) head: 2 }\n",
            // What a `:let` block does not keep.
            "x: { ` :suppress a: 1 b: 2 }\n",
            "x: { _: 1 b: 2 }\n",
            "x: { a: • }\n",
            "x: { a: \"{•1}\" }\n",
            // A pattern.
            "f({k: a}): a\n",
            // Blocks with other metadata, or that are metadata.
            "x: { :io a: io.return(1) }\n",
            "x: { { doc: \"x\" } a: 1 }\n",
            "` { doc: \"x\" }\nx: 1\n",
            "{ doc: \"x\" }\nx: 1\n",
        ] {
            assert_not_offered(&mut session, "Convert to", source);
        }
    }

    #[test]
    fn metadata_with_no_shorthand_is_not_demoted() {
        let mut session = LspTestSession::new();
        for source in [
            "` { doc: \"x\" type: \"any\" }\nx: 1\n",
            "` { doc: \"x\" # why\n}\nx: 1\n",
            "` { doc: \"a {x}\" }\nx: 1\n",
            "` { type: \"any\" }\nx: 1\n",
            // `:trace` alone means something else.
            "` { target: :trace }\nx: 1\n",
        ] {
            assert_not_offered(&mut session, "Demote", source);
        }
    }

    #[test]
    fn a_metadata_field_is_not_added_twice() {
        let mut session = LspTestSession::new();
        for source in [
            "` { doc: \"x\" }\nx: 1\n",
            "` \"x\"\nx: 1\n",
            "` m\nx: 1\n",
            // In a pattern, `k: a` is not a declaration.
            "` \"x\"\nf({k: a}): a\n",
        ] {
            assert_not_offered(&mut session, "Add `doc:`", source);
        }
    }

    #[test]
    fn a_replacement_is_offered_only_for_what_has_one() {
        let mut session = LspTestSession::new();
        // `str.format` takes the arguments of `str.fmt` in another order,
        // so its name alone is not a replacement.
        session.run_pipeline("result: str.fmt(255, \"%x\")\n");
        let warnings = session.pipeline_warnings();
        assert!(warnings.iter().any(|w| w.message.contains("deprecated")));
        assert_not_offered(
            &mut session,
            "Replace 'str.fmt'",
            "result: str.fmt(255, \"%x\")\n",
        );
    }

    #[test]
    fn an_action_is_offered_only_in_the_lines_asked_for() {
        let mut session = LspTestSession::new();
        session.run_pipeline(
            "` { deprecated: true replaced-by: \"g\" } f(x): x\nb: { c: 1 }\ny: f(1)\n",
        );
        for (line, title) in [
            (1, "Convert to sequential let-block"),
            (2, "Replace 'f' with 'g'"),
        ] {
            for asked in 0..3 {
                let titles = session.code_action_titles(asked, 0, asked, 0);
                let offered = titles.iter().any(|t| t.starts_with(title));
                assert_eq!(offered, asked == line, "{title} in line {asked}");
            }
        }
    }
}
