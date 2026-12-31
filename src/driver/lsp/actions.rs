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
use std::sync::LazyLock;

use lsp_types::{CodeAction, CodeActionKind, Range, TextEdit, Url, WorkspaceEdit};
use rowan::ast::AstNode;
use rowan::{TextRange, TextSize};

use crate::common::sourcemap::SourceMap;
use crate::core::anaphora::BLOCK_ANAPHORA;
use crate::core::metadata::{named_precedence, DEFAULT_PRECEDENCE, LOOKUP_PRECEDENCE};
use crate::core::metadata_keys::{shorthand, ShorthandValue};
use crate::core::typecheck::error::TypeWarning;
use crate::driver::resources::Resources;
use crate::syntax::rowan::ast::{
    Block, Declaration, DeclarationKind, DeclarationMetadata, Element, HasSoup, LiteralValue, Unit,
};
use crate::syntax::rowan::kind::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken};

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
    // What a check of just this text found.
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
fn insertion(offset: TextSize, text: impl Into<String>) -> Edit {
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
    // Other metadata, such as a `type:`, can be about the value as it is.
    let is_kept = |key: &str| matches!(key, "doc" | "target" | "export" | "format" | "import");
    if !metadata_keys(decl).is_some_and(|keys| keys.iter().all(|key| is_kept(key))) {
        return;
    }
    let names = Names::of(root);
    let Some(uses) = uses_of(&names, &name, resolver) else {
        return;
    };
    let field = names.unused("value");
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

    let names = Names::of(root);
    let mut declared: HashMap<String, usize> = HashMap::new();
    for name in declarations.iter().flat_map(scope::declared_names) {
        *declared.entry(name_of(&name)).or_default() += 1;
    }
    let namespace = names.unused("my-ns");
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
        // Moving one of two declarations of a name would uncover the other.
        let Some(name) = name.filter(|n| is_named && declared[&name_of(n)] == 1) else {
            return;
        };
        // A type belongs to the block that defines it.
        let is_type = |key: &str| matches!(key, "type-def" | "result-def" | "types");
        if !metadata_keys(decl).is_some_and(|keys| !keys.iter().any(|key| is_type(key))) {
            return;
        }
        let Some(uses) = uses_of(&names, &name, resolver) else {
            return;
        };
        let outside = uses.iter().filter(|used| !whole.contains_range(**used));
        edits.extend(outside.map(|used| insertion(used.start(), format!("{namespace}."))));
    }

    // Indent every line that does not start inside a string.
    let source = actions.lines.source;
    let in_strings = line_starts_in_strings(root);
    for (at, _) in source.match_indices('\n') {
        let start = TextSize::from(at as u32 + 1);
        let is_blank = source[at + 1..].starts_with(['\n', '\r']);
        if start > whole.start() && start < whole.end() && !is_blank && !in_strings.contains(&start)
        {
            edits.push(insertion(start, "  "));
        }
    }
    edits.push(insertion(whole.end(), "\n}"));
    actions.rewrite("Wrap selection into namespace", edits);
}

/// The offsets at which a line starts inside a string, a symbol or a quoted
/// name, where white space is part of the text.
fn line_starts_in_strings(root: &SyntaxNode) -> HashSet<TextSize> {
    let is_text = |element: &SyntaxElement| match element.kind() {
        // The tokens of a pattern can end where a line does.
        SyntaxKind::STRING_PATTERN
        | SyntaxKind::C_STRING_PATTERN
        | SyntaxKind::RAW_STRING_PATTERN => true,
        kind => element.as_token().is_some() && kind != SyntaxKind::WHITESPACE,
    };
    root.descendants_with_tokens()
        .filter(is_text)
        .flat_map(|element| {
            let range = element.text_range();
            let text = element.to_string();
            let starts: Vec<TextSize> = text
                .match_indices('\n')
                .map(|(at, _)| range.start() + TextSize::from(at as u32 + 1))
                .filter(|start| *start < range.end())
                .collect();
            starts
        })
        .collect()
}

/// The name of a declaration of a plain property.
fn property_name(decl: &Declaration) -> Option<SyntaxToken> {
    let head = decl.head()?;
    matches!(head.classify_declaration(), DeclarationKind::Property(_))
        .then(|| scope::declared_name(&head))
        .flatten()
}

/// The names that a document has.
struct Names {
    tokens: HashMap<String, Vec<SyntaxToken>>,
    /// Those that metadata refers to by a string or a symbol.
    in_metadata: HashSet<String>,
}

impl Names {
    fn of(root: &SyntaxNode) -> Self {
        let mut tokens: HashMap<String, Vec<SyntaxToken>> = HashMap::new();
        for token in scope::all_names(root) {
            tokens.entry(name_of(&token)).or_default().push(token);
        }
        Self {
            tokens,
            in_metadata: rename::names_in_metadata(root),
        }
    }

    /// `name`, or if the document has that name already, `name-2` and so on.
    fn unused(&self, name: &str) -> String {
        std::iter::once(name.to_string())
            .chain((2..).map(|n| format!("{name}-{n}")))
            .find(|candidate| !self.tokens.contains_key(candidate))
            .expect("there is always another number")
    }
}

/// The name that `token`, which holds one, is written for.
fn name_of(token: &SyntaxToken) -> String {
    scope::name_text(token).unwrap_or_default().to_string()
}

/// The uses of the declaration of `name`: `None` if some cannot be told
/// from other names, or cannot be written with a dot.
fn uses_of(names: &Names, name: &SyntaxToken, resolver: &Resolver) -> Option<Vec<TextRange>> {
    let text = name_of(name);
    if names.in_metadata.contains(&text) {
        return None;
    }
    let declared = Some(Target::Here(name.text_range()));
    let mut uses = Vec::new();
    for token in &names.tokens[&text] {
        let found = resolver.resolve(token);
        if found.target != declared || token == name {
            continue;
        }
        if !found.certain
            || scope::binder(token).is_some()
            || is_part_of_monad(token)
            || !can_have_dot(token, resolver)
        {
            return None;
        }
        uses.push(token.text_range());
    }
    Some(uses)
}

/// Whether `a.b` can stand where the name `token` does, for some `a.b`.
fn can_have_dot(token: &SyntaxToken, resolver: &Resolver) -> bool {
    // The function that formats an interpolation is a plain name.
    if token.kind() == SyntaxKind::STRING_FORMAT_SPEC {
        return false;
    }
    let Some(element) = token.parent() else {
        return true;
    };
    let operator = |node: Option<SyntaxNode>| {
        let names = node.filter(|n| n.kind() == SyntaxKind::NAME)?;
        scope::all_names(&names).find(|t| t.kind() == SyntaxKind::OPERATOR_IDENTIFIER)
    };
    // An operator that binds as a dot does, or tighter, would take only the
    // part of `a.b` that is next to it. So would the dot in `{ … }.a`.
    let before = operator(element.prev_sibling());
    let after = operator(element.next_sibling()).filter(|t| t.text() != ".");
    before
        .into_iter()
        .chain(after)
        .all(|t| precedence(&t, resolver).is_some_and(|p| p < LOOKUP_PRECEDENCE))
}

/// The precedence of the operator `token`, if it can be told.
fn precedence(token: &SyntaxToken, resolver: &Resolver) -> Option<i32> {
    let found = resolver.resolve(token);
    match found.target.filter(|_| found.certain)? {
        Target::Here(range) => {
            let declared = token.parent_ancestors().last()?.covering_element(range);
            declared_precedence(&declared.ancestors().find_map(Declaration::cast)?)
        }
        Target::Elsewhere(path, place) => {
            let prelude = resolver.prelude_place(token.text());
            let is_prelude = path == [token.text()] && place.is_some() && place == prelude;
            PRELUDE_PRECEDENCES
                .get(token.text())
                .copied()
                .filter(|_| is_prelude)
        }
    }
}

/// The precedence of the operator that `declaration` declares; `None` if it
/// has to be worked out.
fn declared_precedence(declaration: &Declaration) -> Option<i32> {
    if !metadata_keys(declaration)?
        .iter()
        .any(|key| key == "precedence")
    {
        return Some(DEFAULT_PRECEDENCE);
    }
    match metadata::field(declaration, "precedence").as_slice() {
        [Element::Lit(literal)] => match literal.value()? {
            LiteralValue::Num(n) => i32::try_from(n.value()?.as_i64()?).ok(),
            LiteralValue::Sym(s) => named_precedence(s.value()?),
            _ => None,
        },
        _ => None,
    }
}

static PRELUDE_PRECEDENCES: LazyLock<HashMap<String, i32>> = LazyLock::new(|| {
    let resources = Resources::default();
    let prelude = resources.get("prelude").map_or("", String::as_str);
    let unit = crate::syntax::rowan::parse_unit(prelude).tree();
    unit.declarations()
        .filter_map(|d| {
            let name = scope::declared_name(&d.head()?)?;
            let is_operator = name.kind() == SyntaxKind::OPERATOR_IDENTIFIER;
            is_operator.then(|| Some((name_of(&name), declared_precedence(&d)?)))?
        })
        .collect()
});

/// Whether `token` may say how a monadic block is made, as in
/// `{ :monad bind: f return: g }`, which takes a plain name.
fn is_part_of_monad(token: &SyntaxToken) -> bool {
    token
        .parent_ancestors()
        .find_map(Declaration::cast)
        .and_then(|d| property_name(&d))
        .is_some_and(|key| matches!(key.text(), "bind" | "return" | "namespace" | "monad"))
}

/// `range` without the white space at its ends; `None` if it has no more.
fn written(lines: &LineIndex, range: TextRange) -> Option<TextRange> {
    let text = &lines.source[range];
    let start = TextSize::of(&text[..text.len() - text.trim_start().len()]);
    let length = TextSize::of(text.trim());
    (!text.trim().is_empty()).then(|| TextRange::at(range.start() + start, length))
}

// ── Metadata ───────────────────────────────────────────────────────────────────

/// The one element that the metadata of a declaration is.
fn sole_element(meta: &DeclarationMetadata) -> Option<Element> {
    meta.soup()?.singleton()
}

/// The field that shorthand metadata, given as its text, stands for on `decl`.
fn expand_shorthand(text: &str, decl: &Declaration) -> Option<(String, String)> {
    let Some(symbol) = text.strip_prefix(':') else {
        return Some(("doc".to_string(), text.to_string()));
    };
    let Some((key, value)) = shorthand(symbol) else {
        return Some(("target".to_string(), text.to_string()));
    };
    let value = match value {
        ShorthandValue::True => "true".to_string(),
        ShorthandValue::Symbol(name) => format!(":{name}"),
        ShorthandValue::OwnName => {
            let name = scope::declared_name(&decl.head()?)?;
            if name.kind() == SyntaxKind::OPERATOR_IDENTIFIER {
                return None;
            }
            format!(":{}", name.text())
        }
    };
    Some((key.name.to_string(), value))
}

/// The fields that the metadata of `decl` has, shorthand included; `None` if
/// that cannot be told.
fn metadata_keys(decl: &Declaration) -> Option<Vec<String>> {
    let Some(meta) = decl.meta() else {
        return Some(Vec::new());
    };
    match sole_element(&meta)? {
        Element::Block(block) if block.meta().is_none() => block
            .declarations()
            .map(|d| property_name(&d).map(|key| name_of(&key)))
            .collect(),
        element => shorthand_field(&element, decl).map(|(key, _)| vec![key]),
    }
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
    // `_`. With a `•`, both blocks are functions, but a `.name` after a plain
    // one looks in the function, and after a `:let` one it is what that
    // function returns.
    let is_lost = |declaration: &Declaration| {
        let name = property_name(declaration);
        declaration.meta().is_some() || name.is_some_and(|n| n.text() == "_")
    };
    // Nor are the targets of the blocks in it found, so of the metadata
    // there, only what is known not to matter will do.
    let is_lost_inside = |declaration: &Declaration| {
        let is_kept = |key: &String| matches!(key.as_str(), "doc" | "type");
        !metadata_keys(declaration).is_some_and(|keys| keys.iter().all(is_kept))
    };
    let mut inside = block.syntax().descendants().filter_map(Declaration::cast);
    let has_anaphor = scope::all_names(block.syntax())
        .any(|token| scope::name_text(&token).is_some_and(|n| BLOCK_ANAPHORA.is_anaphor(n)));
    if has_anaphor
        || block.declarations().any(|d| is_lost(&d))
        || inside.any(|d| is_lost_inside(&d))
        || !binds_in_order(block, resolver)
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
    let places: HashMap<String, usize> = names.iter().map(name_of).zip(0..).collect();
    let place = |name: &str| places.get(name).copied();
    places.len() == names.len()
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
            "x: 1\nf(p): p.(x + 1)\n",
            // The second `x` is a declaration, so it cannot be `x.value`.
            "x: 1\nx: 2\n",
            "x: str.of\ny: 1\nz: \"{y:x}\"\n",
            // An operator that binds tighter than the dot, on either side,
            // or that may.
            "x: [1, 2]\ny: ↑x\n",
            "` { associates: :right precedence: 90 }\n(l @@ r): r\nx: 1\ny: x @@ 2\n",
            "` { precedence: p }\n(l @@ r): r\nx: 1\ny: x @@ 2\n",
            "x: 1\ny: x @@ 2\n",
            "x: 1\ny: { :io a: io.return(1) }.x\n",
            // Metadata that is about the value, or may be.
            "` { type: t }\nx: 1\n",
            "` { type-def: \"T\" }\nx: 1\n",
            "` :type-def\nx: 1\n",
            "` { monad: \"M\" }\nx: 1\n",
            "` m\nx: 1\n",
        ] {
            session.open(source);
            // Two declarations are not wrapped by this action.
            let line = source.lines().position(|l| l.contains("x:")).unwrap_or(0) as u32;
            let titles = session.code_action_titles(line, 0, line, 0);
            assert!(
                !titles.contains(&"Wrap as namespace".to_string()),
                "offered in line {line} of\n{source}"
            );
        }
    }

    #[test]
    fn declarations_are_not_wrapped_where_a_use_cannot_be_told() {
        let mut session = LspTestSession::new();
        for source in [
            "a: 1\n(x +++ y): x\nc: 1 +++ 2\n",
            "a: 1\nb: 2\nf(p): p.(a + b)\n",
            "a: 1\nb: 2\na: 3\n",
            "[a, b]: [1, 2]\nb: 1\nc: 2\n",
            "a: 1\na: 2\nb: a\n",
            "a: 1\na: 2\n",
            "a(x): x\na: 2\na: 3\n",
            "a(m, f): f(m)\nb(v): v\n⟦{}⟧: { :monad bind: a return: b }\n",
            "a(m, f): f(m)\nb: monad{bind: a, return: a}\nc: { :b d: 1 }\n",
            "a: 1\nb: str.of\nc: \"{a:b}\"\n",
            "a: [1]\nb: [2]\nc: [↑a, ↑b]\n",
            "a: 1\n` :type-def\nb: { c: 1 }\n` { type: s\"b\" }\nd: b\n",
            "a: 1\n` { types: { T: \"number\" } }\nb: 1\n` { type: s\"T\" }\nd: b\n",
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
            // Block anaphora.
            "x: { a: • }\n",
            "x: { a: \"{•1}\" }\n",
            "x: { a: • b: a + 1 }.b(2)\n",
            "x: { :let a: • b: a + 1 }.b(2)\n",
            "x: { a: { ` { target: :foo } b: 1 } }\n",
            "x: { a: { c: { ` :target b: 1 } } }\n",
            "x: { a: { ` m b: 1 } }\n",
            "x: { a: { ` { format: :json } b: 1 } }\n",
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

    /// The places in the text that a check gives are of no use for another.
    #[test]
    fn a_replacement_is_offered_only_for_the_text_that_was_checked() {
        let title = "Replace 'f' with 'g'".to_string();
        let source = "` { deprecated: true replaced-by: \"g\" } f(x): x\ny: f(1)\n";
        let mut session = LspTestSession::new();
        session.run_pipeline(source);
        assert!(session.code_action_titles(1, 0, 1, 0).contains(&title));

        session.apply_edit(1, 0, 1, 0, "zz: 1\n");
        for line in 0..3 {
            let titles = session.code_action_titles(line, 0, line, 0);
            assert!(!titles.contains(&title), "offered in line {line}");
        }
        session.wait_for_pipeline();
        assert!(session.code_action_titles(2, 0, 2, 0).contains(&title));

        // Nor after a check that failed.
        session.run_pipeline(&format!("{{ import: \"nowhere.eu\" }}\n{source}"));
        assert!(session.last_pipeline_error().is_some());
        for line in 0..3 {
            let titles = session.code_action_titles(line, 0, line, 0);
            assert!(!titles.contains(&title), "offered in line {line}");
        }
    }

    /// The time grows with the number of declarations, not with its square.
    #[test]
    fn a_large_selection_does_not_take_long() {
        let mut session = LspTestSession::new();
        let mut time = |count: usize| {
            let lines: String = (0..count)
                .map(|n| format!("a{n}: a{} + 1\n", n.saturating_sub(1)))
                .collect();
            session.open(&lines);
            (0..2)
                .map(|_| {
                    let start = std::time::Instant::now();
                    let titles = session.code_action_titles(0, 0, count as u32, 0);
                    assert!(titles.contains(&"Wrap selection into namespace".to_string()));
                    start.elapsed()
                })
                .min()
                .unwrap()
        };
        let (few, many) = (time(200), time(3_200));
        assert!(many < few * 48, "{few:?} for 200, {many:?} for 3200");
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
