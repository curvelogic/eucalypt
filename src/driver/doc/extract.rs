//! Data model and AST extraction for `eu doc`.
//!
//! Defines the documentation entry types (`DocEntry`, `DocKind`, etc.) and
//! the functions that walk a parsed `Unit` AST to extract them.

use crate::core::desugar::literal::written_text;
use crate::core::metadata::{named_precedence, DEFAULT_PRECEDENCE};
use crate::core::metadata_keys::{self as keys, ShorthandValue};
use crate::syntax::rowan::ast::{self, AstToken, DeclarationKind, HasSoup, LiteralValue, Unit};
use crate::syntax::rowan::kind::SyntaxKind;
use rowan::ast::AstNode;

// ── Data model ───────────────────────────────────────────────────────────────

/// Visibility of a binding.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DocVisibility {
    /// Rendered in output, visible to importers (default).
    Normal,
    /// Hidden from rendered output, visible to importers, and so documented
    /// (`:suppress`).
    Suppress,
    /// Hidden from rendered output and importers, and so from the
    /// documentation too (`:internal`).
    Internal,
}

/// Deprecation information for a binding.
#[derive(Debug, Clone)]
pub struct DeprecationInfo {
    /// Optional message explaining the deprecation.
    pub message: Option<String>,
    /// Optional replacement name.
    pub replaced_by: Option<String>,
}

/// The kind of a documented binding.
#[derive(Debug, Clone)]
pub enum DocKind {
    /// A plain `name: expr` binding.
    Property,
    /// A function `f(x, y): expr`.
    Function { params: Vec<String> },
    /// An operator `(l op r): expr`.
    Operator(OperatorInfo),
    /// A bracket pair `⟦ x ⟧: expr`.
    Brackets,
}

/// Where an operator stands among its operands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperatorPosition {
    Binary,
    Prefix,
    Postfix,
    Nullary,
}

/// What is declared of an operator beside its definition.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OperatorInfo {
    pub position: OperatorPosition,
    /// The declaration's head without its parentheses, such as `l + r`.
    pub form: String,
    /// How tightly it binds.
    pub precedence: i32,
    /// Whether a run of it groups from the right.
    pub right_associative: bool,
}

/// A single documented entry extracted from a eucalypt source unit.
#[derive(Debug, Clone)]
pub struct DocEntry {
    /// Binding name (e.g. `"map"`, `"str"`, `"<"`).
    pub name: String,
    /// Namespace prefix if inside a namespace block (e.g. `"str"` for `str.split`).
    pub namespace: Option<String>,
    /// Kind of binding.
    pub kind: DocKind,
    /// Doc string from `` ` "..." `` or `` ` { doc: "..." } `` metadata.
    pub doc: Option<String>,
    /// Type annotation from `` ` { type: "..." } `` metadata (raw string).
    pub type_annotation: Option<String>,
    /// Deprecation status.
    pub deprecated: Option<DeprecationInfo>,
    /// Visibility (public, internal, suppress).
    pub visibility: DocVisibility,
    /// Section heading from a `##` comment immediately above the declaration.
    pub section: Option<String>,
    /// Example code from `` ` { example: "..." } `` metadata.
    pub example: Option<String>,
    /// See-also references from `` ` { see-also: [...] } `` metadata (raw).
    pub see_also: Vec<String>,
    /// The name that the declaration's whole body is, if it is one.
    pub alias_of: Option<String>,
    /// Child entries for namespace blocks.
    pub children: Vec<DocEntry>,
}

impl DocEntry {
    /// Fully-qualified name (namespace.name or just name).
    pub fn qualified_name(&self) -> String {
        if let Some(ns) = &self.namespace {
            format!("{ns}.{}", self.name)
        } else {
            self.name.clone()
        }
    }

    /// Whether this entry is documented. `:suppress` only keeps a value out
    /// of rendered output: importers can use it, so it is documented.
    pub fn is_public(&self) -> bool {
        self.visibility != DocVisibility::Internal
    }
}

// ── Extraction ────────────────────────────────────────────────────────────────

/// Extract all documentation entries from a parsed `Unit`.
///
/// Walks the top-level declarations and collects `DocEntry` values.
/// Section headings are extracted from `##` comments, which may appear
/// either at the top level of the unit or inside the unit-metadata BLOCK_META
/// soup (between the unit doc string and the first declaration).
pub fn extract_doc_entries(unit: &Unit) -> Vec<DocEntry> {
    let mut entries = Vec::new();
    let mut current_section: Option<String> = None;

    // The unit-level BLOCK_META soup (unit metadata expression) may contain
    // section headings in comments that precede the first declaration.
    // Walk those tokens first so the section is set before we see declarations.
    if let Some(meta) = unit.meta() {
        for tok in meta.syntax().descendants_with_tokens() {
            use rowan::NodeOrToken;
            if let NodeOrToken::Token(t) = tok {
                if t.kind() == crate::syntax::rowan::kind::SyntaxKind::COMMENT {
                    if let Some(heading) = parse_section_heading(t.text()) {
                        current_section = Some(heading);
                    }
                }
            }
        }
    }

    // Now walk the unit's direct children (declarations and inter-declaration comments).
    for node in unit.syntax().children_with_tokens() {
        use rowan::NodeOrToken;
        match node {
            NodeOrToken::Token(tok) => {
                // Extract `##` section headings from comments.
                if tok.kind() == crate::syntax::rowan::kind::SyntaxKind::COMMENT {
                    let text = tok.text();
                    if let Some(heading) = parse_section_heading(text) {
                        current_section = Some(heading);
                    }
                }
            }
            NodeOrToken::Node(node) => {
                if let Some(decl) = ast::Declaration::cast(node) {
                    for mut entry in entries_from_declaration(&decl) {
                        entry.section = current_section.clone();
                        entries.push(entry);
                    }
                }
            }
        }
    }

    entries
}

/// Extract the unit-level documentation from unit metadata.
///
/// Unit metadata is the first expression in a file (before any declarations).
/// Two forms are supported:
/// - Block with `doc:` key: `{ doc: "description" }`
/// - Bare string: `"description"`
pub fn extract_unit_doc(unit: &Unit) -> Option<String> {
    // Unit metadata lives in the BLOCK_META node (accessed via unit.meta()),
    // not in regular declarations.
    doc_text(unit.meta()?.soup()?).map(|doc| collapse_whitespace(&doc))
}

/// Parse a section heading from a comment token.
///
/// Accepts `## Section Name` (double-hash or more) at the start of a
/// comment line. Single-`#` comments are ordinary comments, not sections.
fn parse_section_heading(comment: &str) -> Option<String> {
    let text = comment.trim();
    let after_hashes = text.trim_start_matches('#');
    let leading_hashes = text.len() - after_hashes.len();

    if leading_hashes >= 2 && after_hashes.starts_with(' ') {
        let heading = after_hashes.trim().to_string();
        if !heading.is_empty() {
            return Some(heading);
        }
    }
    None
}

/// Build the entries for a declaration: one, but for a pattern, which has one for
/// each name in it, all with the same metadata.
pub(super) fn entries_from_declaration(decl: &ast::Declaration) -> Vec<DocEntry> {
    let kind = decl.head().map(|head| head.classify_declaration());
    let Some(DeclarationKind::Destructure(pattern)) = kind else {
        return entry_from_declaration(decl).into_iter().collect();
    };
    ast::pattern_names(pattern.syntax())
        .map(|name| DocEntry {
            // A `type:` is that of the whole value, and what is in the value
            // is not in any one name.
            type_annotation: None,
            alias_of: None,
            children: vec![],
            ..entry(decl, name.value().to_string(), DocKind::Property)
        })
        .collect()
}

/// Build a `DocEntry` from a declaration of one name.
fn entry_from_declaration(decl: &ast::Declaration) -> Option<DocEntry> {
    let head = decl.head()?;
    let kind = head.classify_declaration();

    let (name, doc_kind) = match &kind {
        DeclarationKind::Property(id) => (id.value().to_string(), DocKind::Property),
        DeclarationKind::Function(id, args) => {
            let params: Vec<String> = args.items().map(|soup| parameter_text(&soup)).collect();
            (id.value().to_string(), DocKind::Function { params })
        }
        DeclarationKind::Binary(_, l, op, r) => operator(
            decl,
            op,
            OperatorPosition::Binary,
            format!("{} {} {}", l.text(), op.text(), r.text()),
        ),
        DeclarationKind::Prefix(_, op, x) => operator(
            decl,
            op,
            OperatorPosition::Prefix,
            format!("{} {}", op.text(), x.text()),
        ),
        DeclarationKind::Postfix(_, x, op) => operator(
            decl,
            op,
            OperatorPosition::Postfix,
            format!("{} {}", x.text(), op.text()),
        ),
        DeclarationKind::Nullary(_, op) => {
            operator(decl, op, OperatorPosition::Nullary, op.text().to_string())
        }
        DeclarationKind::BracketPair(_, bracket_expr, _)
        | DeclarationKind::BracketBlockDef(_, bracket_expr) => {
            let name = bracket_expr
                .bracket_pair_name()
                .unwrap_or_else(|| "bracket".to_string());
            (name, DocKind::Brackets)
        }
        DeclarationKind::Destructure(_) | DeclarationKind::MalformedHead(_) => return None,
    };
    Some(entry(decl, name, doc_kind))
}

/// The entry for `name`, with what the metadata and body of `decl` say of it.
fn entry(decl: &ast::Declaration, name: String, kind: DocKind) -> DocEntry {
    let doc = extract_doc(decl);
    let type_annotation = extract_meta_str(decl, keys::TYPE.name);
    let deprecated = extract_deprecation(decl);
    let visibility = extract_visibility(decl);
    let example = extract_meta_str(decl, keys::EXAMPLE.name);
    let see_also = extract_see_also(decl);
    let children = extract_children(decl);

    DocEntry {
        name,
        namespace: None,
        kind,
        doc,
        type_annotation,
        deprecated,
        visibility,
        section: None, // filled in by caller
        example,
        see_also,
        alias_of: alias_of(decl),
        children,
    }
}

/// A parameter as it is written, but for comments.
fn parameter_text(soup: &ast::Soup) -> String {
    let text: String = soup
        .syntax()
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
        .filter(|token| token.kind() != SyntaxKind::COMMENT)
        .map(|token| token.text().to_string())
        .collect();
    collapse_whitespace(text.trim())
}

/// The name and kind of an operator declaration.
fn operator(
    decl: &ast::Declaration,
    op: &ast::OperatorIdentifier,
    position: OperatorPosition,
    form: String,
) -> (String, DocKind) {
    let meta = metadata_block(decl);
    let precedence = meta
        .as_ref()
        .and_then(extract_precedence)
        .unwrap_or(DEFAULT_PRECEDENCE);
    let right_associative = meta
        .as_ref()
        .and_then(|block| extract_block_text(block, keys::ASSOCIATES.name))
        .is_some_and(|text| text == "right");
    let info = OperatorInfo {
        position,
        form,
        precedence,
        right_associative,
    };
    (op.text().to_string(), DocKind::Operator(info))
}

/// The block in a unit's metadata.
pub(super) fn metadata_unit_block(unit: &Unit) -> Option<ast::Block> {
    match unit.meta()?.soup()?.unwrapped_singleton()? {
        ast::Element::Block(block) => Some(block),
        _ => None,
    }
}

/// The block in a declaration's metadata.
fn metadata_block(decl: &ast::Declaration) -> Option<ast::Block> {
    match decl.meta()?.soup()?.unwrapped_singleton()? {
        ast::Element::Block(block) => Some(block),
        _ => None,
    }
}

/// The value of `precedence:` in a metadata block: a number, or the name of
/// a level.
fn extract_precedence(block: &ast::Block) -> Option<i32> {
    let value = block_value(block, keys::PRECEDENCE.name)?.unwrapped_singleton()?;
    if let ast::Element::Lit(lit) = &value {
        if let Some(LiteralValue::Num(n)) = lit.value() {
            return n.text().parse().ok();
        }
    }
    named_precedence(&extract_block_text(block, keys::PRECEDENCE.name)?)
}

/// The name that a declaration's body consists of, if it is a single name.
fn alias_of(decl: &ast::Declaration) -> Option<String> {
    match decl.body()?.soup()?.unwrapped_singleton()? {
        ast::Element::Name(name) => Some(name.identifier()?.value().to_string()),
        _ => None,
    }
}

/// Extract doc string from a declaration's metadata.
///
/// Handles `` ` "text" `` and `` ` { doc: "text" } `` forms, for strings of
/// any kind.
fn extract_doc(decl: &ast::Declaration) -> Option<String> {
    doc_text(decl.meta()?.soup()?)
}

/// The doc string that a metadata expression gives.
fn doc_text(soup: ast::Soup) -> Option<String> {
    soup.unwrapped_elements()
        .into_iter()
        .find_map(|element| match element {
            ast::Element::Block(block) => {
                text_or_source(&block_value(&block, keys::DOC.name)?.unwrapped_singleton()?)
            }
            element => text_or_source(&element),
        })
}

/// The text of a string. Where it has something to calculate in it, which
/// is not known here, what is between its braces stays as it was written.
fn text_or_source(element: &ast::Element) -> Option<String> {
    written_text(element).or_else(|| match element {
        ast::Element::Lit(lit) => lit_to_str(lit),
        ast::Element::StringPattern(pattern) => source_text(pattern.chunks()),
        ast::Element::RawStringPattern(pattern) => source_text(pattern.chunks()),
        ast::Element::CStringPattern(pattern) => source_text(pattern.chunks()),
        _ => None,
    })
}

/// The chunks of a string as they were written, but for doubled braces.
fn source_text(chunks: impl Iterator<Item = ast::StringChunk>) -> Option<String> {
    Some(
        chunks
            .map(|chunk| match chunk {
                ast::StringChunk::LiteralContent(c) => c.value().unwrap_or_default().to_string(),
                ast::StringChunk::EscapedOpen(_) => "{".to_string(),
                ast::StringChunk::EscapedClose(_) => "}".to_string(),
                ast::StringChunk::Interpolation(i) => i.syntax().text().to_string(),
            })
            .collect(),
    )
}

/// Extract a string-valued metadata field by key from a metadata block.
///
/// Handles plain strings, c-strings (string patterns), and s-strings.
fn extract_meta_str(decl: &ast::Declaration, key: &str) -> Option<String> {
    let meta = decl.meta()?;
    let soup = meta.soup()?;
    for element in soup.unwrapped_elements() {
        if let ast::Element::Block(block) = element {
            if let Some(s) = extract_block_str(&block, key) {
                return Some(s);
            }
        }
    }
    None
}

/// Extract a string value for `key` from within a block.
pub(crate) fn extract_block_str(block: &ast::Block, key: &str) -> Option<String> {
    for inner_decl in block.declarations() {
        let head = inner_decl.head()?;
        if let DeclarationKind::Property(prop) = head.classify_declaration() {
            if prop.value() != key {
                continue;
            }
            let body = inner_decl.body()?;
            let body_soup = body.soup()?;
            for el in body_soup.elements() {
                match el {
                    ast::Element::Lit(lit) => {
                        if let Some(s) = lit_to_str(&lit) {
                            return Some(s);
                        }
                    }
                    ast::Element::StringPattern(sp) => {
                        return sp.plain_value();
                    }
                    _ => {}
                }
            }
        }
    }
    None
}

/// Extract a symbol name for `key` from within a block (e.g. `export: :internal`).
fn extract_block_sym(block: &ast::Block, key: &str) -> Option<String> {
    for inner_decl in block.declarations() {
        let head = inner_decl.head()?;
        if let DeclarationKind::Property(prop) = head.classify_declaration() {
            if prop.value() != key {
                continue;
            }
            let body = inner_decl.body()?;
            let body_soup = body.soup()?;
            for el in body_soup.elements() {
                if let ast::Element::Lit(lit) = el {
                    if let Some(LiteralValue::Sym(s)) = lit.value() {
                        return s.value().map(|v| v.to_string());
                    }
                }
            }
        }
    }
    None
}

/// The expression given for `key` in a block.
pub(super) fn block_value(block: &ast::Block, key: &str) -> Option<ast::Soup> {
    block
        .declarations()
        .find(|decl| {
            matches!(
                decl.head().map(|head| head.classify_declaration()),
                Some(DeclarationKind::Property(prop)) if prop.value() == key
            )
        })?
        .body()?
        .soup()
}

/// The value of `key` in a block if it is a string or a symbol, as `eu` reads
/// it. A type (`s"…"`) is neither.
pub(super) fn extract_block_text(block: &ast::Block, key: &str) -> Option<String> {
    let value = block_value(block, key)?.unwrapped_singleton()?;
    if let ast::Element::Lit(lit) = &value {
        if let Some(LiteralValue::Sym(s)) = lit.value() {
            return s.value().map(|v| v.to_string());
        }
    }
    written_text(&value)
}

/// Whether the value of `deprecated:` in a block deprecates, if it is there.
/// As in `extract_deprecation_spec`: `true` does and `false` does not; text
/// does, and so does what is still to be calculated; no other value counts.
fn extract_deprecated_flag(block: &ast::Block) -> Option<bool> {
    let value = block_value(block, keys::DEPRECATED.name)?;
    match value.unwrapped_singleton() {
        Some(ast::Element::Name(name)) => match name.identifier()?.text() {
            "false" => Some(false),
            "null" => None,
            _ => Some(true),
        },
        Some(ast::Element::Lit(lit)) => match lit.value()? {
            LiteralValue::Num(_) | LiteralValue::SStr(_) => None,
            _ => Some(true),
        },
        Some(ast::Element::List(_)) => None,
        _ => Some(true),
    }
}

/// Extract a string value from a `Literal` node, accepting Str and SStr.
fn lit_to_str(lit: &ast::Literal) -> Option<String> {
    match lit.value()? {
        LiteralValue::Str(s) => s.value().map(|v| v.to_string()),
        // s"..." type-data literals are accepted as annotation strings.
        LiteralValue::SStr(s) => s.value().map(|v| v.to_string()),
        _ => None,
    }
}

/// Extract deprecation information from metadata.
fn extract_deprecation(decl: &ast::Declaration) -> Option<DeprecationInfo> {
    match decl.meta()?.soup()?.unwrapped_singleton()? {
        // ` :deprecated shorthand
        ast::Element::Lit(lit) => {
            let Some(LiteralValue::Sym(s)) = lit.value() else {
                return None;
            };
            let (key, _) = s.value().and_then(keys::shorthand)?;
            (key == &keys::DEPRECATED).then_some(DeprecationInfo {
                message: None,
                replaced_by: None,
            })
        }
        ast::Element::Block(block) => {
            let message = extract_block_text(&block, keys::DEPRECATED.name);
            let replaced_by = extract_block_text(&block, keys::REPLACED_BY.name);
            // As in `extract_deprecation_spec`: `false` wins, and a
            // replacement alone is enough.
            extract_deprecated_flag(&block)
                .unwrap_or(replaced_by.is_some())
                .then_some(DeprecationInfo {
                    message,
                    replaced_by,
                })
        }
        _ => None,
    }
}

/// Extract visibility from metadata (`:internal`, `:suppress`, `export: :suppress`).
pub(crate) fn extract_visibility(decl: &ast::Declaration) -> DocVisibility {
    let meta = match decl.meta() {
        Some(m) => m,
        None => return DocVisibility::Normal,
    };
    let soup = match meta.soup() {
        Some(s) => s,
        None => return DocVisibility::Normal,
    };

    for element in soup.unwrapped_elements() {
        match element {
            ast::Element::Lit(lit) => {
                if let Some(LiteralValue::Sym(s)) = lit.value() {
                    match s.value().and_then(keys::shorthand) {
                        Some((_, ShorthandValue::Symbol("suppress"))) => {
                            return DocVisibility::Suppress
                        }
                        Some((_, ShorthandValue::Symbol("internal"))) => {
                            return DocVisibility::Internal
                        }
                        _ => {}
                    }
                }
            }
            ast::Element::Block(block) => {
                // `export:` key accepts a symbol value (:internal, :suppress)
                // or a string value ("internal", "suppress").
                if let Some(sym) = extract_block_sym(&block, keys::EXPORT.name) {
                    match sym.as_str() {
                        "suppress" => return DocVisibility::Suppress,
                        "internal" => return DocVisibility::Internal,
                        _ => {}
                    }
                } else if let Some(s) = extract_block_str(&block, keys::EXPORT.name) {
                    match s.as_str() {
                        "suppress" => return DocVisibility::Suppress,
                        "internal" => return DocVisibility::Internal,
                        _ => {}
                    }
                }
            }
            _ => {}
        }
    }
    DocVisibility::Normal
}

/// Extract see-also references from metadata.
///
/// Reads `see-also: [:fn-a, :fn-b]` from backtick block metadata.
/// The value is a eucalypt list (`Element::List`), not a block.
///
/// Uses early returns via helper to keep nesting shallow.
fn extract_see_also(decl: &ast::Declaration) -> Vec<String> {
    let meta = match decl.meta() {
        Some(m) => m,
        None => return vec![],
    };
    let soup = match meta.soup() {
        Some(s) => s,
        None => return vec![],
    };

    for element in soup.unwrapped_elements() {
        if let ast::Element::Block(block) = element {
            if let Some(refs) = extract_see_also_from_block(&block) {
                return refs;
            }
        }
    }
    vec![]
}

/// Extract see-also references from a single metadata block.
fn extract_see_also_from_block(block: &ast::Block) -> Option<Vec<String>> {
    for inner_decl in block.declarations() {
        let head = inner_decl.head()?;
        if let DeclarationKind::Property(prop) = head.classify_declaration() {
            if prop.value() != "see-also" {
                continue;
            }
            let body = inner_decl.body()?;
            let body_soup = body.soup()?;
            for el in body_soup.elements() {
                if let ast::Element::List(list) = el {
                    return Some(collect_symbol_refs(&list));
                }
            }
        }
    }
    None
}

/// Collect symbol names from a list literal.
fn collect_symbol_refs(list: &ast::List) -> Vec<String> {
    let mut refs = vec![];
    for item_soup in list.items() {
        for item_el in item_soup.elements() {
            if let ast::Element::Lit(lit) = item_el {
                if let Some(LiteralValue::Sym(s)) = lit.value() {
                    if let Some(n) = s.value() {
                        refs.push(n.to_string());
                    }
                }
            }
        }
    }
    refs
}

/// Extract child entries for namespace blocks.
///
/// Only `Property` declarations (i.e. `name: { ... }`) are treated as
/// namespace blocks whose inner declarations become documented children.
/// Function declarations whose bodies happen to contain a block literal
/// (e.g. for scoping helpers via block-dot) are explicitly excluded, so
/// internal helper bindings do not leak into the public documentation.
fn extract_children(decl: &ast::Declaration) -> Vec<DocEntry> {
    let body = match decl.body() {
        Some(b) => b,
        None => return vec![],
    };
    let soup = match body.soup() {
        Some(s) => s,
        None => return vec![],
    };

    // Only property declarations create namespace blocks; function bodies
    // that contain block literals (e.g. `f(x): { helpers }.result`) are
    // implementation details and must not expose their internal bindings.
    let namespace: String = match decl.head() {
        Some(h) => match h.classify_declaration() {
            DeclarationKind::Property(id) => id.text().to_string(),
            _ => return vec![],
        },
        None => return vec![],
    };

    if !is_namespace_body(&soup) {
        return vec![];
    }

    let mut children = vec![];
    for element in soup.elements() {
        if let ast::Element::Block(block) = element {
            for inner_decl in block.declarations() {
                for mut child in entries_from_declaration(&inner_decl) {
                    // A nested member is only a sub-namespace when it, or
                    // some public member within it, is documented (scoping
                    // blocks have no children already). Undocumented plain
                    // data blocks stay opaque.
                    if !has_docs(&child) {
                        child.children.clear();
                    }
                    qualify_namespace(&mut child, &namespace);
                    children.push(child);
                }
            }
        }
    }
    children
}

/// Whether `entry` or any of its retained members, at any depth, is public
/// and carries a doc string. A doc string on a non-public member is never
/// rendered, so it does not make its block a namespace.
fn has_docs(entry: &DocEntry) -> bool {
    entry.is_public() && (entry.doc.is_some() || entry.children.iter().any(has_docs))
}

/// Whether a declaration body defines a namespace: it ends in a block
/// literal (`ns: { .. }`, or `io: monad{..} { .. }`) that is not the target
/// of a lookup. A scoping block is an implementation detail and exposes
/// nothing, whether the body goes on past the block
/// (`m: { helper: 1  result: helper }.result`) or ends in a block looked up
/// in it (`m: { helper: 1 }.{ r: helper }`).
fn is_namespace_body(soup: &ast::Soup) -> bool {
    let els: Vec<ast::Element> = soup.elements().collect();
    match els.as_slice() {
        [.., before, ast::Element::Block(_)] => !is_dot(before),
        [ast::Element::Block(_)] => true,
        _ => false,
    }
}

/// Whether an element is the lookup operator `.`.
fn is_dot(el: &ast::Element) -> bool {
    matches!(el, ast::Element::Name(n)
        if n.identifier().is_some_and(|id| id.text() == "."))
}

/// Set `entry`'s namespace to `ns`, and its own children's to `ns.entry`,
/// recursively, so nested blocks carry their full dotted path.
fn qualify_namespace(entry: &mut DocEntry, ns: &str) {
    entry.namespace = Some(ns.to_string());
    let inner = format!("{ns}.{}", entry.name);
    for child in &mut entry.children {
        qualify_namespace(child, &inner);
    }
}

/// Collapse runs of whitespace (including newlines from wrapped source
/// strings) into single spaces.
pub(crate) fn collapse_whitespace(s: &str) -> String {
    s.split_whitespace().collect::<Vec<_>>().join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    fn declarations(source: &str) -> Vec<ast::Declaration> {
        parse_unit(source).tree().declarations().collect()
    }

    /// The same rule as `eu` itself uses to warn (`extract_deprecation_spec`).
    #[test]
    fn deprecation_as_eu_reads_it() {
        let found: Vec<Option<(Option<String>, Option<String>)>> = declarations(
            "` :deprecated\na: 1\n\
             ` { deprecated: true }\nb: 1\n\
             ` { deprecated: \"why\" replaced-by: \"x\" }\nc: 1\n\
             ` { replaced-by: \"x\" }\nd: 1\n\
             ` { deprecated: false replaced-by: \"x\" }\ne: 1\n\
             ` { replaced-by: :x }\nf: 1\n\
             ` { deprecated: :why }\ng: 1\n\
             ` { deprecated: \"a {{b}}\" }\nh: 1\n\
             ` { deprecated: \"a {b}\" }\ni: 1\n\
             ` { deprecated: 3 }\nj: 1\n",
        )
        .iter()
        .map(|decl| extract_deprecation(decl).map(|d| (d.message, d.replaced_by)))
        .collect();
        let x = Some("x".to_string());
        assert_eq!(
            found,
            vec![
                Some((None, None)),
                Some((None, None)),
                Some((Some("why".to_string()), x.clone())),
                Some((None, x.clone())),
                None,
                Some((None, x)),
                Some((Some("why".to_string()), None)),
                Some((Some("a {b}".to_string()), None)),
                Some((None, None)),
                None,
            ]
        );
    }

    #[test]
    fn a_pattern_gives_an_entry_for_each_name() {
        let source = "` { doc: \"Both ends.\" }\n[start, {at: end}]: 1\n";
        let entries: Vec<(String, String)> = declarations(source)
            .iter()
            .flat_map(entries_from_declaration)
            .filter_map(|entry| Some((entry.name, entry.doc?)))
            .collect();
        let entry = |name: &str| (name.to_string(), "Both ends.".to_string());
        assert_eq!(entries, [entry("start"), entry("end")]);
    }
}
