//! Symbol table for LSP semantic features.
//!
//! Collects declaration information from parsed eucalypt files to
//! support go-to-definition, hover, completion, and find-references.
//! Symbols are gathered from multiple sources with defined priority:
//!
//! 1. Local scope (same block / file)
//! 2. Imported file declarations
//! 3. lsp-context file declarations
//! 4. Prelude declarations

use crate::syntax::rowan::ast::{
    AstToken, Block, Declaration, DeclarationKind, HasSoup, NormalIdentifier, Unit,
};
use lsp_types::Url;
use rowan::ast::AstNode;
use std::collections::HashMap;

use super::diagnostics::LineIndex;

/// The kind of a symbol declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DeclKind {
    Property,
    Function { arity: usize },
    Operator { fixity: String },
}

/// The mode of a bracket pair definition.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BracketMode {
    /// Expression mode: `⟦ expr ⟧`
    Expression,
    /// Block mode: `⟦ x: 1, y: 2 ⟧` (declared with `⟦{}⟧: ...`)
    Block,
}

/// The source of a symbol — determines resolution priority.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum SymbolSource {
    /// Declaration in the current file
    Local,
    /// Declaration from an imported file
    Import,
    /// Declaration from an lsp-context co-input
    Context,
    /// Declaration from the prelude
    Prelude,
}

/// Information about a single declared symbol.
#[derive(Debug, Clone)]
pub struct SymbolInfo {
    /// The symbol's name
    pub name: String,
    /// What kind of declaration
    pub kind: DeclKind,
    /// Source priority for resolution
    pub source: SymbolSource,
    /// URI of the file containing the declaration
    pub uri: Url,
    /// Full range of the declaration
    pub range: lsp_types::Range,
    /// Range of the declaration name (for selection)
    pub selection_range: lsp_types::Range,
    /// Documentation from `` ` { doc: "..." } `` metadata
    pub documentation: Option<String>,
    /// Type annotation from `` ` { type: "..." } `` metadata
    pub type_annotation: Option<String>,
    /// Type definition name from `` ` { type-def: "..." } `` metadata
    pub type_def: Option<String>,
    /// Monadic wrapper type from `` ` { monad: "..." } `` metadata.
    /// `None` for non-monads and untyped (`monad: true`) monads.
    pub monad_type: Option<String>,
    /// Whether this is a monad namespace (`monad: true` or `monad: "type"`).
    pub is_monad: bool,
    /// Parameter names for functions
    pub parameters: Vec<String>,
    /// Child symbols (for namespace blocks)
    pub children: Vec<SymbolInfo>,
    /// Whether the value is one block that is written out, so that it holds
    /// nothing but its `children`.
    pub is_whole: bool,
    /// If this is a bracket pair definition, its open/close chars (e.g. `"⟦⟧"`).
    pub bracket_pair_name: Option<String>,
    /// Mode of the bracket pair definition (expression or block).
    pub bracket_mode: Option<BracketMode>,
}

/// A symbol table collecting declarations from multiple sources.
#[derive(Debug, Default)]
pub struct SymbolTable {
    /// Top-level symbols indexed by name
    symbols: HashMap<String, Vec<SymbolInfo>>,
}

impl SymbolTable {
    pub fn new() -> Self {
        Self::default()
    }

    /// Add a symbol to the table.
    pub fn add(&mut self, symbol: SymbolInfo) {
        self.symbols
            .entry(symbol.name.clone())
            .or_default()
            .push(symbol);
    }

    /// Look up symbols by name, ordered by source priority (local first).
    pub fn lookup(&self, name: &str) -> Vec<&SymbolInfo> {
        let mut results: Vec<&SymbolInfo> = self
            .symbols
            .get(name)
            .map(|v| v.iter().collect())
            .unwrap_or_default();
        results.sort_by_key(|s| s.source.clone());
        results
    }

    /// Look up a qualified name like `str.split`.
    ///
    /// Resolves the first component, then searches its children for
    /// the second component.
    pub fn lookup_qualified(&self, prefix: &str, member: &str) -> Vec<&SymbolInfo> {
        self.symbols
            .get(prefix)
            .into_iter()
            .flat_map(|syms| {
                syms.iter()
                    .flat_map(|s| s.children.iter().filter(|c| c.name == member))
            })
            .collect()
    }

    /// Return all symbols, for completion.
    pub fn all_symbols(&self) -> impl Iterator<Item = &SymbolInfo> {
        self.symbols.values().flat_map(|v| v.iter())
    }

    /// Return all top-level symbol names.
    pub fn all_names(&self) -> impl Iterator<Item = &str> {
        self.symbols.keys().map(|s| s.as_str())
    }

    /// Return all monad namespace symbols (those with `monad:` metadata).
    ///
    /// Used by the completion provider to offer monad tags after `{ :`.
    pub fn monad_namespaces(&self) -> impl Iterator<Item = &SymbolInfo> {
        self.symbols
            .values()
            .flat_map(|v| v.iter())
            .filter(|sym| sym.is_monad)
    }

    /// Find qualified names for an unresolved identifier.
    ///
    /// Searches the children of all top-level namespace symbols to
    /// find entries matching `name`. Returns pairs of
    /// `(qualified_name, symbol_info)` like `("str.split", &SymbolInfo)`.
    pub fn find_qualified_matches(&self, name: &str) -> Vec<(String, &SymbolInfo)> {
        let mut matches = Vec::new();
        for syms in self.symbols.values() {
            for sym in syms {
                for child in &sym.children {
                    if child.name == name {
                        matches.push((format!("{}.{}", sym.name, child.name), child));
                    }
                }
            }
        }
        matches
    }

    /// Populate the symbol table from a parsed unit.
    pub fn add_from_unit(
        &mut self,
        unit: &Unit,
        source_text: &str,
        uri: &Url,
        source: SymbolSource,
    ) {
        let lines = &LineIndex::new(source_text);
        for decl in unit.declarations() {
            if let Some(sym) = symbol_from_declaration(&decl, lines, uri, &source) {
                self.add(sym);
            }
        }
    }

    /// Populate from a block's declarations (for namespace traversal).
    pub fn add_from_block(
        &mut self,
        block: &Block,
        source_text: &str,
        uri: &Url,
        source: SymbolSource,
    ) {
        let lines = &LineIndex::new(source_text);
        for decl in block.declarations() {
            if let Some(sym) = symbol_from_declaration(&decl, lines, uri, &source) {
                self.add(sym);
            }
        }
    }
}

/// The label for one parameter position of a function declaration.
///
/// A plain name parameter gives its identifier. Any other parameter — a
/// list (`[i, j]`), head/tail (`[x : xs]`) or block (`{x, y}`)
/// destructuring pattern — gives the pattern's source text, with comments
/// dropped and whitespace runs collapsed to one space. Every position gets
/// a label, so positional consumers (parameter inlay hints) stay aligned
/// and the arity counts every parameter.
fn parameter_label(soup: &crate::syntax::rowan::ast::Soup) -> String {
    use crate::syntax::rowan::kind::SyntaxKind;

    if let Some(crate::syntax::rowan::ast::Element::Name(n)) = soup.singleton() {
        if let Some(id) = n.identifier() {
            return id.text().to_string();
        }
    }

    let mut label = String::new();
    let mut pending_space = false;
    for token in soup
        .syntax()
        .descendants_with_tokens()
        .filter_map(|e| e.into_token())
    {
        match token.kind() {
            SyntaxKind::WHITESPACE | SyntaxKind::COMMENT => pending_space = true,
            _ => {
                if pending_space && !label.is_empty() {
                    label.push(' ');
                }
                pending_space = false;
                label.push_str(token.text());
            }
        }
    }
    label
}

/// Extract a symbol from a declaration.
fn symbol_from_declaration(
    decl: &Declaration,
    lines: &LineIndex,
    uri: &Url,
    source: &SymbolSource,
) -> Option<SymbolInfo> {
    let head = decl.head()?;
    let kind = head.classify_declaration();

    let (name, decl_kind, parameters, bracket_pair_name, bracket_mode) = match &kind {
        DeclarationKind::Property(id) => (
            normal_id_name(id),
            DeclKind::Property,
            Vec::new(),
            None,
            None,
        ),
        DeclarationKind::Function(id, args) => {
            let params: Vec<String> = args.items().map(|soup| parameter_label(&soup)).collect();
            let arity = params.len();
            (
                normal_id_name(id),
                DeclKind::Function { arity },
                params,
                None,
                None,
            )
        }
        DeclarationKind::Nullary(_, op) => (
            op.text().to_string(),
            DeclKind::Operator {
                fixity: "nullary".to_string(),
            },
            Vec::new(),
            None,
            None,
        ),
        DeclarationKind::Prefix(_, op, _) => (
            op.text().to_string(),
            DeclKind::Operator {
                fixity: "prefix".to_string(),
            },
            Vec::new(),
            None,
            None,
        ),
        DeclarationKind::Postfix(_, _, op) => (
            op.text().to_string(),
            DeclKind::Operator {
                fixity: "postfix".to_string(),
            },
            Vec::new(),
            None,
            None,
        ),
        DeclarationKind::Binary(_, _, op, _) => (
            op.text().to_string(),
            DeclKind::Operator {
                fixity: "binary".to_string(),
            },
            Vec::new(),
            None,
            None,
        ),
        DeclarationKind::BracketPair(_, bracket_expr, _) => {
            let pair_name = bracket_expr.bracket_pair_name();
            let name = pair_name.clone().unwrap_or_else(|| "bracket".to_string());
            (
                name,
                DeclKind::Function { arity: 1 },
                Vec::new(),
                pair_name,
                Some(BracketMode::Expression),
            )
        }
        DeclarationKind::BracketBlockDef(_, bracket_expr) => {
            let pair_name = bracket_expr.bracket_pair_name();
            let name = pair_name.clone().unwrap_or_else(|| "bracket".to_string());
            (
                name,
                DeclKind::Function { arity: 0 },
                Vec::new(),
                pair_name,
                Some(BracketMode::Block),
            )
        }
        DeclarationKind::MalformedHead(_) => return None,
    };

    let range = lines.range(decl.syntax().text_range());
    let selection_range = lines.range(
        super::scope::declared_name(&head)
            .map_or_else(|| head.syntax().text_range(), |name| name.text_range()),
    );
    let documentation = extract_documentation(decl);
    let type_annotation = extract_type_annotation(decl);
    let type_def = extract_meta_string(decl, "type-def");
    let (is_monad, monad_type) = extract_monad_metadata(decl);
    let children = extract_children(decl, lines, uri, source);

    let is_whole = decl_kind == DeclKind::Property && super::resolve::is_whole_block(decl);

    Some(SymbolInfo {
        name,
        kind: decl_kind,
        source: source.clone(),
        uri: uri.clone(),
        range,
        selection_range,
        documentation,
        type_annotation,
        type_def,
        monad_type,
        is_monad,
        parameters,
        children,
        is_whole,
        bracket_pair_name,
        bracket_mode,
    })
}

/// Extract documentation from declaration metadata.
///
/// Looks for `` ` { doc: "..." } `` in the declaration's metadata.
fn extract_documentation(decl: &Declaration) -> Option<String> {
    let meta = decl.meta()?;
    let soup = meta.soup()?;

    for element in soup.elements() {
        match element {
            // Block form: ` { doc: "..." }
            crate::syntax::rowan::ast::Element::Block(block) => {
                for inner_decl in block.declarations() {
                    if let Some(head) = inner_decl.head() {
                        if let DeclarationKind::Property(prop) = head.classify_declaration() {
                            if prop.text() == "doc" {
                                if let Some(body) = inner_decl.body() {
                                    if let Some(body_soup) = body.soup() {
                                        for el in body_soup.elements() {
                                            if let crate::syntax::rowan::ast::Element::Lit(lit) = el
                                            {
                                                if let Some(
                                                    crate::syntax::rowan::ast::LiteralValue::Str(s),
                                                ) = lit.value()
                                                {
                                                    return s.value().map(|v| v.to_string());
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
            // Bare string form: ` "docstring"
            crate::syntax::rowan::ast::Element::Lit(lit) => {
                if let Some(crate::syntax::rowan::ast::LiteralValue::Str(s)) = lit.value() {
                    return s.value().map(|v| v.to_string());
                }
            }
            _ => {}
        }
    }
    None
}

/// Extract a type annotation from declaration metadata.
///
/// Looks for `` ` { type: "..." } `` in the declaration's metadata.
fn extract_type_annotation(decl: &Declaration) -> Option<String> {
    extract_meta_string(decl, "type")
}

/// Extract a string-valued metadata field by key name.
///
/// Handles both plain string literals and string patterns (which
/// contain escaped braces like `"{{ ... }}"`).
fn extract_meta_string(decl: &Declaration, key: &str) -> Option<String> {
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
                                        match el {
                                            crate::syntax::rowan::ast::Element::Lit(lit) => {
                                                if let Some(
                                                    crate::syntax::rowan::ast::LiteralValue::Str(s),
                                                ) = lit.value()
                                                {
                                                    return s.value().map(|v| v.to_string());
                                                }
                                                // type: s"..." (type-data s-string)
                                                if let Some(
                                                    crate::syntax::rowan::ast::LiteralValue::SStr(
                                                        s,
                                                    ),
                                                ) = lit.value()
                                                {
                                                    return s.value().map(|v| v.to_string());
                                                }
                                            }
                                            crate::syntax::rowan::ast::Element::StringPattern(
                                                sp,
                                            ) => {
                                                return sp.plain_value();
                                            }
                                            _ => {}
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

/// Whether `decl` declares a monad: it has a `monad:` field in its metadata.
pub(super) fn is_monad(decl: &Declaration) -> bool {
    extract_monad_metadata(decl).0
}

/// Extract monad metadata from a declaration.
///
/// Returns `(is_monad, monad_type)`:
/// - `(false, None)` — no `monad:` field
/// - `(true, None)` — `monad: true` (untyped)
/// - `(true, Some(type_str))` — `monad: "[a]"` or similar (typed)
fn extract_monad_metadata(decl: &Declaration) -> (bool, Option<String>) {
    let meta = match decl.meta() {
        Some(m) => m,
        None => return (false, None),
    };
    let soup = match meta.soup() {
        Some(s) => s,
        None => return (false, None),
    };

    for element in soup.elements() {
        if let crate::syntax::rowan::ast::Element::Block(block) = element {
            for inner_decl in block.declarations() {
                if let Some(head) = inner_decl.head() {
                    if let DeclarationKind::Property(prop) = head.classify_declaration() {
                        if prop.text() == "monad" {
                            if let Some(body) = inner_decl.body() {
                                if let Some(body_soup) = body.soup() {
                                    for el in body_soup.elements() {
                                        // monad: "type" (simple string)
                                        if let crate::syntax::rowan::ast::Element::Lit(lit) = &el {
                                            if let Some(
                                                crate::syntax::rowan::ast::LiteralValue::Str(s),
                                            ) = lit.value()
                                            {
                                                return (true, s.value().map(|v| v.to_string()));
                                            }
                                            // monad: s"type" (type-data s-string)
                                            if let Some(
                                                crate::syntax::rowan::ast::LiteralValue::SStr(s),
                                            ) = lit.value()
                                            {
                                                return (true, s.value().map(|v| v.to_string()));
                                            }
                                        }
                                        // monad: "{{...}}" (string pattern with escapes)
                                        if let crate::syntax::rowan::ast::Element::StringPattern(
                                            pat,
                                        ) = &el
                                        {
                                            if let Some(s) = pat.plain_value() {
                                                return (true, Some(s));
                                            }
                                        }
                                        // monad: true (untyped)
                                        if let crate::syntax::rowan::ast::Element::Name(n) = &el {
                                            if let Some(id) = n.identifier() {
                                                if id.text() == "true" {
                                                    return (true, None);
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
    }
    (false, None)
}

/// Extract child symbols from a declaration's body block.
///
/// If the declaration body is a single block, extract its declarations
/// as child symbols (used for namespace blocks like `str.` or `io.`).
fn extract_children(
    decl: &Declaration,
    lines: &LineIndex,
    uri: &Url,
    source: &SymbolSource,
) -> Vec<SymbolInfo> {
    let body = match decl.body() {
        Some(b) => b,
        None => return vec![],
    };
    let soup = match body.soup() {
        Some(s) => s,
        None => return vec![],
    };

    let mut children = vec![];
    for element in soup.elements() {
        if let crate::syntax::rowan::ast::Element::Block(block) = element {
            for inner_decl in block.declarations() {
                if let Some(sym) = symbol_from_declaration(&inner_decl, lines, uri, source) {
                    children.push(sym);
                }
            }
        }
    }
    children
}

/// Extract the name text from a NormalIdentifier.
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

/// Parse the prelude source and extract symbols.
pub fn prelude_symbols(prelude_uri: &Url) -> SymbolTable {
    let prelude_source = crate::driver::resources::Resources::default()
        .get("prelude")
        .cloned()
        .unwrap_or_default();

    let parse = crate::syntax::rowan::parse_unit(&prelude_source);
    let unit = parse.tree();

    let mut table = SymbolTable::new();
    table.add_from_unit(&unit, &prelude_source, prelude_uri, SymbolSource::Prelude);
    table
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    fn test_uri() -> Url {
        Url::parse("file:///test/file.eu").unwrap()
    }

    #[test]
    fn test_property_symbol() {
        let source = "x: 1\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("x");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].kind, DeclKind::Property);
        assert_eq!(results[0].source, SymbolSource::Local);
    }

    #[test]
    fn test_function_symbol() {
        let source = "f(x, y): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("f");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].kind, DeclKind::Function { arity: 2 });
        assert_eq!(results[0].parameters, vec!["x", "y"]);
    }

    fn function_params(source: &str, name: &str) -> (DeclKind, Vec<String>) {
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);
        let results = table.lookup(name);
        assert_eq!(results.len(), 1, "one symbol for {name}");
        (results[0].kind.clone(), results[0].parameters.clone())
    }

    #[test]
    fn test_function_list_destructuring_params_keep_positions() {
        let (kind, params) = function_params("f([a, b], g, x): x\n", "f");
        assert_eq!(kind, DeclKind::Function { arity: 3 });
        assert_eq!(params, vec!["[a, b]", "g", "x"]);
    }

    #[test]
    fn test_function_block_destructuring_params_keep_positions() {
        let (kind, params) = function_params("f(n, {x, y}, z): z\n", "f");
        assert_eq!(kind, DeclKind::Function { arity: 3 });
        assert_eq!(params, vec!["n", "{x, y}", "z"]);
    }

    #[test]
    fn test_function_head_tail_param() {
        let (kind, params) = function_params("f([x : xs], acc): acc\n", "f");
        assert_eq!(kind, DeclKind::Function { arity: 2 });
        assert_eq!(params, vec!["[x : xs]", "acc"]);
    }

    #[test]
    fn test_function_only_destructuring_params() {
        let (kind, params) = function_params("f([i, j], {k}): i\n", "f");
        assert_eq!(kind, DeclKind::Function { arity: 2 });
        assert_eq!(params, vec!["[i, j]", "{k}"]);
    }

    #[test]
    fn test_function_multiline_pattern_label_is_collapsed() {
        let source = "f([a, # first\n    b],\n  c): c\n";
        let (kind, params) = function_params(source, "f");
        assert_eq!(kind, DeclKind::Function { arity: 2 });
        assert_eq!(params, vec!["[a, b]", "c"]);
    }

    #[test]
    fn test_operator_symbol() {
        let source = "(x + y): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("+");
        assert_eq!(results.len(), 1);
        assert_eq!(
            results[0].kind,
            DeclKind::Operator {
                fixity: "binary".to_string()
            }
        );
    }

    #[test]
    fn test_source_priority() {
        let source = "x: 1\n";
        let parse = parse_unit(source);
        let unit = parse.tree();

        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Prelude);
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("x");
        assert_eq!(results.len(), 2);
        // Local should come first
        assert_eq!(results[0].source, SymbolSource::Local);
        assert_eq!(results[1].source, SymbolSource::Prelude);
    }

    #[test]
    fn test_nested_block_children() {
        let source = "ns: { inner: 1 f(x): x }\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("ns");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].children.len(), 2);
        assert_eq!(results[0].children[0].name, "inner");
        assert_eq!(results[0].children[1].name, "f");
    }

    #[test]
    fn test_qualified_lookup() {
        let source = "ns: { inner: 1 f(x): x }\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup_qualified("ns", "inner");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].name, "inner");
    }

    #[test]
    fn test_documentation_extraction() {
        let source = "` { doc: \"helper function\" }\nf(x): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("f");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].documentation.as_deref(), Some("helper function"));
    }

    #[test]
    fn test_all_names() {
        let source = "x: 1\ny: 2\nf(a): a\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let mut names: Vec<&str> = table.all_names().collect();
        names.sort();
        assert_eq!(names, vec!["f", "x", "y"]);
    }

    #[test]
    fn test_prelude_symbols() {
        let uri = Url::parse("file:///prelude").unwrap();
        let table = prelude_symbols(&uri);

        // Prelude should contain common functions
        let map = table.lookup("map");
        assert!(!map.is_empty(), "prelude should contain 'map'");

        let filter = table.lookup("filter");
        assert!(!filter.is_empty(), "prelude should contain 'filter'");
    }

    #[test]
    fn test_type_annotation_extraction() {
        let source = "` { type: \"number -> number\" }\nf(x): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("f");
        assert_eq!(results.len(), 1);
        assert_eq!(
            results[0].type_annotation.as_deref(),
            Some("number -> number")
        );
    }

    #[test]
    fn test_type_annotation_absent_when_no_type_metadata() {
        let source = "` { doc: \"some doc\" }\nf(x): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("f");
        assert_eq!(results.len(), 1);
        assert!(
            results[0].type_annotation.is_none(),
            "no type annotation should be present when only doc: is given"
        );
    }

    #[test]
    fn test_type_and_doc_both_extracted() {
        let source = "` { doc: \"A function\" type: \"string -> string\" }\ng(s): s\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("g");
        assert_eq!(results.len(), 1);
        assert_eq!(results[0].documentation.as_deref(), Some("A function"));
        assert_eq!(
            results[0].type_annotation.as_deref(),
            Some("string -> string")
        );
    }

    #[test]
    fn test_type_def_and_type_multiline() {
        let source =
            "` {\n  type-def: \"Assembly\"\n  type: \"{{ block: block }}\"\n}\nFoo: { x: 1 }\n";
        let parse = parse_unit(source);
        let unit = parse.tree();

        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("Foo");
        assert_eq!(results.len(), 1, "should find Foo");
        assert_eq!(
            results[0].type_def.as_deref(),
            Some("Assembly"),
            "should extract type-def"
        );
        assert_eq!(
            results[0].type_annotation.as_deref(),
            Some("{ block: block }"),
            "should extract type (escaped braces resolved), got: {:?}",
            results[0].type_annotation
        );
    }

    #[test]
    fn test_monad_typed_metadata() {
        let source = "` { monad: \"[a]\" }\nfor: 1\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("for");
        assert_eq!(results.len(), 1);
        assert!(results[0].is_monad, "should be marked as monad");
        assert_eq!(results[0].monad_type.as_deref(), Some("[a]"));
    }

    #[test]
    fn test_monad_typed_s_string_metadata() {
        let source = "` { monad: s\"[a]\" }\nfor: 1\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("for");
        assert_eq!(results.len(), 1);
        assert!(
            results[0].is_monad,
            "s-string monad should be marked as monad"
        );
        assert_eq!(
            results[0].monad_type.as_deref(),
            Some("[a]"),
            "s-string monad type should be extracted"
        );
    }

    #[test]
    fn test_monad_untyped_metadata() {
        let source = "` { monad: true }\nmy_monad: 1\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let results = table.lookup("my_monad");
        assert_eq!(results.len(), 1);
        assert!(results[0].is_monad, "should be marked as monad");
        assert!(results[0].monad_type.is_none(), "untyped monad has no type");
    }

    #[test]
    fn test_monad_namespaces() {
        let source = "` { monad: \"[a]\" }\nfor: 1\n` { monad: true }\nlet: 2\nx: 3\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let mut table = SymbolTable::new();
        table.add_from_unit(&unit, source, &test_uri(), SymbolSource::Local);

        let monad_names: Vec<&str> = table.monad_namespaces().map(|s| s.name.as_str()).collect();
        assert!(monad_names.contains(&"for"), "should include for");
        assert!(monad_names.contains(&"let"), "should include let");
        assert!(!monad_names.contains(&"x"), "should not include x");
    }
}
