//! Extract document symbols from the Rowan syntax tree.
//!
//! Walks the parsed `Unit` to produce `DocumentSymbol` items for
//! the outline view. Declarations become symbols with appropriate
//! kinds (property, function, operator). Nested blocks produce
//! nested symbol hierarchies.

use crate::syntax::rowan::ast::{
    AstToken, Block, Declaration, DeclarationKind, HasSoup, NormalIdentifier, Unit,
};
use lsp_types::{DocumentSymbol, SymbolKind};
use rowan::ast::AstNode;

use super::diagnostics::LineIndex;

/// Extract document symbols from a parsed unit.
pub fn document_symbols(source: &str, unit: &Unit) -> Vec<DocumentSymbol> {
    let lines = &LineIndex::new(source);
    unit.declarations()
        .flat_map(|decl| declaration_symbols(lines, &decl))
        .collect()
}

/// Convert a declaration to document symbols: one, but for a pattern, which has
/// one for each name in it. What is nested in its value goes under the first.
fn declaration_symbols(lines: &LineIndex, decl: &Declaration) -> Vec<DocumentSymbol> {
    let kind = decl.head().map(|head| head.classify_declaration());
    if !matches!(kind, Some(DeclarationKind::Destructure(_))) {
        return declaration_symbol(lines, decl).into_iter().collect();
    }
    let mut children = Some(nested_block_symbols(lines, decl)).filter(|c| !c.is_empty());
    let names = super::scope::declared_names(decl);
    names
        .iter()
        .map(|name| {
            #[allow(deprecated)]
            DocumentSymbol {
                name: super::scope::name_text(name)
                    .unwrap_or_default()
                    .to_string(),
                detail: None,
                kind: SymbolKind::PROPERTY,
                tags: None,
                deprecated: None,
                range: lines.range(decl.syntax().text_range()),
                selection_range: lines.range(name.text_range()),
                children: children.take(),
            }
        })
        .collect()
}

/// Convert a declaration of one name to a document symbol, recursing into nested blocks.
fn declaration_symbol(lines: &LineIndex, decl: &Declaration) -> Option<DocumentSymbol> {
    let head = decl.head()?;
    let kind = head.classify_declaration();

    let (name, symbol_kind, detail) = match &kind {
        DeclarationKind::Property(id) => (normal_id_name(id), SymbolKind::PROPERTY, None),
        DeclarationKind::Function(id, args) => {
            let param_count = args.items().count();
            let detail = format!(
                "{param_count} parameter{}",
                if param_count == 1 { "" } else { "s" }
            );
            (normal_id_name(id), SymbolKind::FUNCTION, Some(detail))
        }
        DeclarationKind::Nullary(_, op) => (
            op.text().to_string(),
            SymbolKind::OPERATOR,
            Some("nullary".to_string()),
        ),
        DeclarationKind::Prefix(_, op, _) => (
            op.text().to_string(),
            SymbolKind::OPERATOR,
            Some("prefix".to_string()),
        ),
        DeclarationKind::Postfix(_, _, op) => (
            op.text().to_string(),
            SymbolKind::OPERATOR,
            Some("postfix".to_string()),
        ),
        DeclarationKind::Binary(_, _, op, _) => (
            op.text().to_string(),
            SymbolKind::OPERATOR,
            Some("binary".to_string()),
        ),
        DeclarationKind::BracketPair(_, bracket_expr, _) => {
            let name = bracket_expr
                .bracket_pair_name()
                .unwrap_or_else(|| "bracket".to_string());
            (name, SymbolKind::FUNCTION, Some("bracket pair".to_string()))
        }
        DeclarationKind::BracketBlockDef(_, bracket_expr) => {
            let name = bracket_expr
                .bracket_pair_name()
                .unwrap_or_else(|| "bracket".to_string());
            (
                name,
                SymbolKind::FUNCTION,
                Some("bracket block def".to_string()),
            )
        }
        DeclarationKind::Destructure(_) | DeclarationKind::MalformedHead(_) => return None,
    };

    let range = lines.range(decl.syntax().text_range());
    let selection_range = lines.range(head.syntax().text_range());

    // Recurse into nested blocks in the declaration body
    let children = nested_block_symbols(lines, decl);

    #[allow(deprecated)]
    Some(DocumentSymbol {
        name,
        detail,
        kind: symbol_kind,
        tags: None,
        deprecated: None,
        range,
        selection_range,
        children: if children.is_empty() {
            None
        } else {
            Some(children)
        },
    })
}

/// Extract the name text from a NormalIdentifier.
fn normal_id_name(id: &NormalIdentifier) -> String {
    match id {
        NormalIdentifier::UnquotedIdentifier(u) => u.text().to_string(),
        NormalIdentifier::SingleQuoteIdentifier(s) => {
            // Strip surrounding quotes for display
            let text = s.text();
            text.strip_prefix('\'')
                .and_then(|t| t.strip_suffix('\''))
                .unwrap_or(text)
                .to_string()
        }
    }
}

/// Find nested block symbols within a declaration's body.
fn nested_block_symbols(lines: &LineIndex, decl: &Declaration) -> Vec<DocumentSymbol> {
    let body = match decl.body() {
        Some(b) => b,
        None => return vec![],
    };

    let soup = match body.soup() {
        Some(s) => s,
        None => return vec![],
    };

    // Look for block elements in the body soup
    let mut symbols = vec![];
    for element in soup.elements() {
        if let crate::syntax::rowan::ast::Element::Block(block) = element {
            symbols.extend(block_symbols(lines, &block));
        }
    }
    symbols
}

/// Extract symbols from a block's declarations.
fn block_symbols(lines: &LineIndex, block: &Block) -> Vec<DocumentSymbol> {
    block
        .declarations()
        .flat_map(|decl| declaration_symbols(lines, &decl))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    /// Positions come from one line index for the whole document, in well
    /// under a second. An index for each symbol takes about half a minute.
    #[test]
    fn symbols_of_a_long_document_are_quick() {
        let source: String = (0..8_000).map(|i| format!("a{i}: 1\n")).collect();
        let unit = parse_unit(&source).tree();
        let start = std::time::Instant::now();
        assert_eq!(document_symbols(&source, &unit).len(), 8_000);
        let taken = start.elapsed();
        assert!(taken.as_secs() < 5, "{taken:?}");
    }

    #[test]
    fn simple_properties() {
        let source = "x: 1\ny: 2\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert_eq!(symbols.len(), 2);
        assert_eq!(symbols[0].name, "x");
        assert_eq!(symbols[0].kind, SymbolKind::PROPERTY);
        assert_eq!(symbols[1].name, "y");
    }

    #[test]
    fn function_declaration() {
        let source = "f(x, y): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert_eq!(symbols.len(), 1);
        assert_eq!(symbols[0].name, "f");
        assert_eq!(symbols[0].kind, SymbolKind::FUNCTION);
        assert_eq!(symbols[0].detail.as_deref(), Some("2 parameters"));
    }

    #[test]
    fn operator_declaration() {
        let source = "(x + y): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert_eq!(symbols.len(), 1);
        assert_eq!(symbols[0].name, "+");
        assert_eq!(symbols[0].kind, SymbolKind::OPERATOR);
        assert_eq!(symbols[0].detail.as_deref(), Some("binary"));
    }

    #[test]
    fn nested_block_produces_children() {
        let source = "ns: { inner: 1 }\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert_eq!(symbols.len(), 1);
        assert_eq!(symbols[0].name, "ns");
        let children = symbols[0].children.as_ref().expect("should have children");
        assert_eq!(children.len(), 1);
        assert_eq!(children[0].name, "inner");
    }

    #[test]
    fn empty_source_produces_no_symbols() {
        let source = "";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert!(symbols.is_empty());
    }

    #[test]
    fn single_param_detail() {
        let source = "f(x): x\n";
        let parse = parse_unit(source);
        let unit = parse.tree();
        let symbols = document_symbols(source, &unit);
        assert_eq!(symbols[0].detail.as_deref(), Some("1 parameter"));
    }

    #[test]
    fn a_pattern_gives_a_symbol_for_each_name() {
        let source = "{x k: [a, _]}: { inner: 1 }\nb: { [h : t]: r }\n";
        let symbols = document_symbols(source, &parse_unit(source).tree());
        let names: Vec<&str> = symbols.iter().map(|s| s.name.as_str()).collect();
        assert_eq!(names, ["x", "a", "b"]);
        let start = symbols[1].selection_range.start;
        assert_eq!((start.line, start.character), (0, 7));
        let within = symbols[2].children.as_ref().expect("should have children");
        let names: Vec<&str> = within.iter().map(|s| s.name.as_str()).collect();
        assert_eq!(names, ["h", "t"]);
    }
}
