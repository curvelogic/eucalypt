//! Reading the metadata of declarations.
//!
//! Metadata is a block (`` ` { doc: "…" type: "…" } ``) or a shorthand for
//! one (`` ` "…" ``, `` ` :main ``).

use rowan::{TextRange, TextSize};

use crate::syntax::rowan::ast::{
    AstToken, Declaration, DeclarationKind, Element, HasSoup, LiteralValue, Soup,
};

/// The elements of the value that `key` has in the metadata of
/// `declaration`; none if it is not there, or the metadata is not a block.
pub(super) fn field(declaration: &Declaration, key: &str) -> Vec<Element> {
    let metadata = declaration.meta().and_then(|m| m.soup());
    metadata.map_or_else(Vec::new, |soup| field_in(&soup, key))
}

/// As [`field`], for metadata of any kind, given as what is written there.
pub(super) fn field_in(metadata: &Soup, key: &str) -> Vec<Element> {
    metadata
        .elements()
        .filter_map(|element| match element {
            Element::Block(block) => Some(block),
            _ => None,
        })
        .flat_map(|block| block.declarations().collect::<Vec<_>>())
        .find(|d| has_key(d, key))
        .and_then(|d| d.body()?.soup())
        .map(|value| value.elements().collect())
        .unwrap_or_default()
}

fn has_key(declaration: &Declaration, key: &str) -> bool {
    declaration.head().is_some_and(|head| {
        matches!(head.classify_declaration(), DeclarationKind::Property(name) if name.text() == key)
    })
}

/// The text that `key` has as its value: a string, an `s"…"`, or a pattern
/// with nothing in it but escaped braces (`"{{…}}"`).
pub(super) fn string(declaration: &Declaration, key: &str) -> Option<String> {
    field(declaration, key).iter().find_map(string_value)
}

fn string_value(element: &Element) -> Option<String> {
    match element {
        Element::Lit(lit) => match lit.value()? {
            LiteralValue::Str(s) => s.value().map(str::to_string),
            LiteralValue::SStr(s) => s.value().map(str::to_string),
            _ => None,
        },
        Element::StringPattern(pattern) => pattern.plain_value(),
        _ => None,
    }
}

/// As [`string`], for a plain string only, with the range of its text.
pub(super) fn plain_string(declaration: &Declaration, key: &str) -> Option<(String, TextRange)> {
    field(declaration, key).iter().find_map(|element| {
        let Element::Lit(lit) = element else {
            return None;
        };
        let Some(LiteralValue::Str(s)) = lit.value() else {
            return None;
        };
        let range = s.syntax().text_range();
        let quote = TextSize::of('"');
        let content = TextRange::new(range.start() + quote, range.end() - quote);
        s.value().map(|text| (text.to_string(), content))
    })
}

/// The documentation of `declaration`: its `doc:`, or metadata that is just
/// a string.
pub(super) fn documentation(declaration: &Declaration) -> Option<String> {
    let shorthand = || {
        let metadata = declaration.meta()?.soup()?;
        string_value(&metadata.elements().next()?)
    };
    string(declaration, "doc").or_else(shorthand)
}
