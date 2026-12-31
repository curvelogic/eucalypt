//! `names.json`: the prelude's public names, for the editors' grammars.
//!
//! `editors/vscode/scripts/generate-prelude-names.js` reads it.

use super::extract::{entries_from_declaration, DocEntry, DocKind};
use crate::syntax::rowan::ast::{self, AstToken, HasSoup, Unit};
use serde_json::{json, Map, Value};

/// The namespace that builds the others' monad operations: a namespace
/// declared as `name: monad{ … } { … }` has its members as well as its own.
const MONAD: &str = "monad";

/// The names as JSON: `functions` (declared with parameters) and `properties`
/// at the top level, and the same for each of `namespaces`. Operators are
/// left out.
pub fn names_json(unit: &Unit) -> String {
    let declarations: Vec<(ast::Declaration, DocEntry)> = unit
        .declarations()
        .flat_map(|decl| {
            let entries = entries_from_declaration(&decl).into_iter();
            entries.map(move |entry| (decl.clone(), entry))
        })
        .filter(|(_, entry)| entry.is_public())
        .collect();
    let monad: Vec<DocEntry> = declarations
        .iter()
        .find(|(_, entry)| entry.name == MONAD)
        .map(|(decl, _)| members(decl))
        .unwrap_or_default();

    let mut names = by_kind(declarations.iter().map(|(_, entry)| entry));
    let mut namespaces = Map::new();
    for (decl, entry) in &declarations {
        if entry.children.is_empty() {
            continue;
        }
        let derived = if is_monad(decl) { &monad[..] } else { &[] };
        let members = by_kind(derived.iter().chain(&entry.children));
        namespaces.insert(entry.name.clone(), Value::Object(members));
    }
    names.insert("namespaces".to_string(), Value::Object(namespaces));
    format!("{:#}\n", Value::Object(names))
}

/// The public names among `entries`, functions apart from properties, each
/// once and in alphabetical order.
fn by_kind<'a>(entries: impl Iterator<Item = &'a DocEntry>) -> Map<String, Value> {
    let (mut functions, mut properties) = (Vec::new(), Vec::new());
    for entry in entries.filter(|entry| entry.is_public()) {
        match entry.kind {
            DocKind::Function { .. } => functions.push(entry.name.as_str()),
            DocKind::Property => properties.push(entry.name.as_str()),
            DocKind::Operator(_) | DocKind::Brackets => {}
        }
    }
    let mut kinds = Map::new();
    for (kind, mut names) in [("functions", functions), ("properties", properties)] {
        names.sort_unstable();
        names.dedup();
        kinds.insert(kind.to_string(), json!(names));
    }
    kinds
}

fn body(decl: &ast::Declaration) -> Vec<ast::Element> {
    decl.body()
        .and_then(|body| body.soup())
        .map(|soup| soup.elements().collect())
        .unwrap_or_default()
}

/// Whether the declaration's value begins with a call of `monad`.
fn is_monad(decl: &ast::Declaration) -> bool {
    matches!(body(decl).first(), Some(ast::Element::Name(name))
        if name.identifier().is_some_and(|id| id.text() == MONAD))
}

/// The declarations in the block that is a declaration's value, a function's
/// too.
fn members(decl: &ast::Declaration) -> Vec<DocEntry> {
    match body(decl).as_slice() {
        [ast::Element::Block(block)] => block
            .declarations()
            .flat_map(|member| entries_from_declaration(&member))
            .collect(),
        _ => Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    #[test]
    fn names_by_kind_and_namespace() {
        let unit = parse_unit(
            "b: 1\na(x): x\n` :suppress\nc(x): x\n` :internal\nhidden: 1\n(l ⊕ r): l\n\
             ` \"m(d) - the operations\"\nmonad(d): { bind: d.bind map(f, x): x ` :internal h: 1 }\n\
             ns: { ` \"one\" one: 1 ` :internal two(x): x three(x): x }\n\
             io: monad{ bind: b } { ` \"print\" print(x): x map: 1 }\n",
        )
        .tree();
        let names: Value = serde_json::from_str(&names_json(&unit)).unwrap();
        assert_eq!(
            names,
            json!({
                "functions": ["a", "c", "monad"],
                "properties": ["b", "io", "ns"],
                "namespaces": {
                    "ns": { "functions": ["three"], "properties": ["one"] },
                    "io": { "functions": ["map", "print"], "properties": ["bind", "map"] },
                }
            })
        );
    }

    #[test]
    fn each_name_of_a_pattern_is_there() {
        let unit = parse_unit(
            "[a, {k: b}]: r\nmonad(d): { [e, f]: d }\nns: monad{ bind: r } { [c : d]: r }\n",
        )
        .tree();
        let names: Value = serde_json::from_str(&names_json(&unit)).unwrap();
        assert_eq!(names["properties"], json!(["a", "b", "ns"]));
        assert_eq!(
            names["namespaces"]["ns"]["properties"],
            json!(["c", "d", "e", "f"])
        );
    }
}
