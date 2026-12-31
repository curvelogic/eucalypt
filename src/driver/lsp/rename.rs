//! LSP rename provider.
//!
//! Renames a symbol across the current file.
//!
//! The resolver says which names in the file refer to the symbol. A rename
//! is refused, with a reason, where it cannot tell, or where the new name
//! would change what some name refers to.

use crate::syntax::rowan::ast::{Declaration, Unit};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::{parse_unit, Parse};
use lsp_types::{Position, PrepareRenameResponse, TextEdit, Url, WorkspaceEdit};
use rowan::ast::AstNode;
use rowan::{TextRange, TextSize};
use std::collections::{HashMap, HashSet};

use super::alias_index;
use super::diagnostics::LineIndex;
use super::resolve::{ImportedUnit, Resolution, Resolver, Target};
use super::scope::{self, Binder};
use super::selection::position_to_tree_offset;
use super::symbol_table::SymbolTable;

/// Why a rename was refused, as a sentence to show to the user.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RenameRefused(pub String);

/// A document to rename in, and what its names are resolved against.
pub struct Document<'a> {
    pub source: &'a str,
    pub parse: &'a Parse<Unit>,
    pub(super) imports: &'a [ImportedUnit],
    pub(super) prelude: &'a SymbolTable,
}

/// The places to edit in a rename.
struct Occurrences {
    name: String,
    /// The range of the name at the cursor.
    at: TextRange,
    /// The name's definition and every reference to it, in order.
    ranges: Vec<TextRange>,
    is_operator: bool,
    /// Whether the name is declared in a block, not at the top of the file.
    is_field: bool,
    /// Whether the name is also that of a type which the declaration defines.
    is_type: bool,
}

/// Prepare a rename operation — validate that the cursor is on a
/// renameable symbol and return its range.
///
/// `Ok(None)` means that there is no name at the position.
pub fn prepare_rename(
    document: &Document,
    position: &Position,
) -> Result<Option<PrepareRenameResponse>, RenameRefused> {
    let Some(occurrences) = occurrences(document, position)? else {
        return Ok(None);
    };
    Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
        range: LineIndex::new(document.source).range(occurrences.at),
        placeholder: occurrences.name,
    }))
}

/// Perform the rename, returning a `WorkspaceEdit` with text edits for
/// all occurrences of the symbol in the file.
///
/// `Ok(None)` means that there is no name at the position.
pub fn rename(
    document: &Document,
    position: &Position,
    new_name: &str,
    uri: &Url,
) -> Result<Option<WorkspaceEdit>, RenameRefused> {
    let Some(occurrences) = occurrences(document, position)? else {
        return Ok(None);
    };
    let root = &document.parse.syntax_node();
    let new_name = new_name.trim();
    // What `prepare_rename` offers for `'x y'` is `x y`.
    let quoted = format!("'{new_name}'");
    let new_name = if document.source[occurrences.at].starts_with('\'')
        && check_new_name(new_name, false).is_err()
        && check_new_name(&quoted, false).is_ok()
    {
        &quoted
    } else {
        new_name
    };
    let new_kind = check_new_name(new_name, occurrences.is_operator)?;
    let bare_name = match new_kind {
        SyntaxKind::SINGLE_QUOTE_IDENTIFIER => &new_name[1..new_name.len() - 1],
        _ => new_name,
    };
    if bare_name != occurrences.name && is_written_as_symbol(root, bare_name, occurrences.is_field)
    {
        return Err(RenameRefused(format!(
            "`:{bare_name}` is already used as a symbol in this file, \
             which may then refer to the renamed `{}`",
            occurrences.name
        )));
    }
    if occurrences.is_type
        && bare_name != occurrences.name
        && alias_index::is_type_in_strings(root, bare_name)
    {
        return Err(RenameRefused(format!(
            "`{bare_name}` is already the name of a type that this file uses, \
             which would then refer to the renamed `{}`",
            occurrences.name
        )));
    }

    let replacements: Vec<(TextRange, String)> = occurrences
        .ranges
        .iter()
        .map(|&range| {
            let kind = root
                .token_at_offset(range.start())
                .right_biased()
                .map(|t| t.kind());
            let text = match kind {
                // A single-quoted identifier keeps its quotes.
                Some(SyntaxKind::SINGLE_QUOTE_IDENTIFIER) => format!("'{bare_name}'"),
                // An interpolation cannot have any.
                Some(SyntaxKind::STRING_INTERPOLATION_TARGET | SyntaxKind::STRING_FORMAT_SPEC) => {
                    check_new_name(bare_name, false)
                        .map_err(|_| not_everywhere(new_name, &occurrences.name))?;
                    bare_name.to_string()
                }
                _ => new_name.to_string(),
            };
            Ok((range, text))
        })
        .collect::<Result<_, RenameRefused>>()?;
    check_result(document, &replacements, &occurrences.name, bare_name)?;

    let lines = LineIndex::new(document.source);
    let edits = replacements
        .into_iter()
        .map(|(range, new_text)| TextEdit {
            range: lines.range(range),
            new_text,
        })
        .collect();
    Ok(Some(WorkspaceEdit {
        changes: Some(HashMap::from([(uri.clone(), edits)])),
        ..WorkspaceEdit::default()
    }))
}

/// Check that `new_name` can be written where an identifier (or, for
/// `operator`, an operator) stands, and return its kind of token.
pub(super) fn check_new_name(new_name: &str, operator: bool) -> Result<SyntaxKind, RenameRefused> {
    let invalid = || {
        RenameRefused(format!(
            "`{new_name}` is not a valid {}",
            if operator { "operator" } else { "name" }
        ))
    };
    let declaration = if operator {
        format!("(x {new_name} y): x")
    } else {
        format!("{new_name}: 1")
    };
    let parse = parse_unit(&declaration);
    let root = parse.syntax_node();
    let token = scope::all_names(&root)
        .find(|t| t.text() == new_name)
        .filter(|t| parse.errors().is_empty() && scope::binder(t).is_some())
        .ok_or_else(invalid)?;
    let name = scope::name_text(&token).unwrap_or_default();
    if name.is_empty() || name == "." || scope::is_reserved_name(name) {
        return Err(invalid());
    }
    Ok(token.kind())
}

/// Find what the name at `position` is defined as in this file, and every
/// place that refers to it.
fn occurrences(
    document: &Document,
    position: &Position,
) -> Result<Option<Occurrences>, RenameRefused> {
    let root = &document.parse.syntax_node();
    let resolver = Resolver::new(root, document.imports, document.prelude);
    let offset = position_to_tree_offset(document.source, root, position);
    let Some((name, at, resolution)) = resolver.at(offset) else {
        return Ok(None);
    };
    let refuse = |reason: String| Err(RenameRefused(reason));

    if !document.parse.errors().is_empty() {
        return refuse("this file has syntax errors: correct them before renaming".to_string());
    }
    if scope::is_reserved_name(&name) {
        return refuse(format!(
            "`{name}` is part of the language and cannot be renamed"
        ));
    }
    let definition = match resolution.target {
        Some(Target::Here(range)) => range,
        Some(Target::Elsewhere(..)) => {
            return refuse(format!(
                "`{name}` is not defined in this file, so it cannot be renamed here"
            ))
        }
        None => {
            return refuse(format!(
                "`{name}` is a field of a value that this file does not show, \
                 so it cannot be renamed"
            ))
        }
    };
    let target = Some(Target::Here(definition));
    let binder = root
        .token_at_offset(definition.start())
        .right_biased()
        .and_then(|token| scope::binder(&token));

    // The names of a block can be reached through its value: as a field,
    // by symbol, or after a dot. Those of the unit cannot, in this file.
    let mut is_field = false;
    let mut is_type = false;
    match &binder {
        Some(binder) if binder.reads_field() => {
            return refuse(format!(
                "`{name}` is also the name of the field that its pattern reads, \
                 so it cannot be renamed"
            ))
        }
        Some(Binder::Declared { scope, .. }) => {
            if scope
                .ancestors()
                .any(|n| matches!(n.kind(), SyntaxKind::DECL_META | SyntaxKind::BLOCK_META))
            {
                return refuse(format!(
                    "`{name}` is defined in metadata, so it cannot be renamed"
                ));
            }
            if matches!(name.as_str(), "bind" | "return") {
                return refuse(format!(
                    "`{name}` may be part of a monad, which is found by that name, \
                     so it cannot be renamed"
                ));
            }
            if is_pair_monad(scope) {
                return refuse(format!(
                    "`{name}` is part of the monad of a bracket pair, \
                     so it cannot be renamed"
                ));
            }
            is_field = scope.kind() != SyntaxKind::UNIT;
            if let Some(string) = string_naming(root, &name, is_field) {
                return refuse(format!(
                    "`{name}` is also used in {}, which a rename cannot change",
                    string.text()
                ));
            }
            let declaration = root
                .token_at_offset(definition.start())
                .right_biased()
                .and_then(|t| t.parent_ancestors().find_map(Declaration::cast));
            is_type = declaration.is_some_and(|d| alias_index::defines_type_by_name(&d));
            if is_type && alias_index::is_type_in_strings(root, &name) {
                return refuse(format!(
                    "`{name}` is also the name of a type that this file uses, \
                     so it cannot be renamed"
                ));
            }
        }
        // The name of an import.
        None | Some(Binder::Parameter { .. }) => {}
    }
    if is_written_as_symbol(root, &name, is_field) {
        return refuse(format!(
            "`:{name}` is also used as a symbol in this file, \
             which may refer to `{name}`"
        ));
    }

    let mut ranges = Vec::new();
    for (token, found) in resolver.all_named(&name) {
        let refers = found.target == target;
        // `x` in the pattern `{x}` is a field of an argument, too.
        let reads_field = scope::binder(&token).is_some_and(|b| b.reads_field());
        if (!found.certain && (refers || is_field)) || (reads_field && is_field) {
            let at = LineIndex::new(document.source).position(token.text_range().start());
            return refuse(format!(
                "`{name}` in line {} may or may not refer to this `{name}`: \
                 that depends on a value or an import that this file does not show",
                at.line + 1
            ));
        }
        if refers {
            ranges.push(token.text_range());
        }
    }
    if !ranges.contains(&definition) {
        ranges.insert(0, definition);
    }
    let is_operator = root
        .token_at_offset(definition.start())
        .right_biased()
        .is_some_and(|t| t.kind() == SyntaxKind::OPERATOR_IDENTIFIER);
    Ok(Some(Occurrences {
        name,
        at,
        ranges,
        is_operator,
        is_field,
        is_type,
    }))
}

/// The names of declarations that metadata in the file refers to by a string
/// or a symbol.
pub(super) fn names_in_metadata(root: &SyntaxNode) -> HashSet<String> {
    let mut names: HashSet<String> = symbols(root, false).map(|t| symbol_name(&t)).collect();
    for token in root
        .descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(is_reference)
    {
        names.extend(parts_of_reference(&token).map(str::to_string));
    }
    names
}

/// Whether the file has the symbol `:name` where it can refer to a name:
/// at the start of a block or in the definition of a bracket pair, where it
/// says which monad they are for, or, for a field, anywhere, since it can
/// look the field up.
fn is_written_as_symbol(root: &SyntaxNode, name: &str, is_field: bool) -> bool {
    symbols(root, is_field).any(|t| symbol_name(&t) == name)
}

/// The symbols that [`is_written_as_symbol`] is about.
fn symbols(root: &SyntaxNode, is_field: bool) -> impl Iterator<Item = SyntaxToken> {
    root.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| t.kind() == SyntaxKind::SYMBOL)
        .filter(move |t| {
            is_field
                || t.parent_ancestors().any(|n| {
                    matches!(n.kind(), SyntaxKind::BLOCK_META | SyntaxKind::DECL_META)
                        || is_pair_monad(&n)
                })
        })
}

/// `x` for the symbol `:x` or `:'x'`.
fn symbol_name(symbol: &SyntaxToken) -> String {
    let text = symbol.text().trim_start_matches(':');
    text.strip_prefix('\'')
        .and_then(|s| s.strip_suffix('\''))
        .unwrap_or(text)
        .to_string()
}

/// Whether `token` is a `parse-embed:` or `replaced-by:`, which name a
/// declaration.
fn is_reference(token: &SyntaxToken) -> bool {
    matches!(
        alias_index::metadata_key(token.parent()).as_deref(),
        Some("parse-embed" | "replaced-by")
    )
}

/// The names in the text of a reference, such as `"a.b"`.
fn parts_of_reference(token: &SyntaxToken) -> impl Iterator<Item = &str> {
    token.text().split(['.', '"'])
}

/// Whether `node` is the block that says which monad a bracket pair is for.
fn is_pair_monad(node: &SyntaxNode) -> bool {
    node.ancestors()
        .find_map(Declaration::cast)
        .and_then(|d| scope::monad_of_pair(&d))
        .is_some_and(|block| block.syntax() == node)
}

/// A string that refers to the declaration `name`: a `parse-embed:` or
/// `replaced-by:` that names it, or if it is a field, a type with a field of
/// that name.
fn string_naming(root: &SyntaxNode, name: &str, is_field: bool) -> Option<SyntaxToken> {
    let is_named =
        |token: &SyntaxToken| is_reference(token) && parts_of_reference(token).any(|p| p == name);
    let has_field = |token: &SyntaxToken| {
        // `name: …`, or `name?: …` for a field that may be missing.
        let is_key = |rest: &str| {
            let rest = rest.trim_start();
            let rest = rest.strip_prefix('?').unwrap_or(rest);
            rest.trim_start().starts_with(':')
        };
        alias_index::may_be_type(token)
            && alias_index::type_words(token.text())
                .any(|(word, rest)| word == name && is_key(rest))
    };
    root.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .find(|t| is_named(t) || (is_field && has_field(t)))
}

fn not_everywhere(new_name: &str, old_name: &str) -> RenameRefused {
    RenameRefused(format!(
        "`{new_name}` cannot be written everywhere that `{old_name}` is used"
    ))
}

/// Check that the renamed file has the same tokens as before, but for the
/// names, and that every name still refers to the same thing.
fn check_result(
    document: &Document,
    replacements: &[(TextRange, String)],
    old_name: &str,
    new_name: &str,
) -> Result<(), RenameRefused> {
    let mut renamed = document.source.to_string();
    for (range, text) in replacements.iter().rev() {
        renamed.replace_range(std::ops::Range::<usize>::from(*range), text);
    }
    let parse = parse_unit(&renamed);
    let (before, after) = (&document.parse.syntax_node(), &parse.syntax_node());

    let shape = |root: &SyntaxNode| -> Vec<bool> {
        root.descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .map(|t| scope::name_text(&t).is_some())
            .collect()
    };
    if !parse.errors().is_empty() || shape(before) != shape(after) {
        return Err(not_everywhere(new_name, old_name));
    }

    // Where a place in the old text is in the new one.
    let moved = |offset: TextSize| {
        let shift: i64 = replacements
            .iter()
            .take_while(|(range, _)| range.start() < offset)
            .map(|(range, text)| text.len() as i64 - i64::from(u32::from(range.len())))
            .sum();
        i64::from(u32::from(offset)) + shift
    };
    let resolver_before = Resolver::new(before, document.imports, document.prelude);
    let resolver_after = Resolver::new(after, document.imports, document.prelude);
    // Two occurrences are the same if they refer to one place, or to one
    // name outside this file.
    let same = |old: Resolution, new: Resolution| {
        old.certain == new.certain
            && match (old.target, new.target) {
                (Some(Target::Here(old)), Some(Target::Here(new))) => {
                    moved(old.start()) == i64::from(u32::from(new.start()))
                }
                (old, new) => old == new,
            }
    };
    let names_unchanged = scope::all_names(before)
        .zip(scope::all_names(after))
        .filter(|(_, new)| {
            scope::name_text(new).is_some_and(|name| name == new_name || name == old_name)
        })
        .all(|(old, new)| same(resolver_before.resolve(&old), resolver_after.resolve(&new)));
    let (monads_before, monads_after) = (
        resolver_before.monads_in_use(),
        resolver_after.monads_in_use(),
    );
    let monads_unchanged = monads_before.len() == monads_after.len()
        && monads_before
            .into_iter()
            .zip(monads_after)
            .all(|(old, new)| same(old, new));
    if names_unchanged && monads_unchanged {
        Ok(())
    } else {
        Err(RenameRefused(format!(
            "`{new_name}` already has a meaning where `{old_name}` is defined or used, \
             so the rename would change what a name refers to"
        )))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use super::super::testing::LspTestSession;

    /// The position of the `n`th `needle` (from 0), in ASCII text.
    fn position(source: &str, needle: &str, n: usize) -> Position {
        let (offset, _) = source.match_indices(needle).nth(n).expect("needle");
        let line = source[..offset].matches('\n').count();
        let column = offset - source[..offset].rfind('\n').map_or(0, |i| i + 1);
        Position::new(line as u32, column as u32)
    }

    /// Rename at the `n`th `name` and return the text with the edits made.
    fn renamed(source: &str, name: &str, n: usize, new: &str) -> Result<String, String> {
        let mut session = LspTestSession::new();
        session.open(source);
        let at = position(source, name, n);
        session.renamed(at.line, at.character, new)
    }

    /// Check that renaming the `n`th `name` in `source` is refused with
    /// `reason`, and that preparing to is too unless the new name is at
    /// fault.
    #[track_caller]
    fn assert_refused(source: &str, name: &str, n: usize, new: &str, reason: &str) {
        let refusal = renamed(source, name, n, new).expect_err("the rename is refused");
        assert!(refusal.contains(reason), "unexpected reason: {refusal}");
    }

    /// The reason given where what a name refers to cannot be told.
    const UNCERTAIN: &str = "may or may not refer";

    /// The reason given where the new name would capture, or be captured.
    const HAS_MEANING: &str = "already has a meaning";

    /// Prepare to rename at `at`, with nothing to resolve against but the
    /// file itself.
    fn prepared(
        source: &str,
        at: Position,
    ) -> Result<Option<PrepareRenameResponse>, RenameRefused> {
        let document = Document {
            source,
            parse: &parse_unit(source),
            imports: &[],
            prelude: &SymbolTable::new(),
        };
        prepare_rename(&document, &at)
    }

    #[test]
    fn prepare_rename_on_identifier() {
        assert_eq!(
            prepared("x: 1\ny: x\n", Position::new(1, 3)),
            Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: lsp_types::Range::new(Position::new(1, 3), Position::new(1, 4)),
                placeholder: "x".to_string(),
            }))
        );
    }

    #[test]
    fn prepare_rename_refuses_what_rename_refuses() {
        let refused = prepared("x: 1\nf(o): o.(x + 1)\n", Position::new(0, 0));
        assert!(refused.unwrap_err().0.contains(UNCERTAIN));
    }

    #[test]
    fn a_literal_is_not_a_name() {
        let source = "x: 42\n";
        assert_eq!(prepared(source, Position::new(0, 3)), Ok(None));
        let mut session = LspTestSession::new();
        session.open(source);
        assert_eq!(session.rename(0, 3, "y"), Ok(None));
    }

    #[test]
    fn renames_a_declaration_and_its_uses() {
        let source = "x: 1\ny: x\nz: { a: x + 1 }\n";
        for n in 0..3 {
            assert_eq!(
                renamed(source, "x", n, "foo").unwrap(),
                "foo: 1\ny: foo\nz: { a: foo + 1 }\n"
            );
        }
    }

    #[test]
    fn renames_a_function_and_a_parameter() {
        let source = "f(x): x\ny: f(1)\n";
        assert_eq!(renamed(source, "f", 0, "g").unwrap(), "g(x): x\ny: g(1)\n");
        assert_eq!(renamed(source, "x", 1, "n").unwrap(), "f(n): n\ny: f(1)\n");
    }

    #[test]
    fn renames_names_in_patterns() {
        assert_eq!(
            renamed("f({k: a}, [h : t]): a + h ++ t\n", "a", 1, "b").unwrap(),
            "f({k: b}, [h : t]): b + h ++ t\n"
        );
        assert_eq!(
            renamed("f([h : t]): cons(h, t)\n", "t", 1, "tail").unwrap(),
            "f([h : tail]): cons(h, tail)\n"
        );
    }

    #[test]
    fn renames_an_operator() {
        assert_eq!(
            renamed("(x +++ y): x\nz: 1 +++ 2\n", "+++", 1, "&&&").unwrap(),
            "(x &&& y): x\nz: 1 &&& 2\n"
        );
    }

    #[test]
    fn renames_interpolations() {
        let source = "name: 1\na: \"{name} {name:%d}\"\n";
        assert_eq!(
            renamed(source, "name", 0, "id").unwrap(),
            "id: 1\na: \"{id} {id:%d}\"\n"
        );
        assert_refused(source, "name", 0, "'an id'", "cannot be written everywhere");
    }

    #[test]
    fn keeps_and_accepts_single_quotes() {
        assert_eq!(
            renamed("'x y': 1\nz: 'x y'\n", "'x y'", 0, "w").unwrap(),
            "'w': 1\nz: 'w'\n"
        );
        assert_eq!(
            renamed("x: 1\nz: x\n", "x", 0, "'x y'").unwrap(),
            "'x y': 1\nz: 'x y'\n"
        );
    }

    #[test]
    fn refuses_a_name_that_may_be_a_field_of_something_else() {
        // What follows a dot takes names from the value first.
        assert_refused("x: 1\nf(o): o.(x + 1)\n", "x", 0, "y", UNCERTAIN);
        assert_refused("x: 1\nf(o): o.\"{x}\"\n", "x", 0, "y", UNCERTAIN);
        // A field of an unknown value may be a field of this block.
        assert_refused("a: { x: 1 }\nf(o): o.x\n", "x", 0, "y", UNCERTAIN);
        // So may one that a pattern reads.
        for pattern in ["{x}", "{y x}", "{x: n}"] {
            let source = format!("a: {{ x: 1 }}\nf({pattern}): 1\ny: f(a)\n");
            assert_refused(&source, "x", 0, "z", UNCERTAIN);
        }
        // A name at the top of the file is no field.
        assert_eq!(
            renamed("x: 1\nf({x}): x\ny: x\n", "x", 0, "z").unwrap(),
            "z: 1\nf({x}): x\ny: z\n"
        );
        // The field itself has no definition to go to.
        for source in ["name: 1\nf(o): o.name\n", "name: 1\nf(o): \"{o.name}\"\n"] {
            assert_refused(
                source,
                "name",
                1,
                "id",
                "a value that this file does not show",
            );
            let edited = source.replacen("name", "id", 1);
            assert_eq!(renamed(source, "name", 0, "id"), Ok(edited));
        }
        // The key of a pattern is a field of the argument.
        assert_eq!(
            renamed("f({name: n}): n\nname: 1\n", "name", 1, "id").unwrap(),
            "f({name: n}): n\nid: 1\n"
        );
    }

    #[test]
    fn refuses_a_name_that_may_come_from_a_missing_import() {
        for source in [
            "x: 1\na: { { import: \"missing.eu\" } y: x }\n",
            "x: 1\n` { import: \"missing.eu\" }\ny: x\n",
        ] {
            assert_refused(source, "x", 0, "z", UNCERTAIN);
        }
    }

    #[test]
    fn refuses_a_name_that_an_embedded_value_may_have() {
        let source = "x: 1\ny: { { parse-embed: \"v\" } v: 2 }.(x)\n";
        assert_refused(source, "x", 0, "z", UNCERTAIN);
    }

    #[test]
    fn refuses_a_name_defined_in_metadata() {
        assert_refused(
            "` { m: { x: 1 y: x } }\na: 1\n",
            "x",
            0,
            "z",
            "is defined in metadata",
        );
    }

    #[test]
    fn refuses_a_name_that_is_not_the_files_own() {
        assert_refused("a: map(inc)\n", "map", 0, "m", "not defined in this file");
        assert_refused("a: _ + 1\n", "_", 0, "m", "part of the language");
        assert_refused("a: __ADD(1, 2)\n", "__ADD", 0, "m", "part of the language");
        assert_refused(
            "` { doc: \"a\" }\nb: 1\n",
            "doc",
            0,
            "m",
            "is defined in metadata",
        );
    }

    #[test]
    fn refuses_a_name_with_a_second_meaning() {
        assert_refused("f({x y}): x + y\n", "x", 0, "z", "the field");
        assert_refused("f({k: a, y}): a + y\n", "y", 0, "z", "the field");
        let source = "o: { x: 1 }\ny: o lookup(:x)\n";
        assert_refused(source, "x", 0, "z", "as a symbol");
        // A symbol cannot look up a name at the top of the file.
        assert_eq!(
            renamed("x: 1\ny: { x: 2 } lookup(:x)\n", "x", 0, "z").unwrap(),
            "z: 1\ny: { x: 2 } lookup(:x)\n"
        );
    }

    #[test]
    fn refuses_an_invalid_new_name() {
        let source = "x: 1\ny: x\n";
        for new in [
            "has space",
            "",
            "1x",
            "a.b",
            "a: 2 b",
            "f(x)",
            "+",
            "_",
            "•1",
            "__ADD",
            "\"s\"",
            ":s",
            "''",
            "x#",
        ] {
            assert_refused(source, "x", 0, new, "is not a valid name");
        }
        let source = "(x +++ y): x\n";
        for new in ["plus", ".", "+ +", ""] {
            assert_refused(source, "+++", 0, new, "is not a valid operator");
        }
    }

    #[test]
    fn refuses_a_new_name_that_changes_what_a_name_refers_to() {
        // The new name is defined beside the old one.
        assert_refused("x: 1\ny: 2\n", "x", 0, "y", HAS_MEANING);
        // It is used, and would now refer to what was renamed.
        for new in ["z", "map", "'map'"] {
            let source = "x: 1\ny: \"{z}\" map(x)\n";
            assert_refused(source, "x", 0, new, HAS_MEANING);
        }
        // It is a parameter, or a nested name, where the old one is used.
        assert_refused("x: 1\nf(y): x + y\n", "x", 0, "y", HAS_MEANING);
        assert_refused("x: 1\na: { y: 2 b: x }\n", "x", 0, "y", HAS_MEANING);
        assert_refused("y: 1\nf(x): x + y\n", "x", 0, "y", HAS_MEANING);
        // In a scope of its own, it changes nothing.
        assert_eq!(
            renamed("x: 1\nf(y): y\n", "x", 0, "y").unwrap(),
            "y: 1\nf(y): y\n"
        );
    }

    #[test]
    fn refuses_a_new_name_that_runs_into_its_neighbour() {
        // `1+++2` would become `1-2`, but `a---b` is one name.
        assert_refused(
            "(x +++ y): x\nz(a, b): a+++b\n",
            "+++",
            0,
            "---",
            "cannot be written everywhere",
        );
    }

    #[test]
    fn refuses_a_file_with_syntax_errors() {
        assert_refused("x: 1\ny: (x\n", "x", 0, "z", "syntax errors");
    }

    #[test]
    fn a_quoted_name_is_offered_and_taken_without_its_quotes() {
        let source = "'x y': 1\nz: 'x y'\n";
        for (line, character) in [(0, 1), (1, 5)] {
            let Ok(Some(PrepareRenameResponse::RangeWithPlaceholder { placeholder, .. })) =
                prepared(source, Position::new(line, character))
            else {
                panic!("the rename is refused");
            };
            assert_eq!(renamed(source, "'x y'", 0, &placeholder).unwrap(), source);
        }
        for new in ["x z", "'x z'"] {
            assert_eq!(
                renamed(source, "'x y'", 1, new).unwrap(),
                "'x z': 1\nz: 'x z'\n"
            );
        }
        assert_refused("x: 1\n", "x", 0, "x z", "is not a valid name");
        // A name that needs no quotes can still be written in a string.
        assert_eq!(
            renamed("'x': 1\nz: \"{x}\"\n", "'x'", 0, "y").unwrap(),
            "'y': 1\nz: \"{y}\"\n"
        );
    }

    #[test]
    fn quotes_are_added_only_where_there_were_some() {
        assert_eq!(
            renamed("'ab': 1\ny: ab + 'ab'\n", "'ab'", 0, "cd").unwrap(),
            "'cd': 1\ny: cd + 'cd'\n"
        );
    }

    #[test]
    fn a_quoted_name_has_no_quotes_in_an_interpolation() {
        let source = "'ab': 1\nz: \"{ab} {ab:%03d}\"\n";
        for new in ["cd", "'cd'"] {
            assert_eq!(
                renamed(source, "'ab'", 0, new).unwrap(),
                "'cd': 1\nz: \"{cd} {cd:%03d}\"\n"
            );
        }
        for new in ["c d", "'c d'", "'c.d'", "'1'", "'c+d'", "'+'", "'c:d'"] {
            assert_refused(source, "'ab'", 0, new, "cannot be written everywhere");
        }
        let source = "ab: 1\nz: \"{ab}\"\n";
        assert_refused(source, "ab", 0, "'c d'", "cannot be written everywhere");
    }

    #[test]
    fn a_format_can_be_a_function() {
        let source = "up(v): v\ns: \"{s:up} {s: up } {s:%up}\"\n";
        assert_eq!(
            renamed(source, "up", 0, "low").unwrap(),
            "low(v): v\ns: \"{s:low} {s: low } {s:%up}\"\n"
        );
        for new in ["low", "'low'"] {
            assert_eq!(
                renamed("'up': inc\ns: \"{s:up}\"\n", "'up'", 0, new).unwrap(),
                "'low': inc\ns: \"{s:low}\"\n"
            );
        }
        assert_refused(source, "s", 0, "up", HAS_MEANING);
        assert_refused(source, "up", 0, "'a b'", "cannot be written everywhere");
    }

    #[test]
    fn refuses_a_declaration_that_is_a_type_by_its_name() {
        for metadata in [
            ":type-def",
            "{ type-def: true }",
            ":result-def",
            "{ doc: \"x\" result-def: true }",
        ] {
            let source = format!("` {metadata}\nPoint: 1\ny: s\"[Point]\"\n");
            assert_refused(&source, "Point", 0, "Spot", "the name of a type");
            // No string uses the type.
            let source = format!("` {metadata}\nPoint: 1\n");
            assert!(renamed(&source, "Point", 0, "Spot").is_ok());
        }
        // A string uses a type that has the new name.
        let source = "` { type-def: \"Spot\" }\na: 1\n` :type-def\nP: { x: 1 }\ny: s\"[Spot]\"\n";
        assert_refused(source, "P", 0, "Spot", "already the name of a type");
        assert!(renamed(source, "P", 0, "Place").is_ok());
        assert!(renamed(source, "P", 0, "P").is_ok());
        assert!(renamed(source, "a", 0, "Spot").is_ok());
        // The type has a name of its own, or there is none.
        for metadata in ["{ type-def: \"P\" }", ":suppress"] {
            let source = format!("` {metadata}\nPoint: 1\ny: s\"[Point]\"\n");
            assert!(renamed(&source, "Point", 0, "Spot").is_ok());
        }
    }

    #[test]
    fn a_name_is_found_from_its_end() {
        // The end of `o` is the start of the dot.
        let source = "o: { x: 1 }\ny: o.x\n";
        assert_eq!(
            prepared(source, Position::new(1, 4)),
            Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: lsp_types::Range::new(Position::new(1, 3), Position::new(1, 4)),
                placeholder: "o".to_string(),
            }))
        );
    }

    #[test]
    fn follows_the_order_of_monadic_binds() {
        // In its own value, and before it, the name is one from outside.
        for (source, edited) in [
            (
                "y: { :for rev: [1, 2] rev }\n",
                "y: { :for n: [1, 2] rev }\n",
            ),
            (
                "y: { :for rev: [1, 2] rev z: rev }.(rev)\n",
                "y: { :for n: [1, 2] rev z: n }.(n)\n",
            ),
            (
                "y: { :for a: map(rev) rev: [1] }.(a)\n",
                "y: { :for a: map(rev) n: [1] }.(a)\n",
            ),
            (
                "y: { { monad: for } rev: [1] rev }.(rev)\n",
                "y: { { monad: for } n: [1] rev }.(n)\n",
            ),
            (
                "y: ⟦ rev: [1, 2] rev ⟧.(rev)\n",
                "y: ⟦ n: [1, 2] rev ⟧.(n)\n",
            ),
        ] {
            let mut session = LspTestSession::new();
            session.open(source);
            let start = source.find("rev:").unwrap();
            let column = source[..start].chars().count() as u32;
            assert_eq!(session.renamed(0, column, "n").as_deref(), Ok(edited));
        }
        // Every name of a plain block can be seen throughout it. A symbol
        // does not make a block monadic if it has another use, or is not all
        // of the metadata.
        for tag in ["", ":suppress ", ":main ", ":for { k: 1 } "] {
            assert_eq!(
                renamed(&format!("y: {{ {tag}a: b b: 1 }}\n"), "b", 0, "n").unwrap(),
                format!("y: {{ {tag}a: n n: 1 }}\n")
            );
        }
    }

    #[test]
    fn refuses_a_new_name_that_is_a_symbol_in_the_file() {
        let source = "x: 1\ny: { :let a: 2 }.(a + 1)\n";
        for new in ["let", "'let'"] {
            assert_refused(source, "x", 0, new, "is already used as a symbol");
        }
        let source = "f(o): o lookup-or(:z, 1)\ny: f({ x: 1 })\nw: 1\n";
        assert_refused(source, "x", 0, "z", "is already used as a symbol");
        // Nothing can look up a name at the top of the file.
        assert!(renamed(source, "w", 0, "z").is_ok());
    }

    #[test]
    fn refuses_the_functions_of_a_monad() {
        let source = "mm: { bind(m, f): f(m) return(a): a }\nz: { :mm a: 2 }.(a)\n";
        for name in ["bind", "return"] {
            assert_refused(source, name, 0, "other", "may be part of a monad");
        }
        // A parameter of that name is an ordinary name.
        assert_eq!(
            renamed("f(bind): bind\n", "bind", 0, "b").unwrap(),
            "f(b): b\n"
        );
    }

    #[test]
    fn refuses_what_the_monad_of_a_bracket_pair_is_found_by() {
        let my = "my: { bind(m, f): f(m) return(a): a }\n";
        let source = format!("{my}⟦{{}}⟧: {{ :monad namespace: :my }}\nz: ⟦ q: 1 ⟧\n");
        assert_refused(&source, "my", 0, "other", "as a symbol");
        assert_refused(&source, "z", 0, "my", "as a symbol");
        for key in ["namespace", "other"] {
            let source = format!("{my}⟦{{}}⟧: {{ :monad\nnamespace: my\nother: 1 }}\n");
            assert_refused(&source, key, 0, "k", "the monad of a bracket pair");
        }
        // Written as a name, it is renamed with its declaration.
        let source = format!("{my}⟦{{}}⟧: {{ :monad namespace: my }}\nz: ⟦ q: 1 ⟧\n");
        assert_eq!(
            renamed(&source, "my", 0, "other").unwrap(),
            source.replace("my", "other")
        );
        // A symbol elsewhere, or a field of the same name, is nothing to it.
        assert!(renamed("my: 1\nz: :my\n", "my", 0, "other").is_ok());
        assert!(renamed("a: { namespace: 1 }\n", "namespace", 0, "k").is_ok());
    }

    #[test]
    fn refuses_a_new_name_that_hides_a_monad() {
        let pair = "my: { bind(m, f): f(m) return(a): a }\n⟦{}⟧: { :monad namespace: my }\n";
        for (rest, name) in [
            ("g(w1): ⟦ q: w1 ⟧.(q)\n", "w1"),
            ("o: { k: 1 }\ng(w1): o.⟦ q: w1 ⟧\n", "w1"),
            ("z: ⟦\nq: 1\nww: 2 ⟧\n", "q"),
            ("z: ⟦\nq: 1\nww: 2 ⟧\n", "ww"),
            ("z: { k: 1 v: ⟦ q: 2 ⟧ }\n", "k"),
        ] {
            let source = format!("{pair}{rest}");
            assert_refused(&source, name, 0, "my", HAS_MEANING);
            assert!(renamed(&source, name, 0, "other").is_ok());
        }
        // Not where the brackets are not used, or for another pair.
        for rest in [
            "g(w1): w1 + 1\nz: ⟦ q: 1 ⟧\n",
            "«{}»: { :monad namespace: b }\ng(w1): « q: w1 »\n",
        ] {
            let source = format!("{pair}{rest}");
            assert!(renamed(&source, "w1", 0, "my").is_ok());
        }
        // The functions of a monad can be named one by one, and in a block.
        let source = "b1(m, f): f(m)\nr1(v): v\ng(y): { { :monad bind: b1 return: r1 } q: y }\n";
        for new in ["b1", "r1"] {
            assert_refused(source, "q", 0, new, HAS_MEANING);
        }
        let source = "g(y): { { monad: let } q: y }\n";
        assert_refused(source, "q", 0, "let", HAS_MEANING);
    }

    #[test]
    fn refuses_a_declaration_named_in_a_string() {
        for source in [
            "{ parse-embed: \"x\" }\nx: 1\n",
            "x: 1\n` { replaced-by: \"x\" }\ny: 1\n",
            "x: { a: 1 }\n` { replaced-by: \"x.a\" }\ny: 1\n",
        ] {
            let n = source[..source.find("x: ").unwrap()].matches('x').count();
            assert_refused(source, "x", n, "z", "is also used in \"x");
        }
        assert!(renamed("x: 1\n` { doc: \"x\" }\ny: 1\n", "x", 0, "z").is_ok());
    }

    #[test]
    fn refuses_a_field_named_in_a_record_type() {
        for record in [
            "\"{{name: string}} -> any\"",
            "s\"{name : string} -> any\"",
            "\"{{name?: string}} -> any\"",
            "s\"{name ?: string} -> any\"",
            "s\"{name? : string} -> any\"",
        ] {
            let source = format!("` {{ type: {record} }}\nf(b): b\na: {{ name: 1 }}\n");
            assert_refused(&source, "name", 1, "id", "is also used in");
            // A name at the top of the file is no field.
            let source = format!("` {{ type: {record} }}\nf(b): b\nname: 1\n");
            assert!(renamed(&source, "name", 1, "id").is_ok());
        }
        // `name` is a variable here, and `my-name` is another field.
        let source = "` { type: \"{{my-name: name}} -> any\" }\nf(b): b\na: { name: 1 }\n";
        assert!(renamed(source, "name", 2, "id").is_ok());
    }

    #[test]
    fn renames_a_name_declared_by_a_pattern() {
        assert_eq!(
            renamed("[a, {k: b}]: r\nz: { c: a + b }\n", "b", 0, "n").unwrap(),
            "[a, {k: n}]: r\nz: { c: a + n }\n"
        );
        assert_eq!(
            renamed("z: { [h : t]: r, c: h + (t count) }\n", "t", 1, "tail").unwrap(),
            "z: { [h : tail]: r, c: h + (tail count) }\n"
        );
        assert_eq!(
            renamed("z: { :for [x, y]: r, w: x }.(x + w)\n", "x", 2, "n").unwrap(),
            "z: { :for [n, y]: r, w: n }.(n + w)\n"
        );
    }

    #[test]
    fn refuses_a_name_that_a_pattern_also_reads() {
        // `x` is the name of the field as well as the one that is declared.
        let refusal = renamed("{x y}: r\nz: x\n", "x", 1, "n");
        assert!(refusal.is_err(), "{refusal:?}");
    }
}
