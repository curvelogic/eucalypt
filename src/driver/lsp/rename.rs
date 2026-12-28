//! LSP rename provider.
//!
//! Renames a symbol across the current file.
//!
//! A rename that would change a name which means something else, or miss
//! one that means the same, is refused with a reason rather than applied.
//! Until names are resolved through every kind of scope, that includes any
//! name bound more than once in the file.

use crate::syntax::rowan::ast::Unit;
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::{parse_unit, Parse};
use lsp_types::{Position, PrepareRenameResponse, TextEdit, Url, WorkspaceEdit};
use std::collections::HashMap;

use super::alias_index;
use super::diagnostics::LineIndex;
use super::navigation::find_identifier_at;
use super::scope::{self, Binder};
use super::selection::position_to_tree_offset;

/// Why a rename was refused, as a sentence to show to the user.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RenameRefused(pub String);

impl RenameRefused {
    fn new(reason: impl Into<String>) -> Self {
        Self(reason.into())
    }
}

/// Prepare a rename operation — validate that the cursor is on a
/// renameable symbol and return its range.
///
/// `Ok(None)` means that there is no name at the position.
pub fn prepare_rename(
    source: &str,
    parse: &Parse<Unit>,
    position: &Position,
) -> Result<Option<PrepareRenameResponse>, RenameRefused> {
    let root = &parse.syntax_node();
    let offset = position_to_tree_offset(source, root, position);
    let Some(token) = find_identifier_at(root, offset) else {
        return Ok(None);
    };
    let name = scope::name_text(&token).unwrap_or_default();
    occurrences(parse, root, name)?;
    Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
        range: LineIndex::new(source).range(token.text_range()),
        placeholder: name.to_string(),
    }))
}

/// Perform the rename, returning a `WorkspaceEdit` with text edits for
/// all occurrences of the symbol in the file.
///
/// `Ok(None)` means that there is no name at the position.
pub fn rename(
    source: &str,
    parse: &Parse<Unit>,
    position: &Position,
    new_name: &str,
    uri: &Url,
) -> Result<Option<WorkspaceEdit>, RenameRefused> {
    let root = &parse.syntax_node();
    let offset = position_to_tree_offset(source, root, position);
    let Some(token) = find_identifier_at(root, offset) else {
        return Ok(None);
    };
    let name = scope::name_text(&token).unwrap_or_default();
    let tokens = occurrences(parse, root, name)?;

    // What `prepare_rename` offers for `'x y'` is `x y`.
    let new_name = new_name.trim();
    let quoted = format!("'{new_name}'");
    let is_quoted = token.kind() == SyntaxKind::SINGLE_QUOTE_IDENTIFIER;
    let new_name = if is_quoted && check_new_name(&quoted, false).is_ok() {
        &quoted
    } else {
        new_name
    };
    let new_kind = check_new_name(new_name, token.kind() == SyntaxKind::OPERATOR_IDENTIFIER)?;
    let bare_name = match new_kind {
        SyntaxKind::SINGLE_QUOTE_IDENTIFIER => &new_name[1..new_name.len() - 1],
        _ => new_name,
    };
    let is_used = || {
        all_names(root).any(|t| scope::name_text(&t) == Some(bare_name))
            || is_written_as_symbol(root, bare_name)
    };
    if bare_name != name && is_used() {
        return Err(RenameRefused::new(format!(
            "`{bare_name}` is already used in this file"
        )));
    }

    let replacements: Vec<(SyntaxToken, String)> = tokens
        .into_iter()
        .map(|tok| {
            let text = match tok.kind() {
                // A single-quoted identifier keeps its quotes.
                SyntaxKind::SINGLE_QUOTE_IDENTIFIER => format!("'{bare_name}'"),
                // An interpolation cannot have any.
                SyntaxKind::STRING_INTERPOLATION_TARGET | SyntaxKind::STRING_FORMAT_SPEC => {
                    check_new_name(bare_name, false).map_err(|_| not_everywhere(new_name))?;
                    bare_name.to_string()
                }
                _ => new_name.to_string(),
            };
            Ok((tok, text))
        })
        .collect::<Result<_, RenameRefused>>()?;
    check_result_parses(source, root, &replacements, new_name)?;

    let lines = LineIndex::new(source);
    let edits = replacements
        .into_iter()
        .map(|(tok, new_text)| TextEdit {
            range: lines.range(tok.text_range()),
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
        RenameRefused::new(format!(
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
    let token = all_names(&root)
        .find(|t| t.text() == new_name)
        .filter(|t| parse.errors().is_empty() && scope::binder(t).is_some())
        .ok_or_else(invalid)?;
    let name = scope::name_text(&token).unwrap_or_default();
    if name.is_empty() || name == "." || scope::is_reserved_name(name) {
        return Err(invalid());
    }
    Ok(token.kind())
}

/// Every place where `name` is written, provided that they all refer to
/// one declaration or parameter in this file.
fn occurrences(
    parse: &Parse<Unit>,
    root: &SyntaxNode,
    name: &str,
) -> Result<Vec<SyntaxToken>, RenameRefused> {
    if !parse.errors().is_empty() {
        return Err(RenameRefused::new(
            "this file has syntax errors: correct them before renaming",
        ));
    }
    if scope::is_reserved_name(name) {
        return Err(RenameRefused::new(format!(
            "`{name}` is part of the language and cannot be renamed"
        )));
    }

    let tokens: Vec<SyntaxToken> = all_names(root)
        .filter(|t| scope::name_text(t) == Some(name))
        .collect();
    let mut binders = tokens.iter().filter_map(scope::binder);
    let binder = binders.next().ok_or_else(|| {
        RenameRefused::new(format!(
            "`{name}` is not defined in this file, so it cannot be renamed here"
        ))
    })?;
    let several_scopes = || {
        RenameRefused::new(format!(
            "`{name}` is, or may be, used in more than one scope in this file, \
             so renaming it could change a different `{name}`"
        ))
    };
    if binders.next().is_some() {
        return Err(several_scopes());
    }

    let bound_in = match &binder {
        Binder::Declared { scope, declaration } => {
            if is_written_as_symbol(root, name) {
                return Err(RenameRefused::new(format!(
                    "`:{name}` is also used as a symbol in this file, \
                     which may refer to `{name}`"
                )));
            }
            if in_metadata(scope) {
                return Err(RenameRefused::new(format!(
                    "`{name}` is a metadata key and cannot be renamed"
                )));
            }
            if matches!(name, "bind" | "return") {
                return Err(RenameRefused::new(format!(
                    "`{name}` may be part of a monad, which is found by that name, \
                     so it cannot be renamed"
                )));
            }
            if let Some(string) = strings_naming(root, name).next() {
                return Err(RenameRefused::new(format!(
                    "`{name}` is also used in {}, which a rename cannot change",
                    string.text()
                )));
            }
            if alias_index::is_named_as_alias(root, declaration, name) {
                return Err(RenameRefused::new(format!(
                    "`{name}` is also the name of a type that this file uses, \
                     so it cannot be renamed"
                )));
            }
            scope
        }
        Binder::Parameter { scope } => scope,
        Binder::Shorthand { .. } => {
            return Err(RenameRefused::new(format!(
                "`{name}` is also the name of the field that its pattern reads, \
                 so it cannot be renamed"
            )));
        }
    };
    let all_one_name = tokens.iter().all(|t| {
        scope::binder(t).is_some()
            || (binder.is_visible_from(t)
                && !scope::is_in_head(t)
                && !scope::may_be_looked_up(t, bound_in))
    });
    if all_one_name {
        Ok(tokens)
    } else {
        Err(several_scopes())
    }
}

/// Every token in the tree that holds a name.
fn all_names(root: &SyntaxNode) -> impl Iterator<Item = SyntaxToken> {
    root.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| scope::name_text(t).is_some())
}

/// Whether the file has the symbol `:name`, which can look `name` up in a
/// block or say which monad a block is for.
fn is_written_as_symbol(root: &SyntaxNode, name: &str) -> bool {
    root.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| t.kind() == SyntaxKind::SYMBOL)
        .any(|t| {
            let text = t.text().trim_start_matches(':');
            text.strip_prefix('\'')
                .and_then(|s| s.strip_suffix('\''))
                .unwrap_or(text)
                == name
        })
}

/// The strings that refer to the declaration `name`: a `parse-embed:` or
/// `replaced-by:` that names it, or a type with a field of that name.
fn strings_naming<'a>(
    root: &SyntaxNode,
    name: &'a str,
) -> impl Iterator<Item = SyntaxToken> + use<'a> {
    let is_reference = move |token: &SyntaxToken| {
        matches!(
            alias_index::metadata_key(token.parent()).as_deref(),
            Some("parse-embed" | "replaced-by")
        ) && token.text().split(['.', '"']).any(|part| part == name)
    };
    let has_field = move |token: &SyntaxToken| {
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
        .filter(move |t| is_reference(t) || has_field(t))
}

/// Whether `scope` is in the metadata of a declaration, block or unit.
fn in_metadata(scope: &SyntaxNode) -> bool {
    scope
        .ancestors()
        .any(|n| matches!(n.kind(), SyntaxKind::DECL_META | SyntaxKind::BLOCK_META))
}

fn not_everywhere(new_name: &str) -> RenameRefused {
    RenameRefused::new(format!(
        "`{new_name}` cannot be written everywhere that the old name is used"
    ))
}

/// Check that the renamed file has the same tokens as before, but for the
/// names: a new name can run together with what is next to it.
fn check_result_parses(
    source: &str,
    root: &SyntaxNode,
    replacements: &[(SyntaxToken, String)],
    new_name: &str,
) -> Result<(), RenameRefused> {
    let mut renamed = source.to_string();
    for (token, text) in replacements.iter().rev() {
        let range = token.text_range();
        renamed.replace_range(
            usize::from(range.start())..usize::from(range.end()),
            text.as_str(),
        );
    }
    let result = parse_unit(&renamed);
    let shape = |root: &SyntaxNode| -> Vec<bool> {
        root.descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .map(|t| scope::name_text(&t).is_some())
            .collect()
    };
    if result.errors().is_empty() && shape(root) == shape(&result.syntax_node()) {
        Ok(())
    } else {
        Err(not_everywhere(new_name))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn test_uri() -> Url {
        Url::parse("file:///test/file.eu").unwrap()
    }

    /// The position of the `n`th `needle` (from 0), in ASCII text.
    fn position(source: &str, needle: &str, n: usize) -> Position {
        let (offset, _) = source.match_indices(needle).nth(n).expect("needle");
        let line = source[..offset].matches('\n').count();
        let column = offset - source[..offset].rfind('\n').map_or(0, |i| i + 1);
        Position::new(line as u32, column as u32)
    }

    /// Rename at the `n`th `name` and return the text with the edits made.
    fn renamed(source: &str, name: &str, n: usize, new: &str) -> Result<String, String> {
        let parse = parse_unit(source);
        let at = position(source, name, n);
        let edit = rename(source, &parse, &at, new, &test_uri())
            .map_err(|RenameRefused(reason)| reason)?
            .expect("a name at the position");
        let mut edits = edit.changes.unwrap().remove(&test_uri()).unwrap();
        edits.sort_by_key(|e| (e.range.start.line, e.range.start.character));
        let mut text = source.to_string();
        for e in edits.iter().rev() {
            let change = lsp_types::TextDocumentContentChangeEvent {
                range: Some(e.range),
                range_length: None,
                text: e.new_text.clone(),
            };
            text = super::super::apply_content_change(&text, &change);
        }
        Ok(text)
    }

    #[track_caller]
    fn assert_refused(source: &str, name: &str, n: usize, new: &str, reason: &str) {
        let refusal = renamed(source, name, n, new).expect_err("the rename is refused");
        assert!(refusal.contains(reason), "unexpected reason: {refusal}");
    }

    const SEVERAL: &str = "in more than one scope";

    #[test]
    fn prepare_rename_on_identifier() {
        let source = "x: 1\ny: x\n";
        let result = prepare_rename(source, &parse_unit(source), &Position::new(0, 0));
        assert_eq!(
            result,
            Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: lsp_types::Range::new(Position::new(0, 0), Position::new(0, 1)),
                placeholder: "x".to_string(),
            }))
        );
    }

    #[test]
    fn prepare_rename_refuses_what_rename_refuses() {
        let source = "x: 1\nf(x): x\n";
        let result = prepare_rename(source, &parse_unit(source), &Position::new(0, 0));
        assert!(result.unwrap_err().0.contains(SEVERAL));
    }

    #[test]
    fn a_literal_is_not_a_name() {
        let source = "x: 42\n";
        let parse = parse_unit(source);
        let at = Position::new(0, 3);
        assert_eq!(prepare_rename(source, &parse, &at), Ok(None));
        assert_eq!(rename(source, &parse, &at, "y", &test_uri()), Ok(None));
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
    fn a_quoted_name_is_offered_and_taken_without_its_quotes() {
        let source = "'x y': 1\nz: 'x y'\n";
        let at = Position::new(0, 1);
        let Ok(Some(PrepareRenameResponse::RangeWithPlaceholder { placeholder, .. })) =
            prepare_rename(source, &parse_unit(source), &at)
        else {
            panic!("the rename is refused");
        };
        assert_eq!(renamed(source, "'x y'", 0, &placeholder).unwrap(), source);
        for new in ["x z", "'x z'"] {
            assert_eq!(
                renamed(source, "'x y'", 0, new).unwrap(),
                "'x z': 1\nz: 'x z'\n"
            );
        }
        assert_refused("x: 1\n", "x", 0, "x z", "is not a valid name");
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
        let quoted = source.replacen("up", "'up'", 1);
        assert_eq!(
            renamed(&quoted, "'up'", 0, "low").unwrap(),
            "'low'(v): v\ns: \"{s:low} {s: low } {s:%up}\"\n"
        );
        // `%` alone is a format, not the operator.
        assert_eq!(
            renamed("(x % y): x\ns: \"{s:%}\"\n", "%", 0, "&&&").unwrap(),
            "(x &&& y): x\ns: \"{s:%}\"\n"
        );
        assert_refused(source, "s", 0, "up", "is already used in this file");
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
            prepare_rename(source, &parse_unit(source), &Position::new(1, 4)),
            Ok(Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: lsp_types::Range::new(Position::new(1, 3), Position::new(1, 4)),
                placeholder: "o".to_string(),
            }))
        );
    }

    #[test]
    fn refuses_a_monadic_bind_used_before_it_is_bound() {
        // Such a use is of a name from outside the block.
        for source in [
            "y: { :for rev: [1, 2] rev }\n",
            "y: { :for rev: [1, 2] rev z: 1 }.(z)\n",
            "y: { :for a: rev rev: [1] }.(a)\n",
            "y: ⟦ rev: [1, 2] rev ⟧.(1)\n",
        ] {
            assert_refused(source, "rev", 0, "n", SEVERAL);
        }
        assert_eq!(
            renamed("y: { :for a: [1] b: [a] }.(b)\n", "a", 0, "n").unwrap(),
            "y: { :for n: [1] b: [n] }.(b)\n"
        );
        // Every name of a plain block can be seen throughout it.
        assert_eq!(
            renamed("y: { a: b b: 1 }\n", "b", 0, "n").unwrap(),
            "y: { a: n n: 1 }\n"
        );
    }

    #[test]
    fn refuses_a_new_name_that_is_a_symbol_in_the_file() {
        let source = "x: 1\ny: { :let a: 2 }.(a + 1)\n";
        assert_refused(source, "x", 0, "let", "is already used in this file");
        assert_refused(source, "x", 0, "'let'", "is already used in this file");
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
        ] {
            let source = format!("` {{ type: {record} }}\nf(b): b\nname: 1\n");
            assert_refused(&source, "name", 1, "id", "is also used in");
        }
        // `name` is a variable here, and `my-name` is another field.
        let source = "` { type: \"{{my-name: name}} -> any\" }\nf(b): b\nname: 1\n";
        assert!(renamed(source, "name", 2, "id").is_ok());
    }

    #[test]
    fn refuses_a_name_bound_twice() {
        // A top-level name and a parameter, from each of them.
        let source = "x: 1\nf(x): x\n";
        for n in 0..3 {
            assert_refused(source, "x", n, "y", SEVERAL);
        }
        // Two blocks.
        assert_refused("a: { x: 1 }\nb: { x: 2 }\n", "x", 0, "y", SEVERAL);
        // The parameters of two functions.
        assert_refused("f(x): x\ng(x): x\n", "x", 0, "y", SEVERAL);
        // A pattern.
        assert_refused("x: 1\nf([x : t]): x\n", "x", 0, "y", SEVERAL);
    }

    #[test]
    fn refuses_a_name_used_out_of_its_scope() {
        // A field of something else.
        assert_refused("name: 1\nf(o): o.name\n", "name", 0, "id", SEVERAL);
        assert_refused("name: 1\nf(o): \"{o.name}\"\n", "name", 0, "id", SEVERAL);
        assert_refused("f({name: n}): n\nname: 1\n", "name", 1, "id", SEVERAL);
        // What follows a dot takes names from the block first.
        assert_refused("x: 1\nf(o): o.(x + 1)\n", "x", 0, "y", SEVERAL);
        assert_refused("x: 1\nf(o): o.\"{x}\"\n", "x", 0, "y", SEVERAL);
        // The imports of a nested block, or of a declaration, do too.
        for source in [
            "x: 1\na: { { import: \"b.eu\" } y: x }\n",
            "x: 1\n` { import: \"b.eu\" }\ny: x\n",
        ] {
            assert_refused(source, "x", 0, "z", SEVERAL);
        }
        // A block's names are not visible outside it, nor in its metadata.
        assert_refused("a: { map: 1 }\nb: map\n", "map", 0, "m", SEVERAL);
        assert_refused("a: { { k: map } map: 1 }\n", "map", 1, "m", SEVERAL);
        // A parameter is not visible in the metadata of its function.
        assert_refused("` { k: map }\nf(map): map\n", "map", 1, "m", SEVERAL);
    }

    #[test]
    fn refuses_a_name_that_is_not_the_files_own() {
        assert_refused("a: map(inc)\n", "map", 0, "m", "not defined in this file");
        assert_refused("a: _ + 1\n", "_", 0, "m", "part of the language");
        assert_refused("a: __ADD(1, 2)\n", "__ADD", 0, "m", "part of the language");
        assert_refused("` { doc: \"a\" }\nb: 1\n", "doc", 0, "m", "metadata key");
    }

    #[test]
    fn refuses_a_name_with_a_second_meaning() {
        assert_refused("f({x y}): x + y\n", "x", 0, "z", "the field");
        assert_refused("f({k: a, y}): a + y\n", "y", 0, "z", "the field");
        assert_refused("x: 1\ny: lookup(:x)\n", "x", 0, "z", "as a symbol");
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
    fn refuses_a_new_name_already_in_use() {
        for new in ["y", "z", "map", "'map'"] {
            assert_refused(
                "x: 1\ny: \"{z}\" map(x)\n",
                "x",
                0,
                new,
                "is already used in this file",
            );
        }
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
}
