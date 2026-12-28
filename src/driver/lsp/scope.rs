//! Which names a document binds, and where each of them can be seen.
//! `resolve` uses this to say what the others refer to.
//!
//! Follows the scopes the desugarer creates (`core::desugar::rowan_ast`): a
//! declaration is visible throughout the unit or block that holds it, but
//! not in that unit's or block's own metadata, and a parameter is visible
//! in the body of its declaration alone.

use crate::core::anaphora::{BLOCK_ANAPHORA, EXPR_ANAPHORA};
use crate::syntax::rowan::ast::{
    AstToken, Block, Declaration, DeclarationHead, DeclarationKind, Element, HasSoup,
};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use rowan::ast::AstNode;
use rowan::TextSize;

/// What an identifier in a declaration head does.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Binder {
    /// The name a declaration defines, visible throughout `scope` (a
    /// `UNIT`, `BLOCK` or `BRACKET_BLOCK`).
    Declared { scope: SyntaxNode },
    /// A parameter, or a name in a parameter pattern, visible throughout
    /// `scope` (a `DECL_BODY`).
    Parameter { scope: SyntaxNode },
    /// A name such as `x` in the block pattern `{x}`, which is a parameter
    /// and the name of the field it reads, both at once.
    Shorthand { scope: SyntaxNode },
}

/// The binder that `token` is, or `None` if it binds nothing: a reference,
/// or the name of a field that a block pattern reads.
pub(super) fn binder(token: &SyntaxToken) -> Option<Binder> {
    // A pattern in a head can hold declarations of its own (`{x: a}`), so
    // it is the outermost head that says what the name is for.
    let head = token
        .parent_ancestors()
        .filter_map(DeclarationHead::cast)
        .last()?;
    let declaration = head.syntax().parent()?;

    if let DeclarationKind::MalformedHead(_) = head.classify_declaration() {
        return None;
    }
    if declared_name(&head).as_ref() == Some(token) {
        return Some(Binder::Declared {
            scope: declaration.parent()?,
        });
    }

    let scope = declaration
        .children()
        .find(|n| n.kind() == SyntaxKind::DECL_BODY)?;
    match pattern_role(token)? {
        PatternRole::Name => Some(Binder::Parameter { scope }),
        PatternRole::Shorthand => Some(Binder::Shorthand { scope }),
    }
}

/// The name that the declaration with this head defines. A bracket pair
/// has none.
pub(super) fn declared_name(head: &DeclarationHead) -> Option<SyntaxToken> {
    match head.classify_declaration() {
        DeclarationKind::Property(id) | DeclarationKind::Function(id, _) => {
            Some(id.syntax().clone())
        }
        DeclarationKind::Nullary(_, op)
        | DeclarationKind::Prefix(_, op, _)
        | DeclarationKind::Postfix(_, _, op)
        | DeclarationKind::Binary(_, _, op, _) => Some(op.syntax().clone()),
        DeclarationKind::BracketPair(..)
        | DeclarationKind::BracketBlockDef(..)
        | DeclarationKind::MalformedHead(_) => None,
    }
}

enum PatternRole {
    Name,
    Shorthand,
}

/// What a name in a parameter pattern does; `None` for the field a rename
/// (`{field: name}`) reads.
fn pattern_role(token: &SyntaxToken) -> Option<PatternRole> {
    let container = token
        .parent_ancestors()
        .skip(1)
        .find(|n| n.kind() != SyntaxKind::SOUP)?;
    match container.kind() {
        SyntaxKind::DECL_HEAD if container.parent().is_some_and(|d| in_head(&d)) => None,
        SyntaxKind::BLOCK_META | SyntaxKind::ERROR_STOWAWAYS => Some(PatternRole::Shorthand),
        _ => Some(PatternRole::Name),
    }
}

fn in_head(node: &SyntaxNode) -> bool {
    node.ancestors().any(|n| n.kind() == SyntaxKind::DECL_HEAD)
}

/// The name written at `token`: an identifier, or a name inside an
/// interpolation, as the value (`"{name}"`) or the function that formats it
/// (`"{x:name}"`). `None` for any other token.
pub(super) fn name_text(token: &SyntaxToken) -> Option<&str> {
    let text = token.text();
    match token.kind() {
        SyntaxKind::UNQUOTED_IDENTIFIER
        | SyntaxKind::OPERATOR_IDENTIFIER
        | SyntaxKind::STRING_INTERPOLATION_TARGET => Some(text),
        // Anything else is a format, such as `%d`.
        SyntaxKind::STRING_FORMAT_SPEC if !text.starts_with('%') => Some(text),
        SyntaxKind::SINGLE_QUOTE_IDENTIFIER => Some(
            text.strip_prefix('\'')
                .and_then(|t| t.strip_suffix('\''))
                .unwrap_or(text),
        ),
        _ => None,
    }
}

/// Whether `token` is in a declaration head. If it is not a [`binder`], it
/// is then the name of a field that a pattern reads.
pub(super) fn is_in_head(token: &SyntaxToken) -> bool {
    token.parent().is_some_and(|n| in_head(&n))
}

/// Whether `name` means something wherever it is written: an anaphor
/// (`_`, `•1`) or an intrinsic (`__ADD`).
pub(super) fn is_reserved_name(name: &str) -> bool {
    BLOCK_ANAPHORA.is_anaphor(name)
        || EXPR_ANAPHORA.is_anaphor(name)
        || (name.starts_with("__") && name.chars().nth(2).is_some_and(|c| c.is_uppercase()))
}

/// Every token under `node` that holds a name.
pub(super) fn all_names(node: &SyntaxNode) -> impl Iterator<Item = SyntaxToken> {
    node.descendants_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| name_text(t).is_some())
}

/// The token with a name at `offset`, which may be just after it.
pub(super) fn name_at(root: &SyntaxNode, offset: TextSize) -> Option<SyntaxToken> {
    let tokens = root.token_at_offset(offset);
    let after = tokens.clone().right_biased();
    let before = tokens.left_biased();
    after
        .into_iter()
        .chain(before)
        // In `a.b` the end of `a` is the start of the dot.
        .find(|t| name_text(t).is_some_and(|name| name != "."))
}

/// The keys that say which monad a block tagged `:monad` is for.
pub(super) const MONAD_KEYS: [&str; 3] = ["bind", "return", "namespace"];

/// The name that the value of `declaration` is, written as a name or as a
/// symbol.
pub(super) fn named_by(declaration: &Declaration) -> Option<String> {
    match declaration.body()?.soup()?.singleton()? {
        Element::Lit(lit) => {
            let text = lit.syntax().text().to_string();
            Some(text.strip_prefix(':').unwrap_or(&text).to_string())
        }
        Element::Name(name) => Some(name.identifier()?.value().to_string()),
        _ => None,
    }
}

/// Whether the metadata of `block` is `:monad`.
pub(super) fn is_tagged_monad(block: &Block) -> bool {
    let meta = block.meta().and_then(|m| m.soup());
    matches!(meta.and_then(|s| s.singleton()),
        Some(Element::Lit(lit)) if lit.syntax().text() == ":monad")
}

/// The block that says which monad a bracket pair is for, if `declaration`
/// defines one: `⟦{}⟧: { :monad … }`.
pub(super) fn monad_of_pair(declaration: &Declaration) -> Option<Block> {
    if !matches!(
        declaration.head()?.classify_declaration(),
        DeclarationKind::BracketBlockDef(..)
    ) {
        return None;
    }
    match declaration.body()?.soup()?.singleton()? {
        Element::Block(block) => Some(block),
        _ => None,
    }
}
