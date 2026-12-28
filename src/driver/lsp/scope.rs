//! Which names a document binds, and where each of them can be seen.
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

/// What an identifier in a declaration head does.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Binder {
    /// The name that `declaration` defines, visible throughout `scope` (a
    /// `UNIT`, `BLOCK` or `BRACKET_BLOCK`), or in a block that may be
    /// monadic, in what follows the declaration.
    Declared {
        scope: SyntaxNode,
        declaration: SyntaxNode,
    },
    /// A parameter, or a name in a parameter pattern, visible throughout
    /// `scope` (a `DECL_BODY`).
    Parameter { scope: SyntaxNode },
    /// A name such as `x` in the block pattern `{x}`, which is a parameter
    /// and the name of the field it reads, both at once.
    Shorthand { scope: SyntaxNode },
}

impl Binder {
    /// Whether the name can be seen from `token`, if nothing between the
    /// two binds it again.
    pub(super) fn is_visible_from(&self, token: &SyntaxToken) -> bool {
        let (Binder::Declared { scope, .. }
        | Binder::Parameter { scope }
        | Binder::Shorthand { scope }) = self;
        // The part of `scope` that `token` is in.
        let Some(part) = token
            .parent_ancestors()
            .take_while(|n| n != scope)
            .last()
            .filter(|n| n.parent().as_ref() == Some(scope))
        else {
            return token.parent().as_ref() == Some(scope);
        };
        match self {
            _ if part.kind() == SyntaxKind::BLOCK_META => false,
            Binder::Declared { declaration, .. } if binds_in_order(scope) => {
                part.text_range().start() > declaration.text_range().start()
            }
            _ => true,
        }
    }
}

/// Whether the names of `scope` may be bound one after another, as those of
/// a monadic block are. Its metadata may say so (`{ :for … }`), or its
/// brackets.
fn binds_in_order(scope: &SyntaxNode) -> bool {
    match scope.kind() {
        SyntaxKind::BRACKET_BLOCK => true,
        SyntaxKind::BLOCK => scope.children().any(|n| n.kind() == SyntaxKind::BLOCK_META),
        _ => false,
    }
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

    let name = match head.classify_declaration() {
        DeclarationKind::Property(id) | DeclarationKind::Function(id, _) => {
            Some(id.syntax().clone())
        }
        DeclarationKind::Nullary(_, op)
        | DeclarationKind::Prefix(_, op, _)
        | DeclarationKind::Postfix(_, _, op)
        | DeclarationKind::Binary(_, _, op, _) => Some(op.syntax().clone()),
        DeclarationKind::BracketPair(..) | DeclarationKind::BracketBlockDef(..) => None,
        DeclarationKind::MalformedHead(_) => return None,
    };
    if name.as_ref() == Some(token) {
        return Some(Binder::Declared {
            scope: declaration.parent()?,
            declaration,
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

/// Whether some part of the code between `token` and `scope` may take its
/// names from a block that cannot be seen here: what follows a dot
/// (`o.(x + 1)`, `o.x`), or a block or declaration with imports of its
/// own.
pub(super) fn may_be_looked_up(token: &SyntaxToken, scope: &SyntaxNode) -> bool {
    token
        .parent_ancestors()
        .take_while(|n| n != scope)
        .any(|n| follows_dot(&n) || has_imports(&n))
}

fn follows_dot(node: &SyntaxNode) -> bool {
    let mut previous = node.prev_sibling_or_token();
    while previous.as_ref().is_some_and(|e| e.kind().is_trivial()) {
        previous = previous.and_then(|e| e.prev_sibling_or_token());
    }
    previous
        .and_then(|e| e.into_node())
        .and_then(Element::cast)
        .and_then(|e| e.as_operator_identifier())
        .is_some_and(|op| op.text() == ".")
}

/// Whether `node` is a block, or the body of a declaration, whose metadata
/// imports names into it.
fn has_imports(node: &SyntaxNode) -> bool {
    let meta = match node.kind() {
        SyntaxKind::BLOCK => Block::cast(node.clone())
            .and_then(|b| b.meta())
            .and_then(|m| m.soup()),
        SyntaxKind::DECL_BODY => node
            .parent()
            .and_then(Declaration::cast)
            .and_then(|d| d.meta())
            .and_then(|m| m.soup()),
        _ => None,
    };
    meta.is_some_and(|soup| {
        soup.elements().any(|e| match e {
            Element::Block(b) => b.declarations().any(|d| {
                matches!(
                    d.head().map(|h| h.classify_declaration()),
                    Some(DeclarationKind::Property(p)) if p.value() == "import"
                )
            }),
            _ => false,
        })
    })
}
