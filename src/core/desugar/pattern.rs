//! Patterns that take a value apart and name its pieces: `{x y}`, `[a, b]`
//! and `[h : t]`, nested to any depth.
//!
//! [`parse_pattern`] reads one from the syntax. [`bind_params`] and
//! [`bind_value`] say what it binds, as a series of [`Match`]es, and
//! [`Match::bindings`] writes one of those out as the bindings of a `let`.

use super::desugarer::Desugarer;
use super::rowan_ast::text_range_to_span;
use crate::common::sourcemap::Smid;
use crate::core::{error::CoreError, expr::*};
use crate::syntax::rowan::{
    ast::{self as rowan_ast, AstToken, HasSoup},
    kind::{SyntaxKind, SyntaxNode},
};
use rowan::{ast::AstNode, TextRange};
use std::collections::VecDeque;

/// A parsed pattern: a name, or a block or list to take apart
#[derive(Clone)]
pub(super) enum Pattern {
    /// Simple identifier: `x`
    Simple(Name),
    /// Block destructuring: `{x y}` or `{x: a  y: b}` or `{x: [a, b]}`.
    ///
    /// Each entry is `(field_name, value_pattern)`. For shorthand `{x}`,
    /// field is `"x"` and pattern is `Simple("x")`. For rename `{x: a}`,
    /// field is `"x"` and pattern is `Simple("a")`. For nested `{x: [a, b]}`,
    /// field is `"x"` and pattern is `List([Simple("a"), Simple("b")], None)`.
    Block(Vec<(Name, Pattern)>),
    /// Fixed-length list destructuring: `[a, b, c]`, or head/tail pattern
    /// `[x : xs]` or `[a, b : rest]`.
    ///
    /// Elements are `Pattern` to support nesting: `[a, [b: c]]` has
    /// a `Simple("a")` and a `List(["b"], Some("c"))` element.
    /// The tail (after `:`) is always a simple name if present.
    List(Vec<Pattern>, Option<Name>),
}

/// A name in a pattern, and where it is written
#[derive(Clone)]
pub(super) struct Name {
    pub(super) text: String,
    range: TextRange,
}

impl Name {
    fn new(id: &rowan_ast::NormalIdentifier) -> Self {
        Name {
            text: id.value().to_string(),
            range: id.syntax().text_range(),
        }
    }
}

impl Pattern {
    /// The pieces that it takes a value apart into, each with where the piece
    /// is asked for, and the kind of `let` to bind them in.
    fn pieces(self) -> (LetType, Vec<(Access, TextRange, Pattern)>) {
        match self {
            Pattern::Simple(name) => unreachable!("'{}' takes no value apart", name.text),
            Pattern::Block(fields) => (
                LetType::DestructureBlockLet,
                fields
                    .into_iter()
                    .map(|(field, pattern)| (Access::Field(field.text), field.range, pattern))
                    .collect(),
            ),
            Pattern::List(elements, tail) => {
                let count = elements.len();
                let elements = elements.into_iter().enumerate().map(|(index, pattern)| {
                    let range = pattern.range().unwrap_or_default();
                    (Access::Element(index), range, pattern)
                });
                let tail =
                    tail.map(|name| (Access::Rest(count), name.range, Pattern::Simple(name)));
                (LetType::DestructureListLet, elements.chain(tail).collect())
            }
        }
    }

    /// From the first name in it to the last; `None` if it has none.
    fn range(&self) -> Option<TextRange> {
        let cover = |a: TextRange, b| a.cover(b);
        match self {
            Pattern::Simple(name) => Some(name.range),
            Pattern::Block(fields) => fields
                .iter()
                .map(|(field, pattern)| {
                    pattern
                        .range()
                        .map_or(field.range, |r| field.range.cover(r))
                })
                .reduce(cover),
            Pattern::List(elements, tail) => elements
                .iter()
                .filter_map(Pattern::range)
                .chain(tail.iter().map(|name| name.range))
                .reduce(cover),
        }
    }
}

/// Parse a block parameter pattern `{x y}` or `{x: a  y: b}` from a
/// Rowan `Block` AST node in a pattern position.
///
/// Block patterns may contain:
/// - Shorthand names: `{x y}` → `[(x, Simple(x)), (y, Simple(y))]`
/// - Rename declarations: `{x: a  y: b}` → `[(x, Simple(a)), (y, Simple(b))]`
/// - Nested patterns: `{x: [a, b]}` → `[(x, List([Simple(a), Simple(b)], None))]`
/// - Mixed, in any order: `{x  y: b}` or `{y: b, x}` →
///   `[(x, Simple(x)), (y, Simple(b))]`
///
/// The parser reads a pattern block exactly as it reads a block literal.
/// Shorthand names before the first declaration land in the block
/// metadata, but shorthand names after a declaration (`{y: b, x}`) are not
/// metadata: the parser keeps them as loose `ERROR_STOWAWAYS` content
/// between declarations (in a block literal they are surplus content).
/// In a pattern they are shorthand fields like any other, so the block's
/// children are read in source order and both are collected (eu-ioz21.14).
/// Loose content that is not a bare name is reported, rather than
/// silently dropped.
fn parse_block_pattern(
    block: &rowan_ast::Block,
    desugarer: &mut Desugarer,
) -> Result<Vec<(Name, Pattern)>, CoreError> {
    let mut fields: Vec<(Name, Pattern)> = Vec::new();

    for child in block.syntax().children() {
        if let Some(meta) = rowan_ast::BlockMetadata::cast(child.clone()) {
            // Shorthand names before any declaration (e.g. `x y` in `{x y}`)
            if let Some(soup) = meta.soup() {
                parse_block_pattern_shorthands(soup.syntax(), desugarer, &mut fields)?;
            }
        } else if let Some(decl) = rowan_ast::Declaration::cast(child.clone()) {
            // Rename/nested fields (e.g. `x: a  y: b  z: [a, b]`)
            fields.push(parse_block_pattern_declaration(&decl, desugarer)?);
        } else if child.kind() == SyntaxKind::ERROR_STOWAWAYS {
            // Shorthand names after a declaration (e.g. `x` in `{y: b, x}`).
            //
            // ERROR_STOWAWAYS is the parser's error-recovery node, but the
            // parser cannot tell a pattern block from a block literal, so
            // this is where it keeps trailing names in both.  Reading them
            // here, in the one place that knows the block is a pattern, is
            // sound because nothing reports them as surplus first:
            // `DeclarationHead::validate` does not descend into parameter
            // patterns.  If head validation ever recurses, it must exempt
            // pattern blocks or this form becomes a parse error.
            parse_block_pattern_shorthands(&child, desugarer, &mut fields)?;
        }
    }

    Ok(fields)
}

/// Read a rename or nested field declaration in a block pattern.
///
/// Only a property declaration (`field: pattern`) is a field.  Any other
/// declaration (a function `g(x): …`, an operator) is reported as
/// [`CoreError::InvalidBlockPatternContent`] at its head.  The body must
/// be a single name, list pattern or block pattern; anything else is
/// reported as [`CoreError::InvalidBlockPatternField`] at the body.
fn parse_block_pattern_declaration(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
) -> Result<(Name, Pattern), CoreError> {
    let head = decl.head();
    let prop = match head.as_ref().map(|h| h.classify_declaration()) {
        Some(rowan_ast::DeclarationKind::Property(prop)) => prop,
        _ => {
            let range = head
                .map(|h| h.syntax().text_range())
                .unwrap_or_else(|| decl.syntax().text_range());
            let smid = desugarer.new_smid(text_range_to_span(range));
            return Err(CoreError::InvalidBlockPatternContent(smid));
        }
    };
    let field = Name::new(&prop);
    let value_pattern = if let Some(body_soup) = decl.body().and_then(|b| b.soup()) {
        let pattern = match body_soup.singleton() {
            Some(rowan_ast::Element::Name(name)) => match name.identifier() {
                Some(rowan_ast::Identifier::NormalIdentifier(normal)) => {
                    Some(Pattern::Simple(Name::new(&normal)))
                }
                _ => None,
            },
            Some(rowan_ast::Element::List(list)) => {
                // Nested list pattern: `{x: [a, b]}`
                parse_list_pattern(&list, desugarer)?
                    .map(|(heads, tail)| Pattern::List(heads, tail))
            }
            Some(rowan_ast::Element::Block(nested_block)) => {
                // Nested block pattern: `{x: {a b}}`
                Some(Pattern::Block(parse_block_pattern(
                    &nested_block,
                    desugarer,
                )?))
            }
            _ => None,
        };
        match pattern {
            Some(pattern) => pattern,
            None => {
                // Anything else (an expression, a literal, an operator
                // name, a list that is not a list pattern) cannot bind.
                // Most often a comma is missing and the next field was
                // read into this body (`{k: [a, b]  m}`), so report it
                // rather than silently binding the field's own name.
                let mut content = body_soup
                    .syntax()
                    .children_with_tokens()
                    .filter(|item| !item.kind().is_trivial())
                    .map(|item| item.text_range());
                let range = match (content.next(), content.last()) {
                    (Some(first), Some(last)) => first.cover(last),
                    (Some(first), None) => first,
                    _ => body_soup.syntax().text_range(),
                };
                let smid = desugarer.new_smid(text_range_to_span(range));
                return Err(CoreError::InvalidBlockPatternField(smid, field.text));
            }
        }
    } else {
        // No body in declaration — field name = binding name (shorthand)
        Pattern::Simple(field.clone())
    };
    Ok((field, value_pattern))
}

/// Read the shorthand field names in a block pattern, appending them to
/// `fields`: either the block metadata soup before the first declaration
/// (`x y` in `{x y, k: a}`) or loose content after a declaration (`x z`
/// in `{y: b, x, z}`).
///
/// Commas and trivia separate the names.  Anything else is not a field
/// of the pattern and is reported as an
/// [`CoreError::InvalidBlockPatternContent`] at its location.
fn parse_block_pattern_shorthands(
    stowaways: &SyntaxNode,
    desugarer: &mut Desugarer,
    fields: &mut Vec<(Name, Pattern)>,
) -> Result<(), CoreError> {
    for item in stowaways.children_with_tokens() {
        if let Some(name) = item.as_node().cloned().and_then(rowan_ast::Name::cast) {
            if let Some(rowan_ast::Identifier::NormalIdentifier(normal)) = name.identifier() {
                let field = Name::new(&normal);
                fields.push((field.clone(), Pattern::Simple(field)));
                continue;
            }
        } else if item.kind() == SyntaxKind::COMMA || item.kind().is_trivial() {
            continue;
        }
        let smid = desugarer.new_smid(text_range_to_span(item.text_range()));
        return Err(CoreError::InvalidBlockPatternContent(smid));
    }
    Ok(())
}

/// Parsed list pattern: (head elements, optional tail name).
type ListPattern = (Vec<Pattern>, Option<Name>);

/// Parse a list parameter pattern from a Rowan `List` AST node in a
/// pattern position.
///
/// Handles both fixed-length patterns `[a, b, c]` and head/tail
/// patterns `[x : xs]` and `[a, b : rest]`.
///
/// Returns `(head_elements, tail)` where `tail` is `None` for
/// fixed-length patterns and `Some(tail_name)` for head/tail patterns.
fn parse_list_pattern(
    list: &rowan_ast::List,
    desugarer: &mut Desugarer,
) -> Result<Option<ListPattern>, CoreError> {
    let has_colon = list.has_colon();
    let all_items: Vec<_> = list.items().collect();

    if has_colon {
        // Head/tail pattern: items before the colon are heads,
        // the last item after the colon is the tail.
        if all_items.len() < 2 {
            return Ok(None); // Need at least one head and one tail
        }
        let mut heads = Vec::new();
        for item in &all_items[..all_items.len() - 1] {
            match parse_pattern(item, desugarer)? {
                Some(pat) => heads.push(pat),
                None => return Ok(None),
            }
        }
        // Last item (tail) is always a simple name
        let tail_item = all_items.last().unwrap();
        if let Some(rowan_ast::Element::Name(name)) = tail_item.singleton() {
            if let Some(rowan_ast::Identifier::NormalIdentifier(normal)) = name.identifier() {
                Ok(Some((heads, Some(Name::new(&normal)))))
            } else {
                Ok(None)
            }
        } else {
            Ok(None)
        }
    } else {
        // Fixed-length pattern: elements may be names or nested patterns
        let mut elements = Vec::new();
        for item in &all_items {
            match parse_pattern(item, desugarer)? {
                Some(pat) => elements.push(pat),
                None => return Ok(None),
            }
        }
        if elements.is_empty() {
            Ok(None)
        } else {
            Ok(Some((elements, None)))
        }
    }
}

/// Parse a single soup element as a pattern (name, nested list, or nested block).
///
/// Returns `Err` for unsupported nesting, `Ok(None)` for non-pattern elements.
pub(super) fn parse_pattern(
    soup: &rowan_ast::Soup,
    desugarer: &mut Desugarer,
) -> Result<Option<Pattern>, CoreError> {
    match soup.singleton() {
        Some(element) => parse_pattern_element(&element, desugarer),
        None => Ok(None),
    }
}

fn parse_pattern_element(
    element: &rowan_ast::Element,
    desugarer: &mut Desugarer,
) -> Result<Option<Pattern>, CoreError> {
    match element {
        rowan_ast::Element::Name(name) => {
            if let Some(rowan_ast::Identifier::NormalIdentifier(normal)) = name.identifier() {
                Ok(Some(Pattern::Simple(Name::new(&normal))))
            } else {
                Ok(None)
            }
        }
        rowan_ast::Element::List(list) => Ok(
            parse_list_pattern(list, desugarer)?.map(|(heads, tail)| Pattern::List(heads, tail))
        ),
        rowan_ast::Element::Block(block) => {
            parse_block_pattern(block, desugarer).map(|fields| Some(Pattern::Block(fields)))
        }
        _ => Ok(None),
    }
}

/// Name of the `n`th synthetic binder introduced by destructuring
/// parameter patterns.
///
/// Destructuring is desugared while user references are still resolved
/// by name, so a synthetic binder captures any user reference spelled the
/// same way (eu-oaz72.191).  The name therefore contains `'`, which no
/// source identifier can contain: unquoted identifiers and operators
/// exclude it, and single-quoted identifiers are delimited by it with no
/// escape.
fn synthetic_param_name(n: usize) -> String {
    format!("__p'{n}")
}

/// Names for the values that the declarations of one block, file or monadic
/// block take apart. As with [`synthetic_param_name`], none can be written in
/// a program, and [`is_hidden_name`] can tell them from those that are.
pub(super) fn hidden_names() -> impl Iterator<Item = String> {
    (0..).map(|n| format!("{HIDDEN_NAME_PREFIX}{n}"))
}

const HIDDEN_NAME_PREFIX: &str = "__d'";

/// Whether `name` is one of the [`hidden_names`], and so no key of a block.
pub(crate) fn is_hidden_name(name: &str) -> bool {
    name.starts_with(HIDDEN_NAME_PREFIX)
}

/// How to reach one piece of the value that a pattern takes apart
pub(super) enum Access {
    /// The value of a field of a block
    Field(String),
    /// The element of a list at an index
    Element(usize),
    /// What is left of a list after so many elements
    Rest(usize),
}

impl Access {
    /// The expression for this piece of `value`.
    ///
    /// The pieces of a list are reached by `HEAD` and `TAIL` alone: `[a, b : t]`
    /// has `a = HEAD(v)`, `b = HEAD(TAIL(v))` and `t = TAIL(TAIL(v))`.
    fn of(&self, smid: Smid, value: RcExpr) -> RcExpr {
        let rest = |n: usize| {
            (0..n).fold(value.clone(), |list, _| {
                core::app(smid, core::bif(smid, "TAIL"), vec![list])
            })
        };
        match self {
            Access::Field(name) => core::lookup(smid, value, name, None),
            Access::Element(index) => core::app(smid, core::bif(smid, "HEAD"), vec![rest(*index)]),
            Access::Rest(count) => rest(*count),
        }
    }
}

/// A name that a pattern binds to a piece of the value it takes apart
struct Binding {
    /// The name, which is synthetic if the piece is taken apart in its turn
    name: String,
    /// Which piece of the value the name is for
    access: Access,
    /// Where the pattern asks for that piece: a field, or an element of a list
    range: TextRange,
}

/// What one block or list pattern binds. A pattern nested in it is a `Match`
/// of its own, on the value of a synthetic name that this one binds.
pub(super) struct Match {
    /// The name of the value it takes apart
    pub(super) value: String,
    /// The kind of `let` that holds its bindings
    pub(super) let_type: LetType,
    names: Vec<Binding>,
}

impl Match {
    /// The names it binds, synthetic ones included.
    pub(super) fn names(&self) -> impl Iterator<Item = &String> {
        self.names.iter().map(|binding| &binding.name)
    }

    /// From the first name in the pattern to the last.
    fn range(&self) -> TextRange {
        self.names
            .iter()
            .map(|binding| binding.range)
            .reduce(|a, b| a.cover(b))
            .unwrap_or_default()
    }

    /// Its bindings, where `value` refers to the value it takes apart. `at`
    /// gives the location for the expression of a piece asked for at a range.
    pub(super) fn bindings(
        &self,
        value: &RcExpr,
        mut at: impl FnMut(TextRange) -> Smid,
    ) -> Vec<(String, RcExpr)> {
        self.names
            .iter()
            .map(|b| {
                let expr = b.access.of(at(b.range), value.clone());
                (b.name.clone(), expr)
            })
            .collect()
    }

    /// Its bindings, each located where the pattern asks for the piece.
    fn located_bindings(&self, desugarer: &mut Desugarer) -> Vec<(String, RcExpr)> {
        let smid = desugarer.new_smid(text_range_to_span(self.range()));
        let value = core::var(smid, self.value.clone());
        self.bindings(&value, |range| {
            desugarer.new_smid(text_range_to_span(range))
        })
    }
}

/// What `patterns` bind as the parameters of one function: the names of the
/// parameters, with a synthetic one for each that is not a simple name, and
/// how those are taken apart.
pub(super) fn bind_params(patterns: &[Pattern]) -> (Vec<String>, Vec<Match>) {
    let mut synthetic = (0..).map(synthetic_param_name);
    let mut params = Vec::new();
    let mut values = Vec::new();
    for pattern in patterns {
        match pattern {
            Pattern::Simple(name) => params.push(name.text.clone()),
            nested => {
                let name = synthetic.next().expect("names never run out");
                params.push(name.clone());
                values.push((name, nested.clone()));
            }
        }
    }
    let matches = bind_value(values, &mut synthetic);
    (params, matches)
}

/// What is bound by matching each named value in `values` with its pattern.
///
/// `synthetic` names the values that nested patterns take apart. The matches
/// are in order: one that binds a name comes before one that takes it apart.
pub(super) fn bind_value(
    values: Vec<(String, Pattern)>,
    synthetic: &mut impl Iterator<Item = String>,
) -> Vec<Match> {
    let mut matches = Vec::new();
    let mut queue = VecDeque::from(values);
    while let Some((value, pattern)) = queue.pop_front() {
        let (let_type, pieces) = pattern.pieces();
        let names = pieces
            .into_iter()
            .map(|(access, range, pattern)| {
                let name = match pattern {
                    Pattern::Simple(name) => name.text,
                    nested => {
                        let name = synthetic.next().expect("names never run out");
                        queue.push_back((name.clone(), nested));
                        name
                    }
                };
                Binding {
                    name,
                    access,
                    range,
                }
            })
            .collect();
        matches.push(Match {
            value,
            let_type,
            names,
        });
    }
    matches
}

/// How a list or block pattern that is the head of a declaration takes the
/// value of the declaration apart
pub(super) struct Destructuring {
    /// The hidden name of the whole value
    pub(super) value: String,
    pub(super) matches: Vec<Match>,
}

impl Destructuring {
    /// Read the pattern in the head of `decl`, if it has one. `hidden` gives
    /// names for the value and for the parts of it that are taken apart.
    pub(super) fn of(
        decl: &rowan_ast::Declaration,
        hidden: &mut impl Iterator<Item = String>,
        desugarer: &mut Desugarer,
    ) -> Result<Option<Self>, CoreError> {
        let kind = decl.head().map(|head| head.classify_declaration());
        let Some(rowan_ast::DeclarationKind::Destructure(element)) = kind else {
            return Ok(None);
        };
        // The syntax was checked when the head was classified.
        let Some(pattern) = parse_pattern_element(&element, desugarer)? else {
            let span = text_range_to_span(element.syntax().text_range());
            let smid = desugarer.new_smid(span);
            return Err(CoreError::InvalidBlockPatternContent(smid));
        };
        let value = hidden.next().expect("names never run out");
        let matches = bind_value(vec![(value.clone(), pattern)], hidden);
        Ok(Some(Destructuring { value, matches }))
    }

    /// The bindings for all the names, each for its piece of the value: hidden
    /// ones first, and then the others as they are written. All of them belong
    /// in one recursive `let`, beside one for the value.
    pub(super) fn bindings(&self, desugarer: &mut Desugarer) -> Vec<(String, RcExpr)> {
        let mut bindings = Vec::new();
        for m in &self.matches {
            let starts = m.names.iter().map(|binding| binding.range.start());
            bindings.extend(starts.zip(m.located_bindings(desugarer)));
        }
        bindings.retain(|(_, (name, _))| name != "_");
        bindings.sort_by_key(|(start, (name, _))| (!is_hidden_name(name), *start));
        bindings.into_iter().map(|(_, binding)| binding).collect()
    }

    /// Put `body`, in which the names are free, in the scope of the pattern.
    /// What is left free is the value.
    pub(super) fn wrap(&self, body: RcExpr, desugarer: &mut Desugarer) -> RcExpr {
        // The first is outermost: a later one can take apart a value that an
        // earlier one binds.
        self.matches.iter().rev().fold(body, |body, m| {
            let mut bindings = m.located_bindings(desugarer);
            bindings.retain(|(name, _)| name != "_");
            let smid = desugarer.new_smid(text_range_to_span(m.range()));
            RcExpr::from(Expr::Let(smid, close_let_scope(bindings, body), m.let_type))
        })
    }
}
