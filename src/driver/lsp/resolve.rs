//! What each name in a document refers to.
//!
//! One resolver serves go-to-definition, references and rename, so that
//! they agree.  It works on the syntax tree alone and follows the scopes
//! that the desugarer makes (`core::desugar::rowan_ast`), from the inside
//! out:
//!
//! - after a dot, the names of the block before it (`o.x`, `o.(x + 1)`);
//! - the names a block, bracket block or unit declares, except from its own
//!   metadata; the first of two declarations of a name is the one used,
//!   but a monadic block binds its names one after another, so there it is
//!   the last one before the use;
//! - the parameters of a declaration, from its body;
//! - the imports of a block, declaration or unit, the last one first;
//! - the prelude.
//!
//! What a block holds is known only when it is written out.  Where a name
//! might instead be taken from a block that cannot be seen (`p.(x + 1)`,
//! with `p` a parameter), the resolution is marked as not certain.

use std::cell::RefCell;
use std::collections::HashMap;
use std::path::PathBuf;
use std::rc::Rc;
use std::str::FromStr;

use lsp_types::{Location, Url};
use rowan::ast::AstNode;
use rowan::{TextRange, TextSize};

use super::scope::{self, Binder};
use super::symbol_table::{SymbolInfo, SymbolSource, SymbolTable};
use crate::syntax::input::{Input, Locator};
use crate::syntax::rowan::ast::{
    AstToken, Block, BlockMetadata, Declaration, DeclarationKind, Element, HasSoup, LiteralValue,
    Soup,
};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::lex;

/// The names of a file that the document imports.
pub(super) struct ImportedUnit {
    /// The path as the import gives it.
    path: PathBuf,
    names: SymbolTable,
}

impl ImportedUnit {
    pub(super) fn new(path: PathBuf, uri: &Url, source: &str) -> Self {
        let unit = crate::syntax::rowan::parse_unit(source).tree();
        let mut names = SymbolTable::new();
        names.add_from_unit(&unit, source, uri, SymbolSource::Import);
        Self { path, names }
    }
}

/// What a name refers to.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Target {
    /// The name written at this range of the document: that of a
    /// declaration, a parameter, or an import (`lib` in `"lib=a.eu"`).
    Here(TextRange),
    /// A name of the prelude or an imported file, given from the top of
    /// that file, and its place; `None` if nothing is known to define it.
    Elsewhere(Vec<String>, Option<Location>),
}

/// The answer for one name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Resolution {
    /// `None` for a field of a block that cannot be seen.
    pub(super) target: Option<Target>,
    /// Whether the name can refer to nothing else.
    pub(super) certain: bool,
}

impl Resolution {
    const UNKNOWN: Self = Self {
        target: None,
        certain: false,
    };
}

/// What is known of the value before a dot.
enum Fields<'a> {
    /// A block that is written out.
    Block {
        block: SyntaxNode,
        /// Whether the block itself is before the dot, rather than its
        /// name. Its operators can then be used after the dot too.
        literal: bool,
    },
    /// A monadic block, whose names are bound in the element after the
    /// dot, which is otherwise in the scope around it.
    Monadic(SyntaxNode),
    /// A namespace of the prelude or of an imported file.
    Namespace(&'a SymbolInfo, Vec<String>),
    /// An imported file with a name.
    Import(&'a ImportedUnit),
    Unknown,
}

/// What the imports of one scope say of a name.
enum FromImports {
    Found(Target),
    NotThere,
    /// An import that cannot be read, or comes after the one that has the
    /// name, may define it.
    Maybe(Option<Target>),
}

type Names = Rc<HashMap<String, SyntaxToken>>;

/// Resolves the names of one document.
pub(super) struct Resolver<'a> {
    root: SyntaxNode,
    imports: &'a [ImportedUnit],
    prelude: &'a SymbolTable,
    /// The names each scope declares, or each declaration has as
    /// parameters.
    names: RefCell<HashMap<SyntaxNode, Names>>,
    /// Answers already given. Without them a chain of nested lookups would
    /// take time exponential in its depth.
    resolved: RefCell<HashMap<TextSize, Resolution>>,
}

impl<'a> Resolver<'a> {
    pub(super) fn new(
        root: &SyntaxNode,
        imports: &'a [ImportedUnit],
        prelude: &'a SymbolTable,
    ) -> Self {
        Self {
            root: root.clone(),
            imports,
            prelude,
            names: RefCell::default(),
            resolved: RefCell::default(),
        }
    }

    /// What the name at `offset` refers to, with the name and its range.
    pub(super) fn at(&self, offset: TextSize) -> Option<(String, TextRange, Resolution)> {
        if let Some(token) = scope::name_at(&self.root, offset) {
            let name = scope::name_text(&token)?.to_string();
            return Some((name, token.text_range(), self.resolve(&token)));
        }
        let (name, range) = import_names(&self.root)
            .into_iter()
            .find(|(_, range)| range.contains_inclusive(offset))?;
        let resolution = Resolution {
            target: Some(Target::Here(range)),
            certain: true,
        };
        Some((name, range, resolution))
    }

    /// Every token that is written `name`, with what it refers to.
    pub(super) fn all_named(&self, name: &str) -> Vec<(SyntaxToken, Resolution)> {
        scope::all_names(&self.root)
            .filter(|t| scope::name_text(t) == Some(name))
            .map(|t| {
                let resolution = self.resolve(&t);
                (t, resolution)
            })
            .collect()
    }

    /// What `token`, which holds a name, refers to.
    pub(super) fn resolve(&self, token: &SyntaxToken) -> Resolution {
        let start = token.text_range().start();
        if let Some(known) = self.resolved.borrow().get(&start) {
            return known.clone();
        }
        let resolution = self.resolve_afresh(token);
        self.resolved.borrow_mut().insert(start, resolution.clone());
        resolution
    }

    fn resolve_afresh(&self, token: &SyntaxToken) -> Resolution {
        let Some(name) = scope::name_text(token) else {
            return Resolution::UNKNOWN;
        };
        if name == "." || scope::is_reserved_name(name) {
            return Resolution::UNKNOWN;
        }
        if let Some(binder) = scope::binder(token) {
            let names = match &binder {
                Binder::Declared { scope } if is_monadic(scope) => return here(token, true),
                Binder::Declared { scope } => self.declared(scope),
                Binder::Parameter { scope } | Binder::Shorthand { scope } => {
                    self.parameters(&scope.parent().expect("a body is in a declaration"))
                }
            };
            return here(names.get(name).unwrap_or(token), true);
        }
        if scope::is_in_head(token) {
            return Resolution::UNKNOWN;
        }
        let Some(element) = token.parent() else {
            return Resolution::UNKNOWN;
        };

        let mut certain = true;
        // `o.name`, which is only ever a field.
        if let Some(object) = before_dot(&element) {
            match self.field(object.as_ref(), name) {
                Some(target) => {
                    return Resolution {
                        target: Some(target),
                        certain: true,
                    }
                }
                None => match object.map(|o| self.fields(&o)) {
                    // What follows a monadic block is not a field of it.
                    Some(Fields::Monadic(block)) => {
                        certain = block.kind() == SyntaxKind::BRACKET_BLOCK
                    }
                    _ => return Resolution::UNKNOWN,
                },
            }
        }

        // Operators are not looked up in a block, nor are names that need
        // quotes.
        let can_be_looked_up = is_normal(name);
        let mut node = element.clone();
        while let Some(parent) = node.parent() {
            if node != element {
                if let Some(object) = before_dot(&node) {
                    let fields = object.as_ref().map_or(Fields::Unknown, |o| self.fields(o));
                    let scoped = matches!(
                        fields,
                        Fields::Block { literal: true, .. } | Fields::Monadic(_)
                    );
                    if scoped || can_be_looked_up {
                        if let Some(target) = self.field(object.as_ref(), name) {
                            return Resolution {
                                target: Some(target),
                                certain,
                            };
                        }
                        certain &= match &fields {
                            Fields::Block { block, .. } => !is_open(block),
                            Fields::Monadic(block) => block.kind() == SyntaxKind::BRACKET_BLOCK,
                            Fields::Namespace(..) | Fields::Import(_) => true,
                            Fields::Unknown => false,
                        };
                    }
                }
            }

            let (names, meta) = match parent.kind() {
                SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK
                    if node.kind() == SyntaxKind::DECLARATION && is_monadic(&parent) =>
                {
                    if let Some(binder) = bound_before(&node, name) {
                        return here(&binder, certain);
                    }
                    let meta = parent.children().find_map(BlockMetadata::cast);
                    (None, meta.and_then(|m| m.soup()))
                }
                SyntaxKind::UNIT | SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK
                    if node.kind() != SyntaxKind::BLOCK_META =>
                {
                    let meta = parent.children().find_map(BlockMetadata::cast);
                    (Some(self.declared(&parent)), meta.and_then(|m| m.soup()))
                }
                SyntaxKind::DECLARATION if node.kind() == SyntaxKind::DECL_BODY => {
                    let meta = Declaration::cast(parent.clone()).and_then(|d| d.meta());
                    (Some(self.parameters(&parent)), meta.and_then(|m| m.soup()))
                }
                _ => (None, None),
            };
            if let Some(binder) = names.as_ref().and_then(|n| n.get(name)) {
                return here(binder, certain);
            }
            match meta.map_or(FromImports::NotThere, |m| self.look_in_imports(&m, name)) {
                FromImports::Found(target) => {
                    return Resolution {
                        target: Some(target),
                        certain,
                    }
                }
                FromImports::Maybe(Some(target)) => {
                    return Resolution {
                        target: Some(target),
                        certain: false,
                    }
                }
                FromImports::Maybe(None) => certain = false,
                FromImports::NotThere => {}
            }
            node = parent;
        }

        let place = self.prelude.lookup(name).first().map(|s| location(s));
        Resolution {
            target: Some(Target::Elsewhere(vec![name.to_string()], place)),
            certain,
        }
    }

    /// The names that `scope`, a unit or some kind of block, declares.
    fn declared(&self, scope: &SyntaxNode) -> Names {
        self.names_of(scope, || {
            let mut names: Vec<SyntaxToken> = scope
                .children()
                .filter_map(Declaration::cast)
                .filter_map(|d| scope::declared_name(&d.head()?))
                .collect();
            if is_monadic(scope) {
                names.reverse();
            }
            names
        })
    }

    /// The parameters of `declaration`.
    fn parameters(&self, declaration: &SyntaxNode) -> Names {
        self.names_of(declaration, || {
            let head = Declaration::cast(declaration.clone()).and_then(|d| d.head());
            head.into_iter()
                .flat_map(|h| scope::all_names(h.syntax()))
                .filter(|t| {
                    matches!(
                        scope::binder(t),
                        Some(Binder::Parameter { .. } | Binder::Shorthand { .. })
                    )
                })
                .collect()
        })
    }

    fn names_of(&self, node: &SyntaxNode, tokens: impl FnOnce() -> Vec<SyntaxToken>) -> Names {
        if let Some(names) = self.names.borrow().get(node) {
            return names.clone();
        }
        let mut names = HashMap::new();
        for token in tokens() {
            if let Some(name) = scope::name_text(&token) {
                names.entry(name.to_string()).or_insert(token.clone());
            }
        }
        let names = Rc::new(names);
        self.names.borrow_mut().insert(node.clone(), names.clone());
        names
    }

    /// The field `name` of the element `object`, if it is known to have it.
    fn field(&self, object: Option<&SyntaxNode>, name: &str) -> Option<Target> {
        match self.fields(object?) {
            Fields::Block { block, .. } | Fields::Monadic(block) => self
                .declared(&block)
                .get(name)
                .map(|t| Target::Here(t.text_range())),
            Fields::Namespace(symbol, mut path) => {
                let child = symbol.children.iter().find(|c| c.name == name)?;
                path.push(name.to_string());
                Some(Target::Elsewhere(path, Some(location(child))))
            }
            Fields::Import(unit) => {
                let symbol = *unit.names.lookup(name).first()?;
                Some(Target::Elsewhere(
                    vec![name.to_string()],
                    Some(location(symbol)),
                ))
            }
            Fields::Unknown => None,
        }
    }

    /// What is known of the value of `object`, the element before a dot.
    fn fields(&self, object: &SyntaxNode) -> Fields<'a> {
        match object.kind() {
            SyntaxKind::BRACKET_BLOCK => Fields::Monadic(object.clone()),
            SyntaxKind::BLOCK if is_monadic(object) => Fields::Monadic(object.clone()),
            SyntaxKind::BLOCK => Fields::Block {
                block: object.clone(),
                literal: true,
            },
            SyntaxKind::NAME => {
                let Some(token) = object.first_token() else {
                    return Fields::Unknown;
                };
                match self.resolve(&token) {
                    Resolution {
                        target: Some(target),
                        certain: true,
                    } => self.fields_of_target(&target),
                    _ => Fields::Unknown,
                }
            }
            _ => Fields::Unknown,
        }
    }

    fn fields_of_target(&self, target: &Target) -> Fields<'a> {
        match target {
            Target::Here(range) => {
                let token = self.root.token_at_offset(range.start()).right_biased();
                match token {
                    Some(t) if t.kind() == SyntaxKind::STRING => self.named_import(&t),
                    Some(t) => value_block(&t).map_or(Fields::Unknown, |block| Fields::Block {
                        block,
                        literal: false,
                    }),
                    None => Fields::Unknown,
                }
            }
            Target::Elsewhere(path, Some(place)) => {
                let tables = self.imports.iter().map(|i| &i.names).chain([self.prelude]);
                for table in tables {
                    let mut symbols = table.lookup(&path[0]);
                    for name in &path[1..] {
                        symbols = symbols
                            .into_iter()
                            .flat_map(|s| s.children.iter().filter(|c| c.name == *name))
                            .collect();
                    }
                    if let Some(symbol) = symbols.into_iter().find(|s| location(s) == *place) {
                        return Fields::Namespace(symbol, path.clone());
                    }
                }
                Fields::Unknown
            }
            Target::Elsewhere(_, None) => Fields::Unknown,
        }
    }

    /// The file that the string `token` imports.
    fn named_import(&self, token: &SyntaxToken) -> Fields<'a> {
        ImportSpec::read(token)
            .and_then(|spec| self.unit(&spec.input))
            .map_or(Fields::Unknown, Fields::Import)
    }

    fn unit(&self, input: &Input) -> Option<&'a ImportedUnit> {
        let Locator::Fs(path) = input.locator() else {
            return None;
        };
        if input.format() != "eu" {
            return None;
        }
        self.imports.iter().find(|i| i.path == *path)
    }

    /// Look `name` up in the imports that `meta`, the metadata of a unit,
    /// block or declaration, gives.
    fn look_in_imports(&self, meta: &Soup, name: &str) -> FromImports {
        let mut maybe = false;
        for token in import_strings(meta).into_iter().rev() {
            let Some(spec) = token.as_ref().and_then(ImportSpec::read) else {
                maybe = true;
                continue;
            };
            let target = match (&spec.name, self.unit(&spec.input)) {
                (Some((prefix, range)), _) if prefix == name => Target::Here(*range),
                (Some(_), _) => continue,
                (None, Some(unit)) => match unit.names.lookup(name).first() {
                    Some(symbol) => {
                        Target::Elsewhere(vec![name.to_string()], Some(location(symbol)))
                    }
                    None => continue,
                },
                (None, None) => {
                    maybe = true;
                    continue;
                }
            };
            return if maybe {
                FromImports::Maybe(Some(target))
            } else {
                FromImports::Found(target)
            };
        }
        if maybe {
            FromImports::Maybe(None)
        } else {
            FromImports::NotThere
        }
    }
}

fn here(token: &SyntaxToken, certain: bool) -> Resolution {
    Resolution {
        target: Some(Target::Here(token.text_range())),
        certain,
    }
}

fn location(symbol: &SymbolInfo) -> Location {
    Location {
        uri: symbol.uri.clone(),
        range: symbol.selection_range,
    }
}

fn is_normal(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(lex::is_normal_start) && chars.all(lex::is_normal_continuation)
}

/// If the element `node` follows a dot, the element before the dot, or
/// `None` where nothing is.
fn before_dot(node: &SyntaxNode) -> Option<Option<SyntaxNode>> {
    let previous = |node: &SyntaxNode| {
        std::iter::successors(node.prev_sibling_or_token(), |e| e.prev_sibling_or_token())
            .find(|e| !e.kind().is_trivial())
            .and_then(|e| e.into_node())
    };
    let dot = previous(node).filter(|n| {
        n.kind() == SyntaxKind::NAME
            && n.first_token()
                .is_some_and(|t| t.kind() == SyntaxKind::OPERATOR_IDENTIFIER && t.text() == ".")
    })?;
    Some(previous(&dot))
}

/// The block that is the whole value of the property that `token` names.
fn value_block(token: &SyntaxToken) -> Option<SyntaxNode> {
    let Binder::Declared { scope } = scope::binder(token)? else {
        return None;
    };
    // A monadic block's names are given what the action returns, not what
    // is written.
    if is_monadic(&scope) {
        return None;
    }
    let declaration = token.parent_ancestors().find_map(Declaration::cast)?;
    if !matches!(
        declaration.head()?.classify_declaration(),
        DeclarationKind::Property(_)
    ) {
        return None;
    }
    match declaration.body()?.soup()?.singleton()? {
        Element::Block(b) if !is_monadic(b.syntax()) => Some(b.syntax().clone()),
        _ => None,
    }
}

/// Whether `node` is a block that binds its names one after another in a
/// monad: a bracket block, or one tagged as `{ :io … }`,
/// `{ { monad: … } … }` or `{ { :monad … } … }`.
fn is_monadic(node: &SyntaxNode) -> bool {
    if node.kind() == SyntaxKind::BRACKET_BLOCK {
        return true;
    }
    let meta = Block::cast(node.clone())
        .and_then(|b| b.meta())
        .and_then(|m| m.soup());
    match meta.as_ref().and_then(|s| s.elements().next()) {
        // With more after it, a symbol says nothing of a monad.
        Some(Element::Lit(lit)) if meta.and_then(|s| s.singleton()).is_some() => {
            matches!(lit.value(), Some(LiteralValue::Sym(s))
                if !matches!(s.value(), Some("main" | "suppress")))
        }
        Some(Element::Block(b)) => b.meta().is_some() || has_key(&b, "monad"),
        _ => false,
    }
}

/// The last name spelt `name` that is bound before `declaration` in the same
/// monadic block.
fn bound_before(declaration: &SyntaxNode, name: &str) -> Option<SyntaxToken> {
    std::iter::successors(declaration.prev_sibling(), |n| n.prev_sibling())
        .filter_map(Declaration::cast)
        .filter_map(|d| scope::declared_name(&d.head()?))
        .find(|token| scope::name_text(token) == Some(name))
}

/// Whether the value of `block` can hold more than what it declares.
fn is_open(block: &SyntaxNode) -> bool {
    Block::cast(block.clone())
        .and_then(|b| b.meta())
        .is_some_and(|m| {
            m.soup().is_some_and(|s| {
                s.elements().any(|e| match e {
                    Element::Block(b) => has_key(&b, "import") || has_key(&b, "parse-embed"),
                    _ => true,
                })
            })
        })
}

fn has_key(block: &Block, key: &str) -> bool {
    value_of_key(block, key).is_some()
}

fn value_of_key(block: &Block, key: &str) -> Option<Declaration> {
    block.declarations().find(|d| {
        matches!(
            d.head().map(|h| h.classify_declaration()),
            Some(DeclarationKind::Property(p)) if p.value() == key
        )
    })
}

/// An import given as a string, such as `"lib=a.eu"`.
struct ImportSpec {
    /// The name before the `=`, and where it is written.
    name: Option<(String, TextRange)>,
    input: Input,
}

impl ImportSpec {
    fn read(token: &SyntaxToken) -> Option<Self> {
        let text = token.text().strip_prefix('"')?.strip_suffix('"')?;
        let input = Input::from_str(text).ok()?;
        let name = input.name().as_ref().and_then(|name| {
            let before = text.find(name.as_str())?;
            let start = token.text_range().start() + TextSize::of('"');
            let at = start + TextSize::try_from(before).ok()?;
            Some((name.clone(), TextRange::at(at, TextSize::of(name.as_str()))))
        });
        Some(Self { name, input })
    }
}

/// The strings in the `import:` key of some metadata, in order, with `None`
/// for an import that is not a plain string.
fn import_strings(meta: &Soup) -> Vec<Option<SyntaxToken>> {
    let string = |element: Option<Element>| match element {
        Some(Element::Lit(lit)) => match lit.value() {
            Some(LiteralValue::Str(s)) => Some(s.syntax().clone()),
            _ => None,
        },
        _ => None,
    };
    let mut strings = Vec::new();
    for element in meta.elements() {
        let Element::Block(block) = element else {
            continue;
        };
        let Some(imports) = value_of_key(&block, "import") else {
            continue;
        };
        match imports
            .body()
            .and_then(|b| b.soup())
            .and_then(|s| s.singleton())
        {
            Some(Element::List(list)) => {
                strings.extend(list.items().map(|item| string(item.singleton())))
            }
            other => strings.push(string(other)),
        }
    }
    strings
}

/// The names given to imports anywhere in the document, with their places.
pub(super) fn import_names(root: &SyntaxNode) -> Vec<(String, TextRange)> {
    root.descendants()
        .filter(|n| matches!(n.kind(), SyntaxKind::BLOCK_META | SyntaxKind::DECL_META))
        .filter_map(|n| n.children().find_map(Soup::cast))
        .flat_map(|soup| import_strings(&soup))
        .flatten()
        .filter_map(|token| ImportSpec::read(&token)?.name)
        .collect()
}

#[cfg(test)]
mod tests {
    use std::path::Path;

    use lsp_types::{GotoDefinitionResponse, Position, Range, Url};

    use super::super::diagnostics::LineIndex;
    use super::super::testing::LspTestSession;

    /// A document with some of its names marked: `«x»` for each that refers
    /// to one thing, and `«*x»` for the one that defines it.
    struct Marked {
        text: String,
        definition: Option<Range>,
        /// The marked names, the definition among them, in order.
        names: Vec<Range>,
    }

    impl Marked {
        fn new(marked: &str) -> Self {
            let mut text = String::new();
            let mut spans = Vec::new();
            let mut definition = None;
            for (i, part) in marked.split(['«', '»']).enumerate() {
                let name = part.strip_prefix('*').filter(|_| i % 2 == 1);
                let start = text.len() as u32;
                text.push_str(name.unwrap_or(part));
                if i % 2 == 1 {
                    let span = rowan::TextRange::new(start.into(), (text.len() as u32).into());
                    if name.is_some() {
                        assert!(definition.replace(span).is_none(), "two definitions");
                    }
                    spans.push(span);
                }
            }
            let lines = LineIndex::new(&text);
            Self {
                definition: definition.map(|d| lines.range(d)),
                names: spans.into_iter().map(|s| lines.range(s)).collect(),
                text: text.clone(),
            }
        }

        /// The document with the marked names replaced.
        fn renamed(marked: &str, new_name: &str) -> String {
            let parts = marked.split(['«', '»']).enumerate();
            parts
                .map(|(i, part)| if i % 2 == 1 { new_name } else { part })
                .collect()
        }
    }

    fn definition(session: &LspTestSession, at: Position) -> Option<(lsp_types::Url, Range)> {
        match session.goto_definition(at.line, at.character)? {
            GotoDefinitionResponse::Scalar(place) => Some((place.uri, place.range)),
            other => panic!("unexpected response: {other:?}"),
        }
    }

    fn references(session: &LspTestSession, at: Position, declaration: bool) -> Vec<Range> {
        let found = session.references(at.line, at.character, declaration);
        found.into_iter().map(|place| place.range).collect()
    }

    /// Check that go-to-definition and references agree on every marked
    /// name, from both ends of it.
    #[track_caller]
    fn check_places(session: &LspTestSession, marked: &str) -> Marked {
        let expected = Marked::new(marked);
        for name in &expected.names {
            for at in [name.start, name.end] {
                if let Some(place) = expected.definition {
                    let found = definition(session, at).map(|(_, range)| range);
                    assert_eq!(found, Some(place), "definition from {at:?} in\n{marked}");
                }
                assert_eq!(
                    references(session, at, true),
                    expected.names,
                    "references from {at:?} in\n{marked}"
                );
                let uses: Vec<Range> = expected
                    .names
                    .iter()
                    .filter(|r| Some(**r) != expected.definition)
                    .copied()
                    .collect();
                assert_eq!(references(session, at, false), uses, "uses in\n{marked}");
            }
        }
        expected
    }

    /// Check that definition, references and rename agree on every marked
    /// name, and leave the others alone.
    #[track_caller]
    fn check(session: &mut LspTestSession, marked: &str, new_name: &str) {
        session.open(&Marked::new(marked).text);
        let expected = check_places(session, marked);
        for name in &expected.names {
            assert_eq!(
                session.renamed(name.start.line, name.start.character, new_name),
                Ok(Marked::renamed(marked, new_name)),
                "rename from {:?} in\n{marked}",
                name.start
            );
        }
    }

    /// Check that definition and references agree, but that a rename is
    /// refused with `reason`.
    #[track_caller]
    fn check_refused(session: &mut LspTestSession, marked: &str, reason: &str) {
        session.open(&Marked::new(marked).text);
        let expected = check_places(session, marked);
        for name in &expected.names {
            let refusal = session
                .renamed(name.start.line, name.start.character, "renamed")
                .expect_err("a refusal");
            assert!(refusal.contains(reason), "{refusal}\nin\n{marked}");
        }
    }

    #[test]
    fn definition_references_and_rename_agree() {
        let mut session = LspTestSession::new();
        for marked in [
            // Parameters that shadow a declaration, and each other.
            "«*x»: 1\nf(x): x\ng: «x» + f(«x»)\n",
            "x: 1\nf(«*x»): «x» + 1\ng(x): x\n",
            "f(«*x»): { a: «x» b(x): x }\n",
            // Blocks: the nearest declaration, also within its own value.
            "«*x»: 1\na: { x: 2 b: x }\nc: «x»\n",
            "x: 1\na: { «*x»: 2 b: «x» c: { d: «x» } }\ne: x\n",
            "x: 1\na: { «*x»: «x» }\n",
            // Metadata is outside the block, and outside the parameters.
            "«*x»: 1\na: { { k: «x» } x: 2 }\n",
            "«*x»: 1\n` { k: «x» }\nf(x): x\n",
            // The first of two declarations is the one that is used.
            "f({k: «*a»}, [h : t]): «a» + h ++ t\n",
            "a: 1\nf([«*a», [b, c]]): «a» + b\n",
            "f([h : «*t»]): \"{«t»}\"\nt: 2\n",
            "f({k: [«*a» : b], l: {m: c}}): «a» + b + c\n",
            // Interpolation.
            "«*x»: 1\na: \"{«x»} {«x»:%d} {{x}} x\"\nb(x): c\"{x}\"\n",
            "«*o»: { x: 1 }\na: \"{«o».x}\"\n",
            "«*up»: str.to-upper\na(s): \"{s:«up»} up\"\n",
            "x: 1\no: { «*x»: 2 }\na: \"{o.«x»} {x}\"\n",
            // Fields of blocks that are written out.
            "x: 1\no: { «*x»: 2 }\na: o.«x» + x\n",
            "o: { p: { «*x»: 1 } x: 2 }\na: o.p.«x» + o.x\n",
            "o: { p: { x: 1 } «*x»: 2 }\na: o.p.x + o.«x»\n",
            "a: { «*x»: 1 }.«x»\nx: 2\n",
            // What follows a dot is evaluated in the block before it.
            "x: 1\na: { «*x»: 2 }.(«x» + 1)\n",
            "«*x»: 1\na: { y: 2 }.(«x» + y)\n",
            "x: 1\no: { «*x»: 2 }\na: o.(«x» + 1)\nb: o.\"{«x»}\"\nc: o.[«x»]\n",
            "x: 1\no: { x: 2 }\na: o.{ «*x»: 3 b: «x» }\n",
            // An argument is not.
            "«*x»: 1\no: { x: 2 f(a): a }\nb: o.f(«x»)\n",
            // The binds of a monadic block, and what follows it.
            "r: 1\na: { :io «*r»: io.shell(\"a\") s: «r» }.(«r».stdout)\n",
            "r: 1\na: { :io «*r»: io.shell(\"a\") }.«r»\n",
            // Each bind is in the scope of those before it.
            "«*x»: 5\na: { :let x: «x» + 1 }.(x)\n",
            "«*y»: 7\na: { :let x: «y» y: 1 }.(x + y)\n",
            "a: { :let x: 1 «*x»: x + 1 y: «x» }.(«x»)\n",
            "a: { :let «*x»: 1 x: «x» + 1 }.(x)\n",
            // An operator is not looked up in a block that has a name.
            "o: { (a +++ b): a }\n(a «*+++» b): b\nc: o.(1 «+++» 2)\n",
            // A field of another value leaves the names of the file alone.
            "«*x»: 1\nf(p): p.x + «x»\ng({x: a}): a\n",
        ] {
            let new_name = if marked.contains("+++") {
                "&&&"
            } else {
                "renamed"
            };
            check(&mut session, marked, new_name);
        }
    }

    #[test]
    fn definition_references_and_rename_agree_on_type_aliases() {
        let mut session = LspTestSession::new();
        for marked in [
            // The declaration that carries a definition has its own name.
            "` { type-def: \"«*Point»\" }\nPoint: 1\n\
             ` { type: \"«Point» -> [«Point»]\" }\nf(p): Point\n",
            "` { type: \"«Point»\" }\na: 1\n` { types: { «*Point»: \"number\" } }\nb: 2\n",
            "` { type-def: \"«*Point»\" }\np: 1\n\
             ` { types: { Points: \"[«Point»]\" } }\nq: match?(s\"«Point»\", p)\n",
        ] {
            check(&mut session, marked, "Coord");
        }
    }

    #[test]
    fn a_rename_is_refused_where_the_others_agree() {
        let mut session = LspTestSession::new();
        for (marked, reason) in [
            ("f({«*x»}): «x» + 1\nx: 2\n", "its pattern reads"),
            ("o: { «*x»: 1 }\na: o.«x»\nb: o lookup(:x)\n", "as a symbol"),
            ("a: { «*x»: 1 b: «x» }\nf(o): o.x\n", "may or may not"),
            (
                "a: «map»(inc) {map: 1}\nb: «map»(dec)\n",
                "not defined in this file",
            ),
        ] {
            check_refused(&mut session, marked, reason);
        }
    }

    /// A session with a document that can import `tests/lsp/import_lib.eu`.
    fn importing_session() -> LspTestSession {
        let mut session = LspTestSession::new();
        session.set_uri(test_uri("importer.eu").as_str());
        session
    }

    /// The URI of a file in `tests/lsp`.
    fn test_uri(name: &str) -> Url {
        let directory = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/lsp");
        Url::from_file_path(directory.join(name)).expect("an absolute path")
    }

    #[test]
    fn names_from_an_import_are_defined_in_its_file() {
        let mut session = importing_session();
        for marked in [
            "{ import: \"import_lib.eu\" }\na: «double»(1) + «double»(2)\nf(double): double\n",
            "{ import: \"lib=import_lib.eu\" }\ndouble: 1\na: lib.«double»(double)\nb: lib.«double»(2)\n",
            "a: { { import: \"import_lib.eu\" } b: «double»(1) }\nc: double\n",
            "` { import: \"import_lib.eu\" }\na: «double»(1)\nb: double(2)\n",
        ] {
            session.run_pipeline(&Marked::new(marked).text);
            let expected = check_places(&session, marked);
            for name in &expected.names {
                let (uri, range) = definition(&session, name.start).expect("a definition");
                assert_eq!(uri, test_uri("import_lib.eu"));
                // `double(x)`, in the third line.
                assert_eq!(range, Range::new(Position::new(2, 0), Position::new(2, 6)));
                let refusal = session
                    .renamed(name.start.line, name.start.character, "twice")
                    .expect_err("a refusal");
                assert!(refusal.contains("not defined in this file"), "{refusal}");
            }
        }
    }

    #[test]
    fn the_name_of_an_import_is_defined_by_it() {
        let mut session = importing_session();
        for marked in [
            "{ import: \"«*lib»=import_lib.eu\" }\na: «lib».double(1)\nf(lib): lib.double\n",
            "a: { { import: \"«*lib»=import_lib.eu\" } b: «lib».double(1) }\nlib: 1\n",
        ] {
            session.run_pipeline(&Marked::new(marked).text);
            check(&mut session, marked, "renamed");
        }
    }

    /// Check that go-to-definition finds nothing from the marked names.
    #[track_caller]
    fn check_unknown(session: &LspTestSession, marked: &str) {
        for name in Marked::new(marked).names {
            let found = definition(session, name.start);
            assert_eq!(found, None, "definition from {:?} in\n{marked}", name.start);
        }
    }

    #[test]
    fn a_field_that_the_file_does_not_show_has_no_definition() {
        let mut session = LspTestSession::new();
        for marked in [
            "x: 1\nf(p): p.«x»\n",
            "f({«name»: n}): n\nname: 1\n",
            // What an action returns is not what is written.
            "a: { :io x: io.return(1) }\nb: a.«x»\n",
            "a: { :io x: { k: 1 } y: x.«k» }\n",
        ] {
            session.open(&Marked::new(marked).text);
            check_unknown(&session, marked);
        }
        // Nor has a name of a file that is imported as text.
        let mut session = importing_session();
        let marked = "{ import: [\"import_lib.eu\", \"t=text@import_lib.eu\"] }\na: t.«double»\n";
        session.run_pipeline(&Marked::new(marked).text);
        check_unknown(&session, marked);
    }

    #[test]
    fn the_first_of_two_declarations_is_the_definition() {
        let mut session = LspTestSession::new();
        let marked = "a: { «*x»: 1 «x»: 2 b: «x» }\n";
        session.open(&Marked::new(marked).text);
        let expected = Marked::new(marked);
        for name in &expected.names {
            let found = definition(&session, name.start).map(|(_, range)| range);
            assert_eq!(found, expected.definition);
            // The second is a declaration too, so it is not a use.
            assert_eq!(references(&session, name.start, true), expected.names);
            assert_eq!(references(&session, name.start, false), expected.names[2..]);
        }
    }

    #[test]
    fn an_import_that_cannot_be_read_may_define_any_name() {
        let mut session = importing_session();
        for marked in [
            "{ import: [\"«*lib»=import_lib.eu\", \"missing.eu\"] }\na: «lib»\n",
            "«*x»: 1\na: { { import: \"missing.eu\" } y: 2 }.(«x» + y)\n",
        ] {
            check_refused(&mut session, marked, "may or may not refer");
        }
        // The last import that has the name is the one that is used.
        check(
            &mut session,
            "{ import: [\"missing.eu\", \"lib=a.eu\", \"«*lib»=import_lib.eu\"] }\na: «lib»\n",
            "renamed",
        );
    }
}
