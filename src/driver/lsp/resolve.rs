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

use std::cell::{OnceCell, RefCell};
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::rc::Rc;
use std::str::FromStr;

use lsp_types::{Location, Url};
use rowan::ast::AstNode;
use rowan::{TextRange, TextSize, WalkEvent};

use super::diagnostics::LineIndex;
use super::scope::{self, Binder};
use super::symbol_table::{self, SymbolInfo, SymbolSource, SymbolTable};
use crate::syntax::input::{Input, Locator};
use crate::syntax::rowan::ast::{
    AstToken, Block, BlockMetadata, BracketBlock, Declaration, DeclarationKind, Element, HasSoup,
    LiteralValue, Soup,
};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::lex;

/// The names of a file that the document imports.
pub(super) struct ImportedUnit {
    /// The path as the import gives it.
    path: PathBuf,
    names: SymbolTable,
    /// What the file itself imports, in the order of [`imports_in_order`].
    imports: Vec<NestedImport>,
    /// The names that its bracket pairs use where the brackets are used.
    pairs: Vec<(String, String)>,
}

/// An import of an imported file.
struct NestedImport {
    /// `None` for an import that is not a plain string.
    spec: Option<ImportSpec>,
    /// Where the name that it is given is written.
    place: Option<Location>,
    /// Whether it is for all of the file, not just a part.
    for_unit: bool,
}

impl ImportedUnit {
    pub(super) fn new(path: PathBuf, uri: &Url, source: &str) -> Self {
        let unit = crate::syntax::rowan::parse_unit(source).tree();
        let mut names = SymbolTable::new();
        names.add_from_unit(&unit, source, uri, SymbolSource::Import);
        let lines = LineIndex::new(source);
        let imports = imports_in_order(unit.syntax())
            .into_iter()
            .map(|import| {
                let spec = import.string.as_ref().and_then(ImportSpec::read);
                let name = spec.as_ref().and_then(|s| s.name.as_ref());
                NestedImport {
                    place: name.map(|(_, range)| Location {
                        uri: uri.clone(),
                        range: lines.range(*range),
                    }),
                    spec: spec.filter(|_| import.is_read),
                    for_unit: import.for_unit,
                }
            })
            .collect();
        Self {
            path,
            names,
            imports,
            pairs: names_of_pairs(unit.syntax()),
        }
    }

    /// What it imports for all of it; `None` for what cannot be read.
    fn unit_imports(&self) -> impl Iterator<Item = Option<&ImportSpec>> {
        let imports = self.imports.iter().filter(|i| i.for_unit);
        imports.map(|i| i.spec.as_ref())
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
    /// It is defined there, unless the file was imported before.
    Unless(Target),
}

impl FromImports {
    fn found(target: Target, maybe: bool) -> Self {
        if maybe {
            Self::Maybe(Some(target))
        } else {
            Self::Found(target)
        }
    }

    fn not_found(maybe: bool) -> Self {
        if maybe {
            Self::Maybe(None)
        } else {
            Self::NotThere
        }
    }
}

/// What an import brings into scope, the innermost first.
type Brought<'a> = Vec<Layer<'a>>;

enum Layer<'a> {
    /// All that a file declares.
    Names(&'a ImportedUnit),
    /// The name given to an import.
    Name(String, Target),
    /// A file that cannot be read, or is data.
    Unread,
}

/// What each import of a document brings into scope.
struct Imports<'a> {
    /// By where the string of the import starts.
    brought: HashMap<TextSize, Brought<'a>>,
    /// Whether it is known which files are read, and in which order.
    is_known: bool,
}

/// Follows the desugarer through the imports of a document, in order
/// (`Desugarer::translate_import`): a file that one of its files imports
/// brings in nothing if it has been imported already, nor does any import
/// after that.
struct ImportReader<'r, 'a> {
    resolver: &'r Resolver<'a>,
    direct: HashSet<ImportKey>,
    nested: HashSet<ImportKey>,
    /// The first name that the document gives to each file.
    first_names: HashMap<Locator, String>,
    is_known: bool,
}

/// An import of a file under one name and under another are different.
type ImportKey = (Locator, Option<String>);

impl<'a> ImportReader<'_, 'a> {
    /// Read an import of the document itself.
    fn read(&mut self, spec: &ImportSpec) -> Brought<'a> {
        let locator = spec.input.locator().clone();
        let name = spec.name.as_ref().map(|(name, _)| name.clone());
        let key = (locator.clone(), name.clone());
        let Some((name, range)) = &spec.name else {
            if self.nested.contains(&key) {
                return Vec::new();
            }
            self.direct.insert(key);
            return self.read_file(spec);
        };
        let first = self.first_names.get(&locator);
        if first.is_none_or(|first| first == name) {
            if self.nested.contains(&key) {
                return Vec::new();
            }
            self.direct.insert(key);
            self.first_names.insert(locator, name.clone());
        }
        vec![Layer::Name(name.clone(), Target::Here(*range))]
    }

    /// Read what a file brings in: its own names, then those of the files
    /// that it imports for all of it, the last one first.
    fn read_file(&mut self, spec: &ImportSpec) -> Brought<'a> {
        let Some(unit) = self.resolver.unit(&spec.input) else {
            // It may import any file, and data none.
            self.is_known &= spec.input.format() != "eu";
            return vec![Layer::Unread];
        };
        let mut brought = Vec::new();
        for import in &unit.imports {
            let nested = self.read_nested(import);
            if import.for_unit {
                brought.push(nested);
            }
        }
        let own = std::iter::once(Layer::Names(unit));
        own.chain(brought.into_iter().rev().flatten()).collect()
    }

    fn read_nested(&mut self, import: &'a NestedImport) -> Brought<'a> {
        let Some(spec) = &import.spec else {
            self.is_known = false;
            return vec![Layer::Unread];
        };
        let name = spec.name.as_ref().map(|(name, _)| name.clone());
        let key = (spec.input.locator().clone(), name);
        if self.direct.contains(&key) || !self.nested.insert(key) {
            return Vec::new();
        }
        // What a file with a name imports is hidden behind it, and does not
        // count as imported.
        match (&spec.name, &import.place) {
            (Some((name, _)), Some(place)) => {
                vec![Layer::Name(name.clone(), elsewhere(name, place.clone()))]
            }
            _ => self.read_file(spec),
        }
    }
}

/// How a block binds its names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Binding {
    /// All at once, as an ordinary block does.
    Together,
    /// One after another, in a monad.
    InTurn,
    /// One or the other: that depends on an import that cannot be read.
    Unknown,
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
    /// The monads that the document declares, with where each ends.
    monads: OnceCell<Vec<(String, TextSize)>>,
    /// The files imported for all of the document, themselves or through
    /// another, and whether all of them can be read.
    units: OnceCell<(Vec<&'a ImportedUnit>, bool)>,
    brought: OnceCell<Imports<'a>>,
    /// As [`names_of_pairs`] gives, for the document and its imports.
    pairs: OnceCell<Vec<(String, String)>>,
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
            monads: OnceCell::new(),
            units: OnceCell::new(),
            brought: OnceCell::new(),
            pairs: OnceCell::new(),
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

    /// Where the prelude declares `name` at its top.
    pub(super) fn prelude_place(&self, name: &str) -> Option<Location> {
        self.prelude.lookup(name).first().map(|s| location(s))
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
                Binder::Declared { scope } => match self.binding(scope) {
                    Binding::Together => self.declared(scope),
                    Binding::InTurn => return here(token, true),
                    Binding::Unknown => {
                        let first = self.declared(scope).get(name) == Some(token);
                        let only = first && bound_after(token).is_none();
                        return here(token, only);
                    }
                },
                Binder::Parameter { scope } | Binder::Shorthand { scope } => {
                    self.parameters(&scope.parent().expect("a body is in a declaration"))
                }
            };
            return here(names.get(name).unwrap_or(token), true);
        }
        if scope::is_in_head(token) {
            return Resolution::UNKNOWN;
        }
        token.parent().map_or(Resolution::UNKNOWN, |element| {
            self.resolve_from(&element, name)
        })
    }

    /// What `name` refers to where the element `element` is.
    pub(super) fn resolve_from(&self, element: &SyntaxNode, name: &str) -> Resolution {
        let mut certain = true;
        // `o.name`, which is only ever a field.
        if let Some(object) = before_dot(element) {
            match self.field(object.as_ref(), name) {
                Some(field) => return field,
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
        // Where it is defined if nothing around it in this file defines it.
        let mut imported = None;
        let mut node = element.clone();
        while let Some(parent) = node.parent() {
            if node != *element {
                if let Some(object) = before_dot(&node) {
                    let fields = object.as_ref().map_or(Fields::Unknown, |o| self.fields(o));
                    let scoped = matches!(
                        fields,
                        Fields::Block { literal: true, .. } | Fields::Monadic(_)
                    );
                    if scoped || can_be_looked_up {
                        if let Some(field) = self.field(object.as_ref(), name) {
                            return Resolution {
                                certain: certain && field.certain,
                                ..field
                            };
                        }
                        certain &= match &fields {
                            Fields::Block { block, .. } => !is_open(block),
                            Fields::Monadic(block) => block.kind() == SyntaxKind::BRACKET_BLOCK,
                            Fields::Namespace(symbol, _) => symbol.is_whole,
                            Fields::Import(_) => true,
                            Fields::Unknown => false,
                        };
                    }
                }
            }

            let (names, meta) = match parent.kind() {
                SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK
                    if node.kind() == SyntaxKind::DECLARATION
                        && self.binding(&parent) != Binding::Together =>
                {
                    if self.binding(&parent) == Binding::Unknown {
                        certain &= !self.declared(&parent).contains_key(name);
                    }
                    if let Some(binder) = bound_before(&node, name) {
                        return here(&binder, certain);
                    }
                    let meta = block_metadata(&parent);
                    (None, meta.and_then(|m| m.soup()))
                }
                SyntaxKind::UNIT | SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK
                    if node.kind() != SyntaxKind::BLOCK_META =>
                {
                    let meta = block_metadata(&parent);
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
                FromImports::Unless(target) => {
                    certain = false;
                    imported.get_or_insert(target);
                }
                FromImports::NotThere => {}
            }
            node = parent;
        }

        let elsewhere = Target::Elsewhere(vec![name.to_string()], self.prelude_place(name));
        Resolution {
            target: Some(imported.unwrap_or(elsewhere)),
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
            if self.binding(scope) == Binding::InTurn {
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
    fn field(&self, object: Option<&SyntaxNode>, name: &str) -> Option<Resolution> {
        match self.fields(object?) {
            Fields::Block { block, .. } | Fields::Monadic(block) => {
                self.declared(&block).get(name).map(|t| here(t, true))
            }
            Fields::Namespace(symbol, mut path) => {
                let child = symbol.children.iter().find(|c| c.name == name)?;
                path.push(name.to_string());
                Some(Resolution {
                    target: Some(Target::Elsewhere(path, Some(location(child)))),
                    // Whatever the prelude does with it, it is not of this
                    // file.
                    certain: symbol.is_whole || symbol.source == SymbolSource::Prelude,
                })
            }
            Fields::Import(unit) => {
                let symbol = *unit.names.lookup(name).first()?;
                Some(Resolution {
                    target: Some(elsewhere(name, location(symbol))),
                    certain: true,
                })
            }
            Fields::Unknown => None,
        }
    }

    /// How the block, bracket block or unit `node` binds its names, by the
    /// rules of the desugarer.
    fn binding(&self, node: &SyntaxNode) -> Binding {
        if node.kind() == SyntaxKind::BRACKET_BLOCK {
            return Binding::InTurn;
        }
        if block_metadata(node).is_none() {
            return Binding::Together;
        }
        match Block::cast(node.clone()).and_then(|b| monad_of(&b)) {
            None => Binding::Together,
            Some(Monad::Explicit { .. }) => Binding::InTurn,
            // The monad is looked up when the program runs.
            Some(Monad::Namespace(_)) if after_dot(node) => Binding::InTurn,
            Some(Monad::Namespace(name)) => self.monad_named(&name, node.text_range().start()),
        }
    }

    /// How a block that starts at `offset` and names the monad `name` binds
    /// its names: in turn if `name` is declared as a monad before that, at
    /// the top of the document or of a file that is imported for all of it.
    fn monad_named(&self, name: &str, offset: TextSize) -> Binding {
        let monads = self.monads.get_or_init(|| {
            self.root
                .children()
                .filter_map(Declaration::cast)
                .filter(symbol_table::is_monad)
                .filter_map(|d| {
                    let token = scope::declared_name(&d.head()?)?;
                    Some((
                        scope::name_text(&token)?.to_string(),
                        token.text_range().end(),
                    ))
                })
                .collect()
        });
        let is_monad = |table: &SymbolTable| table.lookup(name).iter().any(|s| s.is_monad);
        if monads.iter().any(|(n, end)| n == name && *end <= offset) || is_monad(self.prelude) {
            return Binding::InTurn;
        }
        let (units, read_all) = self.units.get_or_init(|| {
            let mut units = Vec::new();
            let mut read_all = true;
            let imports = imports_in_order(&self.root).into_iter();
            for import in imports.filter(|i| i.for_unit) {
                let spec = import.string.as_ref().and_then(ImportSpec::read);
                read_all &= self.add_units(spec.as_ref(), &mut units);
            }
            (units, read_all)
        });
        if units.iter().any(|u| is_monad(&u.names)) {
            Binding::InTurn
        } else if !read_all || self.imports.iter().any(|u| is_monad(&u.names)) {
            Binding::Unknown
        } else {
            Binding::Together
        }
    }

    /// Add the file that `spec` imports, and those that it imports in turn,
    /// to `units`. False if one of them cannot be read.
    fn add_units(&self, spec: Option<&ImportSpec>, units: &mut Vec<&'a ImportedUnit>) -> bool {
        let Some(unit) = spec.and_then(|s| self.unit(&s.input)) else {
            // Only a file of eucalypt declares monads.
            return spec.is_some_and(|s| s.input.format() != "eu");
        };
        if units.iter().any(|u| u.path == unit.path) {
            return true;
        }
        units.push(unit);
        let mut read_all = true;
        for spec in unit.unit_imports() {
            read_all &= self.add_units(spec, units);
        }
        read_all
    }

    /// The block that is the whole value of the property that `token`
    /// names, if its fields are those that it declares.
    fn value_block(&self, token: &SyntaxToken) -> Option<SyntaxNode> {
        let Binder::Declared { scope } = scope::binder(token)? else {
            return None;
        };
        // A monadic block's names are given what the action returns, not
        // what is written.
        if self.binding(&scope) != Binding::Together {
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
            Element::Block(b)
                if self.binding(b.syntax()) == Binding::Together && !is_embedding(&b) =>
            {
                Some(b.syntax().clone())
            }
            _ => None,
        }
    }

    /// What the names of its monad refer to in each block that binds its
    /// names in turn. Such a block looks its monad up where it is, from
    /// inside the names that it binds.
    pub(super) fn monads_in_use(&self) -> Vec<Resolution> {
        let pairs = self.pairs.get_or_init(|| {
            let imported = self.imports.iter().flat_map(|u| u.pairs.iter().cloned());
            names_of_pairs(&self.root)
                .into_iter()
                .chain(imported)
                .collect()
        });
        let mut found = Vec::new();
        for node in self.root.descendants() {
            let names = if let Some(block) = Block::cast(node.clone()) {
                match monad_of(&block) {
                    Some(monad) if self.binding(&node) != Binding::Together => monad.names(),
                    _ => continue,
                }
            } else if let Some(pair) = BracketBlock::cast(node.clone()) {
                let pair = pair.bracket_pair_name();
                let names = pairs.iter().filter(|(p, _)| Some(p) == pair.as_ref());
                names.map(|(_, name)| name.clone()).collect()
            } else {
                continue;
            };
            let last = node.children().filter_map(Declaration::cast).last();
            let from = last.map_or(node.clone(), |d| d.syntax().clone());
            found.extend(
                names
                    .iter()
                    .map(|name| match self.declared(&node).get(name) {
                        Some(token) => here(token, true),
                        None => self.resolve_from(&from, name),
                    }),
            );
        }
        found
    }

    /// What is known of the value of `object`, the element before a dot.
    fn fields(&self, object: &SyntaxNode) -> Fields<'a> {
        match object.kind() {
            SyntaxKind::BRACKET_BLOCK => Fields::Monadic(object.clone()),
            SyntaxKind::BLOCK if self.binding(object) != Binding::Together => {
                Fields::Monadic(object.clone())
            }
            SyntaxKind::BLOCK if Block::cast(object.clone()).is_some_and(|b| is_embedding(&b)) => {
                Fields::Unknown
            }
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
                    Some(t) => {
                        self.value_block(&t)
                            .map_or(Fields::Unknown, |block| Fields::Block {
                                block,
                                literal: false,
                            })
                    }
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
                // The name of an import of an imported file.
                self.imports
                    .iter()
                    .flat_map(|unit| &unit.imports)
                    .find(|import| import.place.as_ref() == Some(place))
                    .and_then(|import| self.unit(&import.spec.as_ref()?.input))
                    .map_or(Fields::Unknown, Fields::Import)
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

    /// What each import of the document brings into scope.
    fn imports_read(&self) -> &Imports<'a> {
        self.brought.get_or_init(|| {
            let mut reader = ImportReader {
                resolver: self,
                direct: HashSet::new(),
                nested: HashSet::new(),
                first_names: HashMap::new(),
                is_known: true,
            };
            let mut brought = HashMap::new();
            for import in imports_in_order(&self.root) {
                let spec = import.string.as_ref().and_then(ImportSpec::read);
                reader.is_known &= import.is_read && spec.is_some();
                if let (Some(string), Some(spec)) = (import.string, spec) {
                    brought.insert(string.text_range().start(), reader.read(&spec));
                }
            }
            Imports {
                brought,
                is_known: reader.is_known,
            }
        })
    }

    /// Look `name` up in the imports that `meta`, the metadata of a unit,
    /// block or declaration, gives.
    fn look_in_imports(&self, meta: &Soup, name: &str) -> FromImports {
        let strings = import_strings(meta);
        if strings.is_empty() {
            return FromImports::NotThere;
        }
        let imports = self.imports_read();
        let mut maybe = false;
        for token in strings.iter().rev() {
            let brought = token
                .as_ref()
                .and_then(|t| imports.brought.get(&t.text_range().start()));
            let Some(layers) = brought else {
                maybe = true;
                continue;
            };
            for layer in layers {
                let target = match layer {
                    Layer::Names(unit) => unit
                        .names
                        .lookup(name)
                        .first()
                        .map(|symbol| elsewhere(name, location(symbol))),
                    Layer::Name(given, target) => (given == name).then(|| target.clone()),
                    Layer::Unread => {
                        maybe = true;
                        None
                    }
                };
                if let Some(target) = target {
                    if !imports.is_known {
                        return FromImports::Unless(target);
                    }
                    return FromImports::found(target, maybe);
                }
            }
        }
        FromImports::not_found(maybe || !imports.is_known)
    }
}

fn here(token: &SyntaxToken, certain: bool) -> Resolution {
    Resolution {
        target: Some(Target::Here(token.text_range())),
        certain,
    }
}

fn elsewhere(name: &str, place: Location) -> Target {
    Target::Elsewhere(vec![name.to_string()], Some(place))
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

/// Whether a dot follows the element `node`.
fn after_dot(node: &SyntaxNode) -> bool {
    std::iter::successors(node.next_sibling_or_token(), |e| e.next_sibling_or_token())
        .find(|e| !e.kind().is_trivial())
        .and_then(|e| e.into_node()?.first_token())
        .is_some_and(|t| t.kind() == SyntaxKind::OPERATOR_IDENTIFIER && t.text() == ".")
}

/// The monad that a block is tagged with.
enum Monad {
    /// `{ :io … }`, `{ { monad: io } … }` or `{ { :monad namespace: io } … }`.
    Namespace(String),
    /// `{ { :monad bind: f return: g } … }`.
    Explicit { bind: String, unit: String },
}

impl Monad {
    /// The names by which it is looked up.
    fn names(self) -> Vec<String> {
        match self {
            Self::Namespace(name) => vec![name],
            Self::Explicit { bind, unit } => vec![bind, unit],
        }
    }
}

/// The monad that `block` is tagged with, as the desugarer reads it
/// (`extract_block_monad_spec_from_raw`).
fn monad_of(block: &Block) -> Option<Monad> {
    let meta = block.meta()?.soup()?;
    match meta.elements().next()? {
        // With more after it, a symbol says nothing of a monad.
        Element::Lit(lit) if meta.singleton().is_some() => {
            let text = lit.syntax().text().to_string();
            let name = text.strip_prefix(':')?;
            (!matches!(name, "main" | "suppress")).then(|| Monad::Namespace(name.to_string()))
        }
        Element::Block(spec) => {
            let value = |key| value_of_key(&spec, key).and_then(|d| scope::named_by(&d));
            if !scope::is_tagged_monad(&spec) {
                return value("monad").map(Monad::Namespace);
            }
            value("namespace").map(Monad::Namespace).or_else(|| {
                let (bind, unit) = (value("bind")?, value("return")?);
                Some(Monad::Explicit { bind, unit })
            })
        }
        _ => None,
    }
}

/// The names that each bracket pair defined under `root` uses where the
/// brackets are used, with the pair.
fn names_of_pairs(root: &SyntaxNode) -> Vec<(String, String)> {
    root.descendants()
        .filter_map(Declaration::cast)
        .filter_map(|d| {
            let block = scope::monad_of_pair(&d)?;
            let DeclarationKind::BracketBlockDef(_, pair) = d.head()?.classify_declaration() else {
                return None;
            };
            Some((pair.bracket_pair_name()?, block))
        })
        .flat_map(|(pair, block)| {
            scope::MONAD_KEYS
                .iter()
                .filter_map(|key| scope::named_by(&value_of_key(&block, key)?))
                .map(|name| (pair.clone(), name))
                .collect::<Vec<_>>()
        })
        .collect()
}

/// The last name spelt `name` that is bound before `declaration` in the same
/// monadic block.
fn bound_before(declaration: &SyntaxNode, name: &str) -> Option<SyntaxToken> {
    std::iter::successors(declaration.prev_sibling(), |n| n.prev_sibling())
        .filter_map(Declaration::cast)
        .filter_map(|d| scope::declared_name(&d.head()?))
        .find(|token| scope::name_text(token) == Some(name))
}

/// The next declaration of the name `token` in the same block as its own.
fn bound_after(token: &SyntaxToken) -> Option<SyntaxToken> {
    let declaration = token.parent_ancestors().find_map(Declaration::cast)?;
    std::iter::successors(declaration.syntax().next_sibling(), |n| n.next_sibling())
        .filter_map(Declaration::cast)
        .filter_map(|d| scope::declared_name(&d.head()?))
        .find(|other| scope::name_text(other) == scope::name_text(token))
}

/// Whether the value of `block` is what its `parse-embed:` names, and not
/// the block itself.
fn is_embedding(block: &Block) -> bool {
    let meta = block.meta().and_then(|m| m.soup());
    meta.is_some_and(|s| {
        s.elements()
            .any(|e| matches!(e, Element::Block(b) if has_key(&b, "parse-embed")))
    })
}

/// Whether the value of `declaration` is one block whose fields are those
/// that it declares, whatever the rest of the program is.
pub(super) fn is_whole_block(declaration: &Declaration) -> bool {
    match declaration.body().and_then(|b| b.soup()?.singleton()) {
        Some(Element::Block(b)) => {
            monad_of(&b).is_none() && !is_embedding(&b) && !is_open(b.syntax())
        }
        _ => false,
    }
}

/// Whether the value of `block` can hold more than what it declares.
fn is_open(block: &SyntaxNode) -> bool {
    Block::cast(block.clone())
        .and_then(|b| b.meta())
        .is_some_and(|m| {
            m.soup().is_some_and(|s| {
                s.elements().any(|e| match e {
                    Element::Block(b) => has_key(&b, "import"),
                    _ => true,
                })
            })
        })
}

fn has_key(block: &Block, key: &str) -> bool {
    value_of_key(block, key).is_some()
}

pub(super) fn value_of_key(block: &Block, key: &str) -> Option<Declaration> {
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

/// An import as it is written.
struct WrittenImport {
    /// `None` for an import that is not a plain string.
    string: Option<SyntaxToken>,
    /// Whether it is for all of the file, not just a part.
    for_unit: bool,
    /// Whether the desugarer reads it for sure: it does not read the
    /// metadata in a monadic block.
    is_read: bool,
}

/// The metadata of `scope`, a unit or some kind of block, which comes before
/// all that it declares: there can be thousands of those to pass over.
fn block_metadata(scope: &SyntaxNode) -> Option<BlockMetadata> {
    let mut children = scope.children();
    children
        .find(|n| matches!(n.kind(), SyntaxKind::BLOCK_META | SyntaxKind::DECLARATION))
        .and_then(BlockMetadata::cast)
}

/// Every import under the unit `root`, in the order in which the desugarer
/// reads them: those of a unit or block come before its declarations, and
/// those of a declaration after its value.
fn imports_in_order(root: &SyntaxNode) -> Vec<WrittenImport> {
    let mut imports = Vec::new();
    for event in root.preorder() {
        let WalkEvent::Leave(node) = event else {
            continue;
        };
        let meta = match node.kind() {
            SyntaxKind::BLOCK_META => Some(node),
            SyntaxKind::DECLARATION => node.children().find(|n| n.kind() == SyntaxKind::DECL_META),
            _ => None,
        };
        let Some(meta) = meta else {
            continue;
        };
        let strings = meta
            .children()
            .find_map(Soup::cast)
            .map_or_else(Vec::new, |soup| import_strings(&soup));
        if strings.is_empty() {
            continue;
        }
        let for_unit = meta.parent().is_some_and(|p| p == *root);
        let is_read = !meta.ancestors().any(|n| is_metadata_in_monad(&n));
        imports.extend(strings.into_iter().map(|string| WrittenImport {
            string,
            for_unit,
            is_read,
        }));
    }
    imports
}

/// Whether `meta` is the metadata of a block that may be monadic, or of a
/// declaration in one.
fn is_metadata_in_monad(meta: &SyntaxNode) -> bool {
    let holder = match meta.kind() {
        SyntaxKind::BLOCK_META => meta.parent(),
        SyntaxKind::DECL_META => meta.parent().and_then(|d| d.parent()),
        _ => None,
    };
    holder.is_some_and(|n| {
        n.kind() == SyntaxKind::BRACKET_BLOCK
            || Block::cast(n).is_some_and(|b| monad_of(&b).is_some())
    })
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
            // Patterns.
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
            // Through a file that imports it.
            "{ import: \"import_more.eu\" }\na: «double»(1)\n",
            "double: 1\na: { { import: \"import_more.eu\" } b: «double»(1) }\nc: double\n",
            "{ import: \"import_more.eu\" }\na: named.«double»(1)\n",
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

    /// A file that is imported already, itself or through another, is not
    /// brought in again by a file that imports it.
    #[test]
    fn a_file_is_brought_in_once_by_the_files_that_import_it() {
        let mut session = importing_session();
        for marked in [
            // The document has it already.
            "{ import: \"import_lib.eu\" }\n«*double»: 1\n\
             a: { { import: \"import_again.eu\" } b: «double» }\n",
            // Another file, for a part of the document or of itself, has.
            "«*double»: 1\na: { { import: \"import_more.eu\" } b: 0 }\n\
             c: { { import: \"import_again.eu\" } d: «double» }\n",
            "«*double»: 1\na: { { import: \"import_part.eu\" } b: «double» }\n\
             c: { { import: \"import_again.eu\" } d: «double» }\n",
            // Then the document cannot bring it in either.
            "«*double»: 1\na: { { import: \"import_again.eu\" } b: 0 }\n\
             c: { { import: \"import_lib.eu\" } d: «double» }\n",
            "«*named»: 1\na: { { import: \"import_more.eu\" } b: 0 }\n\
             c: { { import: \"named=import_lib.eu\" } d: «named» }\n",
            // The imports of a declaration are read after its value.
            "«*double»: 1\n` { import: \"import_lib.eu\" }\n\
             a: { { import: \"import_again.eu\" } b: 0 }\n\
             ` { import: \"import_lib.eu\" }\nc: «double»\n",
        ] {
            session.run_pipeline(&Marked::new(marked).text);
            check(&mut session, marked, "renamed");
        }
        for (file, marked) in [
            (
                "import_other.eu",
                "{ import: [\"import_lib.eu\", \"import_other.eu\", \"import_again.eu\"] }\n\
                 a: «double»\n",
            ),
            // The document can bring a file in more than once.
            (
                "import_lib.eu",
                "double: 1\na: { { import: \"import_lib.eu\" } b: 0 }\n\
                 c: { { import: \"import_lib.eu\" } d: «double» }\n",
            ),
            // It counts as another import with a name, or behind one.
            (
                "import_lib.eu",
                "double: 1\na: { { import: \"lib=import_lib.eu\" } b: 0 }\n\
                 c: { { import: \"import_again.eu\" } d: «double» }\n",
            ),
            (
                "import_lib.eu",
                "double: 1\na: { { import: \"import_named.eu\" } b: 0 }\n\
                 c: { { import: \"import_again.eu\" } d: «double» }\n",
            ),
            // The last of the files that it imports comes first.
            (
                "import_other.eu",
                "{ import: \"import_both.eu\" }\na: «double»\n",
            ),
            // The document can give a file a second name.
            (
                "import_lib.eu",
                "{ import: \"lib=import_lib.eu\" }\nnamed: 1\n\
                 a: { { import: \"import_more.eu\" } b: 0 }\n\
                 c: { { import: \"named=import_lib.eu\" } d: named.«double»(1) }\n",
            ),
        ] {
            session.run_pipeline(&Marked::new(marked).text);
            for name in &check_places(&session, marked).names {
                let (uri, _) = definition(&session, name.start).expect("a definition");
                assert_eq!(uri, test_uri(file), "in\n{marked}");
            }
        }
        // What is read is not known for metadata that a monad may drop.
        for marked in [
            "«*double»: 1\na: { :let ` { import: \"import_again.eu\" }\n b: 0 }\n\
             c: { { import: \"import_lib.eu\" } d: «double» }\n",
            "«*double»: 1\na: { { monad: let import: \"import_again.eu\" } b: 0 }\n\
             c: { { import: \"import_lib.eu\" } d: «double» }\n",
            "«*double»: 1\na: ⟦ ` { import: \"import_again.eu\" }\n b: 0 ⟧\n\
             c: { { import: \"import_lib.eu\" } d: «double» }\n",
            "«*double»: 1\na: { { import: \"import_dropped.eu\" } b: 0 }\n\
             c: { { import: \"import_lib.eu\" } d: «double» }\n",
        ] {
            session.run_pipeline(&Marked::new(marked).text);
            check_refused(&mut session, marked, "may or may not");
        }
        // Nor is it for a library that is imported as a resource: this one
        // imports `reflect.eu`.
        let marked = "{ import: \"resource:contract\" }\n«*to-data»: 7\n\
                      a: { { import: \"reflect.eu\" } b: «to-data» }\n";
        session.run_pipeline(&Marked::new(marked).text);
        check_refused(&mut session, marked, "may or may not");
        // Even then a name that nothing else defines has a definition.
        let marked = "{ import: \"import_lib.eu\" }\na: «double»(1)\n\
                      b: { :let ` { import: \"import_again.eu\" }\n c: 0 }\n";
        session.run_pipeline(&Marked::new(marked).text);
        for name in &check_places(&session, marked).names {
            let (uri, _) = definition(&session, name.start).expect("a definition");
            assert_eq!(uri, test_uri("import_lib.eu"));
        }
    }

    #[test]
    fn a_name_that_an_import_may_define_is_not_renamed() {
        let mut session = importing_session();
        let source = |rest: &str| format!("{{ import: \"import_more.eu\" }}\n{rest}");
        // These have, or may have, an `x` that is not written out.
        for value in ["made", "merged", "embedded", "opened", "in-turn"] {
            let marked = source(&format!("«*x»: 1\na: {value}.(«x» + 1)\n"));
            session.run_pipeline(&Marked::new(&marked).text);
            check_refused(&mut session, &marked, "may or may not");
        }
        let marked = source("«*y»: 1\na: embedded.core.(«y» + 1)\n");
        session.run_pipeline(&Marked::new(&marked).text);
        check_refused(&mut session, &marked, "may or may not");
        // These do not have an `x`.
        let marked = source("«*x»: 1\na: plain.(«x» + a)\nb: named.(«x» + 1)\n");
        session.run_pipeline(&Marked::new(&marked).text);
        check(&mut session, &marked, "renamed");
        // The name of an import comes with the file, but not as its field.
        let marked = source("a: named.double(1)\n");
        session.run_pipeline(&marked);
        let (uri, range) = definition(&session, Position::new(1, 3)).expect("a definition");
        assert_eq!(uri, test_uri("import_more.eu"));
        assert_eq!(
            range,
            Range::new(Position::new(0, 29), Position::new(0, 34))
        );
        // Data that a file imports may have any name.
        let marked = "«*x»: 1\na: { { import: \"import_data.eu\" } b: «x» }\n";
        session.run_pipeline(&Marked::new(marked).text);
        check_refused(&mut session, marked, "may or may not");
        // A file that cannot be read may define anything.
        let marked = "«*x»: 1\na: { { import: \"no-such-file.eu\" } b: «x» }\n";
        check_refused(&mut session, marked, "may or may not");
    }

    #[test]
    fn a_block_binds_in_turn_only_in_a_monad() {
        let step = "step: { bind(m, f): f(m + 1) return(v): v }\n";
        let monad = format!("` {{ monad: true }}\n{step}");
        let mut session = LspTestSession::new();
        let mut agree = |marked: &str| check(&mut session, marked, "renamed");
        // `:step` is not known to be a monad, at least not yet.
        agree("b: 7\na: { :step c: «b» «*b»: 1 }\n");
        agree(&format!("{step}b: 7\na: {{ :step c: «b» «*b»: 1 }}\n"));
        agree(&format!("b: 7\na: {{ :step c: «b» «*b»: 1 }}\n{monad}"));
        agree("b: 7\na: { { monad: step } c: «b» «*b»: 1 }\n");
        agree("b: 7\na: { { :monad bind: step } c: «b» «*b»: 1 }\n");
        agree("b: 7\na: { { k: { :monad } } c: «b» «*b»: 1 }\n");
        agree("a: { :step x: { «*b»: 1 } }\nc: a.x.«b»\n");
        agree("b: 7\na: { :suppress c: «b» «*b»: 1 }.(c + 1)\n");
        // It is one, or a dot follows, which makes it one.
        agree(&format!("{monad}«*b»: 7\na: {{ :step c: «b» b: 1 }}\n"));
        agree("«*b»: 7\na: { :step c: «b» b: 1 }.(c + b)\n");
        agree("«*b»: 7\na: { :let c: «b» b: 1 }\n");
        agree("«*b»: 7\na: { { monad: let } c: «b» b: 1 }\n");
        agree("«*b»: 7\na: { { monad: :let } c: «b» b: 1 }\n");
        agree("«*b»: 7\na: { { :monad bind: b1 return: r1 } c: «b» b: 1 }\n");

        let mut session = importing_session();
        let marked = "{ import: \"import_more.eu\" }\n«*b»: 7\na: { :step c: «b» b: 1 }\n";
        session.run_pipeline(&Marked::new(marked).text);
        check(&mut session, marked, "renamed");
        // Whether a file that only a block imports has made it one yet
        // depends on the order in which files are read.
        let marked = "a: { { import: \"import_more.eu\" } b: 7 }\n\
                      «*b»: 7\nc: { :step c: «b» b: 1 }\n";
        session.run_pipeline(&Marked::new(marked).text);
        check_refused(&mut session, marked, "may or may not");

        // Nor is it known with a file that cannot be read.
        let mut session = LspTestSession::new();
        let marked = "{ import: \"no-such-file.eu\" }\n«*b»: 7\na: { :step c: «b» b: 1 }\n";
        check_refused(&mut session, marked, "may or may not");
        let marked = "{ import: \"no-such-file.eu\" }\na: { :step «*b»: 1 b: 2 }\n";
        check_refused(&mut session, marked, "may or may not");
        let marked = "{ import: \"no-such-file.eu\" }\nb: 7\na: { :step «*b»: 1 c: «b» }\n";
        check_refused(&mut session, marked, "may or may not");
    }

    #[test]
    fn the_fields_of_an_embedding_are_not_known() {
        let mut session = LspTestSession::new();
        let marked = "o: { { parse-embed: \"v\" } v: { x: 7 } «*x»: 2 }\nout: o.x\n";
        check_refused(&mut session, marked, "may or may not");
        let marked = "o: { { parse-embed: \"v\" } v: { x: 7 } x: 2 }\nout: o.«x»\n";
        session.open(&Marked::new(marked).text);
        check_unknown(&session, marked);
        let marked = "«*x»: 1\nout: { { parse-embed: \"v\" } v: { x: 7 } }.(«x»)\n";
        check_refused(&mut session, marked, "may or may not");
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
            "{ import: [\"lib=a.eu\", \"«*lib»=import_lib.eu\"] }\na: «lib»\n",
            "renamed",
        );
    }
}
