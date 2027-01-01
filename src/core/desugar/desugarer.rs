//! Desugarer maintains state during desugar passes.
use super::desugarable::{Content, Desugarable};
use crate::{
    common::{
        environment::DefaultingEnvironment,
        sourcemap::{Smid, SourceMap},
    },
    core::{
        binding::Var,
        doc::DeclarationDocumentation,
        error::CoreError,
        expr::*,
        metadata::{BlameSpec, DeprecationSpec},
        target::*,
        typecheck::error::TypeWarning,
        unit::TranslationUnit,
    },
    syntax::{import::ResolvedImports, input::*},
};
use codespan::Span;
use std::collections::{HashMap, HashSet};

/// A monad specification registered for a bracket pair or used inline in block metadata.
///
/// Describes how monadic blocks are desugared:
/// - `Explicit` names the bind and return functions directly.
/// - `Namespace` refers to a block in scope that must have `bind` and `return` members.
#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub enum MonadSpec {
    /// Explicit bind/return function names (e.g. from `{ :monad bind: f return: r }`).
    Explicit {
        /// Name of the monadic bind function (e.g. `"list-bind"`)
        bind_name: String,
        /// Name of the monadic return function (e.g. `"list-return"`)
        return_name: String,
    },
    /// Namespace reference: the monad is a block in scope with `bind` and `return` members.
    /// Emits `name.bind(value, lambda)` and `name.return(expr)` calls.
    Namespace(String),
}

/// What the brackets of a bracket pair mean.
#[derive(Debug, Clone)]
pub enum BracketPair {
    /// `⟦x⟧: …`, a function of what is between the brackets
    Function,
    /// `⟦{}⟧: { :monad … }`, for monadic blocks
    Monad {
        spec: MonadSpec,
        /// The wrapper type, if its metadata gives one (`monad: "[a]"`)
        wrapper: Option<String>,
    },
}

/// The bracket pairs in scope, by name (`⟦⟧`).
pub type BracketPairs = HashMap<String, BracketPair>;

/// A file read in one format: what binds a name that an import brings in.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct ImportedFile {
    file_id: usize,
    format: String,
    /// The name it is imported under, which is then the only one it binds
    name: Option<String>,
}

/// What binds each name.
type Binders = HashMap<String, ImportedFile>;

/// The names bound by the lets of data read as core.
pub(super) fn let_names(expr: &RcExpr) -> Vec<String> {
    match &*expr.inner {
        Expr::Let(_, scope, _) => scope.pattern.iter().map(|b| b.name.clone()).collect(),
        Expr::Meta(_, inner, _) => let_names(inner),
        _ => Vec::new(),
    }
}

/// The imports in scope where the next import goes: those earlier in the same
/// list, and what they import in turn for the whole of their own file.
#[derive(Debug, Clone, Default)]
struct ImportScope {
    /// What each name means here
    names: Binders,
    /// Each import, with what every name it brings in, those from its own
    /// imports included, means after it
    imports: Vec<(ImportedFile, Binders)>,
}

/// An import being desugared.
#[derive(Debug)]
struct OpenImport {
    /// `None` for a list of imports inside a file, as its names are not that
    /// file's.
    file: Option<ImportedFile>,
    /// Where it is imported
    smid: Smid,
    /// The names it brings in so far
    names: Binders,
    /// The names that the file itself binds
    own: Vec<(String, KeptName)>,
}

/// What another import may take from a name along with its value.
#[derive(Debug, Clone, Default)]
struct KeptName {
    /// Hidden from importers, by `export: :internal`
    internal: bool,
    operator: Option<(Smid, Fixity, Precedence)>,
    bracket_pair: Option<BracketPair>,
    monad_type: Option<String>,
}

/// A second name for what `file` binds as `name`, by which it can still be
/// had where another import has bound `name` since.
fn kept_name(name: &str, file: &ImportedFile) -> String {
    let imported_as = file.name.as_deref().unwrap_or_default();
    format!(
        "__eu_import:{}:{}:{imported_as}:{name}",
        file.file_id, file.format
    )
}

/// The operator that a declaration's value defines, if it does.
fn operator_of(value: &RcExpr) -> Option<(Smid, Fixity, Precedence)> {
    match &*value.inner {
        Expr::Meta(_, inner, _) => operator_of(inner),
        Expr::Operator(smid, fixity, precedence, _) => Some((*smid, *fixity, *precedence)),
        _ => None,
    }
}

/// State kept during desugaring pass
pub struct Desugarer<'smap> {
    /// Whether an `s"…"` type string may end in `→ _` (an inferred return):
    /// set only while desugaring the metadata of a `result-def` binding
    /// (eu-7c6er).
    pub allow_infer_typedata: bool,
    /// While in the scope of anaphoric string pattern, collect all the
    /// anaphora for processing at the boundary the pattern
    pending_string_anaphora: HashMap<Anaphor<Smid, i32>, String>,
    /// Targets discovered (including those from imported files)
    targets: HashSet<Target>,
    /// Targets that originated from imported files rather than the
    /// top-level unit being desugared.  Used to compute `own_targets`
    /// in [`Self::translate_unit`].
    imported_targets: HashSet<Target>,
    /// Doc strings discovered (path, doc)
    docs: Vec<DeclarationDocumentation>,
    /// Deprecated declarations discovered during desugaring.
    ///
    /// Maps fully-qualified declaration name to its deprecation spec.
    deprecations: HashMap<String, DeprecationSpec>,
    /// Blame classifications discovered during desugaring (eu-1tkk.7.11).
    ///
    /// Maps declaration name to its declared `BlameSpec`. See
    /// `TranslationUnit::blame`'s doc comment for why this side channel
    /// exists (metadata's `blame` key is stripped before it could survive
    /// as runtime `Expr::Meta`).
    blame: HashMap<String, BlameSpec>,
    /// Warnings found on the way. See `TranslationUnit::warnings`.
    warnings: Vec<TypeWarning>,
    /// Stack of names
    stack: Vec<String>,
    /// How many declarations that take a value apart surround this one
    values_taken_apart: usize,
    /// All parsed content for translation
    contents: &'smap HashMap<Input, Content<'smap>>,
    /// What each import, as written in each file, names in `contents`. One
    /// that is not here is there as written.
    resolved_imports: Option<&'smap ResolvedImports>,
    /// SourceMap
    source_map: &'smap mut SourceMap,
    /// Track variable names so we mint appropriate names
    env: DefaultingEnvironment<String, String>,
    /// Current usize
    file: Vec<usize>,
    /// The bracket pairs declared so far, in this unit or in one before it.
    ///
    /// Consulted when desugaring `⟦ … ⟧` expressions.
    bracket_pairs: BracketPairs,
    /// Those in scope at the end of the block that was desugared last
    last_block_brackets: BracketPairs,
    /// Registry mapping namespace names (e.g. `"io"`) to their monad spec.
    ///
    /// Populated when a top-level declaration carries `monad: true` metadata.
    /// Consulted when desugaring `{ :ns ... }` blocks without an explicit
    /// `.expr` return — only registered namespaces trigger implicit return.
    monad_namespace_registry: HashMap<String, MonadSpec>,
    /// Registry mapping monad names to their wrapper type string for type
    /// checking (e.g. `"for" → "[a]"`, `"io" → "IO(a)"`).
    ///
    /// Populated from `monad: "<type>"` metadata on namespace declarations (a
    /// bracket pair's is in `bracket_pairs`).  Consulted during monadic block
    /// desugaring to inject `__type_hint` metadata on binding values.
    monad_type_registry: HashMap<String, String>,
    /// The imports in scope where the next import goes. A nested import that
    /// is already visible is not repeated.
    import_scope: ImportScope,
    /// The imports being desugared, innermost last
    open_imports: Vec<OpenImport>,
    /// The names that more than one file or import binds, once there is an
    /// import
    contested: Option<HashSet<String>>,
    /// The names that also have a [`kept_name`]
    kept: HashMap<(String, ImportedFile), KeptName>,
    /// The files read as streams so far
    streams: HashSet<usize>,
    /// How many levels the binds of the monadic blocks around the current
    /// expression nest it.
    bind_levels: usize,
}

impl<'smap> Desugarer<'smap> {
    /// Construct a Desugarer from a SourceMap and the desugarable contents
    pub fn new(
        contents: &'smap HashMap<Input, Content<'smap>>,
        source_map: &'smap mut SourceMap,
    ) -> Self {
        Desugarer {
            allow_infer_typedata: false,
            pending_string_anaphora: HashMap::new(),
            targets: HashSet::new(),
            imported_targets: HashSet::new(),
            docs: Vec::new(),
            deprecations: HashMap::new(),
            blame: HashMap::new(),
            warnings: Vec::new(),
            stack: vec![],
            values_taken_apart: 0,
            contents,
            resolved_imports: None,
            source_map,
            env: DefaultingEnvironment::new(|k: &String| k.clone()),
            file: vec![],
            bracket_pairs: BracketPairs::new(),
            last_block_brackets: BracketPairs::new(),
            monad_namespace_registry: HashMap::new(),
            monad_type_registry: HashMap::new(),
            import_scope: ImportScope::default(),
            open_imports: Vec::new(),
            contested: None,
            kept: HashMap::new(),
            streams: HashSet::new(),
            bind_levels: 0,
        }
    }

    /// Look up each import by the file it is written in.
    pub fn with_resolved_imports(mut self, imports: &'smap ResolvedImports) -> Self {
        self.resolved_imports = Some(imports);
        self
    }

    /// How many levels the binds of the monadic blocks around the current
    /// expression nest it.
    pub fn bind_levels(&self) -> usize {
        self.bind_levels
    }

    /// Set [`Self::bind_levels`], on entering or leaving a bind.
    pub fn set_bind_levels(&mut self, levels: usize) {
        self.bind_levels = levels;
    }

    /// Record what a bracket pair means from here on.
    pub fn declare_bracket_pair(&mut self, name: String, pair: BracketPair) {
        self.bracket_pairs.insert(name, pair);
    }

    /// Look up the monad spec for a bracket pair, if it is for monadic blocks.
    pub fn monad_spec(&self, pair_name: &str) -> Option<&MonadSpec> {
        match self.bracket_pairs.get(pair_name)? {
            BracketPair::Monad { spec, .. } => Some(spec),
            BracketPair::Function => None,
        }
    }

    /// The bracket pairs in scope, to go back to with
    /// [`Self::leave_bracket_scope`].
    pub fn bracket_scope(&self) -> BracketPairs {
        self.bracket_pairs.clone()
    }

    /// Go back to the bracket pairs of `outer`, and no others.
    pub fn leave_bracket_scope(&mut self, outer: BracketPairs) {
        self.bracket_pairs = outer;
    }

    /// Leave a block for the bracket pairs of `outer`, and keep those of the
    /// block for what follows its dot, if it has one.
    pub fn end_block_brackets(&mut self, outer: BracketPairs) {
        self.last_block_brackets = std::mem::replace(&mut self.bracket_pairs, outer);
    }

    /// The bracket pairs in scope at the end of the block that was desugared
    /// last.
    pub fn last_block_brackets(&self) -> BracketPairs {
        self.last_block_brackets.clone()
    }

    /// Start with the bracket pairs that the inputs before this one declare.
    pub fn seed_bracket_pairs(&mut self, pairs: &BracketPairs) {
        self.bracket_pairs.extend(pairs.clone());
    }

    /// The bracket pairs that `input`, which has been translated, gives to the
    /// inputs after it: those among the names that it declares or imports.
    pub fn bracket_pairs_of(&self, input: &Input) -> BracketPairs {
        if input.name().is_some() {
            return BracketPairs::new();
        }
        let own = self
            .find_content(input)
            .map(|c| c.content().bound_names())
            .unwrap_or_default();
        self.bracket_pairs
            .iter()
            .filter(|(name, _)| own.contains(name) || self.import_scope.names.contains_key(*name))
            .map(|(name, pair)| (name.clone(), pair.clone()))
            .collect()
    }

    /// Return `true` if the desugarer is currently at the top level of a unit
    /// (i.e., the name stack is empty — no outer declaration has been pushed).
    pub fn is_top_level(&self) -> bool {
        self.stack.is_empty()
    }

    /// Register a monad spec for a namespace name.
    ///
    /// Called when a top-level declaration carrying `monad: true` metadata is
    /// processed so that `{ :ns ... }` blocks without `.expr` can use implicit
    /// return semantics.
    pub fn register_monad_namespace(&mut self, name: String, spec: MonadSpec) {
        self.monad_namespace_registry.insert(name, spec);
    }

    /// Look up the monad spec for a namespace name, if one has been registered.
    pub fn monad_namespace_spec(&self, name: &str) -> Option<&MonadSpec> {
        self.monad_namespace_registry.get(name)
    }

    /// Seed the monad namespace registry with entries from a previous
    /// translation unit (e.g. the prelude).
    pub fn seed_monad_namespace_registry(&mut self, registry: &HashMap<String, MonadSpec>) {
        self.monad_namespace_registry.extend(registry.clone());
    }

    /// Drain the monad namespace registry for persistence across units.
    pub fn drain_monad_namespace_registry(&mut self) -> HashMap<String, MonadSpec> {
        std::mem::take(&mut self.monad_namespace_registry)
    }

    /// Register the monadic wrapper type for a monad name.
    pub fn register_monad_type(&mut self, name: String, type_str: String) {
        self.monad_type_registry.insert(name, type_str);
    }

    /// Look up the monadic wrapper type for a monad name, or the name of a
    /// bracket pair.
    pub fn monad_type(&self, name: &str) -> Option<&str> {
        if let Some(BracketPair::Monad { wrapper, .. }) = self.bracket_pairs.get(name) {
            return wrapper.as_deref();
        }
        self.monad_type_registry.get(name).map(|s| s.as_str())
    }

    /// Seed the monad type registry from a previous unit.
    pub fn seed_monad_type_registry(&mut self, registry: &HashMap<String, String>) {
        self.monad_type_registry.extend(registry.clone());
    }

    /// Drain the monad type registry for persistence across units.
    pub fn drain_monad_type_registry(&mut self) -> HashMap<String, String> {
        std::mem::take(&mut self.monad_type_registry)
    }

    /// The content of `input`, or the same content under another name
    /// (eu-v0t6): the `ImportGraph` holds each once, so only the
    /// first-registered `Input` is in the contents map.
    fn find_content(&self, input: &Input) -> Option<&'smap Content<'smap>> {
        let contents = self.contents;
        contents.get(input).or_else(|| {
            contents
                .iter()
                .find(|(k, _)| k.same_content(input))
                .map(|(_, v)| v)
        })
    }

    /// Desugar content at locator (and imports) to create a new
    /// translation unit.
    pub fn translate_unit(&mut self, input: &Input) -> Result<TranslationUnit, CoreError> {
        if let Some(source) = self.find_content(input) {
            self.file.push(source.file_id());
            self.warn_of_reserved_names(source.content());
            let mut expr = source.content().desugar(self)?;

            // A lone name at the top level won't have passed through
            // any desugaring context that varifies it, so handle it
            // explicitly here.
            if expr.inner.is_name() {
                expr = self.varify(expr);
            }

            if let Some(name) = input.name() {
                expr = expr.apply_name(Smid::default(), name);
            };

            // `own_targets` contains only the targets declared in this
            // file itself — targets from imported files are collected
            // separately in `self.imported_targets` by `translate_import`.
            let own_targets = self
                .targets
                .difference(&self.imported_targets)
                .cloned()
                .collect();

            let unit = TranslationUnit {
                expr,
                targets: self.targets.clone(),
                own_targets,
                docs: self.docs.clone(),
                deprecations: self.deprecations.clone(),
                blame: self.blame.clone(),
                warnings: self.warnings.clone(),
            };
            self.file.pop();
            Ok(unit)
        } else {
            Err(CoreError::NoParsedAstFor(Box::new(input.clone())))
        }
    }

    /// Desugar the imports in the metadata of a file, in order.
    pub fn translate_unit_imports(
        &mut self,
        smid: Smid,
        imports: Vec<Input>,
    ) -> Result<Vec<RcExpr>, CoreError> {
        let mut exprs = Vec::with_capacity(imports.len());
        for import in imports {
            // Propagate rather than panic: any `CoreError` raised while
            // translating an import (an invalid embedding in the imported
            // unit, a failed version requirement) is the user's to see
            // (eu-mqlkv).
            exprs.extend(self.translate_import(smid, import)?);
        }
        Ok(exprs)
    }

    /// Desugar the imports in the metadata of a block or declaration, in
    /// order. They are visible only there, and the names around it may hide
    /// what is imported for the whole file.
    pub fn translate_inner_imports(
        &mut self,
        smid: Smid,
        imports: Vec<Input>,
    ) -> Result<Vec<RcExpr>, CoreError> {
        let outer = std::mem::take(&mut self.import_scope);
        // A target in the file is out of reach only of a pattern in the file.
        let values_taken_apart = std::mem::take(&mut self.values_taken_apart);
        self.open_imports.push(OpenImport {
            file: None,
            smid,
            names: Binders::new(),
            own: Vec::new(),
        });
        let exprs = self.translate_unit_imports(smid, imports);
        self.open_imports.pop();
        self.import_scope = outer;
        self.values_taken_apart = values_taken_apart;
        exprs
    }

    /// Record that the file being desugared binds `names` for its importer,
    /// once its own imports are done.
    pub fn bind_unit_names(&mut self, names: impl IntoIterator<Item = String>) {
        if let Some(open) = self.open_imports.last_mut() {
            if let Some(file) = &open.file {
                for name in names {
                    self.import_scope.names.insert(name.clone(), file.clone());
                    open.names.insert(name, file.clone());
                }
            }
        }
    }

    /// Record what the file being desugared binds its names to.
    pub fn note_unit_bindings(&mut self, bindings: &[(String, RcExpr)]) {
        if let Some(open) = self.open_imports.last_mut() {
            open.own.extend(bindings.iter().map(|(name, value)| {
                let kept = KeptName {
                    internal: has_internal_export(value),
                    operator: operator_of(value),
                    ..KeptName::default()
                };
                (name.clone(), kept)
            }));
        }
    }

    /// Record that an import binds `names` for the file that makes it.
    fn bring_in(&mut self, names: Binders) {
        self.import_scope
            .names
            .extend(names.iter().map(|(n, by)| (n.clone(), by.clone())));
        if let Some(open) = self.open_imports.last_mut() {
            open.names.extend(names);
        }
    }

    /// Whether more than one file or import binds `name`, so that one may hide
    /// what another binds it to.
    fn is_contested(&mut self, name: &str) -> bool {
        let contents = self.contents;
        self.contested
            .get_or_insert_with(|| {
                let mut seen = HashSet::new();
                contents
                    .values()
                    .flat_map(|c| c.content().bound_names())
                    .filter(|name| !seen.insert(name.clone()))
                    .collect()
            })
            .contains(name)
    }

    /// Bind a [`kept_name`] to each contested name of `own`, which `file`
    /// binds in `expr`.
    fn keep_names(
        &mut self,
        smid: Smid,
        file: &ImportedFile,
        own: Vec<(String, KeptName)>,
        expr: RcExpr,
    ) -> RcExpr {
        let mut bindings = Vec::new();
        for (name, mut kept) in own {
            if !self.is_contested(&name) {
                continue;
            }
            if !kept.internal {
                kept.bracket_pair = self.bracket_pairs.get(&name).cloned();
                kept.monad_type = self.monad_type_registry.get(&name).cloned();
                bindings.push((
                    kept_name(&name, file),
                    Self::name_for(smid, name.clone(), &kept),
                ));
            }
            self.kept.insert((name, file.clone()), kept);
        }
        if bindings.is_empty() {
            expr
        } else {
            expr.rebody(core::default_let(smid, bindings))
        }
    }

    /// A reference to `name`, to be the value of another name.
    fn name_for(smid: Smid, name: String, kept: &KeptName) -> RcExpr {
        let var = RcExpr::from(Expr::Var(smid, Var::Free(name)));
        match kept.operator {
            Some((def, fixity, precedence)) => {
                RcExpr::from(Expr::Operator(def, fixity, precedence, var))
            }
            None => var,
        }
    }

    /// Whether `name` would reach what `file` binds it to. Another import may
    /// have bound it since, and a name that an import now open is given binds
    /// itself within that import.
    fn means(&self, name: &str, file: &ImportedFile) -> bool {
        let is_name_of = |open: &OpenImport| {
            let imported = open.file.as_ref().and_then(|f| f.name.as_deref());
            imported == Some(name)
        };
        self.import_scope.names.get(name) == Some(file) && !self.open_imports.iter().any(is_name_of)
    }

    /// Import `this` again where it is in scope already: nothing is left to
    /// bind but the names that another import has bound since. `None` if it is
    /// not in scope, and `Some(None)` if there is nothing to bind.
    fn import_again(&mut self, smid: Smid, this: &ImportedFile) -> Option<Option<RcExpr>> {
        let scope = &self.import_scope;
        let (_, names) = scope.imports.iter().find(|(i, _)| i == this)?;
        let names = names.clone();
        let mut hidden = Vec::new();
        for (name, by) in &names {
            if !self.means(name, by) {
                let kept = self.kept.get(&(name.clone(), by.clone()))?;
                hidden.push((name.clone(), kept_name(name, by), kept.clone()));
            }
        }
        hidden.sort_by(|a, b| a.0.cmp(&b.0));
        let mut bindings = Vec::new();
        for (name, kept_as, kept) in hidden {
            if kept.internal {
                continue;
            }
            let value = Self::name_for(smid, kept_as, &kept);
            if let Some(pair) = kept.bracket_pair {
                self.bracket_pairs.insert(name.clone(), pair);
            }
            if let Some(monad_type) = kept.monad_type {
                self.monad_type_registry.insert(name.clone(), monad_type);
            }
            bindings.push((name, value));
        }
        self.bring_in(names);
        Some((!bindings.is_empty()).then(|| core::default_let(smid, bindings)))
    }

    /// Import `this` where the same file is in scope under another name, as
    /// what that name is bound to.
    fn import_as_other_name(&mut self, smid: Smid, this: &ImportedFile) -> Option<RcExpr> {
        let name = this.name.as_ref()?;
        let scope = &self.import_scope;
        let other = scope.imports.iter().find_map(|(i, _)| {
            let other = i.name.as_ref()?;
            if i.file_id != this.file_id || i.format != this.format {
                None
            } else if self.means(other, i) {
                Some(other.clone())
            } else {
                let key = (other.clone(), i.clone());
                self.kept.contains_key(&key).then(|| kept_name(other, i))
            }
        })?;
        let alias = Self::name_for(smid, other, &KeptName::default());
        Some(self.bind_import_name(smid, this, name, alias))
    }

    /// Bind the `name` that `this` is imported under to `value`.
    fn bind_import_name(
        &mut self,
        smid: Smid,
        this: &ImportedFile,
        name: &str,
        value: RcExpr,
    ) -> RcExpr {
        self.close_import(this, HashMap::from([(name.to_string(), this.clone())]));
        let own = vec![(name.to_string(), KeptName::default())];
        self.keep_names(smid, this, own, value.apply_name(smid, name))
    }

    /// Record that `this`, which brings in `names`, is in scope.
    fn close_import(&mut self, this: &ImportedFile, names: Binders) {
        self.bring_in(names.clone());
        self.import_scope.imports.retain(|(i, _)| i != this);
        self.import_scope.imports.push((this.clone(), names));
    }

    /// The rows of a stream that is imported again, where it is not in scope:
    /// each import reads a file for itself. What can be read only once, such as
    /// standard input, cannot be imported again.
    fn stream_again(&self, smid: Smid, import: &Input, rows: &RcExpr) -> Result<RcExpr, CoreError> {
        crate::import::stream_again(rows).ok_or_else(|| {
            // The import to change is in the file being run, however deep the
            // stream is.
            let outermost = self.open_imports.iter().find(|open| open.file.is_some());
            CoreError::StreamImportedAgain(
                outermost.map_or(smid, |open| open.smid),
                import.locator().to_string(),
            )
        })
    }

    /// Used during translation to switch context and desugar an
    /// import.
    ///
    /// Any targets registered whilst desugaring the import are added to
    /// both `self.targets` (so that `-t target-name` can still invoke
    /// them) and `self.imported_targets` (so that [`Self::translate_unit`]
    /// can exclude them from `own_targets`, preventing the test runner
    /// from auto-discovering targets that belong to imported files).
    ///
    /// A file already in scope is not desugared again, so a diamond of imports
    /// holds each file once. The result is then only what is left to bind, or
    /// `Ok(None)` if that is nothing: for `["lens=lens.eu", "optics=lens.eu"]`,
    /// the second gives `let { optics = lens }`.
    fn translate_import(&mut self, smid: Smid, import: Input) -> Result<Option<RcExpr>, CoreError> {
        let import = match (self.file.last(), self.resolved_imports) {
            (Some(file), Some(resolved)) => resolved
                .get(&(*file, import.clone()))
                .cloned()
                .unwrap_or(import),
            _ => import,
        };
        let Some(source) = self.find_content(&import) else {
            return Err(CoreError::NoParsedAstFor(Box::new(import)));
        };
        let file_id = source.file_id();
        let format = import.format();
        let this = ImportedFile {
            file_id,
            format: format.to_string(),
            name: import.name().clone(),
        };

        if let Some(left_to_bind) = self.import_again(smid, &this) {
            return Ok(left_to_bind);
        }
        if let Some(alias) = self.import_as_other_name(smid, &this) {
            return Ok(Some(alias));
        }

        self.file.push(file_id);
        self.open_imports.push(OpenImport {
            file: Some(this.clone()),
            smid,
            names: Binders::new(),
            own: Vec::new(),
        });
        let outside = import
            .name()
            .as_ref()
            .map(|_| (self.import_scope.clone(), self.bracket_scope()));

        // Snapshot targets before desugaring the import so we can
        // identify which targets were added by the imported file.
        let targets_before = self.targets.clone();
        self.warn_of_reserved_names(source.content());
        let mut expr = source.content().desugar(self)?;

        if crate::import::is_stream_format(format) && !self.streams.insert(file_id) {
            expr = self.stream_again(smid, &import, &expr)?;
        }

        // Any targets not present before this import are "imported" —
        // record them so `translate_unit` can exclude them from
        // `own_targets`.
        let newly_added = self.targets.difference(&targets_before).cloned();
        self.imported_targets.extend(newly_added);

        if format != "eu" {
            let names = let_names(&expr);
            self.bind_unit_names(names.iter().cloned());
            if let Some(open) = self.open_imports.last_mut() {
                open.own = names
                    .into_iter()
                    .map(|n| (n, KeptName::default()))
                    .collect();
            }
        }
        let open = self.open_imports.pop();
        if let (Some(name), Some(outside)) = (import.name(), outside) {
            // Only the name is visible outside.
            self.import_scope = outside.0;
            self.leave_bracket_scope(outside.1);
            expr = self.bind_import_name(smid, &this, name, expr);
        } else if let Some(open) = open {
            self.close_import(&this, open.names);
            expr = self.keep_names(smid, &this, open.own, expr);
        }

        self.file.pop();
        Ok(Some(expr))
    }

    /// Translate a chunk of parsed AST that has no imports
    pub fn translate_simple(
        &mut self,
        file_id: usize,
        ast: &impl Desugarable,
    ) -> Result<RcExpr, CoreError> {
        self.file.push(file_id);
        ast.desugar(self)
    }

    /// Reference to the name to variable name environment
    pub fn env(&self) -> &DefaultingEnvironment<String, String> {
        &self.env
    }

    /// Mutable reference to the name to variable name environment
    pub fn env_mut(&mut self) -> &mut DefaultingEnvironment<String, String> {
        &mut self.env
    }

    /// Record source position and mint a SMID for it.
    ///
    /// If we are inside a declaration (stack is non-empty), the SMID
    /// is automatically annotated with the current declaration name so
    /// that stack traces show function names instead of source snippets.
    pub fn new_smid(&mut self, span: Span) -> Smid {
        let file = *self.file.last().unwrap();
        if let Some(name) = self.stack.last() {
            self.source_map.add_annotated(file, span, name.clone())
        } else {
            self.source_map.add(file, span)
        }
    }

    /// Record an annotated source position and mint a SMID for it
    pub fn new_annotated_smid<T: AsRef<str>>(&mut self, span: Span, annotation: T) -> Smid {
        self.source_map
            .add_annotated(*self.file.last().unwrap(), span, annotation)
    }

    /// True iff we are in the main module, not an import
    pub fn in_base_file(&self) -> bool {
        self.file.len() == 1
    }

    /// True if there are string anaphora pending
    pub fn has_pending_string_anaphora(&self) -> bool {
        !self.pending_string_anaphora.is_empty()
    }

    /// Clear any pending string anaphora
    pub fn clear_pending_string_anaphora(&mut self) {
        self.pending_string_anaphora.clear();
    }

    /// Reference to the pending string anaphora for calculating binders
    pub fn pending_string_anaphora(&self) -> &HashMap<Anaphor<Smid, i32>, String> {
        &self.pending_string_anaphora
    }

    /// Add a pending string anaphor
    pub fn add_pending_string_anaphor(&mut self, anaphor: Anaphor<Smid, i32>) -> String {
        let name = free(&format!("{anaphor}"));
        self.pending_string_anaphora.insert(anaphor, name.clone());
        name
    }

    /// Return the appropriate var name to use for `name` in this scope
    pub fn var(&mut self, name: &str) -> String {
        self.env.encounter(name.to_string());
        self.env.get(&name.to_string()).unwrap().clone()
    }

    /// Used in contexts where we are desugaring something "initial"...
    /// i.e. something which is not somewhere in op soup but at the start
    /// of an expression, where names cannot be names but must be
    /// variables.
    ///
    /// The default desugaring leaves names as names to leave soup
    /// desugaring in control of lookup subtleties.
    pub fn varify(&mut self, expr: RcExpr) -> RcExpr {
        match &*expr.inner {
            Expr::Name(smid, name) => {
                let var_name = self.var(name);
                RcExpr::from(Expr::Var(*smid, Var::Free(var_name)))
            }
            _ => expr,
        }
    }

    /// Push a name component on entering a block, to keep track of
    /// locations for defining targets.
    pub fn push(&mut self, name: &str) {
        self.stack.push(String::from(name))
    }

    /// Pop a name component
    pub fn pop(&mut self) {
        self.stack.pop();
    }

    /// Push the pattern of a declaration that takes a value apart, on entering
    /// that value. It locates errors, but is no name to reach a target by.
    pub fn push_pattern(&mut self, pattern: &str) {
        self.values_taken_apart += 1;
        self.push(pattern);
    }

    /// Pop a pattern
    pub fn pop_pattern(&mut self) {
        self.values_taken_apart -= 1;
        self.pop();
    }

    /// Whether this is inside a value that a declaration takes apart
    pub fn in_value_taken_apart(&self) -> bool {
        self.values_taken_apart > 0
    }

    /// Record a target discovered in the desugaring process
    pub fn record_target(
        &mut self,
        target: String,
        doc: String,
        fmt: Option<String>,
        validations: Vec<String>,
        has_checks: bool,
        requires_io: bool,
    ) {
        let tgt = Target::new(
            target,
            doc,
            fmt,
            self.stack.iter().map(String::clone).collect(),
            validations,
        )
        .with_checks(has_checks)
        .with_requires_io(requires_io);
        self.targets.insert(tgt);
    }

    /// Record doc strings discovered during desugaring
    pub fn record_doc(&mut self, doc: String, name: &str, args: Vec<String>) {
        self.docs.push(DeclarationDocumentation {
            name: name.to_string(),
            args,
            path: self.stack.iter().map(String::clone).collect(),
            doc,
        });
    }

    /// Record a deprecated declaration discovered during desugaring.
    ///
    /// A declaration is keyed by the path a caller must write to reach it, and
    /// by that path alone.  A top-level declaration is keyed by its bare name
    /// (`old-fn`), matched against bare variable references.  A declaration
    /// nested inside a namespace block (e.g. `exec` inside `state`) is keyed by
    /// its dotted path (`state.exec`), matched against namespace-member lookups
    /// by the deprecation reference checker.
    ///
    /// A nested declaration must *not* also be keyed by its bare leaf name:
    /// doing so deprecates that name globally, so deprecating `random.exec`
    /// would warn on any user's own binding called `exec`.  The stack holds the
    /// full path including the leaf, since `push(name)` runs before this call.
    ///
    /// One consequence is deliberate and worth stating: a nested declaration
    /// referenced by its bare name from *inside* its own block is not a
    /// reference to the path a caller writes, so it no longer warns.  Only
    /// call sites that reach the declaration the way the deprecation names it
    /// are reported.  Covered by typecheck fixture 114.
    pub fn record_deprecation(&mut self, name: &str, spec: DeprecationSpec) {
        let key = if self.stack.len() > 1 {
            self.stack.join(".")
        } else {
            name.to_string()
        };
        self.deprecations.insert(key, spec);
    }

    /// Record a declaration's blame classification (eu-1tkk.7.11).
    ///
    /// Called from `rowan_declaration_to_binding` when `metadata.blame` is
    /// present, mirroring `record_deprecation` above. This is the *only*
    /// place the classification survives past desugar — it is not wired
    /// into codegen, and `strip_desugar_phase_metadata` removes `blame`
    /// from any metadata block that would otherwise persist as runtime
    /// `Expr::Meta`.
    pub fn record_blame(&mut self, name: &str, spec: BlameSpec) {
        self.blame.insert(name.to_string(), spec);
    }

    /// Warn of each name in the file being desugared that a later version
    /// reserves.
    fn warn_of_reserved_names(&mut self, content: &dyn Desugarable) {
        for reserved in content.reserved_names() {
            let name = &reserved.name;
            let will_be = "names starting with 'λ' will be reserved for lambdas in 0.18";
            let warning = if reserved.takes_arguments {
                TypeWarning::new(format!("{will_be}: rename '{name}'")).with_note(format!(
                    "quoting the name is not enough, as it has arguments: \
                     a quoted name cannot be followed by them, as in '{name}(…)'"
                ))
            } else {
                TypeWarning::new(format!("{will_be}: quote the name ('{name}')"))
            };
            let smid = self.new_smid(reserved.span);
            self.record_warnings([warning.at(smid)]);
        }
    }

    /// Record warnings to be shown with those of the type checker.
    pub fn record_warnings(&mut self, warnings: impl IntoIterator<Item = TypeWarning>) {
        self.warnings.extend(warnings);
    }
}
