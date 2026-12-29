use crate::common::diagnostic_json::JsonDiagnostic;
use crate::common::input;
use crate::common::pipe::emit_to_stderr;
use crate::common::sourcemap::*;
use crate::core::binding::CoreBinding;
use crate::core::binding::Scope;
use crate::core::cook;
use crate::core::desugar::desugarable::Desugarable;
use crate::core::desugar::{Content, Desugarer};
use crate::core::error::CoreError;
use crate::core::expr::{Expr, LetType, RcExpr};
use crate::core::inline::reduce;
use crate::core::inline::tag;
use crate::core::simplify::compress;
use crate::core::simplify::prune;
use crate::core::transform::fuse;
use crate::core::transform::hoist;
use crate::core::typecheck::resolve_typedata::ResolvedTypeData;
use crate::core::unit::TranslationUnit;
use crate::core::verify::closed::verify_prelude_closed;
use crate::core::verify::content;
use crate::driver::error::EucalyptError;
use crate::driver::resources::Resources;
use crate::import::read_to_core;
use crate::syntax::rowan::ast::{Soup, Unit};

/// Enum to hold either a Unit (for files) or Soup (for CLI expressions)
#[derive(Debug)]
pub enum ParsedAst {
    Unit(Unit),
    Soup(Soup),
}

/// Records the git repository/commit a cached file was fetched from, keyed
/// by the file's absolute cache path.
///
/// A file fetched via a git import (`{ git: ..., commit: ..., import: ... }`)
/// may itself declare ordinary relative imports (`{ import: "helpers.eu" }`).
/// Those transitive imports live in the *same* repository at the *same*
/// commit, so they must be fetched the same way rather than resolved as
/// plain filesystem paths (which would only succeed by the accident of a
/// same-named file already existing somewhere on the local lib path — the
/// cache only ever contains the individual files explicitly requested, not
/// a full working copy of the repository).
///
/// `SourceLoader::resolve_import` looks up the importing file's cache path in
/// `SourceLoader::git_context` and, if found, makes a relative import a git
/// import of the same repository and commit.
#[cfg(not(target_arch = "wasm32"))]
#[derive(Debug, Clone)]
struct GitContext {
    url: String,
    commit: String,
    /// Directory (relative to the repository root) containing the file
    /// this context was recorded for.
    repo_dir: PathBuf,
}

impl Desugarable for ParsedAst {
    fn desugar(
        &self,
        desugarer: &mut crate::core::desugar::desugarer::Desugarer,
    ) -> Result<crate::core::expr::RcExpr, crate::core::error::CoreError> {
        match self {
            ParsedAst::Unit(unit) => unit.desugar(desugarer),
            ParsedAst::Soup(soup) => soup.desugar(desugarer),
        }
    }

    fn bound_names(&self) -> Vec<String> {
        match self {
            ParsedAst::Unit(unit) => unit.bound_names(),
            ParsedAst::Soup(soup) => soup.bound_names(),
        }
    }
}
use crate::syntax::error::ParserError;
use crate::syntax::import::{ImportGraph, ResolvedImports};
use crate::syntax::input::Input;
use crate::syntax::input::Locator;
use crate::syntax::parser;
use codespan_reporting::diagnostic::Diagnostic;
use codespan_reporting::files::SimpleFiles;
use codespan_reporting::term::emit;
use codespan_reporting::term::termcolor::NoColor;
use std::collections::{HashMap, HashSet};
use std::io;
use std::iter;
use std::path::{Component, Path, PathBuf};
use std::sync::Arc;

use super::io::{
    create_args_pseudoblock, create_io_pseudoblock, create_io_pseudoblock_deterministic,
};
use super::unit_interface::UnitInterface;

/// The text of a file resolved through `read_fs_input`, tagged with where it
/// actually came from.
///
/// The two cases must not be confused, because the distinction decides whether
/// a diagnostic may blame the file as user code (eu-8a49h). It is a named type
/// rather than a `bool` so a reader of the call site can see which case is
/// which without consulting the function's doc comment.
/// Note that the discriminant must be **provenance**, not the file's name or
/// stem. `tests/harness_test.rs`'s `test_lib_lens` and `test_lib_markup` run a
/// shipped library as the *top-level subject* with `lib` on the path, to
/// exercise the library's own embedded `test-*` targets — there the library
/// genuinely is the code under test and must stay blamable. A name- or
/// stem-based rule would classify it as a resource and break both.
enum FsInput {
    /// Read from the filesystem: this is the user's own file, and a location
    /// inside it is fair to blame — including a library they have deliberately
    /// shadowed on the lib path, or are running directly, since in both cases
    /// they are working on it.
    UserFile {
        text: String,
        /// Where it was found.
        path: PathBuf,
    },
    /// Served from a library baked into the binary, because the filesystem had
    /// no such file. The user has never seen this text, so a location inside it
    /// must never become a diagnostic's primary label.
    BakedInResource(String),
}

impl FsInput {
    /// Whether this text came from a library baked into the binary.
    fn is_baked_in_resource(&self) -> bool {
        matches!(self, FsInput::BakedInResource(_))
    }

    /// The text, discarding its origin.
    fn into_text(self) -> String {
        match self {
            FsInput::UserFile { text, .. } | FsInput::BakedInResource(text) => text,
        }
    }
}

/// Whether the file at `path` is standard input under another name, such as
/// `/dev/stdin`. A regular file that standard input is redirected from is not:
/// it can be read as well as standard input.
#[cfg(unix)]
fn is_stdin(path: &Path) -> bool {
    use std::os::fd::AsFd;
    use std::os::unix::fs::MetadataExt;

    let names = ["/dev/stdin", "/dev/fd/0", "/proc/self/fd/0"];
    if names.iter().any(|name| path == Path::new(name)) {
        return true;
    }
    let stdin = || {
        let stdin = io::stdin().as_fd().try_clone_to_owned()?;
        std::fs::File::from(stdin).metadata()
    };
    match (path.metadata(), stdin()) {
        (Ok(file), Ok(stdin)) => {
            !file.is_file() && (file.dev(), file.ino()) == (stdin.dev(), stdin.ino())
        }
        _ => false,
    }
}

#[cfg(not(unix))]
fn is_stdin(_path: &Path) -> bool {
    false
}

fn could_not_be_read(name: &str, error: io::Error) -> EucalyptError {
    EucalyptError::FileCouldNotBeRead(name.to_string(), Some(error.to_string()))
}

/// What identifies a file however it is reached: its name in the real path of
/// its directory. A link to a file is not followed, as the imports in it are
/// relative to the directory the link is in.
fn file_identity(path: &Path) -> PathBuf {
    let dir = match path.parent() {
        Some(dir) if dir.as_os_str().is_empty() => Path::new("."),
        Some(dir) => dir,
        None => return path.to_path_buf(),
    };
    match (dir.canonicalize(), path.file_name()) {
        (Ok(dir), Some(name)) => dir.join(name),
        _ => path.to_path_buf(),
    }
}

/// `path` without `.`, and without each `..` that undoes the name before it.
fn tidy_path(path: &Path) -> PathBuf {
    let mut tidy = PathBuf::new();
    for part in path.components() {
        match part {
            Component::CurDir => {}
            Component::ParentDir
                if matches!(tidy.components().next_back(), Some(Component::Normal(_))) =>
            {
                tidy.pop();
            }
            part => tidy.push(part),
        }
    }
    tidy
}

/// The one name by which to know the file at `path`, whatever links or `..`
/// lead to it. The file itself need not exist.
pub fn canonical_path(path: &Path) -> PathBuf {
    path.canonicalize()
        .or_else(|error| match (path.parent(), path.file_name()) {
            (Some(parent), Some(name)) => Ok(parent.canonicalize()?.join(name)),
            _ => Err(error),
        })
        .unwrap_or_else(|_| path.to_path_buf())
}

/// A loader for source code that stores the bytes for error reporting
/// and manages the evolution of code through parse, translation to
/// core and manipulation as the final core expression syntax which
/// will be compiled / interpreted.
pub struct SourceLoader {
    /// Baked in resources (like the prelude)
    resources: Resources,
    /// Map Locators to usizes to key other stores
    locators: HashMap<Locator, usize>,
    /// Access to source file text
    files: SimpleFiles<String, String>,
    /// Where each of the user's files was read from, by its id in `files`
    paths: HashMap<usize, PathBuf>,
    /// Text to read in place of what is on disk: see [`Self::with_open_files`]
    open_files: HashMap<PathBuf, Arc<str>>,
    /// Parsed ASTs  pending core translation
    asts: HashMap<usize, ParsedAst>,
    /// Parsed core exprs pending core translation (YAML, JSON etc.)
    cores: HashMap<Input, RcExpr>,
    /// Import analysis
    imports: ImportGraph,
    /// Core Units pending merge
    translation_units: HashMap<Input, TranslationUnit>,
    /// Units once merged
    core: TranslationUnit,
    /// SourceMap for references to source locations across all files
    source_map: SourceMap,
    /// Paths to search for FS resources
    lib_path: Vec<PathBuf>,
    /// Where the file each path names is, once found: a path stands for the
    /// same file from then on.
    found_files: HashMap<PathBuf, PathBuf>,
    /// The name each found file is loaded under, by its [`file_identity`], so
    /// that a file reached by different paths is loaded once.
    file_names: HashMap<PathBuf, PathBuf>,
    /// What each import, as written in each file, names.
    resolved_imports: ResolvedImports,
    /// The eucalypt files whose imports have been loaded.
    imports_loaded: HashSet<usize>,
    /// Command-line arguments passed after -- separator (for __ARGS)
    args: Vec<String>,
    /// Seed for random number generation
    seed: Option<i64>,
    /// When set, the `__io` pseudoblock is built with deterministic
    /// placeholder values (epoch 0, empty env, seed 0, UTC) rather than live
    /// invocation data.  Used by `cargo xtask prelude-compile` so the
    /// generated blob is byte-for-byte reproducible; the runtime always
    /// overrides the `__io` slot with real values anyway.
    deterministic_io: bool,
    /// Prelude override: set when a loaded unit specifies `prelude:` metadata.
    /// The `Input` replaces the default `Resource("prelude")` in the inputs list.
    prelude_override: Option<Input>,
    /// Cross-unit compilation interface.
    ///
    /// Carries monad registries, operator metadata, and type schemes forward
    /// across translation units.  Replaces the former separate
    /// `monad_namespace_registry` and `monad_type_registry` fields.
    unit_interface: UnitInterface,
    /// Parse errors collected during `load_eucalypt`.
    ///
    /// Parse errors no longer abort loading — the partial tree (possibly
    /// containing `ERROR_STOWAWAYS` nodes) is always stored.  Callers drain
    /// this list via `drain_parse_errors` and decide how to surface them.
    pending_parse_errors: Vec<EucalyptError>,
    /// Pre-compiled prelude blob, loaded once in `bin/eu.rs` before `prepare()`.
    ///
    /// Stored here so it can be used in two phases without double-loading:
    /// 1. `cook()` seeds the `Distributor` with `blob.operators`.
    /// 2. `take_prelude_blob()` hands it to the `Executor` for runtime loading.
    #[cfg(not(target_arch = "wasm32"))]
    prelude_blob: Option<crate::eval::stg::blob::PreludeBlob>,
    /// What the type strings that use a type alias stand for.
    ///
    /// Target pruning may remove bindings that carry `type-def:` or
    /// `types:` metadata, so this is worked out before the first dead-code
    /// elimination pass.  Callers that need TypeData resolution (the `eu`
    /// binary, the tester) retrieve it via `resolved_typedata()` after
    /// `prepare()` completes.
    resolved_typedata: ResolvedTypeData,
    /// The names of the type aliases that the full (unpruned) expression
    /// declares.
    declared_type_names: HashSet<String>,
    /// Git repository/commit context for cached files, keyed by their
    /// absolute cache path — see [`GitContext`].
    #[cfg(not(target_arch = "wasm32"))]
    git_context: HashMap<PathBuf, GitContext>,
    /// Whether a git import may be fetched, rather than only read from the
    /// cache: see [`Self::without_git_fetch`].
    #[cfg(not(target_arch = "wasm32"))]
    fetch_git_imports: bool,
    /// The files to be type checked in full, whatever uses their declarations
    /// ([`Self::check_in_full`]).
    checked_files: Vec<usize>,
    /// The path each of the user's own files was read from, in canonical form.
    real_paths: HashMap<usize, PathBuf>,
    /// Whether data that is imported is left unread
    /// ([`Self::without_imported_data`]).
    skip_imported_data: bool,
    /// The text of standard input, when another loader has already read it
    /// ([`Self::share_stdin`]).
    stdin: Option<String>,
    /// Whether [`Self::diagnose_to_stderr`] writes JSON Lines
    /// (`--error-format json`) rather than the human-readable form.
    json_diagnostics: bool,
}

impl Default for SourceLoader {
    fn default() -> Self {
        SourceLoader {
            resources: Resources::default(),
            locators: HashMap::new(),
            files: SimpleFiles::new(),
            paths: HashMap::new(),
            open_files: HashMap::new(),
            asts: HashMap::new(),
            cores: HashMap::new(),
            imports: ImportGraph::default(),
            translation_units: HashMap::new(),
            core: TranslationUnit::default(),
            source_map: SourceMap::new(),
            lib_path: Vec::new(),
            found_files: HashMap::new(),
            file_names: HashMap::new(),
            resolved_imports: HashMap::new(),
            imports_loaded: HashSet::new(),
            args: Vec::new(),
            seed: None,
            deterministic_io: false,
            prelude_override: None,
            unit_interface: UnitInterface::default(),
            pending_parse_errors: Vec::new(),
            #[cfg(not(target_arch = "wasm32"))]
            prelude_blob: None,
            resolved_typedata: ResolvedTypeData::new(),
            declared_type_names: HashSet::new(),
            #[cfg(not(target_arch = "wasm32"))]
            git_context: HashMap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            fetch_git_imports: true,
            checked_files: Vec::new(),
            real_paths: HashMap::new(),
            skip_imported_data: false,
            stdin: None,
            json_diagnostics: false,
        }
    }
}

impl SourceLoader {
    /// Create a fresh blank source loader
    pub fn new(lib_path: Vec<PathBuf>) -> Self {
        SourceLoader {
            resources: Resources::default(),
            locators: HashMap::new(),
            files: SimpleFiles::new(),
            paths: HashMap::new(),
            open_files: HashMap::new(),
            asts: HashMap::new(),
            cores: HashMap::new(),
            imports: ImportGraph::default(),
            translation_units: HashMap::new(),
            core: TranslationUnit::default(),
            source_map: SourceMap::new(),
            lib_path,
            found_files: HashMap::new(),
            file_names: HashMap::new(),
            resolved_imports: HashMap::new(),
            imports_loaded: HashSet::new(),
            args: Vec::new(),
            seed: None,
            deterministic_io: false,
            prelude_override: None,
            unit_interface: UnitInterface::default(),
            #[cfg(not(target_arch = "wasm32"))]
            prelude_blob: None,
            pending_parse_errors: Vec::new(),
            resolved_typedata: ResolvedTypeData::new(),
            declared_type_names: HashSet::new(),
            #[cfg(not(target_arch = "wasm32"))]
            git_context: HashMap::new(),
            #[cfg(not(target_arch = "wasm32"))]
            fetch_git_imports: true,
            checked_files: Vec::new(),
            real_paths: HashMap::new(),
            skip_imported_data: false,
            stdin: None,
            json_diagnostics: false,
        }
    }

    /// Read these texts in place of the files that have them as their
    /// [`canonical_path`]. For the language server, where an imported file
    /// may be open, with edits that are not saved.
    pub fn with_open_files(mut self, open_files: HashMap<PathBuf, Arc<str>>) -> Self {
        self.open_files = open_files;
        self
    }

    /// Set the command-line arguments for the __ARGS pseudoblock
    pub fn with_args(mut self, args: Vec<String>) -> Self {
        self.args = args;
        self
    }

    /// Take the text of standard input from `other`, which has read it: a
    /// second read would find it empty.
    pub fn share_stdin(&mut self, other: &SourceLoader) {
        self.stdin = other.source_text(&Locator::StdIn).map(str::to_string);
    }

    /// Read git imports from the cache only, and make one that is not there an
    /// error rather than fetch it. For a caller such as the language server,
    /// which loads a file because it was opened, not because it was run.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn without_git_fetch(mut self) -> Self {
        self.fetch_git_imports = false;
        self
    }

    /// Set the random seed for the __io pseudoblock
    pub fn with_seed(mut self, seed: Option<i64>) -> Self {
        self.seed = seed;
        self
    }

    /// Build the `__io` pseudoblock deterministically (for blob generation).
    ///
    /// When enabled, the `__io` pseudoblock uses fixed placeholder values
    /// instead of live invocation data, so `cargo xtask prelude-compile`
    /// produces a byte-for-byte reproducible blob.  The runtime always
    /// overrides the `__io` slot with real values, so behaviour is unchanged.
    pub fn with_deterministic_io(mut self, deterministic: bool) -> Self {
        self.deterministic_io = deterministic;
        self
    }

    /// Treat the loaded file at `locator` as a library that comes with `eu`,
    /// though it was read by path: `cargo xtask prelude-compile` loads the
    /// prelude's source so, and its operators must be cooked as the embedded
    /// prelude's are.
    pub fn mark_library(&mut self, locator: &Locator) {
        if let Some(id) = self.locators.get(locator) {
            self.source_map.mark_resource_file(*id);
        }
    }

    /// Write diagnostics to stderr as JSON Lines, one object per diagnostic
    /// (`--error-format json`), rather than in the human-readable form.
    pub fn with_json_diagnostics(mut self, json: bool) -> Self {
        self.json_diagnostics = json;
        self
    }

    /// Return refs to all parsed ASTs by locator,
    pub fn asts(&self) -> Vec<(&Locator, &ParsedAst)> {
        self.locators
            .iter()
            .filter_map(|(k, v)| self.asts.get(v).map(|value| (k, value)))
            .collect()
    }

    /// Retrieve the parsed AST for the specified locator
    pub fn ast(&self, locator: &Locator) -> Option<&ParsedAst> {
        self.locators.get(locator).and_then(|id| self.asts.get(id))
    }

    /// Where the file at `path` is imported, and the path as written there: the
    /// path of the importing file, or `None` for one that is not a file.
    pub fn imported_as(&self, path: &Path) -> Vec<(Option<PathBuf>, PathBuf)> {
        let importer = |id: usize| {
            self.locators.iter().find_map(|(locator, i)| match locator {
                Locator::Fs(path) if *i == id => Some(path.clone()),
                _ => None,
            })
        };
        self.resolved_imports
            .iter()
            .filter(|(_, resolved)| matches!(resolved.locator(), Locator::Fs(p) if p == path))
            .filter_map(|((id, written), _)| match written.locator() {
                Locator::Fs(written) => Some((importer(*id), written.clone())),
                _ => None,
            })
            .collect()
    }

    /// Load only the eucalypt files among what is imported, to see what they
    /// import. Another loader is to read the rest, and a pipe can be read only
    /// once, so a pipe is not read here whatever its format.
    pub fn without_imported_data(mut self) -> Self {
        self.skip_imported_data = true;
        self
    }

    /// Whether a file loaded so far imports standard input, by any name, or
    /// may do so through eucalypt source that was left unread.
    pub fn may_import_stdin(&self) -> bool {
        self.resolved_imports
            .values()
            .any(|import| match import.locator() {
                Locator::StdIn => true,
                Locator::Fs(path) => {
                    (import.format() == "eu" && self.is_skipped(import))
                        || self.found_file(path).is_some_and(is_stdin)
                }
                _ => false,
            })
    }

    /// Whether `import` is left for another loader to read.
    fn is_skipped(&self, import: &Input) -> bool {
        self.skip_imported_data
            && (import.format() != "eu"
                || matches!(import.locator(), Locator::Fs(path)
                    if self.found_file(path).is_some_and(|at| !at.is_file())))
    }

    /// Load an input (and transitive imports)
    pub fn load(&mut self, input: &Input) -> Result<usize, EucalyptError> {
        // Resolve an explicit git import (`{ git: ..., commit: ..., import: ...
        // }`) to a local cached path before any other dispatch.
        #[cfg(not(target_arch = "wasm32"))]
        if let Locator::Git { url, commit, path } = input.locator() {
            return self.load_from_git(url, commit, path, input);
        }

        let fmt = input.format();

        if fmt == "eu" {
            self.load_tree(input.locator(), input)
        } else if fmt == "core" {
            self.load_core(input)
        } else {
            self.load_simple(input.locator(), input)
        }
    }

    /// Fetch `path` from `url`@`commit` via the git cache, record its
    /// [`GitContext`] for the imports in it, and load it as `input`, the git
    /// import that names it.
    #[cfg(not(target_arch = "wasm32"))]
    fn load_from_git(
        &mut self,
        url: &str,
        commit: &str,
        path: &str,
        input: &Input,
    ) -> Result<usize, EucalyptError> {
        if !self.fetch_git_imports && !crate::import::git::is_fetched(url, commit, path) {
            return Err(EucalyptError::Source(Box::new(
                crate::import::error::SourceError::InvalidSource(
                    format!(
                        "git import {url} has not been fetched: \
                     run `eu check` on this file to fetch it"
                    ),
                    None,
                ),
            )));
        }
        let cached_path = crate::import::git::resolve_git_import(url, commit, path)
            .map_err(|e| EucalyptError::Source(Box::new(e)))?;

        let repo_dir = Path::new(path)
            .parent()
            .map(|p| p.to_path_buf())
            .unwrap_or_default();
        self.git_context.insert(
            cached_path.clone(),
            GitContext {
                url: url.to_string(),
                commit: commit.to_string(),
                repo_dir,
            },
        );

        let content = Locator::Fs(cached_path);
        let file_id = if input.format() == "eu" {
            self.load_tree(&content, input)?
        } else {
            self.load_simple(&content, input)?
        };
        self.locators.insert(input.locator().clone(), file_id);
        Ok(file_id)
    }

    /// Loads from a data format that does not support imports. The text is
    /// read from `content`, which differs from the input's own locator only
    /// for a git import.
    fn load_simple(&mut self, content: &Locator, input: &Input) -> Result<usize, EucalyptError> {
        if crate::import::is_stream_format(input.format()) {
            return self.load_stream(content, input);
        }
        // Data, not eucalypt: a missing file is never a shipped library.
        let file_id = self.load_source(content, false)?;
        let core = read_to_core(
            input.format(),
            &mut self.files,
            &mut self.source_map,
            file_id,
        )
        .map_err(|e| EucalyptError::Source(Box::new(e)))?;
        self.imports.add_leaf(input.clone())?;
        self.cores.insert(input.clone(), core);
        Ok(file_id)
    }

    /// Load a streaming format — opens the file directly without
    /// reading it into memory.
    fn load_stream(&mut self, content: &Locator, input: &Input) -> Result<usize, EucalyptError> {
        let path = match content {
            Locator::Fs(p) => self.resolve_fs_path(p)?,
            Locator::StdIn => "-".to_string(),
            _ => {
                return Err(EucalyptError::FileCouldNotBeRead(
                    format!("streaming not supported for locator: {content}"),
                    None,
                ))
            }
        };

        // Register a placeholder in the file store so we have a file_id
        let file_id = self
            .files
            .add(input.locator().to_string(), "(stream)".to_string());
        self.locators.insert(input.locator().clone(), file_id);

        let core = crate::import::create_stream_import(input.format(), &path)
            .map_err(|e| EucalyptError::Source(Box::new(e)))?;
        self.imports.add_leaf(input.clone())?;
        self.cores.insert(input.clone(), core);
        Ok(file_id)
    }

    /// Find a file by searching the library path, then as the path itself. A
    /// directory is passed over.
    fn search_lib_path(&self, path: &Path) -> Option<PathBuf> {
        self.lib_path
            .iter()
            .map(|dir| dir.join(path))
            .chain(std::iter::once(path.to_path_buf()))
            .find(|p| self.is_file_at(p))
    }

    /// Where the file that `path` names is.
    fn find_file(&mut self, path: &Path) -> Option<PathBuf> {
        if let Some(found) = self.found_files.get(path) {
            return Some(found.clone());
        }
        let found = self.search_lib_path(path)?;
        self.found_files.insert(path.to_path_buf(), found.clone());
        self.file_names
            .entry(file_identity(&found))
            .or_insert_with(|| path.to_path_buf());
        Some(found)
    }

    /// Where the file loaded as `path` is, unless it is a shipped library.
    pub fn found_file(&self, path: &Path) -> Option<&Path> {
        self.found_files.get(path).map(PathBuf::as_path)
    }

    /// Where the file that `path` names is, as text.
    fn resolve_fs_path(&mut self, path: &Path) -> Result<String, EucalyptError> {
        match self.find_file(path) {
            Some(found) => Ok(found.to_string_lossy().to_string()),
            None => Err(EucalyptError::FileCouldNotBeRead(
                path.to_string_lossy().to_string(),
                None,
            )),
        }
    }

    /// Load and parse the import-graph of eucalypt files that starts with
    /// `input`, whose text is read from `content`. The two differ only for a
    /// git import, whose text is in the git cache.
    fn load_tree(&mut self, content: &Locator, input: &Input) -> Result<usize, EucalyptError> {
        let file_id = self.load_eucalypt(content)?;

        let ast = self.asts.get(&file_id).expect("AST was just loaded");
        let written = ImportGraph::scrape_rowan_ast_imports(ast)?;
        let mut imports = Vec::with_capacity(written.len());
        for import in written {
            let resolved = self.resolve_import(content, &import);
            self.resolved_imports
                .insert((file_id, import), resolved.clone());
            imports.push(resolved);
        }
        let imports = self.imports.register_imports(input.clone(), imports)?;
        self.imports.check_for_cycles()?;

        if self.imports_loaded.insert(file_id) {
            for import in imports {
                if !self.is_skipped(&import) {
                    self.load(&import)?;
                }
            }
        }
        Ok(file_id)
    }

    /// The input that `import`, as written in the file at `importer`, names.
    ///
    /// A relative path is looked for beside the importing file, then on the
    /// library path. In a file from a git repository, it is a path in that
    /// repository. A file that is not found is left as written: it may be a
    /// library that comes with `eu`, and loading it reports it otherwise.
    fn resolve_import(&mut self, importer: &Locator, import: &Input) -> Input {
        let Locator::Fs(path) = import.locator() else {
            return import.clone();
        };
        let named = |locator| Input::new(locator, import.name().clone(), import.format());

        let importer = match importer {
            Locator::Fs(path) | Locator::Buffer { path, .. } => Some(path.as_path()),
            _ => None,
        };
        if path.is_relative() {
            if let Some(git) = importer.and_then(|p| self.git_context.get(p)) {
                // Git paths always use forward slashes regardless of host OS.
                let path = tidy_path(&git.repo_dir.join(path));
                return named(Locator::Git {
                    url: git.url.clone(),
                    commit: git.commit.clone(),
                    path: path.to_string_lossy().replace('\\', "/"),
                });
            }
        }

        // Each directory by the name it has in messages, and where it is.
        let beside = importer.and_then(|name| {
            let at = self.found_files.get(name).map_or(name, PathBuf::as_path);
            Some((name.parent()?.join(path), at.parent()?.join(path)))
        });
        let cwd = std::env::current_dir().unwrap_or_default();
        let found = beside.filter(|(_, at)| self.is_file_at(at)).or_else(|| {
            let at = self.search_lib_path(path)?;
            let name = at.strip_prefix(&cwd).unwrap_or(&at).to_path_buf();
            Some((name, at))
        });
        let Some((name, at)) = found else {
            return import.clone();
        };

        let identity = file_identity(&at);
        if let Some(name) = self.file_names.get(&identity) {
            return named(Locator::Fs(name.clone()));
        }
        // The name must not be one that means another file.
        let name = tidy_path(&name);
        let taken = self
            .found_files
            .get(&name)
            .cloned()
            .or_else(|| self.search_lib_path(&name))
            .is_some_and(|other| file_identity(&other) != identity);
        let name = if taken { identity.clone() } else { name };
        self.found_files.insert(name.clone(), at);
        self.file_names.insert(identity, name.clone());
        named(Locator::Fs(name))
    }

    /// Return the prelude override `Input` if one was set.
    pub fn prelude_override(&self) -> Option<&Input> {
        self.prelude_override.as_ref()
    }

    /// Read the `prelude:` key from the **first eucalypt unit file** in `inputs`.
    ///
    /// Only the first `.eu` file in the explicit inputs list is inspected.
    /// Subsequent files' `prelude:` keys are intentionally ignored, which
    /// prevents the test harness's validate phase (which re-imports the test
    /// subject as a secondary input) from triggering a prelude override.
    ///
    /// If found, sets the prelude override and eagerly loads the alternative
    /// prelude so it is ready for translate/merge.
    ///
    /// On WASM the prelude is always bundled as a resource; filesystem-based
    /// prelude overrides are not supported.  This method is a no-op stub on
    /// that target.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn detect_and_load_prelude_override(
        &mut self,
        inputs: &[Input],
    ) -> Result<(), EucalyptError> {
        // Scan explicit inputs for the first `.eu` filesystem file that carries a
        // `prelude:` metadata key.  Scanning all inputs (not just the first) means
        // the test harness validate phase can also pick up the override from the
        // test subject even when the first explicit input is non-`.eu` data (e.g.
        // `evidence.yaml`).
        for input in inputs {
            // Only act on user `.eu` filesystem files.
            if !matches!(input.locator(), Locator::Fs(_) | Locator::Buffer { .. })
                || input.format() != "eu"
            {
                continue;
            }

            // Parse the file's source and look for a `prelude:` key.
            let source = match input.locator() {
                Locator::Fs(path) => self.read_fs_input(path, true).ok().map(FsInput::into_text),
                // An editor buffer carries its own (possibly unsaved) text.
                Locator::Buffer { text, .. } => Some(text.clone()),
                _ => None,
            };
            let Some(source) = source else {
                continue;
            };

            let parse_result = crate::syntax::rowan::parse_unit(&source);
            let unit = parse_result.tree();
            let parsed = ParsedAst::Unit(unit);
            let Some(prelude_ref) = read_prelude_from_ast(&parsed) else {
                continue;
            };

            let prelude_input = prelude_ref_to_input(&prelude_ref);

            // Verify the resource exists (gives a clear error for :nonexistent).
            if let Locator::Resource(name) = prelude_input.locator() {
                if self.resources.get(name).is_none() {
                    return Err(EucalyptError::UnknownResource(name.clone()));
                }
            }

            // A filesystem path must exist: `read_fs_input` would otherwise
            // fall back to the bundled library for a bare canonical name
            // (`prelude.eu`), silently ignoring a missing file.
            if let Locator::Fs(path) = prelude_input.locator() {
                let found = self.lib_path.iter().any(|d| d.join(path).is_file()) || path.is_file();
                if !found {
                    return Err(EucalyptError::FileCouldNotBeRead(
                        path.to_string_lossy().to_string(),
                        Some(
                            "prelude: path not found (searched the library path and the \
                             working directory; it is not resolved relative to the file \
                             that names it)"
                                .to_string(),
                        ),
                    ));
                }
            }

            self.prelude_override = Some(prelude_input.clone());
            // Load the alternative prelude now so it is ready for translate/merge.
            self.load(&prelude_input)?;
            return Ok(());
        }
        Ok(())
    }

    /// WASM stub: prelude overrides require filesystem access which is
    /// unavailable on WASM.  Always returns `Ok(())`.
    #[cfg(target_arch = "wasm32")]
    pub fn detect_and_load_prelude_override(
        &mut self,
        _inputs: &[Input],
    ) -> Result<(), EucalyptError> {
        Ok(())
    }

    /// Load and parse the source from a source specified by locator
    pub fn load_eucalypt(&mut self, locator: &Locator) -> Result<usize, EucalyptError> {
        // Load the text
        let id = self.load_source(locator, true)?;

        // We may still have an AST for this content (or we may have
        // consumed it in translation - it is rare enough we don't
        // mind the rework).
        if self.asts.contains_key(&id) {
            // we're done
            return Ok(id);
        }

        let ast = if matches!(locator, Locator::Cli(_)) {
            let (soup, errors) = parser::parse_expression(&self.files, id);
            if !errors.is_empty() {
                self.pending_parse_errors
                    .push(EucalyptError::Parser(ParserError::ParseErrors(id, errors)));
            }
            ParsedAst::Soup(soup)
        } else {
            let (unit, errors) = parser::parse_unit(&self.files, id);
            if !errors.is_empty() {
                self.pending_parse_errors
                    .push(EucalyptError::Parser(ParserError::ParseErrors(id, errors)));
            }
            ParsedAst::Unit(unit)
        };
        self.asts.insert(id, ast);
        Ok(id)
    }

    /// Load pseudoblock as core (dispatches based on pseudo name)
    fn load_core(&mut self, input: &Input) -> Result<usize, EucalyptError> {
        let file_id = self.load_source(input.locator(), false)?;

        // Dispatch based on pseudo name
        let core = match input.locator() {
            Locator::Pseudo(name) if name == "args" => create_args_pseudoblock(&self.args),
            _ if self.deterministic_io => create_io_pseudoblock_deterministic(),
            _ => create_io_pseudoblock(self.seed),
        };

        self.imports.add_leaf(input.clone())?;
        self.cores.insert(input.clone(), core);
        Ok(file_id)
    }

    /// Load the text from the specified location into our file store.
    ///
    /// `library_fallback` says whether a missing filesystem file may be
    /// served from a shipped eucalypt library of the same canonical name
    /// (see [`Self::read_fs_input`]): only an import read *as eucalypt* may
    /// be, so `text@lens.eu` or `yaml@state` naming a missing file is an
    /// error, not the library's source as data (eu-7tlbg).
    fn load_source(
        &mut self,
        locator: &Locator,
        library_fallback: bool,
    ) -> Result<usize, EucalyptError> {
        if let Some(&file_id) = self.locators.get(locator) {
            // The cache is keyed by locator alone, so `lens.eu` read earlier
            // as eucalypt — and served from the shipped library because no
            // such file exists — is cached under the same key a later
            // `text@lens.eu` asks for. A filesystem file marked as a
            // resource can only have come from that fallback, which a
            // non-eucalypt read may not use (eu-7tlbg).
            if let Locator::Fs(path) = locator {
                if !library_fallback && !self.source_map.is_user_file(file_id) {
                    return Err(EucalyptError::FileCouldNotBeRead(
                        path.to_string_lossy().to_string(),
                        None,
                    ));
                }
            }
            return Ok(file_id);
        }

        // Read the text, and alongside it decide whether this file is a
        // shipped library rather than the user's own code. Every arm
        // answers both questions, so there is one place to look for
        // either and no way to add a locator that answers only one.
        let mut read_from = None;
        let (source, is_library) = match locator {
            Locator::Fs(path) => {
                // A filename import may resolve to the user's file *or*
                // fall back to a library baked into the binary — and
                // only `read_fs_input` knows which happened (eu-8a49h).
                let input = self.read_fs_input(path, library_fallback)?;
                let is_library = input.is_baked_in_resource();
                if let FsInput::UserFile { path, .. } = &input {
                    read_from = Some(path.clone());
                }
                (input.into_text(), is_library)
            }
            Locator::Resource(name) => (
                self.resources
                    .get(name)
                    .ok_or_else(|| EucalyptError::UnknownResource(name.clone()))?
                    .clone(),
                true,
            ),
            Locator::Cli(text) => (text.to_string(), false),
            Locator::Literal(text) => (text.to_string(), false),
            Locator::Buffer { text, .. } => (text.to_string(), false),
            Locator::StdIn => (self.read_stdin()?, false),
            Locator::Pseudo(_) => ("(no source)".to_string(), false),
            other => {
                return Err(EucalyptError::FileCouldNotBeRead(
                    format!("unsupported locator: {other}"),
                    None,
                ))
            }
        };

        // store text and map locator to fileid
        let id = self.files.add(locator.to_string(), source);
        self.locators.insert(locator.clone(), id);
        if let Some(path) = read_from {
            self.paths.insert(id, path);
        }
        // A shipped library is not the user's code: mark it so a
        // diagnostic prefers a user-code location as its primary error
        // site rather than excerpting library internals the reader did
        // not write and cannot change.
        if is_library {
            self.source_map.mark_resource_file(id);
        } else if let Locator::Fs(path) = locator {
            // On WASM there is no such path.
            let path = self.resolve_fs_path(path).ok();
            if let Some(real) = path.and_then(|p| Path::new(&p).canonicalize().ok()) {
                self.real_paths.insert(id, real);
            }
        }
        Ok(id)
    }

    /// Desugar the interrelated tree of ASTs identified by `input`
    /// into a core expression.
    pub fn translate(&mut self, input: &Input) -> Result<&TranslationUnit, EucalyptError> {
        // If we already have a translation, we're done.
        if self.translation_units.contains_key(input) {
            return Ok(self
                .translation_units
                .get(input)
                .expect("translation unit existence just confirmed"));
        }

        // Check if this is a core input (already desugared)
        if let Some(core_expr) = self.cores.get(input) {
            // Apply name if specified (same as desugarer does)
            let expr = if let Some(name) = input.name() {
                core_expr.apply_name(Smid::default(), name)
            } else {
                core_expr.clone()
            };

            // Create a translation unit directly from the core expression
            let unit = TranslationUnit {
                expr,
                targets: std::collections::HashSet::new(),
                own_targets: std::collections::HashSet::new(),
                docs: Vec::new(),
                deprecations: std::collections::HashMap::new(),
                blame: std::collections::HashMap::new(),
                duplicate_keys: Vec::new(),
                warnings: Vec::new(),
            };
            self.translation_units.insert(input.clone(), unit);
            return Ok(&self.translation_units[input]);
        }

        // Retrieve the ASTs contributing to the unit
        let inputs = self.imports.unit_inputs(input)?;
        let mut desugarables: HashMap<Input, Content> = HashMap::new();

        for input in inputs {
            if let Some(file_id) = self.locators.get(input.locator()) {
                // Data first: one file may be read as data and as eucalypt.
                if let Some(core_expr) = self.cores.get(input) {
                    desugarables.insert(input.clone(), Content::new(*file_id, core_expr));
                } else if let Some(ast) = self.asts.get(file_id) {
                    desugarables.insert(input.clone(), Content::new(*file_id, ast));
                }
            }
        }

        // Desugar all the content starting from the input specified.
        // Seed the desugarer with the persisted monad namespace registry
        // so that `-e` expressions see `monad: true` from the prelude.
        let mut desugarer = Desugarer::new(&desugarables, &mut self.source_map)
            .with_resolved_imports(&self.resolved_imports);
        self.unit_interface
            .seed_desugarer_monad_registries(&mut desugarer);
        let unit = desugarer.translate_unit(input)?;
        // Persist any newly registered monad namespaces and types for later units.
        self.unit_interface
            .drain_desugarer_monad_registries(&mut desugarer);
        // The built-in prelude must not use a name it does not define, as
        // `cargo xtask prelude-compile` requires: pruning would otherwise
        // hide one from this source path (eu-oaz72.125).
        if *input.locator() == Locator::Resource("prelude".to_string()) {
            verify_prelude_closed(&unit.expr)?;
        }
        self.translation_units.insert(input.clone(), unit);
        Ok(&self.translation_units[input])
    }

    /// Pre-populate `translation_units` for a set of `(Input, TranslationUnit)`
    /// pairs, skipping the normal load + translate for those inputs.
    ///
    /// Used by [`crate::driver::check::run_type_checker_from_blob_core`]
    /// (eu-rb5n): the prelude blob carries each prelude-side unit's
    /// post-translate core (baked once at `cargo xtask prelude-compile`
    /// time), decoded once per process. Injecting those units directly here
    /// lets `merge_units` combine them with a freshly translated user unit
    /// without loading or translating prelude source. A subsequent call to
    /// `translate()` for an injected input is a no-op (see the existing-key
    /// short-circuit at the top of `translate()`).
    ///
    /// Entries for inputs that already have a translation (e.g. re-entrant
    /// calls) are left untouched — first write wins.
    pub fn inject_prelude_units(&mut self, units: Vec<(Input, TranslationUnit)>) {
        for (input, unit) in units {
            self.translation_units.entry(input).or_insert(unit);
        }
    }

    /// Set the body of the core expression to the specified target
    /// and return the target's format if specified
    pub fn retarget(&mut self, target: &str) -> Result<(), EucalyptError> {
        self.core = self.core.retarget(target)?;
        Ok(())
    }

    /// Cook the translated core to organise soup into proper
    /// application tree and to handle expression anaphora.
    ///
    /// When the pre-compiled prelude blob is active (set via `set_prelude_blob`),
    /// the cook `Distributor` is seeded with the blob's operator metadata so that
    /// infix uses of prelude functions in user code resolve correctly even though
    /// the prelude source is not present in the merged expression.
    pub fn cook(&mut self) -> Result<(), EucalyptError> {
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(ref blob) = self.prelude_blob {
            let cooked = cook::cook_with_prelude(
                self.core.expr.clone(),
                &blob.operators,
                &mut self.source_map,
            )?;
            self.core.expr = cooked;
            return Ok(());
        }
        let cooked = cook::cook(self.core.expr.clone(), &mut self.source_map)?;
        self.core.expr = cooked;
        Ok(())
    }

    /// Take the typing metadata off library operators, once the type checker
    /// has read it.
    pub fn drop_library_operator_types(&mut self) {
        self.core.expr =
            cook::fixity::drop_library_operator_types(&self.core.expr, &self.source_map);
    }

    /// Split `LetRec` scopes into minimal `Let`/`LetRec` via SCC
    /// decomposition.
    ///
    /// Builds a dependency graph for each non-block `OtherLet` scope,
    /// computes strongly connected components (Tarjan's algorithm),
    /// topologically sorts them, and re-emits the scope as a chain of
    /// nested `Let` scopes — one per SCC.  `DefaultBlockLet` scopes
    /// are not split.
    pub fn split_letrecs(&mut self) {
        self.core.expr = crate::core::dependency::split_letrecs(&self.core.expr);
    }

    /// Re-flatten nested Let/LetRec scopes after demand analysis.
    ///
    /// Merges chains of directly nested `Let`/`LetRec` scopes back
    /// into a single scope while preserving per-binding demand
    /// annotations.  This reverses the nesting introduced by SCC
    /// splitting so the STG compiler sees flat scopes (single
    /// `EnvFrame` at runtime) but with accurate demand information.
    pub fn reflatten_lets(&mut self) {
        self.core.expr = crate::core::reflatten::reflatten(&self.core.expr);
    }

    /// Run the namespace lambda hoisting pass.
    ///
    /// Hoists inlinable members of namespace `DefaultBlockLet` bindings (such
    /// as `str`, `cal`, `vec`) to top-level `OtherLet` bindings named
    /// `__<namespace>_<member>` and rewrites `Lookup(Var(ns), member)` to
    /// `Var(__<namespace>_<member>)`.  This lets the inline pass work directly
    /// on individual functions without distributing the namespace block.
    ///
    /// When the prelude blob is active the namespace blocks are not present in
    /// the user-code expression.  In that case `hoist_with_blob_globals` is
    /// used instead: it seeds the rewrite map from the blob's `name_to_slot`
    /// so that `Lookup(Var("str"), "upper")` is still rewritten to
    /// `Var(Free("__str_upper"))`, which the compiler resolves to `Ref::G`.
    ///
    /// The pass is a no-op when no hoistable members are found.
    pub fn hoist_namespaces(&mut self) -> Result<(), EucalyptError> {
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(ref blob) = self.prelude_blob {
            self.core.expr = hoist::hoist_with_blob_globals(&self.core.expr, &blob.name_to_slot)?;
            return Ok(());
        }
        self.core.expr = hoist::hoist(&self.core.expr)?;
        Ok(())
    }

    /// Store the pre-compiled prelude blob for use during cooking and evaluation.
    ///
    /// Must be called before `cook()` (for operator seeding) and before
    /// `take_prelude_blob()` (for runtime loading).  Calling this is equivalent
    /// to calling both `set_prelude_operators` and passing the blob to the
    /// `Executor`, but in a single load.
    ///
    /// Reserves the blob's `foreign_smid_ceiling` in this loader's
    /// `SourceMap` first (eu-cq9ne): the blob's `inlinable_bindings` are
    /// spliced into user code, and every `Smid` in them — like every other
    /// `Smid` the blob carries — indexes the blob build's own maps, so left
    /// unreserved it would resolve to whichever user declaration occupies
    /// the same index here. That is only possible before this map mints
    /// anything, so a loader that already has is refused rather than
    /// silently left open to aliasing.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn set_prelude_blob(
        &mut self,
        blob: crate::eval::stg::blob::PreludeBlob,
    ) -> Result<(), EucalyptError> {
        if !self
            .source_map
            .try_reserve_foreign_range(Smid::from(blob.foreign_smid_ceiling))
        {
            return Err(EucalyptError::PreludeBlobLoadedLate);
        }
        // Seed monad specs from the blob so that :for/:random blocks are
        // recognised during desugaring even when the prelude source is skipped.
        self.seed_monad_registries(&blob.monad_specs, &blob.monad_type_hints);
        self.prelude_blob = Some(blob);
        Ok(())
    }

    /// Seed `unit_interface`'s monad registries directly, without taking
    /// ownership of a `PreludeBlob` or activating blob-mode cook/hoist.
    ///
    /// `set_prelude_blob` (above) calls this as part of full blob
    /// activation. It also stands alone for
    /// [`crate::driver::check::run_type_checker_from_blob_core`] (eu-rqwh):
    /// that function's `SourceLoader` injects the blob's baked prelude-side
    /// units directly via `inject_prelude_units`, which skips `translate()`
    /// for them — the very step that normally populates these registries
    /// (see the "Build order" table on [`UnitInterface`]). Without this
    /// seeding, `:for`/`:io` monadic-binding metadata in the user's own file
    /// is never recognised during its `translate()` call, so the type
    /// checker's monadic-bind pre-pass never sees the hint it looks for and
    /// the mismatch warning silently fails to fire — reproducing exactly on
    /// the blob path, never on the source-compiled-prelude path (where
    /// `run_type_checker`'s `SourceLoader` translates the real prelude and
    /// populates the registries the ordinary way).
    pub fn seed_monad_registries(
        &mut self,
        monad_specs: &HashMap<String, crate::core::desugar::desugarer::MonadSpec>,
        monad_type_hints: &HashMap<String, String>,
    ) {
        self.unit_interface
            .monad_specs
            .extend(monad_specs.iter().map(|(k, v)| (k.clone(), v.clone())));
        self.unit_interface
            .monad_type_hints
            .extend(monad_type_hints.iter().map(|(k, v)| (k.clone(), v.clone())));
    }

    /// Check whether a prelude blob is stored (i.e. the blob path is active).
    #[cfg(not(target_arch = "wasm32"))]
    pub fn has_prelude_blob(&self) -> bool {
        self.prelude_blob.is_some()
    }

    /// Peek at the stored prelude blob without taking it.
    ///
    /// Used by `bin/eu.rs` to decode `desugared_unit_cores` for the eval-path
    /// merged type check (eu-rb5n) — this runs before `take_prelude_blob()`
    /// hands the blob to the `Executor`, so the blob must still be present.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn prelude_blob(&self) -> Option<&crate::eval::stg::blob::PreludeBlob> {
        self.prelude_blob.as_ref()
    }

    /// Take the stored prelude blob out of the loader, leaving `None` behind.
    ///
    /// Called by `eval::run()` to pass the blob to the `Executor` without
    /// cloning it — the loader is consumed by `Executor::from(loader)` anyway.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn take_prelude_blob(&mut self) -> Option<crate::eval::stg::blob::PreludeBlob> {
        self.prelude_blob.take()
    }

    /// Inject inlinable prelude bindings from the blob as Let bindings wrapping
    /// the current core expression.
    ///
    /// When the prelude blob is active, prelude source is not loaded, so prelude
    /// function names appear as `Var::Free` in user code after cooking.  By
    /// injecting the blob's combinator lambdas as a Let scope immediately before
    /// the inline pass, the existing `distribute` and `beta_reduce` steps can
    /// distribute them to call sites and fold `+(x, 1)` → `__ADD(x, 1)`.
    ///
    /// The injected Let uses `OtherLet` so the prune pass treats its bindings
    /// as regular let-bindings; after inlining, any that are no longer referenced
    /// are removed by the subsequent eliminate pass.
    ///
    /// No-op when no blob is present or when `inlinable_bindings` is empty.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn inject_prelude_inlinable_bindings(&mut self) {
        let Some(ref blob) = self.prelude_blob else {
            return;
        };
        if blob.inlinable_bindings.is_empty() {
            return;
        }
        let bindings: Vec<CoreBinding<RcExpr>> = blob
            .inlinable_bindings
            .iter()
            .map(|(name, expr)| CoreBinding::new(name.clone(), expr.clone()))
            .collect();
        self.core.expr = RcExpr::from(Expr::Let(
            Smid::default(),
            Scope {
                pattern: bindings,
                body: self.core.expr.clone(),
            },
            LetType::OtherLet,
        ));
    }

    /// Run inliner
    pub fn inline(&mut self) -> Result<(), EucalyptError> {
        self.core.expr = tag::tag_combinators(&self.core.expr)?;
        self.core.expr = reduce::inline_pass(&self.core.expr)?;
        Ok(())
    }

    /// Run the destructure fusion pass.
    ///
    /// This folds static patterns that arise after the inline pass
    /// distributes destructuring lambdas to their call sites:
    /// - `Lookup(Block{...}, "key")` → the corresponding value
    /// - `HEAD(List[v0, ...])` → `v0`
    /// - `TAIL(List[v0, v1, ...])` → `List[v1, ...]`
    ///
    /// Running this pass after `inline` completes the fusion of block and
    /// list destructuring parameter patterns, eliminating intermediate
    /// allocations.
    pub fn fuse_destructure(&mut self) -> Result<(), EucalyptError> {
        self.core.expr = fuse::fuse(&self.core.expr)?;
        Ok(())
    }

    /// Prune definitions of any unused bindings prior to run.
    ///
    /// The single `prune` pass handles both binding-level DCE and
    /// block-level DCE (filtering unreferenced members from
    /// `DefaultBlockLet` bindings that are only accessed via static
    /// Lookup patterns).
    ///
    /// The definitions in [`Self::checked_files`] are all kept.
    pub fn eliminate(&mut self) -> Result<(), EucalyptError> {
        let checked = |smid| {
            self.source_map
                .source_info_for_smid(smid)
                .and_then(|info| info.file)
                .is_some_and(|file| self.checked_files.contains(&file))
        };
        self.core.expr = prune::prune_keeping(&self.core.expr, &checked);
        self.core.expr = compress::compress(&self.core.expr)?;
        Ok(())
    }

    /// Final verification of core expression prior to run
    pub fn verify(&mut self) -> Result<Vec<CoreError>, EucalyptError> {
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(ref blob) = self.prelude_blob {
            let is_global = |n: &str| blob.name_to_slot.contains_key(n);
            return content::verify_with_globals(self.core.expr.clone(), &is_global)
                .map_err(EucalyptError::from);
        }
        content::verify(self.core.expr.clone()).map_err(EucalyptError::from)
    }

    /// The core syntax translation units currently in play
    pub fn units(&self) -> Vec<&TranslationUnit> {
        self.translation_units.values().collect()
    }

    /// Merge all units into a single core expression
    pub fn merge_units(&mut self, inputs: &[Input]) -> Result<(), EucalyptError> {
        let units = inputs
            .iter()
            .map(|i| self.translation_units.get(i).expect("merging unknown unit"));
        self.core = TranslationUnit::merge(units.cloned())?;
        Ok(())
    }

    /// Keep every declaration of the `named` inputs, and of the files of the
    /// user's that they import, for the type checker to visit.
    ///
    /// A git import is left out: its text is fixed by a commit, so a warning
    /// in a part of it that nothing uses is not one the reader can act on.
    pub fn check_in_full(&mut self, named: &[Input]) -> Result<(), EucalyptError> {
        for input in named {
            for unit in self.imports.unit_inputs(input)? {
                let Some(id) = self.locators.get(unit.locator()) else {
                    continue;
                };
                if unit.format() == "eu"
                    && !matches!(unit.locator(), Locator::Git { .. } | Locator::Pseudo(_))
                    && self.source_map.is_user_file(*id)
                    && !self
                        .checked_files
                        .iter()
                        .any(|other| self.same_file(*other, *id))
                {
                    self.checked_files.push(*id);
                }
            }
        }
        Ok(())
    }

    /// The files [`Self::check_in_full`] chose.
    pub fn checked_files(&self) -> &[usize] {
        &self.checked_files
    }

    /// The canonical path of a file of the user's own.
    pub fn real_path(&self, file: usize) -> Option<&Path> {
        self.real_paths.get(&file).map(PathBuf::as_path)
    }

    /// Whether two loaded files are one, perhaps reached by different paths
    /// (`lib/a.eu` on the command line, `a.eu` in an import beside it).
    fn same_file(&self, a: usize, b: usize) -> bool {
        a == b
            || self
                .real_path(a)
                .is_some_and(|path| self.real_path(b) == Some(path))
    }

    /// Collect all explicit inputs into a named collection then merge
    pub fn collect_and_merge_units(
        &mut self,
        collection_name: &str,
        name_inputs: bool,
        prologue_inputs: &[Input],
        explicit_inputs: &[Input],
        epilogue_inputs: &[Input],
    ) -> Result<(), EucalyptError> {
        let prologue_units = prologue_inputs
            .iter()
            .map(|i| self.translation_units.get(i).expect("merging unknown unit"));
        let explicit_units = explicit_inputs
            .iter()
            .map(|i| self.translation_units.get(i).expect("merging unknown unit"));
        let epilogue_units = epilogue_inputs
            .iter()
            .map(|i| self.translation_units.get(i).expect("merging unknown unit"));

        let mut collection_unit = if name_inputs {
            let names: Vec<String> = explicit_inputs
                .iter()
                .map(|i| i.name().clone().unwrap_or(format!("{}", i.locator())))
                .collect();
            TranslationUnit::blockify(&names, explicit_units)?
        } else {
            TranslationUnit::listify(explicit_units)?
        };

        collection_unit.expr = collection_unit
            .expr
            .apply_name(Smid::default(), collection_name);

        self.core = TranslationUnit::merge(
            prologue_units
                .chain(iter::once(&collection_unit))
                .chain(epilogue_units)
                .cloned(),
        )?;

        Ok(())
    }

    /// Retrieve the merged, complete, core expression
    pub fn core(&self) -> &TranslationUnit {
        &self.core
    }

    /// Reconcile the merged unit's declared blame classifications
    /// (`TranslationUnit::blame`, a `BlameSpec` per declaration name — the
    /// desugar-phase side channel) into the trace classifier's `FrameKind`
    /// vocabulary (eu-1tkk.7.12).
    ///
    /// Mirrors the reconciliation `cargo xtask prelude-compile` performs
    /// when building `PreludeBlob::blame` (`src/driver/prelude_blob.rs`) — this is
    /// the same conversion, but for the source-compiled-prelude path
    /// (`cargo test`'s default, and any dev build without a generated
    /// blob). Callable any time after loading, since it only borrows
    /// `self`; call it before [`SourceLoader::complete`] consumes the
    /// loader.
    pub fn blame_table(
        &self,
    ) -> std::collections::HashMap<String, crate::common::diagnostic_json::FrameKind> {
        use crate::common::diagnostic_json::FrameKind;
        use crate::core::metadata::BlameSpec;
        self.core
            .blame
            .iter()
            .map(|(name, spec)| {
                let kind = match spec {
                    BlameSpec::Transparent => FrameKind::Transparent,
                    BlameSpec::Boundary => FrameKind::Boundary,
                };
                (name.clone(), kind)
            })
            .collect()
    }

    /// Replace the core expression (e.g. after post-check alias resolution).
    pub fn set_core_expr(&mut self, expr: RcExpr) {
        self.core.expr = expr;
    }

    /// Store what the type strings of the unpruned expression stand for.
    pub fn set_resolved_typedata(&mut self, resolved: ResolvedTypeData) {
        self.resolved_typedata = resolved;
    }

    /// What the type strings of the unpruned expression stand for.
    pub fn resolved_typedata(&self) -> &ResolvedTypeData {
        &self.resolved_typedata
    }

    /// Return a reference to the cross-unit interface.
    pub fn unit_interface(&self) -> &UnitInterface {
        &self.unit_interface
    }

    /// Extract operator metadata from the current merged core expression into
    /// `unit_interface.operators`.
    ///
    /// Must be called BEFORE `cook()` — cook's `distribute_fixities` strips the
    /// `Meta` wrappers that carry `type:` annotations from operator definitions.
    pub fn extract_operators(&mut self) {
        let expr = self.core.expr.clone();
        self.unit_interface.extract_operators_from_expr(&expr);
    }

    /// Extract declaration visibility from the current merged core expression into
    /// `unit_interface.visibility`.
    ///
    /// Must be called BEFORE `cook()` while `Meta` wrappers are still present.
    /// Typically called alongside `extract_operators`.
    pub fn extract_visibility(&mut self) {
        let expr = self.core.expr.clone();
        self.unit_interface.extract_visibility_from_expr(&expr);
    }

    /// Record the names of the type aliases that the merged core expression
    /// declares, for [`Self::declared_type_names`].
    ///
    /// Must be called BEFORE `eliminate()`, which removes a declaration that
    /// only annotations refer to.
    pub fn extract_type_names(&mut self) {
        self.declared_type_names =
            crate::core::typecheck::names::declared_type_names(&self.core.expr);
    }

    /// The type aliases found by [`Self::extract_type_names`].
    pub fn declared_type_names(&self) -> &HashSet<String> {
        &self.declared_type_names
    }

    /// Extract demand (cardinality/strictness) annotations for exported bindings
    /// into `unit_interface.demands`.
    ///
    /// Must be called AFTER the prune pass (`eliminate()`) — the prune pass
    /// populates `CoreBinding::demand` with `Cardinality::AtMostOnce` for
    /// single-use bindings.  Calling this before prune would always yield
    /// `Demand::default()` (all `Unknown`) because the cardinality information
    /// has not yet been written.
    pub fn extract_demands(&mut self) {
        let expr = self.core.expr.clone();
        self.unit_interface.extract_demands_from_expr(&expr);
    }

    /// Return the source text for a file by its locator.
    pub fn source_text(&self, locator: &Locator) -> Option<&str> {
        self.locators
            .get(locator)
            .and_then(|id| self.files.get(*id).ok())
            .map(|f| f.source().as_str())
    }

    /// Where the file `locator` was read from: `None` if it is not one of
    /// the user's files.
    pub fn source_path(&self, locator: &Locator) -> Option<&Path> {
        self.paths
            .get(self.locators.get(locator)?)
            .map(PathBuf::as_path)
    }

    /// Return all loaded locators (including imports).
    pub fn loaded_locators(&self) -> Vec<&Locator> {
        self.locators.keys().collect()
    }

    /// Declare source manipulation complete and take ownership of
    /// reporting resources, along with the runtime environment data
    /// needed to override stale blob globals at execution time.
    pub fn complete(
        self,
    ) -> (
        SimpleFiles<String, String>,
        SourceMap,
        RcExpr,
        Vec<String>,
        Option<i64>,
    ) {
        (
            self.files,
            self.source_map,
            self.core.expr,
            self.args,
            self.seed,
        )
    }

    /// Read text from the filesystem, using lib-path to resolve the
    /// filenames.
    ///
    /// If the file cannot be found on the filesystem, `library_fallback` is
    /// set (the file is being read as eucalypt) and the path is exactly
    /// a shipped library's canonical file name (`lens.eu`; see
    /// [`Resources::library_for_import_path`]), falls back to that baked-in
    /// library. Any other missing path is an error, even one sharing a
    /// library's stem (eu-7tlbg). Filesystem resolution always takes
    /// priority, allowing users to override baked-in libraries with their
    /// own files.
    ///
    /// The result says **which** of the two it was, because that decides
    /// whether the file may be blamed as user code in a diagnostic (eu-8a49h):
    /// `mark_resource_file` otherwise fires only for `Locator::Resource`, which
    /// needs an explicit `resource:` prefix, while `{ import: "lens.eu" }`
    /// yields `Locator::Fs` and reaches the library through this fallback with
    /// the locator unchanged.
    fn read_fs_input(
        &mut self,
        path: &Path,
        library_fallback: bool,
    ) -> Result<FsInput, EucalyptError> {
        // The first file found is the one meant: if it cannot be read, that
        // is an error, not a reason to look for another.
        if let Some(found) = self.find_file(path) {
            let text = match self.open_text(&found) {
                Some(text) => text.to_string(),
                None => input::read_file(&found)
                    .map_err(|e| could_not_be_read(&path.to_string_lossy(), e))?,
            };
            return Ok(FsInput::UserFile { text, path: found });
        }

        // Fall back to a library baked into the binary, but only when the
        // path is exactly that library's canonical file name (`lens.eu`,
        // `test.eu`): that spelling is how a program asks for the shipped
        // library. Any other path that merely shares its stem (`lib/test.eu`,
        // `test.yaml`) names the user's own file, and a missing one must be
        // an error, not a silent substitution of the library (eu-7tlbg).
        if library_fallback {
            if let Some(name) = Resources::library_for_import_path(path) {
                if let Some(resource_text) = self.resources.get(name) {
                    return Ok(FsInput::BakedInResource(resource_text.clone()));
                }
            }
        }

        Err(EucalyptError::FileCouldNotBeRead(
            path.to_string_lossy().to_string(),
            path.is_dir().then(|| "it is a directory".to_string()),
        ))
    }

    /// The text given for the file at `path`, if it is open.
    fn open_text(&self, path: &Path) -> Option<&str> {
        if self.open_files.is_empty() {
            return None;
        }
        self.open_files.get(&canonical_path(path)).map(|t| &**t)
    }

    /// Whether there is a file at `path`, which may be open and not saved yet.
    fn is_file_at(&self, path: &Path) -> bool {
        (path.exists() && !path.is_dir()) || self.open_text(path).is_some()
    }

    /// Read source from stdin
    fn read_stdin(&mut self) -> Result<String, EucalyptError> {
        if let Some(text) = &self.stdin {
            return Ok(text.clone());
        }
        input::read_stdin().map_err(|e| match e.kind() {
            input::TOO_LONG => could_not_be_read("standard input", e),
            _ => e.into(),
        })
    }

    /// Access to source map for creating diagnostics
    pub fn source_map(&self) -> &SourceMap {
        &self.source_map
    }

    /// Reserve this loader's `Smid` index range up to and including
    /// `highest`, so nothing it goes on to load can be minted into a
    /// foreign `Smid` space that has already been injected (eu-r4647).
    ///
    /// Must be called before any `load`/`translate`, i.e. while the
    /// source map is still empty — see
    /// [`SourceMap::reserve_foreign_range`] for why, and
    /// [`crate::driver::check::run_type_checker_from_blob_core`] for the
    /// one caller.
    pub fn reserve_foreign_smid_range(&mut self, highest: Smid) {
        self.source_map.reserve_foreign_range(highest);
    }

    /// The file id a locator's text was loaded under, if it has been loaded.
    ///
    /// Used by `cargo xtask prelude-compile` to tell prelude-source spans
    /// apart from spans in the other units it loads alongside the prelude
    /// (`build-meta.yaml`, the `io`/`args` pseudoblocks) when baking
    /// `PreludeBlob::binding_spans` (eu-7x0r).
    pub fn file_id_for(&self, locator: &Locator) -> Option<usize> {
        self.locators.get(locator).copied()
    }

    /// Drain and return any parse errors accumulated during `load_eucalypt`.
    ///
    /// Parse errors no longer abort loading — the partial tree is always
    /// stored.  Call this after loading all inputs to collect the errors and
    /// decide how to surface them (e.g. diagnose to stderr, or abort the
    /// pipeline with a structured error).
    pub fn drain_parse_errors(&mut self) -> Vec<EucalyptError> {
        std::mem::take(&mut self.pending_parse_errors)
    }

    /// Access the file store for error location resolution.
    pub fn files(&self) -> &SimpleFiles<String, String> {
        &self.files
    }

    /// Print a diagnostic to stderr, in the form
    /// [`Self::with_json_diagnostics`] chose
    pub fn diagnose_to_stderr(&self, diag: &Diagnostic<usize>) {
        if self.json_diagnostics {
            let json = JsonDiagnostic::from_diagnostic(diag, &self.files, &self.source_map);
            eprintln!("{}", json.to_line());
            return;
        }
        emit_to_stderr(&self.files, diag);
    }

    pub fn diagnose_to_string(&self, diag: &Diagnostic<usize>) -> String {
        let mut s: Vec<u8> = Vec::new();
        {
            let mut writer = NoColor::new(&mut s);
            let config = codespan_reporting::term::Config::default();
            emit(&mut writer, &config, &self.files, diag)
                .expect("failed to write diagnostic to buffer");
        }
        String::from_utf8_lossy(&s).into_owned()
    }
}

/// Read the `prelude:` value from the top-level unit metadata block.
///
/// Returns the raw string value (symbol name or file path) if found.
/// Only inspects `ParsedAst::Unit` — CLI Soup expressions cannot specify
/// a prelude override.
#[cfg(not(target_arch = "wasm32"))]
fn read_prelude_from_ast(ast: &ParsedAst) -> Option<String> {
    use crate::syntax::rowan::ast::{AstToken, DeclarationKind, Element, HasSoup};

    let unit = match ast {
        ParsedAst::Unit(u) => u,
        ParsedAst::Soup(_) => return None,
    };

    let meta = unit.meta()?;
    let soup = meta.soup()?;

    for element in soup.elements() {
        if let Element::Block(block) = element {
            for decl in block.declarations() {
                let head = decl.head()?;
                if let DeclarationKind::Property(prop) = head.classify_declaration() {
                    if prop.text() == "prelude" {
                        if let Some(body) = decl.body() {
                            if let Some(body_soup) = body.soup() {
                                for body_elem in body_soup.elements() {
                                    if let Element::Lit(lit) = body_elem {
                                        if let Some(val) = lit.value() {
                                            // Accept both string literals and symbol literals
                                            if let Some(s) = val.string_value() {
                                                return Some(s.to_string());
                                            }
                                            if let Some(s) = val.symbol_name() {
                                                return Some(s.to_string());
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    None
}

/// Convert a prelude reference string into an `Input`.
///
/// - If the string is a valid filesystem path (contains `/` or ends with `.eu`), use `Locator::Fs`.
/// - Otherwise treat it as a resource name, using `Locator::Resource`.
#[cfg(not(target_arch = "wasm32"))]
fn prelude_ref_to_input(prelude_ref: &str) -> Input {
    use std::path::PathBuf;

    // Use filesystem path if it looks like a path (contains a directory separator
    // or file extension).  Plain names like "v2" are treated as resource names.
    let is_path =
        prelude_ref.contains('/') || prelude_ref.contains('\\') || prelude_ref.ends_with(".eu");
    if is_path {
        Input::new(Locator::Fs(PathBuf::from(prelude_ref)), None, "eu")
    } else {
        Input::new(Locator::Resource(prelude_ref.to_string()), None, "eu")
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use std::fs;
    use std::path::Path;

    fn eu_paths() -> Vec<PathBuf> {
        let mut paths = vec![];

        if let Ok(entries) = fs::read_dir("./tests/harness") {
            for f in entries.flatten() {
                let path = f.path();
                if path.extension().and_then(|s| s.to_str()) == Some("eu") {
                    let name = path
                        .file_stem()
                        .and_then(|s| s.to_str())
                        .expect(".eu file should have a valid UTF-8 stem");

                    if name == "x013_arith_overflow" {
                        continue;
                    }
                    paths.push(f.path())
                }
            }
        } else {
            panic!("Failed to read test directory");
        }

        paths
    }

    /// Taking a prelude blob reserves the blob build's `Smid` range, so an
    /// index baked into the blob resolves to no location here rather than
    /// to whatever this loader's own source occupies at that index
    /// (eu-cq9ne).
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn set_prelude_blob_reserves_the_blob_smid_range() {
        let mut blob = crate::eval::stg::blob::tests::minimal_blob();
        blob.foreign_smid_ceiling = 500;
        let mut loader = SourceLoader::new(vec![]);
        loader.set_prelude_blob(blob).unwrap();
        let first = loader.source_map.add(0, codespan::Span::new(0u32, 1u32));
        assert!(u32::from(first) > 500);
        assert!(loader
            .source_map()
            .source_info_for_smid(Smid::from(500))
            .is_none());
    }

    /// A blob handed to a loader that has already recorded locations is
    /// refused with an error, not a panic, and is not activated (eu-cq9ne).
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn set_prelude_blob_after_minting_is_refused() {
        let mut blob = crate::eval::stg::blob::tests::minimal_blob();
        blob.foreign_smid_ceiling = 500;
        let mut loader = SourceLoader::new(vec![]);
        loader.source_map.add_synthetic("early");
        assert!(matches!(
            loader.set_prelude_blob(blob),
            Err(EucalyptError::PreludeBlobLoadedLate)
        ));
        assert!(!loader.has_prelude_blob());
    }

    #[test]
    fn test_parse_harness_tests() {
        let mut loader = SourceLoader::new(vec![
            std::env::current_dir().unwrap(),
            Path::new("./tests").to_path_buf(),
        ]);

        for f in eu_paths() {
            if let Err(e) = loader.load_eucalypt(&Locator::Fs(f.clone())) {
                let diag = loader.diagnose_to_string(&e.to_diagnostic(loader.source_map()));
                panic!("Failed to parse {:?}.\n{}", f, diag);
            }
        }
    }

    #[test]
    fn test_desugar_tests() {
        let mut loader = SourceLoader::new(vec![Path::new("./tests/harness").to_path_buf()]);

        for f in eu_paths() {
            let loc = Locator::Fs(f.clone());

            if let Err(e) = loader.load(&Input::from(loc.clone())) {
                let diag = loader.diagnose_to_string(&e.to_diagnostic(loader.source_map()));
                panic!("Failed to parse {:?}.\n{}", f, diag);
            }

            if let Err(e) = loader.translate(&Input::from(loc.clone())) {
                let diag = loader.diagnose_to_string(&e.to_diagnostic(loader.source_map()));
                panic!("Failed to desugar {:?}.\n{}", f, diag);
            };
        }
    }

    #[test]
    fn test_load_prelude() {
        let mut loader = SourceLoader::default();
        let prelude = Locator::Resource("prelude".to_string());
        let _id = loader.load(&Input::from(prelude.clone())).unwrap();
        let _ast = loader.ast(&prelude);
    }

    /// Translate the built-in prelude resource, with `extra` appended to
    /// its source, as the source-prelude path does.
    fn translate_prelude_with(extra: &str) -> Result<(), EucalyptError> {
        let mut loader = SourceLoader::default();
        let source = loader.resources.get("prelude").unwrap().clone();
        loader
            .resources
            .insert("prelude", format!("{source}\n{extra}"));
        let prelude = Input::from(Locator::Resource("prelude".to_string()));
        loader.load(&prelude)?;
        loader.translate(&prelude).map(|_| ())
    }

    /// A plain string does not process `\"`, so a prelude doc string
    /// written with it ends at the `\` and leaves stray names behind.
    /// `cargo xtask prelude-compile` rejects that (see the matching test
    /// in `src/driver/prelude_blob.rs`); the source path must too, rather than
    /// letting pruning hide it (eu-oaz72.125).
    #[test]
    fn source_prelude_rejects_doc_string_with_escaped_quote() {
        translate_prelude_with("` { doc: \"ok\" }\ndoc-probe: __NULL\n")
            .expect("a well-formed doc string is accepted");
        match translate_prelude_with("` { doc: \"say \\\"hi\\\" now\" }\ndoc-probe: __NULL\n") {
            Err(EucalyptError::Core(CoreError::UnresolvedVariable(_, name))) => {
                assert_eq!(name, "hi")
            }
            other => panic!("expected an unresolved variable error, got {other:?}"),
        }
    }

    /// When `import: "test.eu"` is used and no `test.eu` file exists on disk,
    /// the loader should fall back to the baked-in `test` resource.
    #[test]
    fn test_resource_fallback_for_fs_import() {
        // Use an empty lib_path so no filesystem files will be found.
        let mut loader = SourceLoader::new(vec![]);
        // `test.eu` is not present on disk relative to this path, but `test`
        // is a baked-in resource; loading via a Fs locator should succeed.
        let locator = Locator::Fs(PathBuf::from("test.eu"));
        let id = loader
            .load_eucalypt(&locator)
            .expect("should fall back to baked-in `test` resource");
        // The AST should have been stored under the original Fs locator.
        assert!(loader.ast(&locator).is_some(), "AST not stored for locator");
        // Verify a file entry was created in the file store (id is always a valid usize).
        let _ = id;
    }

    /// A filename that has no corresponding baked-in resource should still
    /// produce a FileCouldNotBeRead error.
    #[test]
    fn test_no_fallback_for_unknown_file() {
        let mut loader = SourceLoader::new(vec![]);
        let locator = Locator::Fs(PathBuf::from("nonexistent_file_xyz.eu"));
        let result = loader.load_eucalypt(&locator);
        assert!(
            result.is_err(),
            "should error when file and resource are both missing"
        );
    }

    /// eu-8a49h: `read_fs_input` reports *where the text came from*, because
    /// that is what decides whether the file counts as user code for blame.
    ///
    /// A library served from the baked-in fallback is not the user's code and
    /// must be marked as a resource, so a frame inside it cannot become a
    /// diagnostic's primary label.
    #[test]
    fn test_read_fs_input_flags_the_baked_in_resource_fallback() {
        let mut loader = SourceLoader::new(vec![]);
        let input = loader
            .read_fs_input(Path::new("reflect.eu"), true)
            .expect("reflect.eu resolves via the baked-in resource fallback");
        assert!(
            matches!(input, FsInput::BakedInResource(_)),
            "a library reached through the resource fallback must report itself as one"
        );
        assert!(
            input.into_text().contains("to-data"),
            "should have loaded the real reflect.eu text"
        );
    }

    /// eu-8a49h, the deliberate other half: a library the user has **shadowed
    /// on disk** is *not* flagged, and so is *not* marked as a resource.
    ///
    /// This is the subtle half of the fix and it is intentional: once a file
    /// is present on the lib path, the user is editing it, and blaming a
    /// location inside it is exactly what they want. Only the shipped copy is
    /// off-limits for blame.
    #[test]
    fn test_read_fs_input_does_not_flag_a_library_shadowed_on_disk() {
        // Process-unique scratch directory, matching
        // `tests/diagnostics_blame_plumbing_test.rs`: a fixed path is shared
        // between concurrent `cargo test` invocations on one machine (a debug
        // and a release run, say), which would have them racing on the same
        // file under the same test name.
        let dir = std::env::temp_dir().join(format!("eu-8a49h-shadow-{}", std::process::id()));
        fs::create_dir_all(&dir).expect("temp dir");
        let shadow = dir.join("reflect.eu");
        fs::write(&shadow, "shadowed-marker: 1\n").expect("write shadow library");

        let mut loader = SourceLoader::new(vec![dir.clone()]);
        let result = loader.read_fs_input(Path::new("reflect.eu"), true);

        // Clean up before asserting, so a failure does not leave the scratch
        // copy behind for the next run to trip over.
        let _ = fs::remove_dir_all(&dir);

        let input = result.expect("the on-disk copy resolves");
        assert!(
            matches!(input, FsInput::UserFile { .. }),
            "a library found on the lib path is the user's file, not a resource"
        );
        assert!(
            input.into_text().contains("shadowed-marker"),
            "the on-disk copy must take priority over the baked-in resource"
        );
    }

    /// eu-7tlbg: a missing file that only *shares a shipped library's stem*
    /// is an error, never a silent load of the library. Only the bare
    /// canonical name (`test.eu`) asks for the library itself.
    #[test]
    fn test_read_fs_input_does_not_substitute_a_library_for_a_missing_file() {
        // Every non-canonical path sits under a directory unique to this
        // process, so no stray file in the working directory can satisfy it.
        let absent = format!("eu-7tlbg-absent-{}", std::process::id());
        let mut loader = SourceLoader::new(vec![]);
        for path in [
            "test.eu",
            "lens.eu",
            "sub/state.eu",
            "lens",
            "test.yaml",
            "package.eu",
        ] {
            let path = Path::new(&absent).join(path);
            assert!(
                matches!(
                    loader.read_fs_input(&path, true),
                    Err(EucalyptError::FileCouldNotBeRead(..))
                ),
                "a missing '{}' must not resolve to a baked-in resource",
                path.display()
            );
        }
        // Top-level paths that share a library's stem but are not its
        // canonical name; none of them exists in the repository.
        for path in ["lens.txt", "state.yaml", "package.eu", "build-meta.eu"] {
            assert!(
                matches!(
                    loader.read_fs_input(Path::new(path), true),
                    Err(EucalyptError::FileCouldNotBeRead(..))
                ),
                "a missing '{path}' must not resolve to a baked-in resource"
            );
        }
        for path in ["test.eu", "lens.eu", "prelude.eu", "prelude", "lens"] {
            assert!(
                matches!(
                    loader.read_fs_input(Path::new(path), true),
                    Ok(FsInput::BakedInResource(_))
                ),
                "the canonical name '{path}' must still reach the shipped library"
            );
            // Read as data rather than eucalypt (`text@lens.eu`), a missing
            // file is an error even under the canonical name.
            assert!(
                matches!(
                    loader.read_fs_input(Path::new(path), false),
                    Err(EucalyptError::FileCouldNotBeRead(..))
                ),
                "'{path}' read as data must not resolve to a baked-in resource"
            );
        }
    }

    /// eu-7tlbg: the file cache is keyed by locator alone, so a library
    /// served for `lens.eu` read as eucalypt must not be handed to a later
    /// non-eucalypt read (`text@lens.eu`) of the same missing file.
    #[test]
    fn test_load_source_cache_does_not_serve_a_library_to_a_data_read() {
        let mut loader = SourceLoader::new(vec![]);
        let locator = Locator::Fs(PathBuf::from("lens.eu"));
        loader
            .load_source(&locator, true)
            .expect("lens.eu read as eucalypt reaches the shipped library");
        assert!(
            matches!(
                loader.load_source(&locator, false),
                Err(EucalyptError::FileCouldNotBeRead(..))
            ),
            "a data read must not reuse the cached library text"
        );
        assert!(
            loader.load_source(&locator, true).is_ok(),
            "a second eucalypt read still reuses the cache"
        );
    }
}
