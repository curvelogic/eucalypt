//! Type annotation check command (`eu check`).
//!
//! Two phases:
//!
//! 1. **Annotation syntax check** — parse each source file's rowan AST,
//!    find all `type:` metadata annotations, and validate them against the
//!    type grammar.  This is fast and requires no pipeline processing.
//!
//! 2. **Bidirectional type check** — load files through the pipeline, then
//!    run the type checker.  The prelude is checked once per process and the
//!    result cached; user files are seeded with the cached prelude types,
//!    avoiding redundant prelude re-checking on every file.
//!
//! Type issues are always warnings unless `--strict` is passed. Genuine
//! parse errors and content-verifier errors (e.g. always-divergent
//! bindings) are exceptions to that rule: both are unconditional hard
//! errors — `eu check` exits non-zero for them with or without `--strict`
//! (eu-3621) — because they are more fundamental than a type-annotation
//! mismatch and the plain `eu` eval path already treats them as fatal.

use std::collections::{HashMap, HashSet};
use std::path::Path;
use std::sync::Mutex;
use std::time::Instant;

use crate::common::input;
use crate::core::error::CoreError;
use crate::core::expr::{Expr, RcExpr};
use crate::core::typecheck::{
    check::{
        parse_operator_overloads, type_check, type_check_for_prelude, type_check_full,
        type_check_with_operator_overloads, type_check_with_seed, PreludeSummary, TypeCheckResult,
    },
    names::unknown_type_names,
    parse,
};
use crate::core::unit::TranslationUnit;
use crate::core::verify::deprecation::check_deprecated_references;
use crate::driver::error::EucalyptError;
use crate::driver::options::EucalyptOptions;
use crate::driver::source::SourceLoader;
use crate::driver::unit_interface::UnitInterface;
use crate::syntax::input::{Input, Locator};
use crate::syntax::rowan::ast::{self, Block, Declaration, Element, HasSoup};
use crate::syntax::rowan::parse_unit;
use rowan::ast::AstNode;

// ── Prelude interface cache (§B7) ────────────────────────────────────────────

/// In-memory cache for compiled `UnitInterface`s, keyed by prelude identifier.
///
/// The key is the prelude resource name (e.g. `"prelude"`) or file path.
/// Multiple entries allow different preludes to coexist without cache corruption
/// when files in the same invocation select different preludes.
static PRELUDE_CACHE: Mutex<Option<HashMap<String, UnitInterface>>> = Mutex::new(None);

/// Return a cached (or freshly built) `UnitInterface` for the given prelude key.
///
/// Runs the prelude through load → translate → cook (no eliminate) once per key,
/// then calls `type_check_for_prelude` to capture the root scope.
/// Subsequent calls with the same key return the cached value immediately.
fn get_or_build_prelude_interface_for(prelude_key: &str) -> Option<UnitInterface> {
    {
        let guard = PRELUDE_CACHE.lock().ok()?;
        if let Some(ref map) = *guard {
            if let Some(ui) = map.get(prelude_key) {
                return Some(ui.clone());
            }
        }
    }

    let ui = build_prelude_interface_for(prelude_key).ok()?;
    let mut guard = PRELUDE_CACHE.lock().ok()?;
    let map = guard.get_or_insert_with(HashMap::new);
    map.entry(prelude_key.to_string())
        .or_insert(ui)
        .clone()
        .into()
}

/// Build the `UnitInterface` for a given prelude key.
///
/// `prelude_key` is a resource name (e.g. `"prelude"`) or a filesystem path.
/// Loads the prelude, translates, merges, extracts operators (once, before
/// cook), and cooks it (no eliminate step — every prelude binding must be
/// retained for caching), then runs `type_check_for_prelude` to capture
/// binding type schemes, aliases, and branch shapes.
fn build_prelude_interface_for(prelude_key: &str) -> Result<UnitInterface, EucalyptError> {
    use std::path::PathBuf;
    let locator = if prelude_key.contains('/') || prelude_key.ends_with(".eu") {
        Locator::Fs(PathBuf::from(prelude_key))
    } else {
        Locator::Resource(prelude_key.to_string())
    };
    let prelude = Input::new(locator, None, "eu");
    let inputs = vec![prelude];

    let mut loader = SourceLoader::new(vec![]);

    for input in &inputs {
        loader.load(input)?;
    }
    for input in &inputs {
        loader.translate(input)?;
    }
    loader.merge_units(&inputs)?;
    summarise_merged_prelude(loader)
}

/// Cook the merged prelude in `loader` and capture its `UnitInterface`,
/// with a type summary of binding type schemes, aliases, branch shapes and
/// operator overloads.
///
/// Shared by [`build_prelude_interface_for`] (prelude source) and
/// [`build_blob_prelude_summary`] (the blob's baked prelude core), so both
/// summarise the prelude the same way.
fn summarise_merged_prelude(mut loader: SourceLoader) -> Result<UnitInterface, EucalyptError> {
    // Extract operator metadata and visibility BEFORE cook strips the
    // library operators' Meta wrappers.
    loader.extract_operators();
    loader.extract_visibility();

    loader.cook()?;
    // Deliberately NO eliminate — every prelude binding must be retained for
    // caching so that type information is not lost.

    let core_expr = loader.core().expr.clone();
    let (_, mut summary) = type_check_for_prelude(&core_expr);

    // Populate operator_overloads in the type summary from the pre-cook
    // operator info stored in unit_interface.
    //
    // Any operator-annotation parse-error warnings are discarded here, same
    // as the primary `type_check_for_prelude` warnings above — the prelude
    // is expected to stay warning-free (verified by `cargo xtask
    // prelude-compile` and the full test suite), so there is nothing for a
    // per-invocation cache build to usefully report.
    let operator_type_strings = loader.unit_interface().operator_type_strings();
    let (operator_overloads, _operator_annotation_warnings) =
        parse_operator_overloads(&operator_type_strings);
    summary.operator_overloads = operator_overloads;

    let mut ui = loader.unit_interface().clone();
    ui.type_summary = summary;
    Ok(ui)
}

/// The blob prelude type summary cache: the summary for the blob whose
/// `source_hash` is the key, built at most once per process.
static BLOB_PRELUDE_SUMMARY: Mutex<Option<([u8; 32], PreludeSummary)>> = Mutex::new(None);

/// Return the type summary of the prelude `blob` was compiled from, built
/// from the blob's baked desugared prelude core and cached per process.
///
/// On the blob path the prelude is not part of the program's core, so a
/// check of that core alone sees every prelude function and operator as
/// free (`any`). `prepare()` seeds the pre-prune alias check with this
/// summary so that inferred `type-def` / `result-def` aliases get the same
/// field types as in source mode, where the prelude is merged in
/// (eu-porum). Returns `None` when the blob carries no baked cores or they
/// fail to build; the caller then falls back to the unseeded check.
pub(crate) fn blob_prelude_summary(
    blob: &crate::eval::stg::blob::PreludeBlob,
) -> Option<PreludeSummary> {
    // The cached value is only ever replaced whole, so a poisoned lock
    // still guards a consistent value.
    let lock = || {
        BLOB_PRELUDE_SUMMARY
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    };
    if let Some((hash, summary)) = lock().as_ref() {
        if *hash == blob.source_hash {
            return Some(summary.clone());
        }
    }

    // A blob without baked cores (a format from before they existed) has
    // nothing to summarise; the eval-path check falls back for it too.
    let units = blob.decode_desugared_unit_cores()?;
    let summary = match build_blob_prelude_summary(&units, blob.foreign_smid_ceiling) {
        Ok(summary) => summary?,
        Err(e) => {
            // The blob's own prelude failed to cook: the blob build checks
            // the same core, so this is a defect, not a user error.
            debug_assert!(false, "blob prelude summary failed to build: {e}");
            return None;
        }
    };
    *lock() = Some((blob.source_hash, summary.clone()));
    Some(summary)
}

/// Build the type summary of the prelude whose baked desugared cores are
/// `units` (`None` if they hold no prelude core): inject its core in place of loading and translating prelude
/// source, as [`run_type_checker_from_blob_core`] does, then summarise it
/// as [`build_prelude_interface_for`] does.
fn build_blob_prelude_summary(
    units: &[(String, RcExpr)],
    foreign_smid_ceiling: u32,
) -> Result<Option<PreludeSummary>, EucalyptError> {
    let mut loader = SourceLoader::new(vec![]);
    reserve_blob_smid_range(&mut loader, units, foreign_smid_ceiling);

    let prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
    if !inject_blob_unit(&mut loader, &prelude, units, &Default::default()) {
        return Ok(None);
    }
    loader.merge_units(&[prelude])?;

    Ok(Some(summarise_merged_prelude(loader)?.type_summary))
}

/// Reserve the index range the blob's baked cores' foreign `Smid`s occupy,
/// before `loader` mints a `Smid` of its own (eu-r4647).
///
/// Done over *all* the supplied units, not just the ones a caller goes on
/// to inject, so the reservation cannot depend on which inputs happen to
/// match — under-reserving is what reintroduces the aliasing. The blob's
/// recorded `foreign_smid_ceiling` (eu-cq9ne) covers every map the blob
/// build minted into; `max_smid` over the units is kept alongside it so a
/// caller that supplies cores without a ceiling (a test, or a ceiling of
/// 0) is still covered.
fn reserve_blob_smid_range(
    loader: &mut SourceLoader,
    units: &[(String, RcExpr)],
    foreign_smid_ceiling: u32,
) {
    let highest_foreign = units
        .iter()
        .map(|(_, expr)| expr.max_smid())
        .max()
        .unwrap_or_default()
        .max(crate::common::sourcemap::Smid::from(foreign_smid_ceiling));
    loader.reserve_foreign_smid_range(highest_foreign);
}

/// Inject the blob's baked core for the prelude-side `input`, if `units`
/// has one, in place of loading and translating it. Returns whether it
/// was injected.
///
/// The blob carries one merged deprecation table for all four prelude-side
/// units, so it hangs on the prelude unit itself rather than on each;
/// `TranslationUnit` merge unions these.
fn inject_blob_unit(
    loader: &mut SourceLoader,
    input: &Input,
    units: &[(String, RcExpr)],
    deprecations: &HashMap<String, crate::core::metadata::DeprecationSpec>,
) -> bool {
    let Some(tag) = tag_for_prelude_side_input(input) else {
        return false;
    };
    let Some((_, expr)) = units.iter().find(|(t, _)| t == tag) else {
        return false;
    };
    let unit_deprecations = if tag == "prelude" {
        deprecations.clone()
    } else {
        Default::default()
    };
    let unit = TranslationUnit {
        expr: expr.clone(),
        targets: Default::default(),
        own_targets: Default::default(),
        docs: Vec::new(),
        deprecations: unit_deprecations,
        blame: Default::default(),
        warnings: Vec::new(),
    };
    loader.inject_prelude_units(vec![(input.clone(), unit)]);
    true
}

// ── Phase 1: Annotation syntax check ────────────────────────────────────────

/// A single type annotation found in a source file.
struct Annotation {
    /// Byte offset of the annotation string within the source file.
    source_offset: usize,
    /// The annotation string value.
    value: String,
    /// Name of the declaration the annotation was attached to (for error messages).
    decl_name: String,
    /// Whether the same metadata block registers a `result-def` alias, so
    /// that the annotation may end in `→ _` (eu-7c6er).
    defines_result: bool,
}

impl Annotation {
    /// Parse the annotation (without any leading `!`), allowing `→ _` only
    /// alongside `result-def`.
    fn check_syntax(&self) -> Result<(), parse::ParseError> {
        let type_str = self.value.strip_prefix('!').unwrap_or(&self.value).trim();
        if self.defines_result {
            parse::parse_scheme_inferring(type_str).map(|_| ())
        } else {
            parse::parse_scheme(type_str).map(|_| ())
        }
    }
}

/// Run the `eu check` command.
pub fn check(opt: &EucalyptOptions) -> Result<i32, String> {
    let files: Vec<_> = opt.explicit_inputs().iter().collect();

    if files.is_empty() {
        eprintln!("eu check: no files specified");
        return Ok(1);
    }

    let t_check = Instant::now();
    let mut report = CheckReport::default();
    let result = run_type_checker(opt, None, CheckScope::NamedFiles);
    // Standard input has been read by now, and cannot be read again.
    let reads_stdin = opt
        .inputs()
        .iter()
        .any(|input| *input.locator() == Locator::StdIn);
    let stopped = matches!(&result, Ok(result) if result.stopped);
    if stopped && files.len() > 1 && !reads_stdin {
        // One of the files stopped the check of them all: check each by itself,
        // so that what is wrong with the others is reported too.
        for (i, file) in files.iter().enumerate() {
            let opt = opt.clone().with_explicit_inputs(vec![(*file).clone()]);
            let mut result = run_type_checker(&opt, None, CheckScope::OneOfNamedFiles);
            // A file sees the names of those before it, so without them a type
            // warning can be wrong, and is left until the mistake is mended.
            if let (1.., Ok(result)) = (i, &mut result) {
                result.warnings.clear();
            }
            report.add(result, std::slice::from_ref(file));
        }
    }
    // If nothing is wrong with any file alone, it is in the files together.
    if !report.has_errors {
        report.add(result, &files);
    }
    // Report timings when --statistics is active
    if opt.statistics() {
        eprintln!(
            "eu check: type check: {:.3}s",
            t_check.elapsed().as_secs_f64(),
        );
    }

    Ok(i32::from(
        report.has_errors || (report.has_warnings && opt.check_strict()),
    ))
}

/// What [`check`] has reported so far.
#[derive(Default)]
struct CheckReport {
    /// A failure here is a type warning only, unless `--strict`.
    has_warnings: bool,
    /// These fail the check whatever the options.
    has_errors: bool,
    /// The diagnostics shown, as text: a file that several others import can
    /// give the same one for each.
    shown: HashSet<Vec<u8>>,
}

impl CheckReport {
    /// Report the result of checking `files`.
    fn add(&mut self, result: Result<PipelineCheckResult, EucalyptError>, files: &[&Input]) {
        let result = match result {
            Ok(result) => result,
            Err(e) => {
                // A file that could not be checked must never pass silently,
                // strict or not (e.g. an unreadable `prelude:` override).
                eprintln!("eu check: error: could not check: {e}");
                self.has_errors = true;
                self.add_annotation_errors(files);
                return;
            }
        };

        // Emit type warnings, then content verifier errors (e.g. trivial
        // self-assignment).
        let warnings = result
            .warnings
            .iter()
            .map(|w| w.to_diagnostic(&result.source_map));
        let errors = result
            .core_errors
            .iter()
            .map(|e| e.to_diagnostic(&result.source_map));
        for diag in warnings.chain(errors) {
            self.show(&diag, &result.files);
        }

        self.has_warnings |= !result.warnings.is_empty();
        // An always-divergent binding or a parse error is more fundamental
        // than a type warning, and evaluation stops on either (eu-3621).
        self.has_errors |= !result.core_errors.is_empty() || result.parse_error_count > 0;

        // So is an annotation that is not a type. The checker reports one
        // too, with an excerpt: report here only those it did not reach.
        if result.stopped {
            self.add_annotation_errors(files);
        }
        for file in &result.checked_files {
            let Ok(f) = result.files.get(*file) else {
                continue;
            };
            for e in check_annotation_syntax(f.name(), f.source()) {
                self.has_errors = true;
                if !e.is_reported_in(&result, f.source()) {
                    eprintln!("{e}");
                }
            }
        }
    }

    /// Check the annotations of those of `files` that can be read, when the
    /// check of the files stopped before it came to them.
    fn add_annotation_errors(&mut self, files: &[&Input]) {
        for input in files.iter().filter(|input| input.format() == "eu") {
            let name = input.locator().to_string();
            if let Ok(source) = input::read_file(Path::new(&name)) {
                for e in check_annotation_syntax(&name, &source) {
                    self.has_errors = true;
                    eprintln!("{e}");
                }
            }
        }
    }

    /// Write a diagnostic to stderr, unless it has been written already.
    fn show(
        &mut self,
        diag: &codespan_reporting::diagnostic::Diagnostic<usize>,
        files: &codespan_reporting::files::SimpleFiles<String, String>,
    ) {
        use codespan_reporting::term;

        let config = term::Config::default();
        let mut text = term::termcolor::NoColor::new(vec![]);
        // Ignore render errors — best effort
        let _ = term::emit(&mut text, &config, files, diag);
        if self.shown.insert(text.into_inner()) {
            let writer =
                term::termcolor::StandardStream::stderr(term::termcolor::ColorChoice::Auto);
            let _ = term::emit(&mut writer.lock(), &config, files, diag);
        }
    }
}

/// Run the type checker on a single eucalypt source file, loading the prelude
/// automatically.
///
/// Returns all `TypeWarning`s found.  Returns an empty `Vec` if the pipeline
/// fails (parse error, import error, etc.) — the caller is responsible for
/// deciding how to surface those errors separately.
///
/// This function is used by the LSP server to run the checker on document
/// open/change events.
pub fn type_check_path(path: &Path) -> Vec<crate::core::typecheck::error::TypeWarning> {
    type_check_path_full(path).warnings
}

/// Annotation syntax errors (Phase 1 only) — exposed for LSP use.
pub fn annotation_syntax_errors(source: &str) -> Vec<(usize, String, String)> {
    let parse_result = parse_unit(source);
    let unit = parse_result.tree();
    let annotations = collect_annotations_from_unit(&unit, source);
    let mut errors = vec![];
    for ann in annotations {
        if let Err(e) = ann.check_syntax() {
            errors.push((ann.source_offset, ann.decl_name.clone(), e.to_string()));
        }
    }
    errors
}

/// Result of running the type checker via the pipeline: warnings, inferred
/// types, and the source map for resolving warning locations.
pub struct PathCheckResult {
    /// Type warnings (mismatches, missing fields, etc.).
    pub warnings: Vec<crate::core::typecheck::error::TypeWarning>,
    /// Flattened type environment mapping binding names to their inferred types.
    pub types: std::collections::HashMap<String, crate::core::typecheck::types::Type>,
    /// Source map for resolving Smids to source locations.
    pub source_map: crate::common::sourcemap::SourceMap,
}

/// Run the type checker on a single eucalypt source file, returning both
/// warnings and the inferred type environment.
///
/// Uses the prelude-cached pipeline: the prelude is checked once per
/// process and cached; user files are checked seeded with the cached
/// prelude types.  User-file imports are still resolved normally — only
/// the prelude is cached.  Falls back to the merged pipeline if the
/// prelude cache cannot be built.
///
/// If the pipeline fails at any stage, returns a single warning
/// explaining which stage failed rather than silently producing no
/// results.
pub fn type_check_path_full(path: &Path) -> PathCheckResult {
    use crate::core::typecheck::error::TypeWarning;

    let pipeline_error = |stage: &str, err: &dyn std::fmt::Display| PathCheckResult {
        warnings: vec![TypeWarning::new(format!(
            "type checking unavailable: {stage} failed: {err}"
        ))],
        types: std::collections::HashMap::new(),
        source_map: crate::common::sourcemap::SourceMap::new(),
    };

    // Detect any prelude: override declared in the file so that the correct
    // prelude interface is used for seeding — AC5.
    let prelude_key = detect_prelude_key(path).unwrap_or_else(|| "prelude".to_string());

    // ── Attempt prelude-cached check (fast path) ──────────────────────────
    if let Some(ui) = get_or_build_prelude_interface_for(&prelude_key) {
        return type_check_path_with_seed(path, &ui, pipeline_error);
    }

    // ── Fallback: merged pipeline (prelude cache could not be built) ───────
    type_check_path_merged(path, pipeline_error)
}

/// Read a eucalypt source file and return the value of its `prelude:` metadata
/// key, if present.  Returns `None` if the file cannot be read, has no unit
/// metadata, or carries no `prelude:` key.
fn detect_prelude_key(path: &Path) -> Option<String> {
    use crate::syntax::rowan::ast::{AstToken, DeclarationKind, HasSoup};

    let source = input::read_file(path).ok()?;
    let parse_result = parse_unit(&source);
    let unit = parse_result.tree();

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

/// Check a single user file seeded with a cached prelude interface (§B7 fast path).
fn type_check_path_with_seed(
    path: &Path,
    ui: &UnitInterface,
    pipeline_error: impl Fn(&str, &dyn std::fmt::Display) -> PathCheckResult,
) -> PathCheckResult {
    let file = Input::new(Locator::Fs(path.to_path_buf()), None, "eu");
    let inputs = vec![file];

    let mut loader = SourceLoader::new(vec![]);

    if let Err(e) = loader.load(&inputs[0]) {
        return pipeline_error("load", &e);
    }
    if let Err(e) = loader.translate(&inputs[0]) {
        return pipeline_error("desugar", &e);
    }
    if let Err(e) = loader.merge_units(&inputs) {
        return pipeline_error("merge", &e);
    }
    if let Err(e) = loader.cook() {
        return pipeline_error("cook", &e);
    }
    loader.extract_type_names();
    if let Err(e) = loader.eliminate() {
        return pipeline_error("eliminate", &e);
    }

    let result = type_check_loaded_core(&loader, CoreCheckMode::Seeded(&ui.type_summary));
    let (_, source_map, _, _, _) = loader.complete();
    PathCheckResult {
        warnings: result.warnings,
        types: std::collections::HashMap::new(),
        source_map,
    }
}

/// Check a file using the original merged pipeline (fallback when the
/// prelude cache is unavailable).
pub(crate) fn type_check_path_merged(
    path: &Path,
    pipeline_error: impl Fn(&str, &dyn std::fmt::Display) -> PathCheckResult,
) -> PathCheckResult {
    let prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
    let file = Input::new(Locator::Fs(path.to_path_buf()), None, "eu");
    let inputs = vec![prelude, file];

    let mut loader = SourceLoader::new(vec![]);

    for input in &inputs {
        if let Err(e) = loader.load(input) {
            return pipeline_error("load", &e);
        }
    }
    for input in &inputs {
        if let Err(e) = loader.translate(input) {
            return pipeline_error("desugar", &e);
        }
    }
    if let Err(e) = loader.merge_units(&inputs) {
        return pipeline_error("merge", &e);
    }
    if let Err(e) = loader.cook() {
        return pipeline_error("cook", &e);
    }
    loader.extract_type_names();
    if let Err(e) = loader.eliminate() {
        return pipeline_error("eliminate", &e);
    }

    let result = type_check_loaded_core(&loader, CoreCheckMode::Full);
    let (_, source_map, _, _, _) = loader.complete();
    PathCheckResult {
        warnings: result.warnings,
        types: result.types,
        source_map,
    }
}

/// Which checker [`type_check_loaded_core`] runs over the loaded core.
pub(crate) enum CoreCheckMode<'a> {
    /// An unseeded checker that also returns inferred types, lambda
    /// parameter types and aliases (the LSP and the merged path fallback).
    Full,
    /// A checker seeded with a cached prelude summary (warnings only).
    Seeded(&'a PreludeSummary),
    /// An unseeded checker given the operator overloads parsed from the
    /// loader's pre-cook operator interface (warnings only). Requires
    /// `extract_operators` to have run before cook; annotation warnings
    /// from parsing the overloads are reported after the type warnings.
    Operators,
}

/// Run the deprecation reference check and then the type checker over the
/// loader's pruned core, returning one result whose warnings are the type
/// warnings followed by the deprecation warnings.
///
/// This is the single place that sequences the two checks for `eu check`,
/// evaluation's warning pass and the LSP. Deprecation references are read
/// from the pruned core (after `eliminate`), so unreferenced deprecated
/// bindings do not warn. Fields other than `warnings` are empty except in
/// [`CoreCheckMode::Full`].
pub(crate) fn type_check_loaded_core(
    loader: &SourceLoader,
    mode: CoreCheckMode,
) -> TypeCheckResult {
    let deprecation_warnings =
        check_deprecated_references(&loader.core().expr, &loader.core().deprecations);
    let core_expr = &loader.core().expr;
    let warnings_only = |warnings| TypeCheckResult {
        warnings,
        types: HashMap::new(),
        lambda_params: HashMap::new(),
        aliases: HashMap::new(),
    };
    let mut declared = loader.declared_type_names().clone();
    if let CoreCheckMode::Seeded(summary) = &mode {
        declared.extend(summary.aliases.keys().cloned());
    }
    let mut result = match mode {
        CoreCheckMode::Full => type_check_full(core_expr),
        CoreCheckMode::Seeded(summary) => warnings_only(type_check_with_seed(core_expr, summary)),
        CoreCheckMode::Operators => {
            let operator_type_strings = loader.unit_interface().operator_type_strings();
            // The checker reads the annotation of an operator in a user's file
            // itself, unless pruning has removed the operator. Take only the
            // others' warnings from here.
            let mut annotated = HashSet::new();
            collect_annotated_bindings(core_expr, &mut annotated);
            let (read, unread): (HashMap<_, _>, HashMap<_, _>) = operator_type_strings
                .into_iter()
                .partition(|(name, _)| annotated.contains(name.as_str()));
            let (mut operator_overloads, _) = parse_operator_overloads(&read);
            let (unread_overloads, operator_annotation_warnings) =
                parse_operator_overloads(&unread);
            operator_overloads.extend(unread_overloads);
            let mut warnings = if operator_overloads.is_empty() {
                type_check(core_expr).0
            } else {
                type_check_with_operator_overloads(core_expr, operator_overloads)
            };
            warnings.extend(operator_annotation_warnings);
            warnings_only(warnings)
        }
    };
    add_negative_literal_hints(&mut result.warnings, loader);
    result
        .warnings
        .extend(unknown_type_names(core_expr, &declared));
    result.warnings.extend(deprecation_warnings);
    result.warnings.extend(desugar_warnings(loader));
    result
}

/// Collect the names of the top-level bindings in `expr` whose metadata has a
/// `type:` entry.
fn collect_annotated_bindings<'a>(expr: &'a RcExpr, out: &mut HashSet<&'a str>) {
    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            for b in &scope.pattern {
                if let Expr::Meta(_, _, meta) = &*b.expr.inner {
                    if matches!(&*meta.inner, Expr::Block(_, m) if m.get("type").is_some()) {
                        out.insert(b.name.as_str());
                    }
                }
            }
            collect_annotated_bindings(&scope.body, out);
        }
        Expr::Meta(_, inner, _) => collect_annotated_bindings(inner, out),
        _ => {}
    }
}

/// The warnings found while the inputs were desugared, each source position
/// and message once: a library that several inputs import is desugared once
/// for each of them, with new Smids each time.
fn desugar_warnings(loader: &SourceLoader) -> Vec<crate::core::typecheck::error::TypeWarning> {
    let mut seen = HashSet::new();
    loader
        .core()
        .warnings
        .iter()
        .filter(|warning| {
            let position = loader
                .source_map()
                .source_info_for_smid(warning.smid)
                .map(|info| (info.file, info.span.map(|s| s.start().to_usize())));
            seen.insert((position, warning.message.clone()))
        })
        .cloned()
        .collect()
}

/// Add the section hint to each warning about a parenthesised negative
/// number literal, `(-1)`, passed where a function is expected (eu-cro39).
///
/// The checker sees only the literal; whether it was parenthesised is in the
/// source text, which the loader holds.
fn add_negative_literal_hints(
    warnings: &mut [crate::core::typecheck::error::TypeWarning],
    loader: &SourceLoader,
) {
    use codespan_reporting::files::Files;

    for warning in warnings {
        let Some(literal) = warning
            .uncallable
            .as_ref()
            .filter(|operand| operand.hint.is_none())
            .and_then(|operand| operand.literal.clone())
        else {
            continue;
        };
        let Some((file, span)) = loader
            .source_map()
            .source_info_for_smid(warning.smid)
            .and_then(|info| info.file.zip(info.span))
        else {
            continue;
        };
        let Ok(source) = loader.files().source(file) else {
            continue;
        };
        let span = (span.start().to_usize(), span.end().to_usize());
        // Only a literal written in place earns the hint: `(n)` with
        // `n: -1` is a name, whatever it is bound to.
        if source.get(span.0..span.1) != Some(literal.as_str()) {
            continue;
        }
        if let Some(hint) =
            crate::driver::warning_link::negative_literal_hint(&literal, source, span)
        {
            warning.notes.push(format!("hint: {hint}"));
            if let Some(operand) = warning.uncallable.as_mut() {
                operand.hint = Some(hint);
            }
        }
    }
}

/// Result of running the type checker through the full pipeline.
pub struct PipelineCheckResult {
    /// The files checked in full ([`CheckScope::NamedFiles`]), in `files`.
    pub checked_files: Vec<usize>,
    /// How many parse errors the files read had, each already reported.
    pub parse_error_count: usize,
    pub warnings: Vec<crate::core::typecheck::error::TypeWarning>,
    /// Static errors detected by the content verifier (e.g. trivial self-assignment).
    pub core_errors: Vec<CoreError>,
    /// Whether an error stopped the check before the types were checked. It is
    /// in `core_errors`, and nothing else is known of the files.
    pub stopped: bool,
    pub files: codespan_reporting::files::SimpleFiles<String, String>,
    pub source_map: crate::common::sourcemap::SourceMap,
}

/// Verdict of [`eval_path_type_check`].
pub enum EvalPathCheck {
    /// Evaluation proceeds. Carries the checker's argument-level findings,
    /// resolved to source coordinates while the checker's own `SourceMap`
    /// was alive (eu-1tkk.7.40), for the evaluator to promote into the
    /// labels of a runtime error blamed on the same call. Empty when the
    /// checker did not run or found nothing.
    Proceed(crate::driver::warning_link::TypeWarningLinks),
    /// `--strict` is set and the checker warned: evaluation must not run,
    /// and the invocation exits 1.
    StrictFailure,
}

/// The type check every evaluating invocation runs before evaluation, with
/// its warnings rendered to `sink`, as JSON Lines under
/// `--error-format json`.
///
/// This is the one place that decides *which* checker the eval path uses,
/// shared by `src/bin/eu.rs` and the in-process test runner
/// ([`crate::driver::tester`]) so that the two cannot diverge (eu-8ke8a: the
/// harness used to run in-process without any type check, so a regression
/// confined to this dispatch was invisible to every ordinary harness test).
///
/// On the blob path, the blob's baked desugared, per-unit prelude-side cores
/// (`desugared_unit_cores`) let [`run_type_checker_from_blob_core`] reproduce
/// the merged check without loading or translating prelude source (the
/// dominant cost [`run_type_checker`] would otherwise pay); the cores are
/// decoded lazily here, so the decode cost is only paid when the check
/// actually runs (under `--suppress-type-warnings`, only for `--strict`). A blob without
/// baked cores (stale format, or generated before this field existed) falls
/// back explicitly to [`run_type_checker`] — always correct, just paying the
/// prelude-source compile for this invocation. Non-blob configs (source
/// prelude, alternative prelude) always use [`run_type_checker`]. See
/// eu-rb5n.
///
/// A pipeline failure inside the checker is reported to `sink` as a
/// one-line note and evaluation proceeds, or fails under `--strict`, since
/// nothing was checked; otherwise the evaluator reports the real error, if
/// there is one, itself.
pub fn eval_path_type_check(
    opt: &EucalyptOptions,
    loader: &SourceLoader,
    sink: &mut dyn codespan_reporting::term::termcolor::WriteColor,
) -> EvalPathCheck {
    use crate::common::diagnostic_json::JsonDiagnostic;
    use crate::driver::warning_link::TypeWarningLinks;

    let json = *opt.error_format() == crate::driver::options::ErrorFormat::Json;

    // Suppressing hides the warnings, not the verdict: under `--strict` the
    // check still runs, and a warning still fails the run (eu-xind0.6).
    let hide = opt.suppress_type_warnings();
    if hide && !opt.check_strict() {
        return EvalPathCheck::Proceed(TypeWarningLinks::default());
    }

    // eu-rqwh: carry the blob's own monad registries alongside the decoded
    // prelude_units, so `run_type_checker_from_blob_core` can seed them into
    // its fresh `SourceLoader` — that loader injects the prelude-side units
    // directly (skipping `translate()`, the step that would otherwise
    // populate these registries), so without this the user's own
    // `:for`/`:io` monadic-binding metadata is never recognised on this
    // (blob) path.
    //
    // eu-1tkk.2: the blob's deprecation table rides along for the same
    // reason — `deprecated` metadata is desugar-phase only, so skipping
    // translate() also skips the step that would have collected it, and a
    // `deprecated` declaration in `lib/prelude.eu` would be inert on this
    // (shipped default) path while working under `eu check`.
    let blob_check_seed = loader
        .prelude_blob()
        // A `prelude:` unit-metadata override replaces the prelude the blob
        // baked, so the blob's cores would check the user's file against the
        // wrong prelude (eu-oaz72.177): take the source path, which honours
        // the override as `eu check` does.
        .filter(|_| loader.prelude_override().is_none())
        .and_then(|b| {
            b.decode_desugared_unit_cores().map(|units| {
                (
                    units,
                    &b.monad_specs,
                    &b.monad_type_hints,
                    &b.deprecations,
                    b.foreign_smid_ceiling,
                )
            })
        });

    let note = |sink: &mut dyn codespan_reporting::term::termcolor::WriteColor, text: &str| {
        let _ = if json {
            let diag = codespan_reporting::diagnostic::Diagnostic::warning().with_message(text);
            let files = codespan_reporting::files::SimpleFiles::new();
            let json = JsonDiagnostic::from_diagnostic(&diag, &files, loader.source_map());
            writeln!(sink, "{}", json.to_line())
        } else {
            writeln!(sink, "eu: {text}")
        };
    };

    let check_result = match &blob_check_seed {
        Some((prelude_units, monad_specs, monad_type_hints, deprecations, ceiling)) => {
            run_type_checker_from_blob_core(
                opt,
                Some(loader),
                prelude_units,
                monad_specs,
                monad_type_hints,
                deprecations,
                *ceiling,
            )
        }
        None => run_type_checker(opt, Some(loader), CheckScope::Reached),
    };

    match check_result {
        Ok(result) => {
            let config = codespan_reporting::term::Config::default();
            for w in result.warnings.iter().filter(|_| !hide) {
                let diag = w.to_diagnostic(&result.source_map);
                let _ = if json {
                    let json =
                        JsonDiagnostic::from_diagnostic(&diag, &result.files, &result.source_map);
                    writeln!(sink, "{}", json.to_line())
                } else {
                    codespan_reporting::term::emit(sink, &config, &result.files, &diag)
                        .map_err(std::io::Error::other)
                };
            }
            if opt.check_strict() && !result.warnings.is_empty() {
                if hide {
                    note(
                        sink,
                        &format!(
                            "--strict: not run, because of {} type warning(s) hidden by \
                             --suppress-type-warnings",
                            result.warnings.len()
                        ),
                    );
                }
                return EvalPathCheck::StrictFailure;
            }
            EvalPathCheck::Proceed(TypeWarningLinks::build(
                &result.warnings,
                &result.source_map,
                &result.files,
            ))
        }
        Err(e) => {
            note(sink, &format!("type-check pipeline warning: {e}"));
            if opt.check_strict() {
                return EvalPathCheck::StrictFailure;
            }
            EvalPathCheck::Proceed(TypeWarningLinks::default())
        }
    }
}

/// Which declarations [`run_type_checker`] checks.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum CheckScope {
    /// Those the last input's output reaches, as evaluation does.
    Reached,
    /// Every one in each file named, and in the user's own files they import
    /// (`eu check`).
    NamedFiles,
    /// All in one of the files named, which were loaded together before this:
    /// their parse errors have been shown.
    OneOfNamedFiles,
}

/// Run the bidirectional type checker by loading files through the pipeline.
///
/// Returns warnings, the SimpleFiles (for rendering), and the SourceMap (for
/// resolving Smids to source locations).  Returns an `Err` if the pipeline
/// fails (e.g. an input that cannot be read), having reported any parse errors
/// in the inputs it did read.
///
/// `evaluating` is the loader of the program being run, when this check is part
/// of a run: it has read standard input already.
pub fn run_type_checker(
    opt: &EucalyptOptions,
    evaluating: Option<&SourceLoader>,
    scope: CheckScope,
) -> Result<PipelineCheckResult, EucalyptError> {
    let mut loader = SourceLoader::new(opt.lib_path().to_vec());
    if let Some(evaluating) = evaluating {
        loader.share_stdin(evaluating);
    }

    // Detect a `prelude:` override in the explicit inputs before loading,
    // as `prepare()` does.
    loader.detect_and_load_prelude_override(opt.explicit_inputs())?;

    match run_type_checker_in(&mut loader, opt, scope) {
        // The files are not wholly checked, but the source map knows where
        // the mistake is, so `check` can show it as it does the others.
        Err(EucalyptError::Core(error)) if scope != CheckScope::Reached => {
            let (files, source_map, _, _, _) = loader.complete();
            Ok(PipelineCheckResult {
                checked_files: vec![],
                parse_error_count: 0,
                warnings: vec![],
                core_errors: vec![error],
                stopped: true,
                files,
                source_map,
            })
        }
        Err(error) => Err(error),
        Ok(progress) => {
            let (files, source_map, _, _, _) = loader.complete();
            Ok(PipelineCheckResult {
                checked_files: progress.checked_files,
                parse_error_count: progress.parse_error_count,
                warnings: progress.warnings,
                core_errors: progress.core_errors,
                stopped: false,
                files,
                source_map,
            })
        }
    }
}

/// What [`run_type_checker_in`] finds.
struct Checked {
    checked_files: Vec<usize>,
    parse_error_count: usize,
    warnings: Vec<crate::core::typecheck::error::TypeWarning>,
    core_errors: Vec<CoreError>,
}

/// The work of [`run_type_checker`], after the prelude is settled.
fn run_type_checker_in(
    loader: &mut SourceLoader,
    opt: &EucalyptOptions,
    scope: CheckScope,
) -> Result<Checked, EucalyptError> {
    // Load all inputs (prelude + user files).
    let loaded: Vec<_> = opt
        .inputs()
        .iter()
        .map(|input| loader.load(input))
        .collect();
    let parse_error_count = report_parse_errors(loader, scope != CheckScope::OneOfNamedFiles);
    loaded.into_iter().collect::<Result<Vec<_>, _>>()?;

    // Honour a `prelude:` unit-metadata override found while loading, exactly
    // as evaluation does (`driver/prepare.rs`): substitute it for the default
    // prelude, or prepend it under `--no-prelude`.  Without this, `check`
    // merged the standard prelude and the override's bindings were unknown.
    let inputs = crate::driver::prepare::substitute_prelude_override(
        &opt.inputs(),
        loader.prelude_override(),
        true,
    );

    // Translate each input to core, and merge into a single expression.
    for input in &inputs {
        loader.translate(input)?;
    }
    if scope != CheckScope::Reached {
        loader.check_in_full(opt.explicit_inputs())?;
    }
    loader.merge_units(&inputs)?;

    // Extract operator metadata BEFORE cook strips Meta wrappers.
    //
    // The `distribute_fixities` step in cook removes `Meta` wrappers from
    // operator definitions (e.g. `(l < r): ...`) to move fixity info to call
    // sites.  This erases the `type:` annotation from operators.  We capture
    // them here, before cook, so that constraint discharge can verify that
    // e.g. `<(a, a) => a → a → a` is satisfiable for the argument types.
    loader.extract_operators();
    loader.extract_visibility();

    // Cook (resolve operator precedence).
    loader.cook()?;

    // Eliminate dead bindings, but not the names of the types they declare.
    loader.extract_type_names();
    loader.eliminate()?;

    // Extract demand annotations AFTER eliminate so the prune pass has had a
    // chance to populate `CoreBinding::demand` with cardinality information.
    loader.extract_demands();

    // Run the deprecation reference checker and the type checker, seeded
    // with the pre-cook operator overloads.
    let mut warnings = type_check_loaded_core(loader, CoreCheckMode::Operators).warnings;
    if scope != CheckScope::Reached {
        remove_repeated_warnings(&mut warnings, loader);
    }

    // Run content verifier to catch static errors (e.g. trivial self-assignment).
    let core_errors = loader.verify()?;

    Ok(Checked {
        checked_files: loader.checked_files().to_vec(),
        parse_error_count,
        warnings,
        core_errors,
    })
}

/// Report the parse errors in the files loaded, if `show`, and return how many
/// there are.
///
/// They do not abort the check: the partial tree (with ERROR_STOWAWAYS nodes)
/// allows the type checker to run on the syntactically valid portions.
fn report_parse_errors(loader: &mut SourceLoader, show: bool) -> usize {
    let parse_errors = loader.drain_parse_errors();
    for e in parse_errors.iter().filter(|_| show) {
        let diag = e.to_diagnostic(loader.source_map());
        loader.diagnose_to_stderr(&diag);
    }
    parse_errors.len()
}

/// Remove all but the first of the warnings that say the same of the same
/// place.
///
/// A file is desugared once for each input that imports it, with fresh `Smid`s
/// each time.
fn remove_repeated_warnings(
    warnings: &mut Vec<crate::core::typecheck::error::TypeWarning>,
    loader: &SourceLoader,
) {
    let mut seen = HashSet::new();
    warnings.retain(|w| {
        let place = loader
            .source_map()
            .source_info_for_smid(w.smid)
            .and_then(|info| info.file.zip(info.span));
        // One without a place in the source may be about anything.
        let Some((file, span)) = place else {
            return true;
        };
        // A file reached by two paths is loaded twice.
        let path = loader.real_path(file).map(Path::to_path_buf);
        let loaded_as = path.is_none().then_some(file);
        seen.insert((
            path,
            loaded_as,
            span,
            w.message.clone(),
            w.expected.clone(),
            w.found.clone(),
        ))
    });
}

/// The four prelude-side prologue inputs, tagged to match the `(tag, expr)`
/// pairs baked into `PreludeBlob::desugared_unit_cores` by `cargo xtask
/// prelude-compile`. Order and construction mirror
/// `EucalyptOptions::finalize`'s `prepend_input` calls exactly (locator,
/// name, format) so the `Input`s hash-match what `opt.inputs()` produces.
fn tag_for_prelude_side_input(input: &Input) -> Option<&'static str> {
    match (input.locator(), input.name().as_deref()) {
        (Locator::Resource(name), Some("__build")) if name == "build-meta" => Some("build"),
        (Locator::Pseudo(name), Some("__io")) if name == "io" => Some("io"),
        (Locator::Pseudo(name), Some("__args")) if name == "args" => Some("args"),
        (Locator::Resource(name), None) if name == "prelude" => Some("prelude"),
        _ => None,
    }
}

/// Run the bidirectional type checker using the prelude blob's baked
/// desugared, per-unit cores instead of loading and translating prelude
/// source (eu-rb5n).
///
/// Mirrors [`run_type_checker`] exactly — same `merge_units` →
/// `extract_operators`/`extract_visibility` → `cook` → `eliminate` →
/// `extract_demands` → `check_deprecated_references` →
/// `type_check`/`type_check_with_operator_overloads` → `verify` pipeline —
/// except that the four prelude-side inputs (`__build`, `__io`, `__args`,
/// the prelude itself) are injected from `prelude_units` (as decoded via
/// [`crate::eval::stg::blob::PreludeBlob::decode_desugared_unit_cores`])
/// rather than loaded and translated from source. This is the only step
/// skipped; the resulting warning set must be byte-equal to
/// `run_type_checker`'s for the same inputs (verified by the eu-rb5n test
/// matrix).
///
/// `prelude_units` entries missing a recognised tag are silently not
/// injected — the corresponding input falls through to a normal load +
/// translate, degrading to `run_type_checker`'s cost for that unit only
/// (e.g. a partial or stale blob still produces a correct, if slower,
/// result).
///
/// `monad_specs`/`monad_type_hints` are the blob's own registries (eu-rqwh).
/// Injecting `prelude_units` skips `translate()` for the prelude-side
/// inputs, which is the step that normally populates a fresh
/// `SourceLoader`'s monad registries (see the "Build order" table on
/// [`crate::driver::unit_interface::UnitInterface`]). Without seeding them
/// here directly, `:for`/`:io` monadic-binding metadata in the user's own
/// file would never be recognised when *it* is translated, so the type
/// checker's monadic-bind pre-pass would never see the hint it looks for —
/// the warning would silently fail to fire only on this (blob) path. See
/// `SourceLoader::seed_monad_registries` for the shared seeding logic.
///
/// ## `Smid` cross-process scoping (eu-rb5n / eu-r4647)
///
/// The injected `prelude_units` cores carry `Smid` values minted by the
/// offline `cargo xtask prelude-compile` process's own `SourceMap`. `Smid`
/// (`src/common/sourcemap.rs`) is a bare index into a process-local `Vec`,
/// so these indices are foreign to this call's fresh `SourceLoader`/
/// `SourceMap`.
///
/// Left alone, that aliases. A warning sited inside an injected prelude
/// core carries a foreign index; once this call's own `SourceMap` grows
/// past it — which takes a few thousand user declarations, well inside
/// the size of a real project file — the index resolves against
/// whichever *unrelated user declaration* happens to occupy that slot, and
/// the diagnostic renders a primary label pointing at innocent user code.
/// (The eu-rb5n review reasoned this was safe because a small check
/// invocation's `SourceMap` never approaches the thousands of indices the
/// offline compile mints. That reasoning is unsound: it holds only for
/// small inputs. The same reasoning, on the eval path, is what let
/// `xs nth(99)` blame three arbitrary lines of a 2000-declaration file —
/// eu-7x0r defect 2.)
///
/// So before loading anything of our own, this function reserves the whole
/// foreign index range in the loader's `SourceMap`
/// ([`crate::common::sourcemap::SourceMap::reserve_foreign_range`], sized
/// by the higher of `foreign_smid_ceiling` — the blob's
/// `PreludeBlob::foreign_smid_ceiling`, eu-cq9ne — and [`RcExpr::max_smid`]
/// over the injected units). Foreign indices then
/// resolve to `None` — a diagnostic keeps its message and simply has no
/// location label, which is the only truthful answer since the
/// pre-compiled prelude's source is not registered in this map at all —
/// and every `Smid` this call goes on to mint lands above the reserved
/// range, so no user location can ever be aliased. Gated by
/// `tests::in_prelude_smid_cannot_alias_user_code_in_a_large_source_map`.
///
/// `deprecations` is the blob's baked `PreludeBlob::deprecations` — the union
/// of what the prelude-side units declared. It has to be supplied the same way
/// the cores are: `deprecated` metadata is consumed by the desugarer and does
/// not survive as runtime `Expr::Meta`, so skipping translate() also skips the
/// only step that would have populated it. Leaving it empty here is what made
/// `lib/prelude.eu`'s deprecations inert on this path while `eu check` (source
/// prelude) reported them — the eval-path/blob-path coverage hole eu-vbctt
/// tracks in general (eu-1tkk.2).
///
/// `evaluating` is as for [`run_type_checker`].
pub fn run_type_checker_from_blob_core(
    opt: &EucalyptOptions,
    evaluating: Option<&SourceLoader>,
    prelude_units: &[(String, RcExpr)],
    monad_specs: &HashMap<String, crate::core::desugar::desugarer::MonadSpec>,
    monad_type_hints: &HashMap<String, String>,
    deprecations: &HashMap<String, crate::core::metadata::DeprecationSpec>,
    foreign_smid_ceiling: u32,
) -> Result<PipelineCheckResult, EucalyptError> {
    let mut loader = SourceLoader::new(opt.lib_path().to_vec());
    if let Some(evaluating) = evaluating {
        loader.share_stdin(evaluating);
    }
    // eu-rqwh: seed the monad registries the injected prelude_units' skipped
    // translate() would otherwise have populated, so :for/:io metadata in
    // the user's own file (translated below) is recognised as monadic.
    loader.seed_monad_registries(monad_specs, monad_type_hints);
    let inputs = opt.inputs();

    // eu-r4647: reserve the index range the baked cores' foreign `Smid`s
    // occupy, before the loader mints a single `Smid` of its own. See the
    // "`Smid` cross-process scoping" section above.
    reserve_blob_smid_range(&mut loader, prelude_units, foreign_smid_ceiling);

    // Inject the prelude-side units the blob supplied a baked core for, and
    // record which inputs that covers so the load loop below can skip them.
    let mut injected: std::collections::HashSet<&Input> = std::collections::HashSet::new();
    for input in &inputs {
        if inject_blob_unit(&mut loader, input, prelude_units, deprecations) {
            injected.insert(input);
        }
    }

    // Load every input that wasn't just injected (the user's files, plus any
    // prelude-side input the blob didn't cover).
    for input in &inputs {
        if injected.contains(input) {
            continue;
        }
        loader.load(input)?;
    }

    let parse_error_count = report_parse_errors(&mut loader, true);

    // Translate every input — injected prelude-side units short-circuit
    // immediately (see `translate()`'s existing-key check), so this only
    // does real work for the user's files.
    for input in &inputs {
        loader.translate(input)?;
    }

    loader.merge_units(&inputs)?;

    loader.extract_operators();
    loader.extract_visibility();

    loader.cook()?;
    loader.extract_type_names();
    loader.eliminate()?;
    loader.extract_demands();

    let warnings = type_check_loaded_core(&loader, CoreCheckMode::Operators).warnings;

    let core_errors = loader.verify()?;

    let (files, source_map, _, _, _) = loader.complete();
    Ok(PipelineCheckResult {
        checked_files: Vec::new(),
        parse_error_count,
        warnings,
        core_errors,
        stopped: false,
        files,
        source_map,
    })
}

// ── Annotation syntax check helpers ─────────────────────────────────────────

/// A `type:` annotation that is not a type.
struct AnnotationError {
    /// The file, as named on the command line.
    filename: String,
    /// Byte offset of the annotation string within the file.
    offset: usize,
    line_col: String,
    decl_name: String,
    error: parse::ParseError,
}

impl std::fmt::Display for AnnotationError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}:{}: error: invalid type annotation on '{}': {}",
            self.filename, self.line_col, self.decl_name, self.error
        )
    }
}

impl AnnotationError {
    /// Whether the checker's own warnings include this error, in the file whose
    /// text is `source` (which may be loaded twice, by different paths).
    fn is_reported_in(&self, result: &PipelineCheckResult, source: &str) -> bool {
        use codespan_reporting::files::Files;

        let message = crate::core::typecheck::check::invalid_annotation_message(&self.error);
        result.warnings.iter().any(|w| {
            w.message == message
                && result
                    .source_map
                    .source_info_for_smid(w.smid)
                    .and_then(|info| info.file.zip(info.span))
                    .is_some_and(|(file, span)| {
                        result.files.source(file).is_ok_and(|s| s == source)
                            && (span.start().to_usize()..span.end().to_usize())
                                .contains(&self.offset)
                    })
        })
    }
}

/// The malformed `type:` annotations in a single source string.
///
/// Parse errors in the file itself are the pipeline's to report.
fn check_annotation_syntax(filename: &str, source: &str) -> Vec<AnnotationError> {
    collect_annotations_from_unit(&parse_unit(source).tree(), source)
        .into_iter()
        .filter_map(|ann| {
            let error = ann.check_syntax().err()?;
            Some(AnnotationError {
                filename: filename.to_string(),
                offset: ann.source_offset,
                line_col: byte_offset_to_line_col(source, ann.source_offset),
                decl_name: ann.decl_name,
                error,
            })
        })
        .collect()
}

/// Convert a byte offset to a `line:col` string (1-based).
fn byte_offset_to_line_col(source: &str, offset: usize) -> String {
    let clamped = offset.min(source.len());
    let prefix = &source[..clamped];
    let line = prefix.bytes().filter(|&b| b == b'\n').count() + 1;
    let col = match prefix.rfind('\n') {
        Some(last_nl) => clamped - last_nl,
        None => clamped + 1,
    };
    format!("{line}:{col}")
}

/// Collect all `type:` annotations from a `Unit`.
fn collect_annotations_from_unit(unit: &ast::Unit, _source: &str) -> Vec<Annotation> {
    let mut result = Vec::new();
    for decl in unit.declarations() {
        collect_annotations_from_decl(&decl, &mut result);
    }
    result
}

/// Collect `type:` annotations from a declaration (and any nested blocks in its body).
fn collect_annotations_from_decl(decl: &Declaration, out: &mut Vec<Annotation>) {
    let decl_name = declaration_name(decl);

    // Inspect the declaration's backtick metadata block for a `type:` field.
    if let Some(meta) = decl.meta() {
        if let Some(soup) = meta.soup() {
            let elems: Vec<ast::Element> = soup.elements().collect();
            if let Some(Element::Block(meta_block)) = elems.first() {
                if let Some(ann) = extract_type_annotation(meta_block, &decl_name) {
                    out.push(ann);
                }
            }
        }
    }

    // Recurse into nested block bodies.
    if let Some(body) = decl.body() {
        if let Some(body_soup) = body.soup() {
            for elem in body_soup.elements() {
                if let Element::Block(inner_block) = elem {
                    collect_annotations_from_block(&inner_block, out);
                }
            }
        }
    }
}

/// Collect `type:` annotations from all declarations within a block.
fn collect_annotations_from_block(block: &Block, out: &mut Vec<Annotation>) {
    for decl in block.declarations() {
        collect_annotations_from_decl(&decl, out);
    }
}

/// Try to extract a `type:` string literal from a metadata block.
fn extract_type_annotation(meta_block: &Block, decl_name: &str) -> Option<Annotation> {
    let defines_result = crate::core::desugar::rowan_ast::block_defines_result(meta_block);
    for inner_decl in meta_block.declarations() {
        let Some(head) = inner_decl.head() else {
            continue;
        };
        let ast::DeclarationKind::Property(prop) = head.classify_declaration() else {
            continue;
        };
        if prop.value() != "type" {
            continue;
        }

        // Found a `type:` field — extract its string literal value.
        let body = inner_decl.body()?;
        let body_soup = body.soup()?;
        let body_elems: Vec<ast::Element> = body_soup.elements().collect();

        if let Some(Element::Lit(lit)) = body_elems.first() {
            if let Some(lit_val) = lit.value() {
                if let Some(type_str) = lit_val.string_value() {
                    let node_offset = usize::from(lit.syntax().text_range().start());
                    return Some(Annotation {
                        source_offset: node_offset,
                        value: type_str.to_string(),
                        decl_name: decl_name.to_string(),
                        defines_result,
                    });
                }
            }
        }
    }
    None
}

/// Attempt to extract a human-readable name from a declaration head.
fn declaration_name(decl: &Declaration) -> String {
    let Some(head) = decl.head() else {
        return "<unknown>".to_string();
    };
    match head.classify_declaration() {
        ast::DeclarationKind::Property(id) => id.value().to_string(),
        ast::DeclarationKind::Function(name, _) => name.value().to_string(),
        _ => "<unknown>".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A checker pipeline that fails (here, on a file that is not there) is
    /// noted in the form `--error-format` asks for.
    #[test]
    fn a_failed_check_is_noted_in_the_chosen_format() {
        use crate::driver::options::ErrorFormat;

        let note = |error_format| {
            let mut opt = EucalyptOptions::default()
                .with_explicit_inputs(vec!["no-such-file.eu".parse().expect("input")]);
            opt.error_format = error_format;
            let mut sink = codespan_reporting::term::termcolor::NoColor::new(Vec::new());
            let verdict = eval_path_type_check(&opt, &SourceLoader::default(), &mut sink);
            assert!(matches!(verdict, EvalPathCheck::Proceed(_)));
            String::from_utf8(sink.into_inner()).expect("UTF-8")
        };

        assert!(note(ErrorFormat::Human).starts_with("eu: type-check pipeline warning: "));
        let json: serde_json::Value =
            serde_json::from_str(&note(ErrorFormat::Json)).expect("one JSON object");
        assert_eq!(json["level"], "warning");
        assert_eq!(json["primary"]["file"], serde_json::Value::Null);
    }

    #[test]
    fn no_errors_for_valid_annotations() {
        let src = r#"
` { type: "number -> number" }
double(x): x * 2
"#;
        assert!(check_annotation_syntax("<test>", src).is_empty());
    }

    #[test]
    fn reports_invalid_annotation() {
        let src = r#"
` { type: "number ->" }
bad(x): x
"#;
        assert_eq!(check_annotation_syntax("<test>", src).len(), 1);
    }

    #[test]
    fn ignores_declarations_without_type_annotation() {
        let src = r#"
` { doc: "just a doc" }
no_type(x): x
"#;
        assert!(check_annotation_syntax("<test>", src).is_empty());
    }

    #[test]
    fn multiple_valid_annotations() {
        let src = r#"
` { type: "(a -> b) -> [a] -> [b]" }
map(f, xs): __MAP

` { type: "(a -> bool) -> [a] -> [a]" }
filter(p, xs): __FILTER
"#;
        assert!(check_annotation_syntax("<test>", src).is_empty());
    }

    #[test]
    fn multiple_annotations_one_bad() {
        let src = r#"
` { type: "(a -> b) -> [a] -> [b]" }
map(f, xs): __MAP

` { type: "number ->" }
bad(x): x
"#;
        assert_eq!(check_annotation_syntax("<test>", src).len(), 1);
    }

    /// Regression for eu-3621: `eu check` — with or without `--strict` —
    /// must exit non-zero on a file with a genuine parse error, not just
    /// print it. This is the actual bug reported (`eu check --strict`
    /// exited 0 for a file that never parsed at all) and exercises the full
    /// `check()` decision path end-to-end, unlike
    /// `counts_file_parse_errors_separately_from_annotation_errors` above,
    /// which only checks `check_annotation_syntax`'s tallied counts in
    /// isolation. Both strict and non-strict are asserted here: a parse
    /// error is a more fundamental failure than a type warning (the file
    /// produced no syntax tree at all) and the plain `eu` eval path already
    /// aborts unconditionally on one, so `eu check` must not report success
    /// either way.
    #[test]
    fn check_exits_nonzero_on_genuine_parse_error_strict_and_non_strict() {
        use crate::driver::options::EucalyptCli;
        use clap::Parser;
        use std::io::Write;

        let mut file = tempfile::Builder::new()
            .suffix(".eu")
            .tempfile()
            .expect("create temp file");
        // Same malformed-declaration-head shape as the original bug report:
        // a second top-level colon is not valid syntax anywhere in Eucalypt.
        writeln!(file, "x: \"hello\" : \"string\"").expect("write temp file");
        let path = file.path().to_str().expect("utf8 path").to_string();

        for strict_flag in [true, false] {
            let mut args = vec!["eu", "check"];
            if strict_flag {
                args.push("--strict");
            }
            args.push(&path);
            let cli = EucalyptCli::try_parse_from(args).expect("should parse");
            let opt = EucalyptOptions::from(cli);
            let exit = check(&opt).expect("check() should not itself error");
            assert_eq!(
                exit,
                1,
                "eu check{} on a file with a genuine parse error must exit 1, got {}",
                if strict_flag { " --strict" } else { "" },
                exit
            );
        }
    }

    /// eu-pken2: a declaration with an empty body (`x:`), with or without a
    /// stray colon or backtick after it, is a located parse error, and the
    /// type-check phase of `eu check` (and of the language server) must
    /// still run on the partial tree. The empty body used to desugar to the
    /// pruning marker `ErrEliminated`, so the block's reference to `x`
    /// failed with "internal compiler error: variable 'x' references an
    /// eliminated binding" and `eu check` printed it after the parse error.
    #[test]
    fn type_check_runs_on_empty_declaration_bodies() {
        use crate::driver::options::EucalyptCli;
        use clap::Parser;
        use std::io::Write;

        for src in [
            "x:\ny: 1\n",
            "x: : 1\n",
            "y: { x: : 1 }\n",
            "x:` \"doc\"\ny: 2\n",
        ] {
            let mut file = tempfile::Builder::new()
                .suffix(".eu")
                .tempfile()
                .expect("create temp file");
            write!(file, "{src}").expect("write temp file");
            let path = file.path().to_str().expect("utf8 path").to_string();
            let cli =
                EucalyptCli::try_parse_from(["eu", "check", path.as_str()]).expect("should parse");
            let opt = EucalyptOptions::from(cli);
            if let Err(e) = run_type_checker(&opt, None, CheckScope::Reached) {
                panic!("{src:?}: type check could not run on the partial tree: {e}");
            }
        }
    }

    #[test]
    fn byte_offset_line_col_first_line() {
        let src = "hello world";
        assert_eq!(byte_offset_to_line_col(src, 0), "1:1");
        assert_eq!(byte_offset_to_line_col(src, 5), "1:6");
    }

    #[test]
    fn byte_offset_line_col_second_line() {
        let src = "line1\nline2";
        assert_eq!(byte_offset_to_line_col(src, 6), "2:1");
    }

    /// The highest `Smid` `cargo xtask prelude-compile` bakes into
    /// `PreludeBlob::desugared_unit_cores`, measured on the checked-in
    /// `lib/prelude.eu` (2026-07-27: `build` 35, `io` 0, `args` 0,
    /// `prelude` 7357).
    ///
    /// The two tests below use it so their fixtures are calibrated
    /// against the real artefact rather than an arbitrary number. It is
    /// not a contract — the tests stay meaningful if the prelude grows,
    /// they just stop being a tight fit — so nothing asserts it.
    const BAKED_SMID_HIGH_WATER: u32 = 7357;

    /// Build a synthetic "prelude" unit carrying a genuine internal type
    /// mismatch — `probe: number -> number` applied to a string — whose
    /// *argument* is tagged with `foreign`, standing in for a `Smid`
    /// minted by the offline `cargo xtask prelude-compile` process.
    ///
    /// The argument, not the enclosing `App`, is where the tag has to go:
    /// `TypeChecker::synthesise_app` deliberately sites an argument
    /// mismatch at `arg.smid()` "so warnings point at the offending
    /// argument, not the function call site". A tag on the `App` node is
    /// simply never read, which is one of the two reasons the test this
    /// pair replaces could not observe the defect it claimed to rule out.
    fn synthetic_prelude_with_internal_mismatch_at(
        foreign: crate::common::sourcemap::Smid,
    ) -> RcExpr {
        use crate::common::sourcemap::Smid;
        use crate::core::expr::core;

        let type_val = core::str(Smid::default(), "number -> number");
        let meta_block = core::block(Smid::default(), [("type".to_string(), type_val)]);
        let probe_lambda = core::lam(
            Smid::default(),
            vec!["x".to_string()],
            core::var(Smid::default(), "x".to_string()),
        );
        let probe = core::meta(Smid::default(), probe_lambda, meta_block);

        let bad_call = core::app(
            foreign,
            core::var(Smid::default(), "probe".to_string()),
            vec![core::str(foreign, "boom")],
        );

        core::let_(
            Smid::default(),
            vec![
                ("probe".to_string(), probe),
                ("entry".to_string(), bad_call),
            ],
            core::var(Smid::default(), "entry".to_string()),
        )
    }

    /// Run `run_type_checker_from_blob_core` over a user file of
    /// `filler_decls` trivial declarations plus one `result:`, with
    /// `synthetic_prelude` injected in place of the real one
    /// (`lib/prelude.eu` is untouched). Only `"prelude"` is injected —
    /// `build`/`io`/`args` load normally — so this exercises the same
    /// injection/fallback machinery `bin/eu.rs` uses.
    fn check_synthetic_prelude_against_filler_file(
        synthetic_prelude: RcExpr,
        filler_decls: usize,
    ) -> PipelineCheckResult {
        check_synthetic_prelude_with_ceiling(synthetic_prelude, filler_decls, 0)
    }

    /// As [`check_synthetic_prelude_against_filler_file`], passing
    /// `foreign_smid_ceiling` through as the blob's recorded ceiling.
    fn check_synthetic_prelude_with_ceiling(
        synthetic_prelude: RcExpr,
        filler_decls: usize,
        foreign_smid_ceiling: u32,
    ) -> PipelineCheckResult {
        use clap::Parser as _;

        let dir = tempfile::tempdir().expect("tempdir");
        let file_path = dir.path().join("probe.eu");
        let mut src = String::new();
        for i in 0..filler_decls {
            src.push_str(&format!("filler{i}: {i}\n"));
        }
        src.push_str("result: entry\n");
        std::fs::write(&file_path, &src).expect("write temp file");

        let cli = crate::driver::options::EucalyptCli::try_parse_from([
            "eu",
            "check",
            "--strict",
            file_path.to_str().expect("utf8 path"),
        ])
        .expect("parse cli");
        let mut opt = EucalyptOptions::from(cli);
        opt.process_defaults().expect("process_defaults");

        let prelude_units = vec![("prelude".to_string(), synthetic_prelude)];
        run_type_checker_from_blob_core(
            &opt,
            None,
            &prelude_units,
            &HashMap::new(),
            &HashMap::new(),
            &HashMap::new(),
            foreign_smid_ceiling,
        )
        .expect("run_type_checker_from_blob_core")
    }

    /// The blob's recorded `foreign_smid_ceiling` is reserved even when it
    /// lies above every `Smid` in the injected units (eu-cq9ne): it covers
    /// maps the units say nothing about, so the check path's own Smids must
    /// start above it.
    #[test]
    fn blob_core_check_reserves_the_recorded_ceiling() {
        use crate::common::sourcemap::Smid;
        const CEILING: u32 = 3 * BAKED_SMID_HIGH_WATER;
        let prelude =
            synthetic_prelude_with_internal_mismatch_at(Smid::fake(BAKED_SMID_HIGH_WATER as usize));
        assert!(u32::from(prelude.max_smid()) < CEILING);
        let result = check_synthetic_prelude_with_ceiling(prelude, 10, CEILING);
        assert_eq!(result.source_map.foreign_floor(), CEILING as usize);
        assert!(u32::from(result.source_map.highest_smid()) > CEILING);
    }

    /// How many `Smid`s this `SourceMap` minted itself, derived from the
    /// public lookup API alone: the lowest and highest absolute indices
    /// that resolve.
    ///
    /// Everything below the lowest belongs to the reserved foreign range
    /// (`SourceMap::reserve_foreign_range`), so the span between them is
    /// exactly what the loader registered for its own inputs.
    fn locally_minted_count(
        source_map: &crate::common::sourcemap::SourceMap,
        probe_to: u32,
    ) -> u32 {
        use crate::common::sourcemap::Smid;
        let mut lowest = None;
        let mut highest = 0;
        for i in 0..probe_to {
            if source_map.source_info_for_smid(Smid::from(i + 1)).is_some() {
                lowest.get_or_insert(i);
                highest = i;
            }
        }
        match lowest {
            Some(lo) => highest - lo + 1,
            None => 0,
        }
    }

    /// eu-r4647 — the regression gate.
    ///
    /// `PreludeBlob::desugared_unit_cores` carries `RcExpr` cores whose
    /// `Smid`s were minted by the offline `cargo xtask prelude-compile`
    /// process's own `SourceMap`; `run_type_checker_from_blob_core`
    /// injects them into a *fresh* runtime `SourceMap`. `Smid`
    /// (`src/common/sourcemap.rs`) is a bare index into a process-local
    /// `Vec`, so those indices mean nothing here — and once the runtime
    /// map grows past them, they resolve against whichever unrelated user
    /// declaration occupies the slot.
    ///
    /// This test constructs exactly that: a prelude-internal mismatch
    /// tagged with a `Smid` at the real blob's high-water mark, checked
    /// against a user file big enough that the loader mints past it.
    /// Before the fix this rendered a primary label on `filler`-something
    /// — a line of user code with no connection to the fault. It must
    /// render no label at all.
    ///
    /// The `locally_minted_count` assertion is not decoration: it fails
    /// the test if the fixture ever stops being adversarial. A version of
    /// this test with a small user file passes whether or not the bug is
    /// present, which is precisely how the defect survived review the
    /// first time.
    #[test]
    fn in_prelude_smid_cannot_alias_user_code_in_a_large_source_map() {
        use crate::common::sourcemap::Smid;

        let foreign = Smid::fake(BAKED_SMID_HIGH_WATER as usize);
        // Enough declarations that the loader's own Smids run past
        // `foreign` — see the assertion below, which enforces it.
        let result = check_synthetic_prelude_against_filler_file(
            synthetic_prelude_with_internal_mismatch_at(foreign),
            9000,
        );

        let minted = locally_minted_count(&result.source_map, 4 * BAKED_SMID_HIGH_WATER);
        assert!(
            minted > BAKED_SMID_HIGH_WATER,
            "fixture is not adversarial: the loader minted only {minted} Smids of its own, \
             so a foreign Smid at index {BAKED_SMID_HIGH_WATER} could not alias user code \
             even with the reservation removed — enlarge the filler file"
        );

        assert!(
            !result.warnings.is_empty(),
            "expected a type mismatch warning from the synthetic prelude's internal probe(\"boom\") call"
        );
        let diag = result.warnings[0].to_diagnostic(&result.source_map);
        assert!(
            diag.labels.is_empty(),
            "a Smid baked by xtask must never resolve against this process's SourceMap: \
             expected no location label, got {:?}",
            diag.labels
        );
        assert!(
            !diag.message.is_empty(),
            "diagnostic message should survive even without a location"
        );
    }

    /// eu-r4647 — the complementary small-input case.
    ///
    /// Kept deliberately, and deliberately *not* trusted as the gate.
    /// The test this replaces asserted graceful degradation using "a
    /// `Smid` far outside any range this test's tiny `SourceMap` will
    /// ever register", reasoning that the offline compile mints thousands
    /// of indices a small check invocation never approaches. That
    /// reasoning is unsound — it holds only while the input is small, and
    /// the moment it is not, the same `Smid` aliases real user code (see
    /// `in_prelude_smid_cannot_alias_user_code_in_a_large_source_map`
    /// above, and eu-7x0r defect 2 for the same class on the eval path).
    ///
    /// What this case still earns its place proving is that an index
    /// beyond even the reserved range degrades rather than panicking or
    /// indexing out of bounds.
    #[test]
    fn in_prelude_smid_beyond_the_reserved_range_still_degrades_gracefully() {
        use crate::common::sourcemap::Smid;

        let foreign = Smid::fake(999_999);
        let result = check_synthetic_prelude_against_filler_file(
            synthetic_prelude_with_internal_mismatch_at(foreign),
            0,
        );

        assert!(
            !result.warnings.is_empty(),
            "expected a type mismatch warning from the synthetic prelude's internal probe(\"boom\") call"
        );
        let diag = result.warnings[0].to_diagnostic(&result.source_map);
        assert!(
            diag.labels.is_empty(),
            "an out-of-range in-prelude Smid must degrade to 'no location label': {diag:?}"
        );
        assert!(
            !diag.message.is_empty(),
            "diagnostic message should survive even without a location"
        );
    }
}
