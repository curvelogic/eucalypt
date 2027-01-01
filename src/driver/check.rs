//! Type annotation check command (`eu check`).
//!
//! Two phases:
//!
//! 1. **Annotation syntax check** — parse each source file's rowan AST,
//!    find all `type:` metadata annotations, and validate them against the
//!    type grammar.  This is fast and requires no pipeline processing.
//!
//! 2. **Bidirectional type check** — load files through the pipeline, then
//!    run the type checker over them and the prelude together.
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
use crate::common::sourcemap::Smid;
use crate::core::desugar::desugarer::MonadSpec;
use crate::core::error::CoreError;
use crate::core::expr::{Expr, RcExpr};
use crate::core::metadata::DeprecationSpec;
use crate::core::transform::passes::{self, CoreErrors};
use crate::core::typecheck::{
    check::{
        parse_operator_overloads, type_check, type_check_for_prelude, type_check_full,
        type_check_with_operator_overloads, PreludeSummary, TypeCheckResult,
    },
    names::unknown_type_names,
    parse,
};
use crate::core::unit::TranslationUnit;
use crate::core::verify::deprecation::check_deprecated_references;
use crate::driver::error::EucalyptError;
use crate::driver::options::EucalyptOptions;
use crate::driver::source::SourceLoader;
use crate::eval::stg::blob::PreludeBlob;
use crate::syntax::input::{Input, Locator};
use crate::syntax::rowan::ast::{self, Block, Declaration, Element, HasSoup};
use crate::syntax::rowan::parse_unit;
use rowan::ast::AstNode;

// ── The compiled prelude's types ─────────────────────────────────────────────

/// Cook the merged prelude in `loader`, and summarise its types: those of its
/// bindings and operators, and its aliases and branch shapes.
fn summarise_merged_prelude(loader: &mut SourceLoader) -> Result<PreludeSummary, EucalyptError> {
    // Nothing is pruned: every one of the prelude's bindings is wanted.
    loader.run(passes::COOK.iter().copied(), None)?;

    // The warnings, here and for the operators, are not the user's concern:
    // `cargo xtask prelude-compile` and the tests see that there are none.
    let (_, mut summary) = type_check_for_prelude(&loader.core().expr);
    let (operator_overloads, _) =
        parse_operator_overloads(&loader.unit_interface().operator_type_strings());
    summary.operator_overloads = operator_overloads;
    Ok(summary)
}

/// The blob prelude type summary cache: the summary for the blob whose
/// `source_hash` is the key, built at most once per process.
static BLOB_PRELUDE_SUMMARY: Mutex<Option<([u8; 32], PreludeSummary)>> = Mutex::new(None);

/// Return the type summary of the prelude `blob` was compiled from, built
/// from the blob's baked desugared prelude core and cached per process.
///
/// On the blob path the prelude is not part of the program's core, so a
/// check of that core alone sees every prelude function and operator as
/// free (`any`). [`SourceLoader::run`] seeds the pre-prune alias check with
/// this summary so that inferred `type-def` / `result-def` aliases get the same
/// field types as in source mode, where the prelude is merged in
/// (eu-porum). Returns `None` when the blob carries no baked cores or they
/// fail to build; the caller then falls back to the unseeded check.
pub(crate) fn blob_prelude_summary(blob: &PreludeBlob) -> Option<PreludeSummary> {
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
    let baked = BakedPrelude::from_blob(blob)?;
    let summary = match summarise_baked_prelude(&baked) {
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

/// The type summary of `baked`, or `None` if it holds no prelude core.
fn summarise_baked_prelude(baked: &BakedPrelude) -> Result<Option<PreludeSummary>, EucalyptError> {
    let prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
    let inputs = [prelude];
    let mut loader = SourceLoader::new(vec![]);
    baked.put_into(&mut loader, &inputs);
    if !loader.is_translated(&inputs[0]) {
        return Ok(None);
    }
    loader.merge_units(&inputs)?;
    summarise_merged_prelude(&mut loader).map(Some)
}

/// The prelude-side units (`__build`, `__io`, `__args` and the prelude) as a
/// blob keeps them for the type checker: desugared, and nothing more.
///
/// Put into a loader ([`Self::put_into`]), they stand for the prelude's source
/// without the time it takes to load and translate it (eu-rb5n). Whatever
/// translating them would have told the loader has to be put in with them.
struct BakedPrelude<'a> {
    /// Each unit's tag ([`tag_for_prelude_side_input`]) and core.
    units: Vec<(String, RcExpr)>,
    /// The monads they define, so that `:for` and `:io` metadata in the user's
    /// own file is recognised (eu-rqwh).
    monad_specs: &'a HashMap<String, MonadSpec>,
    monad_type_hints: &'a HashMap<String, String>,
    /// What they deprecate, all together (eu-1tkk.2).
    deprecations: &'a HashMap<String, DeprecationSpec>,
    /// The highest `Smid` that the build of the blob minted (eu-cq9ne).
    foreign_smid_ceiling: u32,
}

impl<'a> BakedPrelude<'a> {
    /// The units in `blob`, if it has them.
    fn from_blob(blob: &'a PreludeBlob) -> Option<Self> {
        Some(BakedPrelude {
            units: blob.decode_desugared_unit_cores()?,
            monad_specs: &blob.monad_specs,
            monad_type_hints: &blob.monad_type_hints,
            deprecations: &blob.deprecations,
            foreign_smid_ceiling: blob.foreign_smid_ceiling,
        })
    }

    /// Give `loader`, which must be new, those of `inputs` that are units of
    /// the prelude, already translated. One that is missing here is left for
    /// `loader` to load as usual, which takes longer and gives the same.
    ///
    /// The units' `Smid`s are indices into the blob build's own `SourceMap`,
    /// and mean nothing in the loader's. So all the indices they might have
    /// are reserved first: they then have no location, where otherwise one
    /// would take that of whichever of the user's declarations came to have
    /// the same index (eu-r4647). `max_smid` covers units that come without a
    /// ceiling. Gated by
    /// `tests::in_prelude_smid_cannot_alias_user_code_in_a_large_source_map`.
    fn put_into(&self, loader: &mut SourceLoader, inputs: &[Input]) {
        let highest = self
            .units
            .iter()
            .map(|(_, expr)| expr.max_smid())
            .max()
            .unwrap_or_default()
            .max(Smid::from(self.foreign_smid_ceiling));
        loader.reserve_foreign_smid_range(highest);
        loader.seed_monad_registries(self.monad_specs, self.monad_type_hints);

        for input in inputs {
            let Some(tag) = tag_for_prelude_side_input(input) else {
                continue;
            };
            let Some((_, expr)) = self.units.iter().find(|(t, _)| t == tag) else {
                continue;
            };
            let unit = TranslationUnit {
                expr: expr.clone(),
                // Merging joins the units' tables, so one can carry it all.
                deprecations: if tag == "prelude" {
                    self.deprecations.clone()
                } else {
                    HashMap::new()
                },
                ..TranslationUnit::default()
            };
            loader.inject_prelude_units(vec![(input.clone(), unit)]);
        }
    }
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
            // warning can be wrong, and so can an error that a bracket pair is
            // not for blocks. Both are left until the mistake is mended.
            if let (1.., Ok(result)) = (i, &mut result) {
                result.warnings.clear();
                result
                    .core_errors
                    .retain(|error| !matches!(error, CoreError::NoMonadSpec(..)));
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

/// Which checker [`type_check_loaded_core`] runs over the loaded core.
pub(crate) enum CoreCheckMode {
    /// A checker that also returns inferred types, lambda parameter types and
    /// aliases (the LSP).
    Full,
    /// A checker given the operator overloads parsed from the loader's
    /// pre-cook operator interface (warnings only). Annotation warnings from
    /// parsing the overloads are reported after the type warnings.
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
    let mut result = match mode {
        CoreCheckMode::Full => type_check_full(core_expr),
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
    result.warnings.extend(unknown_type_names(
        core_expr,
        &loader.declared_types().names,
    ));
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

    let baked = loader
        .prelude_blob()
        // A `prelude:` unit-metadata override replaces the prelude the blob
        // baked, so the blob's cores would check the user's file against the
        // wrong prelude (eu-oaz72.177): take the source path, which honours
        // the override as `eu check` does.
        .filter(|_| loader.prelude_override().is_none())
        .and_then(BakedPrelude::from_blob);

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

    let check_result = match &baked {
        Some(baked) => run_type_checker_from_blob_core(opt, Some(loader), baked),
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
    let mut loader = check_loader(opt, evaluating);

    // Detect a `prelude:` override in the explicit inputs before loading,
    // as `prepare()` does.
    loader.detect_and_load_prelude_override(opt.explicit_inputs())?;

    check_with(loader, opt, scope)
}

/// Run the bidirectional type checker as [`run_type_checker`] does, for a
/// program that is being evaluated, with the prelude `baked` into a blob in
/// place of its source.
///
/// The only step this saves is loading and translating the prelude: the
/// warnings must be those that [`run_type_checker`] gives (eu-rb5n).
fn run_type_checker_from_blob_core(
    opt: &EucalyptOptions,
    evaluating: Option<&SourceLoader>,
    baked: &BakedPrelude,
) -> Result<PipelineCheckResult, EucalyptError> {
    let mut loader = check_loader(opt, evaluating);
    baked.put_into(&mut loader, &opt.inputs());
    check_with(loader, opt, CheckScope::Reached)
}

/// A new loader for a check, which may be part of a run: see
/// [`run_type_checker`] for `evaluating`.
fn check_loader(opt: &EucalyptOptions, evaluating: Option<&SourceLoader>) -> SourceLoader {
    let mut loader = SourceLoader::new(opt.lib_path().to_vec());
    if let Some(evaluating) = evaluating {
        loader.share_stdin(evaluating);
    }
    loader
}

/// Check the inputs with `loader`, in which the prelude is settled.
fn check_with(
    mut loader: SourceLoader,
    opt: &EucalyptOptions,
    scope: CheckScope,
) -> Result<PipelineCheckResult, EucalyptError> {
    let (checked, stopped) = match check_inputs(&mut loader, opt, scope) {
        // The files are not wholly checked, but the source map knows where
        // the mistake is, so `check` can show it as it does the others.
        Err(EucalyptError::Core(error)) if scope != CheckScope::Reached => {
            let checked = Checked {
                core_errors: vec![error],
                ..Checked::default()
            };
            (checked, true)
        }
        result => (result?, false),
    };
    let (files, source_map, _, _, _) = loader.complete();
    Ok(PipelineCheckResult {
        checked_files: checked.checked_files,
        parse_error_count: checked.parse_error_count,
        warnings: checked.warnings,
        core_errors: checked.core_errors,
        stopped,
        files,
        source_map,
    })
}

/// What [`check_inputs`] finds.
#[derive(Default)]
struct Checked {
    checked_files: Vec<usize>,
    parse_error_count: usize,
    warnings: Vec<crate::core::typecheck::error::TypeWarning>,
    core_errors: Vec<CoreError>,
}

/// The work of [`check_with`].
fn check_inputs(
    loader: &mut SourceLoader,
    opt: &EucalyptOptions,
    scope: CheckScope,
) -> Result<Checked, EucalyptError> {
    // Load all inputs (prelude + user files).
    let inputs = opt.inputs();
    let mut loaded = vec![];
    for input in &inputs {
        if !loader.is_translated(input) {
            loaded.push(loader.load(input));
        }
    }
    let parse_error_count = report_parse_errors(loader, scope != CheckScope::OneOfNamedFiles);
    loaded.into_iter().collect::<Result<Vec<_>, _>>()?;

    // Honour a `prelude:` unit-metadata override found while loading, exactly
    // as evaluation does (`driver/prepare.rs`): substitute it for the default
    // prelude, or prepend it under `--no-prelude`.  Without this, `check`
    // merged the standard prelude and the override's bindings were unknown.
    let inputs = crate::driver::prepare::substitute_prelude_override(
        &inputs,
        loader.prelude_override(),
        true,
    );

    loader.translate_and_merge(&inputs)?;
    if scope != CheckScope::Reached {
        loader.check_in_full(opt.explicit_inputs())?;
    }

    loader.run(passes::COOK.iter().copied(), None)?;
    loader.run(passes::BEFORE_TYPE_CHECK.iter().copied(), None)?;

    // Run the deprecation reference checker and the type checker, seeded
    // with the pre-cook operator overloads.
    let mut warnings = type_check_loaded_core(loader, CoreCheckMode::Operators).warnings;
    if scope != CheckScope::Reached {
        remove_repeated_warnings(&mut warnings, loader);
    }

    // Find what is certain to fail (e.g. trivial self-assignment).
    let core_errors = loader
        .run(passes::AFTER_TYPE_CHECK.iter().copied(), None)
        .map_or_else(CoreErrors::into_vec, |()| vec![]);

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
        ast::DeclarationKind::Destructure(pattern) => pattern.syntax().text().to_string(),
        _ => "<unknown>".to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_pattern_names_its_declaration() {
        let source = "` { type: \"number\" }\n[a, b]: r\n";
        let unit = crate::syntax::rowan::parse_unit(source).tree();
        let annotations = collect_annotations_from_unit(&unit, source);
        let names: Vec<_> = annotations.iter().map(|a| a.decl_name.as_str()).collect();
        assert_eq!(names, ["[a, b]"]);
    }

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

        let baked = BakedPrelude {
            units: vec![("prelude".to_string(), synthetic_prelude)],
            monad_specs: &HashMap::new(),
            monad_type_hints: &HashMap::new(),
            deprecations: &HashMap::new(),
            foreign_smid_ceiling,
        };
        run_type_checker_from_blob_core(&opt, None, &baked)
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
