//! Evaluate core
//!
//! This might be by various strategies including delegating to
//! another implementation or interpreting core directly
use crate::{
    common::{
        diagnostic_json::{FrameKind, JsonDiagnostic, JsonFrame, JsonLevel, JsonPos},
        pipe::emit_to_stderr,
        prettify,
        sourcemap::*,
    },
    core::expr::*,
    driver::{
        bytecode_io_run::{inject_world_and_run, io_run_and_render, render_headless_result},
        error::EucalyptError,
        io_common::IoRunError,
        options::{ErrorFormat, EucalyptOptions},
        source::SourceLoader,
        warning_link::TypeWarningLinks,
    },
    eval::{
        error::{curate_trace_with_env, ExecutionError, TRACE_BUDGET},
        machine::intrinsic::{Omission, OmittedValue},
        stg::{self, make_standard_runtime, runtime::Runtime, RenderType, StgSettings},
    },
    export,
};

/// Try to load the pre-compiled prelude blob and return it.
///
/// Returns `None` when:
/// - the blob is unavailable or stale (`cfg(prelude_blob_stale)`)
/// - `--source-prelude` was requested
/// - `EU_SOURCE_PRELUDE=1` is set
pub fn maybe_load_prelude_blob(
    opt: &EucalyptOptions,
) -> Option<crate::eval::stg::blob::PreludeBlob> {
    // Source-prelude override takes priority. The text that `--embed` writes
    // holds the prelude's definitions, which are not in the blob as core.
    if opt.source_prelude
        || opt.quote_embed()
        || std::env::var("EU_SOURCE_PRELUDE").as_deref() == Ok("1")
    {
        return None;
    }

    #[cfg(prelude_blob_ok)]
    {
        let bytes = crate::driver::resources::PRELUDE_BLOB_BYTES;
        match crate::eval::stg::blob::PreludeBlob::from_bytes(bytes) {
            Ok(blob) => Some(blob),
            Err(e) => {
                eprintln!(
                    "{}",
                    opt.error_format().unlocated_line(
                        JsonLevel::Warning,
                        &format!("failed to load prelude blob, falling back to source: {e}")
                    )
                );
                None
            }
        }
    }

    #[cfg(not(prelude_blob_ok))]
    None
}
use codespan_reporting::{
    diagnostic::{Diagnostic, Label},
    files::{Files, SimpleFiles},
    term::{self, termcolor::NoColor},
};
use indexmap::IndexSet;

use std::{io::Write, time::Instant};

use super::statistics::Statistics;

/// Classify a write failure surfacing from the emitter at the driver
/// boundary.
///
/// The document-producing emitters buffer the whole document and write it
/// once at `stream_end`, so this — not an intrinsic — is where a broken pipe
/// or a full disk usually surfaces. A closed pipe becomes
/// `OutputStreamClosed` (a silent exit 0 later); anything else is a real
/// failure and is reported (eu-1tkk.7.25).
fn stream_write_error(error: crate::export::error::RenderError) -> ExecutionError {
    if error.is_broken_pipe() {
        ExecutionError::OutputStreamClosed
    } else {
        ExecutionError::OutputWriteFailed(Smid::default(), error.to_string())
    }
}

/// Classify a write failure from an `eu dump` printing straight to stdout.
///
/// As for rendered output, a closed pipe (`eu dump stg … | head`) becomes
/// `OutputStreamClosed` — a silent exit 0 — and anything else is reported.
fn stdout_dump_error(error: std::io::Error) -> ExecutionError {
    if crate::common::pipe::is_broken_pipe(&error) {
        ExecutionError::OutputStreamClosed
    } else {
        ExecutionError::OutputWriteFailed(Smid::default(), error.to_string())
    }
}

/// The file that `-o` names.
struct OutputFile<'a> {
    path: &'a std::path::Path,
    /// A pipe or a device, which can be opened only once.
    special: Option<std::fs::File>,
}

impl<'a> OutputFile<'a> {
    /// Check that `path` can be written, and leave it as it was: the program
    /// may fail, and what is there by then may be another's.
    fn check(path: &'a std::path::Path) -> std::io::Result<Self> {
        let mut options = std::fs::OpenOptions::new();
        options.write(true);
        let special = match options.clone().create_new(true).open(path) {
            Ok(file) => {
                drop(file);
                // Windows lets a device be created, but not removed.
                let _ = std::fs::remove_file(path);
                None
            }
            // A link to a file that is yet to be made also exists.
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {
                let file = options.create(true).truncate(false).open(path)?;
                let regular = file.metadata().is_ok_and(|m| m.is_file());
                (!regular).then_some(file)
            }
            Err(e) => return Err(e),
        };
        Ok(OutputFile { path, special })
    }

    /// Replace what the file holds with `contents`.
    fn write(self, contents: &[u8]) -> std::io::Result<()> {
        match self.special {
            Some(mut file) => file.write_all(contents),
            None => std::fs::write(self.path, contents),
        }
    }
}

/// Finish the output stream, folding any write failure into `result`.
///
/// A write failure at `stream_end` must not be lost just because evaluation
/// itself succeeded — that is how a truncated file gets reported as success.
/// An error already in `result` wins, being the earlier and more specific
/// failure.
fn finish_stream(
    emitter: &mut dyn crate::eval::emit::Emitter,
    result: Result<Option<u8>, ExecutionError>,
) -> Result<Option<u8>, ExecutionError> {
    match (emitter.stream_end(), result) {
        (Err(e), Ok(_)) => Err(stream_write_error(e)),
        (_, other) => other,
    }
}

/// Convert an `IoRunError` to an `ExecutionError`, using structured variants
/// for user-facing errors and `Panic` for internal machine errors.
fn io_run_error_to_execution(e: IoRunError) -> ExecutionError {
    match e {
        IoRunError::IoNotAllowed(smid) => ExecutionError::IoNotAllowed(smid),
        IoRunError::Fail(smid, msg) => ExecutionError::IoFail(smid, msg),
        IoRunError::Timeout(smid, secs) => ExecutionError::IoTimeout(smid, secs),
        IoRunError::CommandError(smid, msg) => ExecutionError::IoCommandError(smid, msg),
        IoRunError::MachineError(boxed) => *boxed,
    }
}

/// Collect machine, GC, and heap statistics from the bytecode machine after
/// all execution phases (eval, render, IO) have completed.
///
/// Allocation counts come from the shared machine state (see
/// `BytecodeMachine::allocs`) rather than `Metrics`, because they are recorded
/// inside the free `handle_op` dispatch.
fn collect_bytecode_stats(
    machine: &crate::eval::bytecode::BytecodeMachine<'_>,
    stats: &mut Statistics,
) {
    use crate::eval::machine::metrics::ThreadOccupation;

    // GC phase timings
    for (k, v) in machine.clock().report() {
        stats.timings_mut().record(k, v);
    }

    // Machine counters
    stats.set_ticks(machine.metrics().ticks());
    stats.set_allocs(machine.allocs());
    stats.set_max_stack(machine.metrics().max_stack());

    // Heap stats
    let heap_stats = machine.heap_stats();
    stats.set_blocks_allocated(heap_stats.blocks_allocated);
    stats.set_lobs_allocated(heap_stats.lobs_allocated);
    stats.set_blocks_used(heap_stats.used);
    stats.set_blocks_recycled(heap_stats.recycled);
    stats.set_collections_count(heap_stats.collections_count);
    stats.set_peak_heap_blocks(heap_stats.peak_heap_blocks);

    // Aggregate GC timings
    stats.set_total_mark_time(machine.clock().duration(ThreadOccupation::CollectorMark));
    stats.set_total_sweep_time(machine.clock().duration(ThreadOccupation::CollectorSweep));
}

/// Run the prepared core expression and output to selected emitter
/// Run result: statistics and an optional process exit code override.
///
/// The exit code is `Some(130)` when the program was interrupted by
/// SIGINT and `None` for normal completion.
pub struct RunResult {
    pub stats: Statistics,
    pub exit_code: Option<u8>,
}

pub fn run(opt: &EucalyptOptions, loader: SourceLoader) -> Result<RunResult, EucalyptError> {
    run_with_type_findings(opt, loader, TypeWarningLinks::default())
}

/// Run the prepared core expression, carrying the type checker's
/// argument-level findings so that a runtime error blamed on a call the
/// checker already flagged can show which argument was wrong (eu-1tkk.7.40).
///
/// [`run`] is this with no findings — the right thing for every caller that
/// does not run the type checker first (the test harness, the WASM entry
/// point), which then get exactly the diagnostics they got before.
pub fn run_with_type_findings(
    opt: &EucalyptOptions,
    mut loader: SourceLoader,
    type_findings: TypeWarningLinks,
) -> Result<RunResult, EucalyptError> {
    let format = determine_format(opt, &loader);
    let mut stats = Statistics::default();
    // Extract the blob before the loader is consumed by Executor::from().
    // The blob was loaded once in bin/eu.rs and is passed through without
    // a second deserialisation.
    let blob = loader.take_prelude_blob();
    // Capture the source-compiled-prelude path's declared blame table
    // (eu-1tkk.7.12) before `Executor::from(loader)` consumes the loader via
    // `complete()`, which otherwise drops `TranslationUnit::blame` on the
    // floor. On the blob path this is typically empty (the prelude wasn't
    // desugared from source at all); `set_prelude_blob` below merges in the
    // blob's own `blame` table for that path instead.
    let blame_table = loader.blame_table();
    let mut executor = Executor::from(loader);
    executor.source_map.extend_blame_table(blame_table);
    executor.type_findings = type_findings;
    executor.set_prelude_blob(blob);
    let exit_code = executor
        .execute(opt, &mut stats, format)
        .map_err(|e| EucalyptError::Execution(Box::new(e)))?;
    Ok(RunResult { stats, exit_code })
}

/// Determine the output format from options and targets
fn determine_format(opt: &EucalyptOptions, loader: &SourceLoader) -> String {
    let target_format = opt
        .target()
        .and_then(|n| loader.core().target(n))
        .and_then(|t| t.format().as_ref());

    let main_format = loader
        .core()
        .target("main")
        .and_then(|t| t.format().as_ref());

    let opt_format = opt.export_type();

    opt_format
        .or(target_format)
        .or(main_format)
        .unwrap_or(&"yaml".to_string())
        .to_string()
}

pub struct Executor<'a> {
    /// Access to source file text for error reporting
    files: SimpleFiles<String, String>,

    /// SourceMap for references to source locations across all files
    source_map: SourceMap,

    /// Core expression to evaluate
    evaluand: RcExpr,

    /// Overriden output stream
    out: Option<Box<dyn Write + 'a>>,

    /// Error stream
    err: Option<Box<dyn Write + 'a>>,

    /// Pre-compiled prelude blob, loaded once and passed through from
    /// the source loader.  When `Some`, the runtime global table is extended
    /// with pre-compiled prelude `LambdaForm`s and the STG compiler resolves
    /// prelude free variables to `Ref::G` rather than raising `CompileError::FreeVar`.
    prelude_blob: Option<crate::eval::stg::blob::PreludeBlob>,

    /// The blob's per-slot demand signatures, moved out of it once by
    /// `set_prelude_blob` and shared with each compile, rather than copied
    /// for every run (eu-oaz72.92).
    prelude_demand_sigs: crate::eval::stg::compiler::PreludeDemandSignatures,

    /// The blob's per-slot arities, moved out of it once by
    /// `set_prelude_blob` and shared with each compile (eu-oaz72.80).
    prelude_arities: crate::eval::stg::compiler::PreludeArities,

    /// Command-line arguments passed after `--`.
    ///
    /// Used to override the stale `__args` global baked into the blob at
    /// compile time with the actual runtime argument list.
    args: Vec<String>,

    /// Random seed from `--seed`, if provided.
    ///
    /// Used to override the stale `__io` global baked into the blob at
    /// compile time with fresh runtime environment data.
    seed: Option<i64>,

    /// The type checker's argument-level findings, resolved to source
    /// coordinates before the check pass's own `SourceMap` was dropped
    /// (eu-1tkk.7.40).  Empty unless the caller ran the checker.
    type_findings: TypeWarningLinks,

    /// The fields that the run's output left out.
    omissions: IndexSet<Omission>,
}

impl From<SourceLoader> for Executor<'_> {
    fn from(loader: SourceLoader) -> Self {
        let (files, source_map, evaluand, args, seed) = loader.complete();
        let mut executor = Self::new(files, source_map, evaluand);
        executor.args = args;
        executor.seed = seed;
        executor
    }
}

impl<'a> Executor<'a> {
    /// Construct a new Executor, taking ownership of reporting
    /// resources and the evaluand
    pub fn new(
        files: SimpleFiles<String, String>,
        source_map: SourceMap,
        evaluand: RcExpr,
    ) -> Self {
        Executor {
            files,
            source_map,
            evaluand,
            out: None,
            err: None,
            prelude_blob: None,
            prelude_demand_sigs: Default::default(),
            prelude_arities: Default::default(),
            args: Vec::new(),
            seed: None,
            type_findings: TypeWarningLinks::default(),
            omissions: IndexSet::new(),
        }
    }

    /// Attach a pre-compiled prelude blob.
    ///
    /// Called by `run()` after extracting the blob from the `SourceLoader`
    /// (which has already used it to seed the cook `Distributor`).
    /// Must be called before `execute()`.
    ///
    /// Also merges the blob's own `blame` table and `name_to_slot` (as
    /// `slot_to_name`) into `source_map`, so [`SourceMap::classify_frame`]
    /// can classify blob-mode global-slot Smids (eu-1tkk.7.12) the same way
    /// it classifies source-compiled-prelude Smids.
    pub fn set_prelude_blob(&mut self, mut blob: Option<crate::eval::stg::blob::PreludeBlob>) {
        if let Some(ref mut blob) = blob {
            self.prelude_demand_sigs =
                std::sync::Arc::new(std::mem::take(&mut blob.demand_signatures));
            self.prelude_arities = std::sync::Arc::new(std::mem::take(&mut blob.arities));
            self.source_map.extend_blame_table(blob.blame.clone());
            let slot_to_name: std::collections::HashMap<u32, String> = blob
                .name_to_slot
                .iter()
                .map(|(name, &slot)| (slot as u32, name.clone()))
                .collect();
            self.source_map.set_slot_names(slot_to_name);
            // Declaration spans for those same slots (eu-7x0r), so a
            // blob-mode trace frame can cite `[prelude]:line:col`. The
            // prelude *text* is registered lazily, only if a diagnostic is
            // actually rendered — see `ensure_prelude_source_registered`.
            let slot_spans: std::collections::HashMap<u32, codespan::Span> = blob
                .binding_spans
                .iter()
                .enumerate()
                .filter_map(|(slot, span)| {
                    span.map(|(start, end)| (slot as u32, codespan::Span::new(start, end)))
                })
                .collect();
            self.source_map.set_slot_spans(slot_spans);
        }
        self.prelude_blob = blob;
    }

    /// Supply the type checker's argument-level findings, for promotion
    /// into the labels of a runtime error blamed on the same call
    /// (eu-1tkk.7.40). Used by the in-process test runner, which runs the
    /// checker itself (eu-8ke8a).
    pub fn set_type_findings(&mut self, type_findings: TypeWarningLinks) {
        self.type_findings = type_findings;
    }

    /// Provide override streams to capture the output to stdout and stderr
    pub fn capture_output(&mut self, out: Box<dyn Write + 'a>, err: Box<dyn Write + 'a>) {
        self.out = Some(out);
        self.err = Some(err);
    }

    /// Write diagnostic messages recorded during a run (e.g. `EXPECT
    /// FAILED` from `__EXPECT`, via `IntrinsicMachine::record_diagnostic`)
    /// to the active error sink: the captured buffer if `capture_output`
    /// installed one (so the test harness's evidence.yaml can see them),
    /// else the process stderr — mirroring where `diagnose()` sends
    /// execution-error output (eu-ntwg.2).
    ///
    /// Takes `err` by explicit field reference (not `&mut self`) so it can
    /// be called while another field (e.g. `self.out`, borrowed by the
    /// still-live output emitter) is also mutably borrowed.
    fn flush_diagnostics(err: &mut Option<Box<dyn Write + 'a>>, messages: Vec<String>) {
        for msg in messages {
            if let Some(err) = err {
                let _ = writeln!(err, "{msg}");
            } else {
                eprintln!("{msg}");
            }
        }
    }

    /// Use the STG machine
    pub fn execute(
        &mut self,
        opt: &EucalyptOptions,
        stats: &mut Statistics,
        format: String,
    ) -> Result<Option<u8>, ExecutionError> {
        let result = self.try_execute(opt, stats, format);
        self.warn_of_omissions(opt.error_format());
        self.diagnose(result, opt.error_format(), opt.debug_trace())
    }

    /// Execute using the STG machine
    fn try_execute(
        &mut self,
        opt: &EucalyptOptions,
        stats: &mut Statistics,
        format: String,
    ) -> Result<Option<u8>, ExecutionError> {
        // Output for a file is kept in memory until the run has succeeded, so
        // a failed run leaves what the file held before.
        let Some(outfile) = opt.output().filter(|_| self.out.is_none()) else {
            let mut output: Box<dyn Write + '_> = match self.out.take() {
                Some(out) => out,
                None => Box::new(std::io::stdout()),
            };
            return self.evaluate_to(opt, stats, format, output.as_mut());
        };
        let mut rendered: Vec<u8> = Vec::new();
        // An `eu dump` prints to standard output, not to the file.
        if opt.inspects_ir() {
            return self.evaluate_to(opt, stats, format, &mut rendered);
        }
        let write_error = |e: std::io::Error| {
            if crate::common::pipe::is_broken_pipe(&e) {
                return ExecutionError::OutputStreamClosed;
            }
            ExecutionError::OutputWriteFailed(
                Smid::default(),
                format!("{}: {e}", outfile.display()),
            )
        };
        // Checked first, so that a path that cannot be written is found before
        // the program has any effect.
        let file = OutputFile::check(outfile).map_err(write_error)?;
        let exit_code = self.evaluate_to(opt, stats, format, &mut rendered)?;
        file.write(&rendered).map_err(write_error)?;
        Ok(exit_code)
    }

    /// Evaluate, and render the result in `format` to `output`.
    fn evaluate_to(
        &mut self,
        opt: &EucalyptOptions,
        stats: &mut Statistics,
        format: String,
        output: &mut dyn Write,
    ) -> Result<Option<u8>, ExecutionError> {
        let mut emitter = export::create_emitter(&format, output)
            .ok_or_else(|| ExecutionError::UnknownFormat(format.to_string()))?;

        // ── Pre-compiled prelude blob path ────────────────────────────────────
        // The blob was loaded once in `bin/eu.rs` (or `eval::run()`) and stored
        // on this executor via `set_prelude_blob()`.  Use it to populate the
        // runtime global table and inject the prelude name→slot map into the
        // STG compiler so that free prelude references resolve to Ref::G.
        let mut rt = make_standard_runtime(&mut self.source_map)?;

        if let Some(ref b) = self.prelude_blob {
            // Build a slot-ordered name list from name_to_slot (name → slot index).
            let mut names = vec![String::new(); b.binding_entries.len()];
            for (name, &slot) in &b.name_to_slot {
                if slot < names.len() {
                    names[slot] = name.clone();
                }
            }
            rt.set_prelude_bindings(
                b.nodes.clone(),
                b.forms_pool.clone(),
                b.binding_entries.clone(),
                names,
            );

            // Override the stale __args and __io globals baked into the blob
            // at compile time with freshly-constructed runtime values.
            //
            // The blob compiles these pseudoblocks once with empty/default
            // values.  At runtime the actual argument list and environment must
            // be substituted so that `io.args`, `io.RANDOM_SEED`,
            // `io.epoch-time`, and `io.env` reflect the current invocation.
            let override_settings = stg::StgSettings {
                generate_annotations: false,
                suppress_updates: false,
                suppress_inlining: true,
                suppress_optimiser: false,
                render_type: stg::RenderType::Headless,
                prelude_globals: Some(b.name_to_slot.clone()),
                ..Default::default()
            };

            if let Some(&args_slot) = b.name_to_slot.get("__args") {
                let args_expr = crate::driver::io::create_args_pseudoblock(&self.args);
                if let Ok(stg_syn) = stg::compile(&override_settings, args_expr, rt.as_ref()) {
                    rt.set_prelude_slot_override(
                        args_slot,
                        stg::syntax::LambdaForm::thunk(stg_syn),
                    );
                }
            }

            if let Some(&io_slot) = b.name_to_slot.get("__io") {
                // Inspection-only invocations (`eu dump runtime`/`stg`) print
                // the runtime globals, which include this overridden `__io`
                // slot.  Use a sanitised (empty-env) pseudoblock so the real
                // process environment is never embedded in dump output; eval
                // (`opt.run()`) still substitutes the live environment.
                let io_expr = if opt.inspects_ir() {
                    crate::driver::io::create_io_pseudoblock_deterministic()
                } else {
                    crate::driver::io::create_io_pseudoblock(self.seed)
                };
                if let Ok(stg_syn) = stg::compile(&override_settings, io_expr, rt.as_ref()) {
                    rt.set_prelude_slot_override(io_slot, stg::syntax::LambdaForm::thunk(stg_syn));
                }
            }
        }

        if opt.dump_runtime() {
            writeln!(std::io::stdout(), "{}", prettify::prettify(rt.as_ref()))
                .map_err(stdout_dump_error)?;
            Ok(None)
        } else {
            // Always compile in headless mode so that IO constructors can
            // yield to the io-run driver rather than being passed to
            // RENDER_DOC.
            //
            // After the first run we inspect the result:
            //
            // • IO yield directly → run the io-run loop.
            //
            // • Normal termination, WHNF is a function (arity > 0) → inject
            //   the world token and re-run.  If this yields IO, run the
            //   io-run loop; otherwise the program is erroneous.
            //
            // • Normal termination, WHNF is a data value (arity = 0) → the
            //   program is a plain document.  Build RENDER_DOC on the
            //   existing heap and re-run the same machine — one compile,
            //   one machine, no GC hazard.
            let mut stg_settings = StgSettings {
                render_type: RenderType::Headless,
                lambda_annotations: std::sync::Arc::new(
                    self.source_map.lone_anaphor_annotations().clone(),
                ),
                ..opt.stg_settings().clone()
            };

            // Inject prelude global slot map from blob so the STG compiler can
            // resolve free variable references to prelude names as Ref::G.
            if let Some(ref b) = self.prelude_blob {
                stg_settings.prelude_globals = Some(b.name_to_slot.clone());
                // The demand signatures derived for each prelude global when
                // the blob was built, by slot (eu-oaz72.77).
                stg_settings.prelude_demand_sigs = self.prelude_demand_sigs.clone();
                // And the arity of each, which decides `DirectApp`
                // dispatch (eu-oaz72.80).
                stg_settings.prelude_arities = self.prelude_arities.clone();
            }

            // Run demand analysis on the core expression before STG compile.
            // In blob mode the program's calls of prelude globals take the
            // signatures derived for them, as source mode's analysis of
            // prelude and program together sees them (eu-oaz72.92).
            if !stg_settings.suppress_demand_analysis {
                let t = Instant::now();
                let prelude = self.prelude_blob.as_ref().map(|b| {
                    crate::core::analyse_demand::PreludeSignatures {
                        name_to_slot: &b.name_to_slot,
                        sigs: &self.prelude_demand_sigs,
                    }
                });
                let (annotated, _signatures) =
                    crate::core::analyse_demand::analyse_demands_with_prelude(
                        &self.evaluand,
                        prelude,
                    );
                self.evaluand = annotated;
                stats.timings_mut().record("demand-analysis", t.elapsed());
            }

            // Re-flatten nested Let/LetRec scopes after demand analysis.
            // SCC splitting decomposes LetRec into chains of nested scopes
            // for precise demand analysis; this pass merges them back into
            // single scopes (single EnvFrame at runtime) while preserving
            // the per-binding demand annotations.
            {
                let t = Instant::now();
                self.evaluand = crate::core::reflatten::reflatten(&self.evaluand);
                stats.timings_mut().record("reflatten", t.elapsed());
            }

            if opt.dump_reflatten() {
                if opt.quote_debug() {
                    writeln!(std::io::stdout(), "{:#?}", self.evaluand)
                } else {
                    let pretty = crate::common::prettify::prettify(&self.evaluand);
                    writeln!(std::io::stdout(), "{pretty}")
                }
                .map_err(stdout_dump_error)?;
                return Ok(None);
            }

            let syn = {
                let t = Instant::now();
                let syn = stg::compile(&stg_settings, self.evaluand.clone(), rt.as_ref())?;
                stats.timings_mut().record("stg-compile", t.elapsed());
                syn
            };

            if opt.dump_stg() {
                writeln!(std::io::stdout(), "{}", prettify::prettify(&*syn))
                    .map_err(stdout_dump_error)?;
                Ok(None)
            } else {
                // The bytecode engine (BV1). Compile headless (`syn` above is
                // already the headless compile) so IO constructors yield to the
                // bytecode io-run driver rather than being consumed by a
                // RENDER_DOC wrapper. After the first run the result is handled
                // in three cases: a direct IO yield, a terminated IO function
                // (inject world), or a plain document (RENDER_DOC in place).
                // BV5 (eu-amp9): when the blob carries a pre-encoded prelude
                // BytecodeProgram, run straight off it — append only the user
                // program root and the per-invocation __args/__io override
                // globals — instead of re-encoding every prelude and intrinsic
                // global on this run. When absent (source-prelude fallback or a
                // pre-BV5 blob), encode the whole program from STG as before.
                let embedded = self.prelude_blob.as_ref().and_then(|b| b.bytecode.as_ref());

                let (prog, root, gforms) = match embedded {
                    Some(image) => {
                        let mut gforms = image.global_forms.clone();
                        let overrides = rt.prelude_global_overrides();
                        let (prog, root) = crate::eval::bytecode::encode_overrides_and_root(
                            &image.program,
                            &overrides,
                            &mut gforms,
                            &syn,
                        );
                        (prog, root, gforms)
                    }
                    None => {
                        let globals = rt.globals();
                        crate::eval::bytecode::encode(&syn, &globals)
                    }
                };
                // Refuse a program whose code buffer overruns the 32-bit
                // code-offset space rather than handing the VM corrupt,
                // truncated offsets that decode as an invalid opcode
                // (eu-2sa6.11).
                crate::eval::bytecode::ensure_code_fits(&prog)?;
                emitter.stream_start().map_err(stream_write_error)?;
                let heap_mib = stg_settings.heap_limit_mib.unwrap_or(0);
                let mut m = crate::eval::bytecode::BytecodeMachine::new(
                    prog,
                    root,
                    &gforms,
                    rt.intrinsics(),
                    emitter,
                    heap_mib,
                    stg_settings.test_mode,
                )?;
                m.set_user_location_mask(self.source_map.user_location_mask());
                if opt.profile() {
                    m.enable_profiler(opt.profile_folded().is_some());
                }
                let t_exec = Instant::now();
                let ret = m.run(None);
                stats
                    .timings_mut()
                    .record("bytecode-eval", t_exec.elapsed());

                // A command's output is read outside the managed heap, so the
                // heap limit is applied to it here (0 is no limit).
                let output_limit = (heap_mib > 0).then(|| heap_mib.saturating_mul(1 << 20));

                let result = if ret.is_ok() {
                    if m.io_yielded() {
                        let t_io = Instant::now();
                        let io_result = io_run_and_render(&mut m, opt.allow_io, output_limit)
                            .map_err(io_run_error_to_execution);
                        stats.timings_mut().record("io-run", t_io.elapsed());
                        io_result
                    } else {
                        // Terminated without yielding: try world injection to
                        // handle IO functions, else render as a plain document.
                        let io_yielded =
                            inject_world_and_run(&mut m).map_err(io_run_error_to_execution);
                        match io_yielded {
                            Ok(true) => {
                                let t_io = Instant::now();
                                let io_result =
                                    io_run_and_render(&mut m, opt.allow_io, output_limit)
                                        .map_err(io_run_error_to_execution);
                                stats.timings_mut().record("io-run", t_io.elapsed());
                                io_result
                            }
                            Ok(false) => {
                                let t_render = Instant::now();
                                let render_result = render_headless_result(&mut m)
                                    .map_err(io_run_error_to_execution);
                                stats
                                    .timings_mut()
                                    .record("bytecode-render", t_render.elapsed());
                                render_result
                            }
                            Err(e) => Err(e),
                        }
                    }
                } else {
                    ret.map(|_| None)
                };
                let result = finish_stream(m.take_emitter().as_mut(), result);

                // Collect machine/GC statistics from all execution phases,
                // even on error (e.g. Interrupted), so that -S output is
                // available.
                collect_bytecode_stats(&m, stats);

                self.omissions = m.take_omissions();
                let mut diagnostics = m.take_diagnostics();
                // Outside test mode a recorded message is always followed by
                // the assertion error that says the same, so the JSON form
                // leaves the plain-text line out.
                if *opt.error_format() == ErrorFormat::Json && !stg_settings.test_mode {
                    diagnostics.clear();
                }

                // `--profile` (eu-oaz72.37): report even on error, like -S,
                // so an interrupted or failing run still shows where its
                // time went.
                if let Some(profiler) = m.profiler() {
                    Self::register_prelude_source(
                        self.prelude_blob.is_some(),
                        &mut self.files,
                        &mut self.source_map,
                    );
                    diagnostics.push(profiler.report(
                        &self.source_map,
                        &self.files,
                        opt.profile_top(),
                    ));
                    if let Some(path) = opt.profile_folded() {
                        let folded = profiler.folded_report(&self.source_map, &self.files);
                        if let Err(e) = std::fs::write(path, folded) {
                            diagnostics.push(opt.error_format().unlocated_line(
                                JsonLevel::Warning,
                                &format!(
                                    "could not write folded stacks to {}: {e}",
                                    path.display()
                                ),
                            ));
                        }
                    }
                }
                Self::flush_diagnostics(&mut self.err, diagnostics);

                result
            }
        }
    }

    /// Warn of each field that the output left out and that its author meant
    /// to see: an IO action that nothing performed, and a function that a YAML
    /// file gives with an `!eu` tag. Other functions are left out silently.
    fn warn_of_omissions(&mut self, error_format: &ErrorFormat) {
        for Omission { key, smid, value } in std::mem::take(&mut self.omissions) {
            let (message, help) = match value {
                OmittedValue::IoAction => (
                    format!("the IO action '{key}' was not performed, so the output leaves it out"),
                    "eu performs only the action that a program, a target or '-e' gives: evaluate \
                     this one with '-e', or use its result in an ':io' block",
                ),
                OmittedValue::Function if self.source_map.is_embedded(smid) => (
                    format!("the '!eu' value '{key}' is a function, so the output leaves it out"),
                    "apply it to its arguments, or define it with '!eu::fn' for other values \
                     to use",
                ),
                OmittedValue::Function => continue,
            };
            let labels = self
                .source_map
                .source_info_for_smid(smid)
                .and_then(|info| info.file.zip(info.span))
                .map(|(file, span)| {
                    // The span of a declaration's value takes in the space
                    // before it.
                    let (start, end) = (span.start().to_usize(), span.end().to_usize());
                    let text = self.files.source(file).ok().and_then(|t| t.get(start..end));
                    let space = text.map_or(0, |t| t.len() - t.trim_start().len());
                    Label::primary(file, start + space..end)
                })
                .into_iter()
                .collect();
            let diagnostic = Diagnostic::warning()
                .with_message(message)
                .with_labels(labels)
                .with_notes(vec![format!("help: {help}")]);
            match error_format {
                ErrorFormat::Human => self.diagnose_to_stderr(&diagnostic),
                ErrorFormat::Json => {
                    let json =
                        JsonDiagnostic::from_diagnostic(&diagnostic, &self.files, &self.source_map);
                    self.write_json_to_stderr(&json);
                }
            }
        }
    }

    /// Print any errors as diagnoses to stderr
    ///
    /// `debug_trace` selects between the default curated trace (design
    /// spec §4.3: classify → drop transparent → collapse recursion → keep
    /// user+boundary → budget, eu-1tkk.7.12) and the raw, uncurated
    /// continuation-stack dump behind `--debug-trace`.
    fn diagnose(
        &mut self,
        result: Result<Option<u8>, ExecutionError>,
        error_format: &ErrorFormat,
        debug_trace: bool,
    ) -> Result<Option<u8>, ExecutionError> {
        match result {
            Err(ref e) if e.is_interrupted() => {
                eprintln!("\nInterrupted (Ctrl-C) — partial statistics follow");
                Ok(Some(130))
            }
            // The reader of our output stopped listening — `eu … | head`,
            // `| less` then quitting. That is not a failure: exit 0 with
            // nothing on stderr. Exit 0 rather than 141 because we caught
            // the condition rather than dying of the signal, and 141 would
            // fail any pipeline running under `set -o pipefail` for what is
            // a normal event (eu-1tkk.7.25).
            //
            // Only `OutputStreamClosed` takes this path. Every other write
            // failure — a full disk, a read-only target — is a real error
            // and falls through to be reported below; silently succeeding
            // on those would be worse than the panic this replaced, because
            // the user would believe a truncated file was complete.
            Err(ref e) if e.is_output_stream_closed() => Ok(Some(0)),
            Err(e) => {
                self.ensure_prelude_source_registered();
                match error_format {
                    ErrorFormat::Human => {
                        let mut diagnostic =
                            e.to_diagnostic_with_source(&self.source_map, &self.files);
                        self.promote_type_findings(&e, &mut diagnostic);

                        let mut notes = vec![];

                        if let Some(trace) = e.stack_trace() {
                            let stack_trace = if debug_trace {
                                self.source_map.format_trace(trace, &self.files)
                            } else {
                                let curated = curate_trace_with_env(
                                    trace,
                                    e.env_trace().unwrap_or_default(),
                                    &self.source_map,
                                    TRACE_BUDGET,
                                );
                                self.source_map
                                    .format_curated_trace(&curated.frames, &self.files)
                            };
                            if !stack_trace.is_empty() {
                                notes.push(format!(
                                    "while evaluating (outermost first):\n{stack_trace}"
                                ));
                            }
                        }

                        diagnostic = diagnostic.with_notes(notes);

                        self.diagnose_to_stderr(&diagnostic);
                    }
                    ErrorFormat::Json => {
                        let json = self.error_to_json(&e, debug_trace);
                        self.write_json_to_stderr(&json);
                    }
                }

                Err(e)
            }
            Ok(code) => Ok(code),
        }
    }

    /// Register the prelude source text so blob-mode trace frames can cite a
    /// `[prelude]:line:col` location (eu-7x0r).
    ///
    /// On the blob path the prelude is never loaded, so its text is absent
    /// from `files` and `PreludeBlob::binding_spans` has no file to be a span
    /// *in*. The text is embedded in the binary either way, so registering it
    /// costs only a string clone plus codespan's line index — paid once, and
    /// only when a diagnostic is actually being rendered, so the happy path
    /// is untouched. Marked as a resource file (via
    /// `SourceMap::set_prelude_file`), so it can never be mistaken for user
    /// code when a primary error location is chosen.
    ///
    /// A no-op on the source-compiled path (no blob) and after the first
    /// call.
    fn ensure_prelude_source_registered(&mut self) {
        Self::register_prelude_source(
            self.prelude_blob.is_some(),
            &mut self.files,
            &mut self.source_map,
        );
    }

    /// [`Self::ensure_prelude_source_registered`] over explicit fields, for
    /// a caller that holds another field borrowed (the `--profile` report,
    /// rendered while the output emitter still borrows `self.out`).
    fn register_prelude_source(
        has_blob: bool,
        files: &mut SimpleFiles<String, String>,
        source_map: &mut SourceMap,
    ) {
        if !has_blob || source_map.has_prelude_file() {
            return;
        }
        let resources = crate::driver::resources::Resources::default();
        let Some(text) = resources.get("prelude") else {
            return;
        };
        let name = crate::syntax::input::Locator::Resource("prelude".to_string()).to_string();
        let file_id = files.add(name, text.clone());
        source_map.set_prelude_file(file_id);
    }

    /// Add the type checker's argument-level findings for the call this error
    /// is blamed on, as secondary labels (eu-1tkk.7.40).
    ///
    /// The primary label stays exactly where the error placed it; what this
    /// adds is a caret on each argument the checker had already flagged at
    /// that same call, carrying the checker's own `expected …, found …` text.
    /// The error otherwise describes the failure in terms of the callee's
    /// internals and never points at the argument responsible.
    ///
    /// Two kinds of location count as "this call": the error's own primary
    /// label, and each frame of the curated stack trace — the calls actually
    /// pending when the error was raised, and the very frames printed below
    /// the message, so nothing is cited that the reader cannot already see.
    /// In both cases the span must be *byte-identical* to the call the warning
    /// was raised against; see [`crate::driver::warning_link`] on why the match
    /// is this narrow.
    fn promote_type_findings(&self, error: &ExecutionError, diag: &mut Diagnostic<usize>) {
        use codespan_reporting::diagnostic::{Label, LabelStyle};

        if self.type_findings.is_empty() {
            return;
        }

        // Candidate call sites, in the order they should be considered.
        let mut sites: Vec<(usize, usize, usize)> = diag
            .labels
            .iter()
            .filter(|l| l.style == LabelStyle::Primary)
            .map(|l| (l.file_id, l.range.start, l.range.end))
            .collect();

        if let Some(stack) = error.stack_trace() {
            let curated = curate_trace_with_env(
                stack,
                error.env_trace().unwrap_or_default(),
                &self.source_map,
                TRACE_BUDGET,
            );
            for (smid, _) in &curated.frames {
                if let Some((file, span)) = self
                    .source_map
                    .source_info_for_smid(*smid)
                    .and_then(|info| info.file.zip(info.span))
                {
                    sites.push((file, span.start().to_usize(), span.end().to_usize()));
                }
            }
        }

        // Never double up on a caret the diagnostic already has.
        let existing: Vec<(usize, usize, usize)> = diag
            .labels
            .iter()
            .map(|l| (l.file_id, l.range.start, l.range.end))
            .collect();

        let mut added: Vec<(usize, usize, usize, String)> = Vec::new();
        for (file_id, start, end) in sites {
            let Ok(file_name) = self.files.name(file_id) else {
                continue;
            };
            for (span, message) in self
                .type_findings
                .findings_for_call(&file_name, (start, end))
            {
                if existing.contains(&(file_id, span.0, span.1)) {
                    continue;
                }
                let entry = (file_id, span.0, span.1, message);
                if !added.contains(&entry) {
                    added.push(entry);
                }
            }
        }

        for (file_id, start, end, message) in added {
            diag.labels
                .push(Label::secondary(file_id, start..end).with_message(message));
        }

        self.promote_uncallable_origin(error, diag);
    }

    /// For a "not callable" error, point at the operand the called value came
    /// from, when the type checker found it passed where a function is
    /// expected (eu-cro39).
    ///
    /// Laziness can call such a value far from where it was supplied — the
    /// error is blamed on the eventual call, perhaps on another line — so the
    /// operand is added as a secondary label, with the section hint when it
    /// is a parenthesised negative number.  Only an error raised outside the
    /// user's files, inside the library code the value was passed to, is
    /// traced; see [`TypeWarningLinks::uncallable_origin`] for when an
    /// operand qualifies.
    fn promote_uncallable_origin(&self, error: &ExecutionError, diag: &mut Diagnostic<usize>) {
        use codespan_reporting::diagnostic::Label;

        let mut inner = error;
        while let ExecutionError::Traced(wrapped, _) = inner {
            inner = wrapped;
        }
        let ExecutionError::NotCallable(raised_at, type_name, value) = inner else {
            return;
        };
        // A value called where the user wrote the call (`n(1)`) needs no
        // pointer elsewhere; only one handed to library code and called
        // there, such as the composition `;` builds, is traced back.
        let raised_in_user_code = self
            .source_map
            .source_info_for_smid(*raised_at)
            .and_then(|info| info.file)
            .is_some_and(|file| self.source_map.is_user_file(file));
        if raised_in_user_code {
            return;
        }
        let Some((file_name, origin)) = self
            .type_findings
            .uncallable_origin(type_name, value.as_deref())
        else {
            return;
        };
        let Some(file_id) = (0..)
            .map_while(|id| self.files.name(id).ok().map(|name| (id, name)))
            .find_map(|(id, name)| (name == file_name).then_some(id))
        else {
            return;
        };
        let range = origin.operand.0..origin.operand.1;
        if diag
            .labels
            .iter()
            .any(|l| l.file_id == file_id && l.range == range)
        {
            return;
        }
        diag.labels
            .push(Label::secondary(file_id, range).with_message(origin.label));
        if let Some(hint) = origin.hint {
            diag.notes.push(format!("hint: {hint}"));
        }
    }

    /// Print a diagnostic to stderr
    fn diagnose_to_stderr(&mut self, diag: &Diagnostic<usize>) {
        let config = codespan_reporting::term::Config::default();
        match self.err {
            None => emit_to_stderr(&self.files, diag),
            Some(ref mut err) => {
                term::emit(&mut NoColor::new(err.as_mut()), &config, &self.files, diag)
                    .expect("failed to write diagnostic to buffer");
            }
        }
    }

    /// Build the curated, outermost-first frame trace from a stack trace,
    /// mirroring the filtering in [`SourceMap::format_trace`]: a frame is kept
    /// only when it has a user-visible name (intrinsic display name or
    /// annotation) or a source snippet; internal machinery is dropped.
    ///
    /// Frame classification comes from [`SourceMap::classify_frame`] — the
    /// same declared-blame lookup the human path uses — and, unless
    /// `debug_trace` is set, the sequence is curated by
    /// [`curate_trace_with_env`] first (transparent plumbing dropped,
    /// recursion collapsed, boundary recovered, budget applied), so the JSON
    /// `trace` and the human `while evaluating (outermost first):` note
    /// describe the same frames (eu-1tkk.7.12).
    fn json_trace(&self, trace: &[Smid], env: &[Smid], debug_trace: bool) -> Vec<JsonFrame> {
        let classified: Vec<(Smid, FrameKind)> = if debug_trace {
            trace
                .iter()
                .map(|&smid| (smid, self.source_map.classify_frame(smid)))
                .collect()
        } else {
            curate_trace_with_env(trace, env, &self.source_map, TRACE_BUDGET).frames
        };

        let mut frames: Vec<JsonFrame> = classified
            .iter()
            .filter_map(|&(smid, kind)| {
                // Frame resolution and naming are shared with the human
                // renderer, so the JSON and human traces describe the same
                // frames by the same names (eu-cefl).
                let info = self.source_map.trace_frame_info(smid)?;
                let name = SourceMap::trace_frame_name(&info, &self.files)?;

                let pos = match (info.file, info.span) {
                    (Some(file), Some(span)) => JsonPos::resolve(
                        file,
                        span.start().to_usize(),
                        &self.files,
                        &self.source_map,
                    ),
                    _ => JsonPos::synthetic(),
                };

                Some(JsonFrame {
                    name: Some(name),
                    pos,
                    kind,
                })
            })
            .collect();

        // Read outermost-first (the VM yields innermost-first), matching
        // format_trace's conventional ordering.
        frames.reverse();
        frames
    }

    /// Convert an execution error to a structured JSON diagnostic.
    ///
    /// This shares the human renderer's location logic: it derives the primary
    /// position and labels from [`ExecutionError::to_diagnostic`] — the same
    /// selection (user-file own Smid, else first user Smid in the env trace,
    /// then the stack trace) — rather than resolving `source_info(error)` alone.
    /// The two paths converge so that a plausible-but-wrong location cannot
    /// diverge between them.
    fn error_to_json(&self, error: &ExecutionError, debug_trace: bool) -> JsonDiagnostic {
        // Reuse the human path's diagnostic wholesale so that message, primary
        // label, and secondary labels come from exactly the same selection —
        // including the type checker's promoted argument findings (eu-1tkk.7.40).
        let mut diagnostic = error.to_diagnostic_with_source(&self.source_map, &self.files);
        self.promote_type_findings(error, &mut diagnostic);

        // Structured trace from the same stack trace the human note renders.
        let trace = error
            .stack_trace()
            .map(|t| self.json_trace(t, error.env_trace().unwrap_or_default(), debug_trace))
            .unwrap_or_default();

        // `code` comes straight from the diagnostic's `code` field
        // (`ExecutionError::code()` sets it via `with_code` in
        // `to_diagnostic`), so the JSON path and the human header are always
        // in sync.
        JsonDiagnostic {
            trace,
            ..JsonDiagnostic::from_diagnostic(&diagnostic, &self.files, &self.source_map)
        }
    }

    /// Write JSON error to stderr
    fn write_json_to_stderr(&mut self, json: &JsonDiagnostic) {
        let output = json.to_line();
        match self.err {
            None => {
                eprintln!("{output}");
            }
            Some(ref mut err) => {
                writeln!(err, "{output}").expect("failed to write JSON error to buffer");
            }
        }
    }
}
