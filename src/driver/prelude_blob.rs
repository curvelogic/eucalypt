//! Build the pre-compiled prelude blob (`lib/prelude.blob`).
//!
//! This is the ahead-of-time counterpart of the path that compiles the
//! prelude from source on each run ([`super::prepare`] and [`super::eval`]).
//! `cargo xtask prelude-compile` calls [`build_prelude_blob`] and writes the
//! result; `build.rs` embeds the file when it is fresh, and
//! `super::eval::maybe_load_prelude_blob` loads it.
//!
//! ## How the blob is generated
//!
//! 1. Hash the inputs, this file included, for the freshness check.
//! 2. Load `lib/prelude.eu` through the front end (parse → desugar → merge →
//!    cook → hoist → fuse), extracting `OperatorInfo` before cook strips
//!    `Meta` wrappers.
//! 3. Type-check the prelude as a build-time sanity pass (warnings only — not
//!    baked into the blob).
//! 4. Peel the merged `Let` expression back into individual `(name, body)` pairs
//!    using `open_let_scope_full`, converting `Var::Bound` intra-prelude
//!    references back to `Var::Free(name)`, and collect those the user's
//!    program may inline.
//! 5. Build `name_to_slot` from the peeled binding order, with each slot's
//!    demand signature and arity.
//! 6. Compile each binding body independently with `prelude_globals` set so that
//!    `Var::Free("name")` → `Ref::G(INTRINSIC_COUNT + slot)`, and wrap each
//!    compiled `Rc<StgSyn>` as a `LambdaForm::Thunk`.
//! 7. Flatten all lambda form bodies into a shared `ArenaStgSyn` node pool.
//! 8. Pre-encode the bytecode image.
//! 9. Encode the desugared unit cores and the blame table.
//! 10. Assemble the `PreludeBlob`.
//!
//! The blob's bytes depend only on the files under the workspace root that
//! the freshness hash covers: two builds of the same tree are identical.
//! What this file does shapes the blob, so it is itself one of those files
//! ([`PRELUDE_BUILD_PATH`]).

use std::{
    collections::{HashMap, HashSet},
    path::Path,
};

use thiserror::Error;

use crate::{
    common::{
        diagnostic_json::FrameKind,
        sourcemap::{HasSmid, Smid, SourceMap},
    },
    core::{
        analyse_demand::{
            derive_top_level_signatures, DemandAnalyser, DemandSignature, PreludeSignatures,
        },
        desugar::desugarer::MonadSpec,
        expr::{close_let_scope, open_let_scope_full, Expr, LetType, RcExpr},
        inline::{
            reduce::{self, pre_expand_blob_inlines},
            tag::{all_free_vars_in_set_with_self, tag_combinators_named},
        },
        metadata::BlameSpec,
        reflatten::reflatten,
        transform::fuse,
        typecheck::check::type_check,
        verify::closed::verify_prelude_closed,
    },
    driver::{error::EucalyptError, source::SourceLoader, unit_interface::OperatorInfo},
    eval::{
        bytecode::encode_prelude,
        stg::{
            arena::{ArenaLambdaForm, ArenaStgSyn, StgArena},
            arity::prelude_arities,
            blob::{PreludeBlob, PreludeBytecodeImage},
            compile_named, make_standard_runtime,
            runtime::Runtime,
            syntax::LambdaForm,
            wire_format::{
                blob_source_hash, read_front_end_sources, read_stg_sources, DEMAND_ANALYSIS_PATHS,
                INTRINSIC_TABLE_PATH, PRELUDE_SOURCE_PATH,
            },
            RenderType, StgSettings,
        },
    },
    syntax::input::{Input, Locator},
};

#[cfg(doc)]
use crate::eval::stg::wire_format::PRELUDE_BUILD_PATH;

/// Why the prelude blob could not be built.
#[derive(Debug, Error)]
pub enum PreludeBuildError {
    /// The prelude refers to a name that nothing defines. The field is the
    /// rendered diagnostic, which points at the prelude source.
    #[error("prelude uses a name it does not define\n{0}")]
    UnresolvedName(String),
    /// One stage of the build failed.
    #[error("{stage}")]
    Stage {
        /// What was being done.
        stage: String,
        /// The stage's own error.
        source: Box<dyn std::error::Error + Send + Sync>,
    },
}

/// Name the build stage in an error raised by it.
trait StageResult<T> {
    fn stage<S: Into<String>>(self, stage: impl FnOnce() -> S) -> Result<T, PreludeBuildError>;
}

impl<T, E: Into<Box<dyn std::error::Error + Send + Sync>>> StageResult<T> for Result<T, E> {
    fn stage<S: Into<String>>(self, stage: impl FnOnce() -> S) -> Result<T, PreludeBuildError> {
        self.map_err(|e| PreludeBuildError::Stage {
            stage: stage().into(),
            source: e.into(),
        })
    }
}

/// A freshly built blob, with what the caller should report about it.
#[derive(Debug)]
pub struct PreludeBuild {
    /// The blob, ready to serialise.
    pub blob: PreludeBlob,
    /// How many warnings the type checker gave for the prelude. They do not
    /// change the blob.
    pub type_warnings: usize,
}

/// Compile `lib/prelude.eu` under `workspace_root` into a [`PreludeBlob`].
///
/// Reads the prelude, `build-meta.yaml` and the hashed sources from disk
/// rather than from the resources compiled into this binary, and writes
/// nothing. `progress` is given one line of text for each figure worth
/// reporting.
pub fn build_prelude_blob(
    workspace_root: &Path,
    progress: &mut dyn FnMut(&str),
) -> Result<PreludeBuild, PreludeBuildError> {
    // ── 1. Hash the blob's inputs ─────────────────────────────────────────────
    let source_hash = hash_inputs(workspace_root)?;

    // ── 2. Run the front-end pipeline ────────────────────────────────────────
    let FrontEnd {
        loader,
        prelude_locator,
        desugared_unit_cores,
        operators,
        monad_specs,
        monad_type_hints,
    } = run_front_end(workspace_root, progress)?;

    // ── 3. Type-check as a sanity pass over the prelude source ────────────────
    //
    // Not baked into the blob (eu-2sa6.20 removed `PreludeBlob::type_summary`,
    // the only consumer of a captured `PreludeSummary` here) — this just
    // surfaces prelude authoring mistakes as build-time diagnostics.
    let core_expr = loader.core().expr.clone();
    let (tc_warnings, _) = type_check(&core_expr);
    let type_warnings = tc_warnings.len();

    // Blame classifications declared on prelude combinators (eu-1tkk.7.11).
    //
    // `desugar_phase_blame` is read from the desugared unit's side channel
    // (`TranslationUnit::blame`, populated by `Desugarer::record_blame` —
    // metadata's `blame` key is desugar-phase-only and does not survive as
    // runtime `Expr::Meta`, so it cannot be re-extracted from `core_expr`
    // here). Independent of `generate_annotations`/Smid generation
    // entirely: this is plain desugar-time metadata, captured before the
    // STG-compile step below (which runs with `generate_annotations:
    // false`) even begins.
    let desugar_phase_blame = loader.core().blame.clone();
    progress(&format!(
        "blame classifications declared: {}",
        desugar_phase_blame.len()
    ));

    // Deprecations declared on prelude-side declarations (eu-1tkk.2).
    //
    // Same desugar-phase side channel as `blame` above, and captured for the
    // same reason: `deprecated` metadata is consumed by
    // `Desugarer::record_deprecation` and does not survive as runtime
    // `Expr::Meta`, so the baked `desugared_unit_cores` cannot supply it.
    // Baking it lets `run_type_checker_from_blob_core` report a prelude
    // deprecation on the evaluate path, which is what users actually run;
    // without it the table is empty there and the declaration is inert.
    // This is the merged union across all four prelude-side units.
    let deprecations = loader.core().deprecations.clone();
    progress(&format!("deprecations declared: {}", deprecations.len()));

    // ── 4. Peel the merged Let expression into individual binding bodies ──────
    // After merge_units + cook, the prelude is a nested Let where all
    // intra-prelude references are Var::Bound.  The STG compiler would emit
    // Ref::L (de Bruijn) for these, producing a blob whose forms only work
    // when loaded as a nested Let — not as independent global slots.
    //
    // To produce Ref::G for intra-prelude references, we reverse the merge:
    // repeatedly peel the outermost Let scope using open_let_scope_full, which
    // converts Var::Bound(scope=0) back to Var::Free(name) and decrements all
    // outer scope indices.  After peeling, each binding body has free-variable
    // references to other prelude names rather than de Bruijn bound references.
    //
    // We then compile each body individually with prelude_globals set so that
    // Var::Free("name") → Ref::G(INTRINSIC_COUNT + slot).
    let mut binding_bodies: Vec<(String, RcExpr)> = Vec::new();
    peel_all_let_bindings(&core_expr, &mut binding_bodies);

    progress(&format!(
        "prelude bindings (peeled): {}",
        binding_bodies.len()
    ));

    // Count hoisted namespace members: names matching `__<ns>_<member>` where
    // `<ns>` is a non-empty lowercase segment and `<member>` is non-empty.
    // These are the new globals produced by the `hoist_namespaces` step above.
    let hoisted_count = binding_bodies
        .iter()
        .filter(|(n, _)| {
            n.starts_with("__")
                && n[2..]
                    .find('_')
                    .is_some_and(|sep| sep > 0 && sep + 1 < n[2..].len())
        })
        .count();
    progress(&format!("namespace members hoisted: {hoisted_count}"));

    // ── 4b. Collect inlinable combinator bindings ─────────────────────────────
    let inlinable_bindings = collect_inlinable_bindings(&binding_bodies, progress)?;

    // ── 5. Build name→slot mapping from peeled bindings ──────────────────────
    let name_to_slot: HashMap<String, usize> = binding_bodies
        .iter()
        .enumerate()
        .map(|(i, (name, _))| (name.clone(), i))
        .collect();

    // ── 5b. Derive each binding's demand signature (eu-oaz72.77) ─────────────
    // Run the demand analysis source mode runs over the prelude, on the same
    // merged core the peel above took the bodies from, and keep the
    // signature of each top-level lambda by slot. The STG compiler takes a
    // prelude global's signature from here, both for user calls at run time
    // and for the intra-prelude calls compiled below, so blob and source
    // mode use one analysis.
    let derived = derive_top_level_signatures(&core_expr);
    let demand_signatures: Vec<Option<DemandSignature>> = binding_bodies
        .iter()
        .map(|(name, _)| derived.get(name).cloned().flatten())
        .collect();
    progress(&format!(
        "demand signatures derived: {}/{} slots",
        demand_signatures.iter().filter(|s| s.is_some()).count(),
        demand_signatures.len()
    ));

    // ── 5c. Read each binding's arity from its form (eu-oaz72.80) ────────────
    // The STG compiler chooses `DirectApp` for a call to a prelude global
    // from this, not from the length of the slot's demand signature, so
    // dispatch does not depend on strictness.
    let arities = prelude_arities(&binding_bodies, &name_to_slot);
    progress(&format!(
        "arities read: {}/{} slots",
        arities.iter().filter(|a| a.is_some()).count(),
        arities.len()
    ));

    // ── 6. Compile each binding body independently with Ref::G for peers ─────
    let mut source_map = SourceMap::new();
    let runtime = make_standard_runtime(&mut source_map)
        .stage(|| "building the standard runtime for the blob")?;

    let stg_settings = StgSettings {
        generate_annotations: false,
        suppress_updates: false,
        // Inline intrinsic wrappers, as user and source-mode code compile
        // (eu-oaz72.47): the `IF` the inline pass leaves becomes a case.
        suppress_inlining: false,
        suppress_optimiser: false,
        render_type: RenderType::Headless,
        // Resolve Var::Free references to prelude names as Ref::G.
        prelude_globals: Some(name_to_slot.clone()),
        prelude_demand_sigs: std::sync::Arc::new(demand_signatures.clone()),
        prelude_arities: std::sync::Arc::new(arities.clone()),
        ..Default::default()
    };

    let mut forms: Vec<LambdaForm> = Vec::with_capacity(binding_bodies.len());
    for (name, body) in &binding_bodies {
        // Resolve intrinsic aliases in this binding (eu-oaz72.47), as source
        // mode's whole-prelude inline pass does. Without this, `foldl` and
        // the other prelude loops call the global `if` with thunked branches
        // instead of branching on an inlined case.
        let body = &inline_intrinsic_aliases(name, body, &inlinable_bindings)
            .stage(|| format!("inline intrinsic aliases into '{name}'"))?;
        // Run the demand analysis and re-flatten over this body, as
        // `driver/eval.rs` does for user code and source mode does for the
        // whole prelude (eu-oaz72.175). Without it the body's inner
        // let/letrec bindings keep default demands: a local recursive
        // producer such as `range`'s `up` passes its counter unforced, and
        // the alias chain pins the list under a consumer.
        // Analysed as a nested value: source mode analyses a prelude body
        // inside the prelude block, never as the rendered root unit, so the
        // members of a namespace block must stay lazy.
        let (annotated, _signatures) = DemandAnalyser::new()
            .with_prelude(Some(PreludeSignatures {
                name_to_slot: &name_to_slot,
                sigs: &demand_signatures,
            }))
            .as_nested_value()
            .analyse(body);
        let annotated = reflatten(&annotated);
        // Compile with the binding's own name as the self-recursion context
        // (eu-e3c3i). After peeling, a binding's recursive self-reference is
        // `Var::Free(<own name>)` — invisible to demand analysis, which can
        // only mark `demand.recursive` on bindings inside a Let/LetRec scope.
        // Passing the name here lets the STG compiler detect self-recursive
        // call sites and set `eager_args` on them, so the VM resolves their
        // `Ref::L` arguments via `create_arg_array_eager` instead of building
        // a fresh `Atom{Ref::L}` indirection per iteration. Without this,
        // every lazily-threaded parameter of a self-recursive prelude
        // combinator (e.g. `foldl`'s `op`) accumulates an unmemoised
        // indirection chain that is re-walked on every recursive step —
        // the O(N²) behind eu-e3c3i (`count`/`sum`/`filter`/`str.len`).
        // This supplies exactly the `demand.recursive`-derived context that
        // source-mode whole-unit compilation gives these same bindings.
        let stg = compile_named(
            &stg_settings,
            annotated,
            runtime.as_ref(),
            Some(name.as_str()),
        )
        .stage(|| format!("STG compile binding '{name}'"))?;
        // Wrap the compiled STG body as a 0-arity updatable thunk.
        //
        // Simple bindings (e.g. `x = 1 + 2`) compile to a `Let { bindings:
        // [thunk], body: Ref::L(0,0) }` — one inner form; complex bindings
        // (e.g. `__build = { version: ..., ... }`) compile to a `LetRec {
        // bindings: [f0..fN], body: Ref::L(0,k) }` — many inner forms.
        //
        // Rather than extracting a single `LambdaForm` from the compiled tree
        // (which fails for complex cases), we wrap the *entire* compiled
        // `Rc<StgSyn>` as the body of a fresh `Thunk`.  When the VM forces
        // this thunk the inner Let/LetRec allocates its local bindings normally
        // and the slot is updated to the resulting WHNF — identical behaviour
        // to the single-form case, with at most one extra indirection step.
        forms.push(LambdaForm::thunk(stg));
    }

    progress(&format!("STG lambda forms compiled: {}", forms.len()));

    // ── 6b. Capture each binding's prelude declaration span (eu-7x0r) ────────
    // Blob mode never loads prelude source, so a runtime trace frame naming a
    // prelude combinator has nowhere to point unless the declaration site
    // travels in the blob. Take it from the peeled body's own Smid, keeping
    // only spans that really are in `lib/prelude.eu` — the `__build` binding's
    // body lives in `build-meta.yaml` and the `__io` / `__args` pseudoblocks
    // have no source at all, so those record `None`.
    let prelude_file_id = loader.file_id_for(&prelude_locator);
    let binding_spans: Vec<Option<(u32, u32)>> = binding_bodies
        .iter()
        .map(|(_, body)| {
            let smid = body.smid();
            let info = loader.source_map().source_info_for_smid(smid)?;
            let span = info.span?;
            if info.file != prelude_file_id {
                return None;
            }
            Some((span.start().to_usize() as u32, span.end().to_usize() as u32))
        })
        .collect();
    progress(&format!(
        "binding declaration spans captured: {}/{}",
        binding_spans.iter().filter(|s| s.is_some()).count(),
        binding_spans.len()
    ));

    // ── 7. Flatten lambda forms into a shared arena ───────────────────────────
    let (nodes, forms_pool, binding_entries) = flatten_forms_to_arena(&forms);

    progress(&format!(
        "arena: {} nodes, {} forms ({} bindings)",
        nodes.len(),
        forms_pool.len(),
        binding_entries.len()
    ));

    // ── 8. Pre-encode the prelude BytecodeProgram (BV5, eu-amp9) ─────────────
    // Encode the fixed templates plus every global body (intrinsic wrappers
    // followed by the prelude bindings, in the same slot order the runtime
    // uses) with no program root. The bytecode engine loads this image
    // directly and appends only the user root (and the per-invocation
    // __args/__io overrides) at run time, instead of re-encoding the prelude.
    //
    // `runtime.globals()` here returns just the intrinsic wrappers (this
    // runtime has no prelude bindings set); `forms` are the prelude bindings.
    let bytecode = {
        // Encode the prelude bindings from the SAME arena-reconstructed forms
        // the runtime uses in `globals()`, so the baked bytecode is identical
        // to what a fresh `encode(&syn, &rt.globals())` would produce.
        let arena = StgArena {
            nodes: nodes.clone(),
            forms: forms_pool.clone(),
        };
        // Stamp the same global-slot identity (eu-1tkk.7.11) that
        // `StandardRuntime::globals()` stamps at load time, so the baked
        // bytecode path and the HeapSyn arena-reconstruction path agree on
        // which prelude global each reconstructed form identifies.
        let prelude_forms: Vec<LambdaForm> = binding_entries
            .iter()
            .enumerate()
            .map(|(i, &e)| {
                arena
                    .reconstruct_form_annotated(e, Smid::global_slot(i as u32))
                    .expect("reconstruct prelude form for bytecode encode")
            })
            .collect();
        let mut all_globals = runtime.globals();
        all_globals.extend(prelude_forms);
        let (program, global_forms) = encode_prelude(&all_globals);
        progress(&format!(
            "bytecode: {} bytes, {} constants, {} global forms",
            program.code.len(),
            program.constants.len(),
            global_forms.len(),
        ));
        Some(PreludeBytecodeImage {
            program,
            global_forms,
        })
    };

    // ── 9. Encode the tagged desugared, per-unit prelude-side cores (eu-rb5n) ─
    let desugared_unit_cores_bytes =
        postcard::to_allocvec(&desugared_unit_cores).stage(|| "encode desugared_unit_cores")?;
    progress(&format!(
        "desugared_unit_cores: {} bytes ({} tagged units)",
        desugared_unit_cores_bytes.len(),
        desugared_unit_cores.len(),
    ));

    // ── 9b. Reconcile BlameSpec (source vocabulary) → FrameKind (blob/classifier
    // vocabulary) for the blob's blame table (eu-1tkk.7.11) ───────────────────
    //
    // Tolerant by construction: only names that both declared a blame
    // contract AND survived peeling into an actual global slot are kept —
    // a combinator without blame metadata simply isn't in the table (the
    // classifier treats absence as "no declared contract", not an error).
    let blame: HashMap<String, FrameKind> = desugar_phase_blame
        .into_iter()
        .filter(|(name, _)| name_to_slot.contains_key(name.as_str()))
        .map(|(name, spec)| {
            let kind = match spec {
                BlameSpec::Transparent => FrameKind::Transparent,
                BlameSpec::Boundary => FrameKind::Boundary,
            };
            (name, kind)
        })
        .collect();
    progress(&format!(
        "blame classifications retained in blob: {}",
        blame.len()
    ));

    // ── 9c. Record the Smid range this build minted (eu-cq9ne) ───────────────
    //
    // Every Smid baked above is an index into the loader's map or the
    // runtime's map. A loading process reserves everything up to the higher
    // of the two, so none of them can resolve against its own user source.
    let foreign_smid_ceiling = u32::from(
        loader
            .source_map()
            .highest_smid()
            .max(source_map.highest_smid()),
    );
    progress(&format!("foreign smid ceiling: {foreign_smid_ceiling}"));

    // ── 10. Assemble ──────────────────────────────────────────────────────────
    let blob = PreludeBlob {
        source_hash,
        nodes,
        forms_pool,
        binding_entries,
        binding_spans,
        name_to_slot,
        blame,
        deprecations,
        operators,
        monad_specs,
        monad_type_hints,
        inlinable_bindings,
        desugared_unit_cores: desugared_unit_cores_bytes,
        bytecode,
        demand_signatures,
        foreign_smid_ceiling,
        arities,
    };

    Ok(PreludeBuild {
        blob,
        type_warnings,
    })
}

/// The freshness hash of the files under `workspace_root` that decide what
/// the blob holds.
///
/// `blob_source_hash` is shared verbatim with `build.rs` (which `include!`s
/// the module), so the stamp written here and the expectation checked there
/// cannot drift. It covers the prelude source, the intrinsic catalogue —
/// whose length fixes the global slot numbering baked into the blob — the
/// demand analysis that derives the baked signatures, this file, the STG
/// sources (compiler and intrinsic wrappers) whose code is baked in, the
/// parser and core front end, and the BV1 wire-format version.
fn hash_inputs(workspace_root: &Path) -> Result<[u8; 32], PreludeBuildError> {
    let read = |relative: &str| {
        let path = workspace_root.join(relative);
        std::fs::read(&path).stage(|| format!("reading {}", path.display()))
    };
    let source_bytes = read(PRELUDE_SOURCE_PATH)?;
    let intrinsic_table_bytes = read(INTRINSIC_TABLE_PATH)?;
    let demand_analysis_bytes = DEMAND_ANALYSIS_PATHS
        .iter()
        .map(|p| read(p))
        .collect::<Result<Vec<_>, _>>()?;
    let stg_sources = read_stg_sources(workspace_root).stage(|| "reading the STG sources")?;
    let front_end_sources =
        read_front_end_sources(workspace_root).stage(|| "reading the front-end sources")?;
    Ok(blob_source_hash(
        &source_bytes,
        &intrinsic_table_bytes,
        &demand_analysis_bytes,
        &stg_sources,
        &front_end_sources,
    ))
}

/// What the front end leaves for the rest of the build.
struct FrontEnd {
    /// Holds the merged, cooked, hoisted and fused prelude core.
    loader: SourceLoader,
    /// The prelude source's locator, which identifies its spans.
    prelude_locator: Locator,
    /// Each unit's tag and desugared core, from before the merge.
    desugared_unit_cores: Vec<(String, RcExpr)>,
    operators: HashMap<String, OperatorInfo>,
    monad_specs: HashMap<String, MonadSpec>,
    monad_type_hints: HashMap<String, String>,
}

/// Load the prelude and the units it needs, and run the front end over them.
fn run_front_end(
    workspace_root: &Path,
    progress: &mut dyn FnMut(&str),
) -> Result<FrontEnd, PreludeBuildError> {
    // The prelude references `__build` (from build-meta.yaml) and intrinsics
    // such as `__IO_BIND` (from the pseudo io input). These must be loaded
    // before the prelude itself so that the desugarer can resolve them.
    // Load build-meta.yaml from disk (not the compiled-in resource) so that
    // the blob picks up the freshly regenerated version during CI release
    // builds, rather than the stale committed copy.
    let build_meta_path = workspace_root.join("build-meta.yaml");
    let build_meta = Input::new(
        Locator::Fs(build_meta_path),
        Some("__build".to_string()),
        "yaml",
    );
    let io_input = Input::new(
        Locator::Pseudo("io".to_string()),
        Some("__io".to_string()),
        "core",
    );
    let args_input = Input::new(
        Locator::Pseudo("args".to_string()),
        Some("__args".to_string()),
        "core",
    );
    let prelude_locator = Locator::Fs(workspace_root.join(PRELUDE_SOURCE_PATH));
    let prelude_input = Input::new(prelude_locator.clone(), None, "eu");

    // Load order: __build, __io, __args, prelude.
    let all_inputs = vec![
        build_meta.clone(),
        io_input.clone(),
        args_input.clone(),
        prelude_input.clone(),
    ];

    // Build the `__io` pseudoblock deterministically: the blob must not embed
    // the current epoch time / random seed / environment (all overridden at
    // runtime anyway), or two prelude-compile runs would produce differing
    // blobs (see eu-c2ue).
    let mut loader = SourceLoader::new(vec![]).with_deterministic_io(true);
    for inp in &all_inputs {
        loader.load(inp).stage(|| format!("load {inp}"))?;
    }
    loader.mark_library(&prelude_locator);
    // Tags match `all_inputs`' fixed order (build-meta, io, args, prelude) and
    // must match `tag_for_prelude_side_input` in `src/driver/check.rs`, which
    // re-keys these by `Input` identity (locator/name/format), not position.
    let unit_tags = ["build", "io", "args", "prelude"];
    let mut desugared_unit_cores: Vec<(String, RcExpr)> = Vec::with_capacity(all_inputs.len());
    for (inp, tag) in all_inputs.iter().zip(unit_tags.iter()) {
        // Capture each unit's desugared core — exactly as `translate()`
        // produced it, before `merge_units` — for the eval-path merged type
        // check (eu-rb5n): baking these lets `run_type_checker_from_blob_core`
        // reproduce `run_type_checker` exactly while skipping prelude load +
        // translate.
        let unit = loader.translate(inp).stage(|| format!("translate {inp}"))?;
        // An unresolved name anywhere in the prelude fails the per-binding
        // STG compile below; report it here, at its source, with the same
        // diagnostic the source-prelude path gives (eu-oaz72.125).
        if *tag == "prelude" {
            if let Err(e) = verify_prelude_closed(&unit.expr) {
                let e = EucalyptError::from(e);
                let diag = loader.diagnose_to_string(&e.to_diagnostic(loader.source_map()));
                return Err(PreludeBuildError::UnresolvedName(diag));
            }
        }
        desugared_unit_cores.push((tag.to_string(), unit.expr.clone()));
    }
    loader.merge_units(&all_inputs).stage(|| "merge_units")?;

    // Extract operators and visibility BEFORE cook strips Meta wrappers.
    loader.extract_operators();
    loader.extract_visibility();

    let operators = loader.unit_interface().operators.clone();

    // Extract monad specs (e.g. :for, :random) populated during translate.
    let monad_specs = loader.unit_interface().monad_specs.clone();
    let monad_type_hints = loader.unit_interface().monad_type_hints.clone();
    progress(&format!("monad specs: {}", monad_specs.len()));

    // Cook (resolve operator precedence).
    loader.cook().stage(|| "cook")?;
    loader.drop_library_operator_types();

    // Hoist namespace members to top-level bindings.
    //
    // This lifts inlinable members of namespace blocks (e.g. `str`, `cal`,
    // `vec`) to individual `OtherLet` bindings named `__<ns>_<member>`.
    // After hoisting, the peel step produces one `binding_body` entry per
    // hoisted member, giving each its own global slot in the blob.  The
    // `inlinable_bindings` fixed-point then picks up hoisted intrinsics (e.g.
    // `__str_to-upper`) exactly like other prelude combinators.
    loader.hoist_namespaces().stage(|| "hoist_namespaces")?;

    // Run destructure fusion only.
    // NOTE: We skip `inline()` deliberately: the inline pass aggressively
    // folds internal Let bindings into their single call site, reducing the
    // ~295 prelude top-level bindings to only a handful in the compiled STG.
    // Preserving all Let bindings here ensures the blob has one LambdaForm
    // per prelude name, which Phase 5 loads into global slots INTRINSIC_COUNT+i.
    // Intrinsic aliases are inlined into each binding body on its own
    // instead, just before its STG compile (`inline_intrinsic_aliases`,
    // eu-oaz72.47).
    loader.fuse_destructure().stage(|| "fuse_destructure")?;
    // No eliminate — every prelude binding must be retained in the blob.

    Ok(FrontEnd {
        loader,
        prelude_locator,
        desugared_unit_cores,
        operators,
        monad_specs,
        monad_type_hints,
    })
}

/// Collect the prelude bindings a user's program may inline.
///
/// After peeling, intra-prelude references are Var::Free(name) rather than
/// de Bruijn Var::Bound indices.  For combinator lambdas (bodies that are
/// App(Intrinsic, vars) or Var), the lambda parameter references are
/// Var::Bound(scope=0, binder=i) — still correct after peeling.  We tag and
/// collect these so they can be injected before the user-code inline pass.
///
/// A fixed-point iteration is used so that lambdas whose bodies reference
/// previously collected set members (via Var::Free) are also included.
/// Round 0 seeds the set with bare intrinsic aliases (e.g. `if: __IF`).
/// Each subsequent round adds lambdas whose only free variables are names
/// already in the set, repeating until no new names are added.
fn collect_inlinable_bindings(
    binding_bodies: &[(String, RcExpr)],
    progress: &mut dyn FnMut(&str),
) -> Result<Vec<(String, RcExpr)>, PreludeBuildError> {
    let mut inlinable_names: HashSet<String> = HashSet::new();
    let mut inlinable_bindings: Vec<(String, RcExpr)> = Vec::new();

    // Round 0: bare intrinsics (after peel_meta)
    for (name, body) in binding_bodies {
        let peeled = peel_meta(body);
        if matches!(&*peeled.inner, Expr::Intrinsic(_, _)) {
            inlinable_names.insert(name.clone());
            inlinable_bindings.push((name.clone(), peeled.clone()));
        }
    }
    progress(&format!(
        "inlinable bindings round 0 (intrinsic aliases): {}",
        inlinable_bindings.len()
    ));

    // The `if` intrinsic alias is substituted into each candidate before it
    // is tagged, so a combinator written through an alias (`then(t, f, c):
    // if(c, t, f)`) has the closed body `IF(c, t, f)` that tagging requires.
    // Without this it stays an opaque global in blob mode while the source
    // path inlines it, and a self-recursive loop through `then` pushes a
    // stack frame per iteration (eu-oaz72.34).
    //
    // Only the `if` alias is substituted: that is what the conditional
    // combinators need. Substituting every alias also admits combinators
    // such as `//=?`, whose inlining moves an assertion's blob-mode
    // diagnostic location — a separate decision.
    let intrinsic_aliases: Vec<(String, RcExpr)> = inlinable_bindings
        .iter()
        .filter(|(name, _)| name == "if")
        .cloned()
        .collect();

    // Iterate: add lambdas whose Free vars are all in the set
    loop {
        let mut added = 0;
        for (name, body) in binding_bodies {
            if inlinable_names.contains(name) {
                continue;
            }
            let body = &body.substs(&intrinsic_aliases);
            let tagged = tag_combinators_named(body, Some(name))
                .stage(|| format!("tag_combinators on '{name}'"))?;
            let peeled = peel_meta(&tagged);
            if let Expr::Lam(_, true, scope) = &*peeled.inner {
                // The binding's own name counts as resolvable so a self-recursive
                // combinator is not rejected on its recursive reference (§3.2).
                if all_free_vars_in_set_with_self(&scope.body, &inlinable_names, name) {
                    inlinable_names.insert(name.clone());
                    inlinable_bindings.push((name.clone(), peeled.clone()));
                    added += 1;
                }
            }
        }
        if added == 0 {
            break;
        }
        progress(&format!(
            "inlinable bindings round: +{added} (total {})",
            inlinable_bindings.len()
        ));
    }
    progress(&format!(
        "inlinable bindings total (fixed-point): {}",
        inlinable_bindings.len()
    ));

    // Pre-expand: substitute collected definitions into each other so the
    // runtime inline pass sees them resolved (no multi-pass resolution
    // needed), apart from references kept by name: a self-recursive
    // inlinable's reference to itself, and one withheld to avoid capture.
    // The fixed point collects in dependency order, so a single forward
    // pass suffices. It substitutes capture-avoidingly, as the source path
    // does, so the two cannot diverge (eu-oaz72.189).
    pre_expand_blob_inlines(inlinable_bindings).stage(|| "pre-expanding inlinable bindings")
}

/// Peel through `Meta` wrappers to reach the underlying expression node.
///
/// Prelude bindings annotated with doc strings or type signatures are wrapped
/// in `Expr::Meta` nodes.  This helper strips those wrappers so the caller can
/// inspect the actual expression variant.
fn peel_meta(expr: &RcExpr) -> &RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => peel_meta(inner),
        _ => expr,
    }
}

/// Run the core inline pass over one peeled prelude binding body with the
/// prelude's intrinsic aliases (`if: __IF`, `nil?`, `head`, `=`, ...) in
/// scope, so a call through an alias becomes a call of the intrinsic itself
/// (eu-oaz72.47). With `suppress_inlining` off, the STG compiler then
/// inlines the intrinsic's wrapper: `IF` becomes a case on the condition
/// instead of a call to the global `if` with both branches thunked.
///
/// Only the bare aliases (round 0 of the inlinable set) are bound, not the
/// combinator lambdas built on them. Inlining those as well (`//=`, `nth`,
/// ...) moves an assertion's blob-mode primary location away from the
/// source-mode one, the hazard noted in `collect_inlinable_bindings`.
///
/// The aliases are bound in a `Let` around the body, which `inline_pass`
/// distributes to call sites; `fuse` then folds the static destructures this
/// exposes, as source mode's `fuse_destructure` does. The `Let` is then
/// opened again so the body no longer refers to it; an alias in a value
/// position has by then been replaced by the bare intrinsic.
fn inline_intrinsic_aliases(
    name: &str,
    body: &RcExpr,
    inlinable_bindings: &[(String, RcExpr)],
) -> Result<RcExpr, Box<dyn std::error::Error + Send + Sync>> {
    let aliases: Vec<(String, RcExpr)> = inlinable_bindings
        .iter()
        .filter(|(n, b)| n != name && matches!(&*b.inner, Expr::Intrinsic(_, _)))
        .cloned()
        .collect();
    let tagged = tag_combinators_named(body, Some(name))?;
    let wrapped = RcExpr::from(Expr::Let(
        tagged.smid(),
        close_let_scope(aliases, tagged),
        LetType::OtherLet,
    ));
    let inlined = reduce::inline_pass(&wrapped)?;
    let Expr::Let(_, scope, _) = &*inlined.inner else {
        return Err("inline pass did not preserve the alias scope".into());
    };
    let (_, opened) = open_let_scope_full(scope);
    Ok(fuse::fuse(&opened)?)
}

/// Peel all top-level `Let` scopes from the merged prelude core expression,
/// collecting each binding as a `(name, body)` pair where intra-prelude
/// references are `Var::Free(name)` rather than de Bruijn `Var::Bound` indices.
///
/// This reverses the effect of `merge_units` + `cook` on the prelude, allowing
/// each binding to be STG-compiled independently with `prelude_globals` set so
/// that `Var::Free("name")` → `Ref::G(INTRINSIC_COUNT + slot)`.
///
/// The peeling uses `open_let_scope_full` which:
/// - Converts `Var::Bound(scope=0, binder=i)` → `Var::Free(names[i])` in all positions.
/// - Decrements scope indices of references to outer Let scopes by 1 so that
///   after peeling each layer the remaining bound references stay consistent.
fn peel_all_let_bindings(expr: &RcExpr, out: &mut Vec<(String, RcExpr)>) {
    let mut current = expr.clone();
    loop {
        match &*current.inner {
            // `Expr::Let` is the only let form in the core IR — there is no
            // separate `Expr::LetRec` variant.  All core lets are semantically
            // recursive (any binding may reference any other in the same scope).
            // The wildcard on `LetType` correctly handles all variants:
            // DefaultBlockLet, OtherLet, DestructureBlockLet, DestructureListLet.
            Expr::Let(_, scope, _) => {
                let (open_bindings, open_body) = open_let_scope_full(scope);
                out.extend(open_bindings);
                current = open_body;
            }
            Expr::Meta(_, inner, _) => {
                current = inner.clone();
            }
            _ => break,
        }
    }
}

/// Flatten a list of entry-level `LambdaForm`s into a shared `StgArena`.
///
/// Returns `(nodes, forms_pool, binding_entries)` where:
/// - `nodes` is the complete arena node pool (`PreludeBlob.nodes`)
/// - `forms_pool` is ALL lambda forms — entry thunks AND any inner forms
///   allocated by `Let`/`LetRec` nodes within each thunk body
///   (`PreludeBlob.forms_pool`)
/// - `binding_entries` is one `FormIdx` per entry form pointing into
///   `forms_pool` (`PreludeBlob.binding_entries`)
///
/// Storing `forms_pool` in full ensures that `StgArena { nodes, forms:
/// forms_pool }` can reconstruct any form without missing inner references
/// from complex bindings (e.g. `__build`'s 14-field block).
fn flatten_forms_to_arena(
    forms: &[LambdaForm],
) -> (Vec<ArenaStgSyn>, Vec<ArenaLambdaForm>, Vec<u32>) {
    let mut arena = StgArena::default();
    let mut binding_entries: Vec<u32> = Vec::with_capacity(forms.len());
    for lf in forms {
        let form_idx = arena.flatten_form(lf);
        binding_entries.push(form_idx);
    }
    // arena.forms holds ALL forms (top-level wrappers + inner LetRec forms).
    (arena.nodes, arena.forms, binding_entries)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    fn workspace_root() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
    }

    /// A scratch workspace holding the blob's inputs from this one, with
    /// `extra` appended to its `lib/prelude.eu`.
    fn scratch_workspace(extra: &str) -> tempfile::TempDir {
        let real = workspace_root();
        let dir = tempfile::tempdir().unwrap();
        let write = |relative: &str, bytes: &[u8]| {
            let to = dir.path().join(relative);
            std::fs::create_dir_all(to.parent().unwrap()).unwrap();
            std::fs::write(&to, bytes).unwrap();
        };
        for relative in DEMAND_ANALYSIS_PATHS.iter().chain([&INTRINSIC_TABLE_PATH]) {
            write(relative, &std::fs::read(real.join(relative)).unwrap());
        }
        // `build-meta.yaml` is among the front-end sources.
        let sources = read_stg_sources(&real)
            .unwrap()
            .into_iter()
            .chain(read_front_end_sources(&real).unwrap());
        for (relative, bytes) in sources {
            write(&relative, &bytes);
        }
        let mut prelude = std::fs::read(real.join(PRELUDE_SOURCE_PATH)).unwrap();
        prelude.extend_from_slice(extra.as_bytes());
        write(PRELUDE_SOURCE_PATH, &prelude);
        dir
    }

    fn build(root: &Path) -> Result<PreludeBuild, PreludeBuildError> {
        build_prelude_blob(root, &mut |_| {})
    }

    /// The same inputs give the same bytes, wherever the workspace is.
    #[test]
    fn blob_depends_only_on_the_hashed_inputs() {
        let bytes = |root: &Path| build(root).unwrap().blob.to_bytes().unwrap();
        let scratch = scratch_workspace("");
        assert!(
            bytes(&workspace_root()) == bytes(scratch.path()),
            "two builds from the same inputs differ"
        );
    }

    /// A plain string does not process `\"`, so a prelude doc string
    /// written with it ends at the `\` and leaves stray names behind. The
    /// blob build rejects it, naming the first stray name, exactly as
    /// the source-prelude path does (the matching test is
    /// `source_prelude_rejects_doc_string_with_escaped_quote` in
    /// `src/driver/source.rs`; eu-oaz72.125).
    #[test]
    fn blob_build_rejects_doc_string_with_escaped_quote() {
        let scratch = scratch_workspace("\n` { doc: \"say \\\"hi\\\" now\" }\ndoc-probe: __NULL\n");
        let message = build(scratch.path())
            .expect_err("the blob build must fail")
            .to_string();
        assert!(
            message.contains("unresolved variable: hi"),
            "unexpected error: {message}"
        );
    }
}
