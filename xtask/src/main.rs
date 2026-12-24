//! `cargo xtask` — development automation for eucalypt.
//!
//! ## Commands
//!
//! - `cargo xtask prelude-compile` — compile `lib/prelude.eu` and write
//!   the pre-compiled prelude blob to `lib/prelude.blob`.
//! - `cargo xtask highlight-html FILE.eu...` — render eucalypt source to a
//!   standalone highlighted HTML page (see `highlight_html.rs`).
//!
//! ## How the blob is generated
//!
//! 1. Load `lib/prelude.eu` through the full front-end pipeline
//!    (parse → desugar → cook → fuse → type-check).
//! 2. Extract `OperatorInfo` (before cook strips `Meta` wrappers); type-check
//!    the prelude as a build-time sanity pass (warnings only — not baked
//!    into the blob).
//! 3. Peel the merged `Let` expression back into individual `(name, body)` pairs
//!    using `open_let_scope_full`, converting `Var::Bound` intra-prelude
//!    references back to `Var::Free(name)`.
//! 4. Build `name_to_slot` from the peeled binding order.
//! 5. Compile each binding body independently with `prelude_globals` set so that
//!    `Var::Free("name")` → `Ref::G(INTRINSIC_COUNT + slot)`.
//! 6. Wrap each compiled `Rc<StgSyn>` as a `LambdaForm::Thunk`.
//! 7. Flatten all lambda form bodies into a shared `ArenaStgSyn` node pool.
//! 8. Serialise the `PreludeBlob` with postcard and write `lib/prelude.blob`.

use std::{
    collections::{HashMap, HashSet},
    path::{Path, PathBuf},
    time::Instant,
};

use anyhow::{bail, Context, Result};
use eucalypt::{
    common::sourcemap::HasSmid,
    core::{
        expr::{close_let_scope, open_let_scope_full, Expr, LetType, RcExpr},
        inline::{
            reduce,
            tag::{all_free_vars_in_set_with_self, tag_combinators_named},
        },
        transform::fuse,
        typecheck::check::type_check,
        verify::closed::verify_prelude_closed,
    },
    driver::source::SourceLoader,
    eval::stg::{
        arena::{ArenaLambdaForm, ArenaStgSyn, StgArena},
        blob::{PreludeBlob, PreludeBytecodeImage},
        make_standard_runtime,
        syntax::LambdaForm,
        wire_format::{
            blob_source_hash, read_front_end_sources, read_stg_sources, BLOB_PATH,
            DEMAND_ANALYSIS_PATHS, INTRINSIC_TABLE_PATH, PRELUDE_SOURCE_PATH,
        },
    },
    syntax::input::{Input, Locator},
};

mod diag_snapshot;
mod engine_ab;
mod highlight_html;

fn main() -> Result<()> {
    let mut args = std::env::args().skip(1);
    match args.next().as_deref() {
        Some("prelude-compile") => cmd_prelude_compile(),
        Some("engine-ab") => engine_ab::run(&mut args),
        Some("diag-snapshot") => diag_snapshot::run(&mut args),
        Some("highlight-html") => highlight_html::run(&mut args),
        Some(cmd) => bail!("unknown xtask command: {cmd}"),
        None => {
            eprintln!("Usage: cargo xtask <command>");
            eprintln!("Commands:");
            eprintln!("  prelude-compile   Compile lib/prelude.eu → lib/prelude.blob");
            eprintln!("  engine-ab         Run the engine A/B suite; append results.jsonl");
            eprintln!("  engine-ab --check Flag regressions vs the previous ledger run");
            eprintln!(
                "  diag-snapshot     Golden diagnostic snapshots (--bless/--capture/--compare)"
            );
            eprintln!("  highlight-html    Render .eu files to highlighted HTML (tree-sitter)");
            std::process::exit(1);
        }
    }
}

// ── prelude-compile ───────────────────────────────────────────────────────────

fn cmd_prelude_compile() -> Result<()> {
    compile_prelude_in(&workspace_root()?)
}

/// Compile `lib/prelude.eu` under `workspace_root` and write the blob to
/// `lib/prelude.blob` there.
fn compile_prelude_in(workspace_root: &Path) -> Result<()> {
    let prelude_src = workspace_root.join(PRELUDE_SOURCE_PATH);
    let intrinsic_table = workspace_root.join(INTRINSIC_TABLE_PATH);
    let blob_out = workspace_root.join(BLOB_PATH);

    println!("Compiling prelude: {}", prelude_src.display());
    let t_start = Instant::now();

    // ── 1. Hash the blob's inputs ─────────────────────────────────────────────
    // `blob_source_hash` is shared verbatim with `build.rs` (which `include!`s
    // the module), so the stamp written here and the expectation checked there
    // cannot drift. It covers the prelude source, the intrinsic catalogue —
    // whose length fixes the global slot numbering baked in below — the
    // demand analysis that derives the baked signatures (step 5b), the STG
    // sources (compiler and intrinsic wrappers) whose code is baked in, the
    // parser and core front end that run in step 2, and the BV1 wire-format
    // version.
    let source_bytes = std::fs::read(&prelude_src)
        .with_context(|| format!("reading {}", prelude_src.display()))?;
    let intrinsic_table_bytes = std::fs::read(&intrinsic_table)
        .with_context(|| format!("reading {}", intrinsic_table.display()))?;
    let demand_analysis_bytes = DEMAND_ANALYSIS_PATHS
        .iter()
        .map(|p| {
            let path = workspace_root.join(p);
            std::fs::read(&path).with_context(|| format!("reading {}", path.display()))
        })
        .collect::<Result<Vec<_>>>()?;
    let stg_sources = read_stg_sources(workspace_root).context("reading the STG sources")?;
    let front_end_sources =
        read_front_end_sources(workspace_root).context("reading the front-end sources")?;
    let source_hash = blob_source_hash(
        &source_bytes,
        &intrinsic_table_bytes,
        &demand_analysis_bytes,
        &stg_sources,
        &front_end_sources,
    );

    // ── 2. Run the front-end pipeline ────────────────────────────────────────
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
    let locator = Locator::Fs(prelude_src.clone());
    let prelude_input = Input::new(locator.clone(), None, "eu");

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
        loader.load(inp).with_context(|| format!("load {inp}"))?;
    }
    loader.mark_library(&locator);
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
        let unit = loader
            .translate(inp)
            .with_context(|| format!("translate {inp}"))?;
        // An unresolved name anywhere in the prelude fails the per-binding
        // STG compile below; report it here, at its source, with the same
        // diagnostic the source-prelude path gives (eu-oaz72.125).
        if *tag == "prelude" {
            if let Err(e) = verify_prelude_closed(&unit.expr) {
                let e = eucalypt::driver::error::EucalyptError::from(e);
                let diag = loader.diagnose_to_string(&e.to_diagnostic(loader.source_map()));
                bail!("prelude uses a name it does not define\n{diag}");
            }
        }
        desugared_unit_cores.push((tag.to_string(), unit.expr.clone()));
    }
    loader.merge_units(&all_inputs).context("merge_units")?;

    // Extract operators and visibility BEFORE cook strips Meta wrappers.
    loader.extract_operators();
    loader.extract_visibility();

    let operators = loader.unit_interface().operators.clone();

    // Extract monad specs (e.g. :for, :random) populated during translate.
    let monad_specs = loader.unit_interface().monad_specs.clone();
    let monad_type_hints = loader.unit_interface().monad_type_hints.clone();
    println!("  monad specs: {}", monad_specs.len());

    // Cook (resolve operator precedence).
    loader.cook().context("cook")?;

    // Hoist namespace members to top-level bindings.
    //
    // This lifts inlinable members of namespace blocks (e.g. `str`, `cal`,
    // `vec`) to individual `OtherLet` bindings named `__<ns>_<member>`.
    // After hoisting, the peel step produces one `binding_body` entry per
    // hoisted member, giving each its own global slot in the blob.  The
    // `inlinable_bindings` fixed-point then picks up hoisted intrinsics (e.g.
    // `__str_to-upper`) exactly like other prelude combinators.
    loader.hoist_namespaces().context("hoist_namespaces")?;

    // Run destructure fusion only.
    // NOTE: We skip `inline()` deliberately: the inline pass aggressively
    // folds internal Let bindings into their single call site, reducing the
    // ~295 prelude top-level bindings to only a handful in the compiled STG.
    // Preserving all Let bindings here ensures the blob has one LambdaForm
    // per prelude name, which Phase 5 loads into global slots INTRINSIC_COUNT+i.
    // Intrinsic aliases are inlined into each binding body on its own
    // instead, just before its STG compile (`inline_intrinsic_aliases`,
    // eu-oaz72.47).
    loader.fuse_destructure().context("fuse_destructure")?;
    // No eliminate — every prelude binding must be retained in the blob.

    // ── 3. Type-check as a sanity pass over the prelude source ────────────────
    //
    // Not baked into the blob (eu-2sa6.20 removed `PreludeBlob::type_summary`,
    // the only consumer of a captured `PreludeSummary` here) — this just
    // surfaces prelude authoring mistakes as build-time diagnostics.
    let core_expr = loader.core().expr.clone();
    let (tc_warnings, _) = type_check(&core_expr);
    if !tc_warnings.is_empty() {
        eprintln!("  {} type-check warning(s) (non-fatal)", tc_warnings.len());
    }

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
    println!(
        "  blame classifications declared: {}",
        desugar_phase_blame.len()
    );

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
    println!("  deprecations declared: {}", deprecations.len());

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

    println!("  prelude bindings (peeled): {}", binding_bodies.len());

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
    println!("  namespace members hoisted: {hoisted_count}");

    // ── 4b. Collect inlinable combinator bindings ─────────────────────────────
    // After peeling, intra-prelude references are Var::Free(name) rather than
    // de Bruijn Var::Bound indices.  For combinator lambdas (bodies that are
    // App(Intrinsic, vars) or Var), the lambda parameter references are
    // Var::Bound(scope=0, binder=i) — still correct after peeling.  We tag and
    // collect these so they can be injected before the user-code inline pass.
    //
    // A fixed-point iteration is used so that lambdas whose bodies reference
    // previously collected set members (via Var::Free) are also included.
    // Round 0 seeds the set with bare intrinsic aliases (e.g. `if: __IF`).
    // Each subsequent round adds lambdas whose only free variables are names
    // already in the set, repeating until no new names are added.
    let mut inlinable_names: HashSet<String> = HashSet::new();
    let mut inlinable_bindings: Vec<(String, RcExpr)> = Vec::new();

    // Round 0: bare intrinsics (after peel_meta)
    for (name, body) in &binding_bodies {
        let peeled = peel_meta(body);
        if matches!(&*peeled.inner, Expr::Intrinsic(_, _)) {
            inlinable_names.insert(name.clone());
            inlinable_bindings.push((name.clone(), peeled.clone()));
        }
    }
    println!(
        "  inlinable bindings round 0 (intrinsic aliases): {}",
        inlinable_bindings.len()
    );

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
        for (name, body) in &binding_bodies {
            if inlinable_names.contains(name) {
                continue;
            }
            let body = &body.substs(&intrinsic_aliases);
            let tagged = tag_combinators_named(body, Some(name))
                .with_context(|| format!("tag_combinators on '{name}'"))?;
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
        println!(
            "  inlinable bindings round: +{added} (total {})",
            inlinable_bindings.len()
        );
    }
    println!(
        "  inlinable bindings total (fixed-point): {}",
        inlinable_bindings.len()
    );

    // Pre-expand: substitute collected definitions into each other so the
    // runtime inline pass sees them resolved (no multi-pass resolution
    // needed), apart from references kept by name: a self-recursive
    // inlinable's reference to itself, and one withheld to avoid capture.
    // The fixed point collects in dependency order, so a single forward
    // pass suffices. It substitutes capture-avoidingly, as the source path
    // does, so the two cannot diverge (eu-oaz72.189).
    let inlinable_bindings =
        eucalypt::core::inline::reduce::pre_expand_blob_inlines(inlinable_bindings)
            .context("pre-expanding inlinable bindings")?;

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
    let derived = eucalypt::core::analyse_demand::derive_top_level_signatures(&core_expr);
    let demand_signatures: Vec<Option<eucalypt::core::analyse_demand::DemandSignature>> =
        binding_bodies
            .iter()
            .map(|(name, _)| derived.get(name).cloned().flatten())
            .collect();
    println!(
        "  demand signatures derived: {}/{} slots",
        demand_signatures.iter().filter(|s| s.is_some()).count(),
        demand_signatures.len()
    );

    // ── 5c. Read each binding's arity from its form (eu-oaz72.80) ────────────
    // The STG compiler chooses `DirectApp` for a call to a prelude global
    // from this, not from the length of the slot's demand signature, so
    // dispatch does not depend on strictness.
    let arities = eucalypt::eval::stg::arity::prelude_arities(&binding_bodies, &name_to_slot);
    println!(
        "  arities read: {}/{} slots",
        arities.iter().filter(|a| a.is_some()).count(),
        arities.len()
    );

    // ── 6. Compile each binding body independently with Ref::G for peers ─────
    let mut source_map = eucalypt::common::sourcemap::SourceMap::new();
    let runtime = make_standard_runtime(&mut source_map)
        .context("building the standard runtime for the blob")?;

    let stg_settings = eucalypt::eval::stg::StgSettings {
        generate_annotations: false,
        suppress_updates: false,
        // Inline intrinsic wrappers, as user and source-mode code compile
        // (eu-oaz72.47): the `IF` the inline pass leaves becomes a case.
        suppress_inlining: false,
        suppress_optimiser: false,
        render_type: eucalypt::eval::stg::RenderType::Headless,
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
            .with_context(|| format!("inline intrinsic aliases into '{name}'"))?;
        // Run the demand analysis and re-flatten over this body, as
        // `driver/eval.rs` does for user code and source mode does for the
        // whole prelude (eu-oaz72.175). Without it the body's inner
        // let/letrec bindings keep default demands: a local recursive
        // producer such as `range`'s `up` passes its counter unforced, and
        // the alias chain pins the list under a consumer.
        // Analysed as a nested value: source mode analyses a prelude body
        // inside the prelude block, never as the rendered root unit, so the
        // members of a namespace block must stay lazy.
        let (annotated, _signatures) = eucalypt::core::analyse_demand::DemandAnalyser::new()
            .with_prelude(Some(eucalypt::core::analyse_demand::PreludeSignatures {
                name_to_slot: &name_to_slot,
                sigs: &demand_signatures,
            }))
            .as_nested_value()
            .analyse(body);
        let annotated = eucalypt::core::reflatten::reflatten(&annotated);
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
        let stg = eucalypt::eval::stg::compile_named(
            &stg_settings,
            annotated,
            runtime.as_ref(),
            Some(name.as_str()),
        )
        .with_context(|| format!("STG compile binding '{name}'"))?;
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

    println!("  STG lambda forms compiled: {}", forms.len());

    // ── 6b. Capture each binding's prelude declaration span (eu-7x0r) ────────
    // Blob mode never loads prelude source, so a runtime trace frame naming a
    // prelude combinator has nowhere to point unless the declaration site
    // travels in the blob. Take it from the peeled body's own Smid, keeping
    // only spans that really are in `lib/prelude.eu` — the `__build` binding's
    // body lives in `build-meta.yaml` and the `__io` / `__args` pseudoblocks
    // have no source at all, so those record `None`.
    let prelude_file_id = loader.file_id_for(&locator);
    let binding_spans: Vec<Option<(u32, u32)>> = binding_bodies
        .iter()
        .map(|(_, body)| {
            let smid = eucalypt::common::sourcemap::HasSmid::smid(body);
            let info = loader.source_map().source_info_for_smid(smid)?;
            let span = info.span?;
            if info.file != prelude_file_id {
                return None;
            }
            Some((span.start().to_usize() as u32, span.end().to_usize() as u32))
        })
        .collect();
    println!(
        "  binding declaration spans captured: {}/{}",
        binding_spans.iter().filter(|s| s.is_some()).count(),
        binding_spans.len()
    );

    // ── 7. Extract binding names for the PreludeBlob (slot order) ────────────
    let names: Vec<String> = binding_bodies.into_iter().map(|(n, _)| n).collect();
    let name_to_slot: HashMap<String, usize> = names
        .iter()
        .enumerate()
        .map(|(i, n)| (n.clone(), i))
        .collect();

    // ── 8. Flatten lambda forms into a shared arena ───────────────────────────
    let (nodes, forms_pool, binding_entries) = flatten_forms_to_arena(&forms);

    println!(
        "  arena: {} nodes, {} forms ({} bindings)",
        nodes.len(),
        forms_pool.len(),
        binding_entries.len()
    );

    // ── 8b. Pre-encode the prelude BytecodeProgram (BV5, eu-amp9) ─────────────
    // Encode the fixed templates plus every global body (intrinsic wrappers
    // followed by the prelude bindings, in the same slot order the runtime
    // uses) with no program root. The bytecode engine loads this image
    // directly and appends only the user root (and the per-invocation
    // __args/__io overrides) at run time, instead of re-encoding the prelude.
    //
    // `runtime.globals()` here returns just the intrinsic wrappers (this
    // runtime has no prelude bindings set); `forms` are the prelude bindings.
    let bytecode = {
        use eucalypt::eval::stg::runtime::Runtime;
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
                    .reconstruct_form_annotated(
                        e,
                        eucalypt::common::sourcemap::Smid::global_slot(i as u32),
                    )
                    .expect("reconstruct prelude form for bytecode encode")
            })
            .collect();
        let mut all_globals = runtime.globals();
        all_globals.extend(prelude_forms);
        let (program, global_forms) = eucalypt::eval::bytecode::encode_prelude(&all_globals);
        println!(
            "  bytecode: {} bytes, {} constants, {} global forms",
            program.code.len(),
            program.constants.len(),
            global_forms.len(),
        );
        Some(PreludeBytecodeImage {
            program,
            global_forms,
        })
    };

    // ── 9. Encode the tagged desugared, per-unit prelude-side cores (eu-rb5n) ─
    let desugared_unit_cores_bytes =
        postcard::to_allocvec(&desugared_unit_cores).context("encode desugared_unit_cores")?;
    println!(
        "  desugared_unit_cores: {} bytes ({} tagged units)",
        desugared_unit_cores_bytes.len(),
        desugared_unit_cores.len(),
    );

    // ── 9b. Reconcile BlameSpec (source vocabulary) → FrameKind (blob/classifier
    // vocabulary) for the blob's blame table (eu-1tkk.7.11) ───────────────────
    //
    // Tolerant by construction: only names that both declared a blame
    // contract AND survived peeling into an actual global slot are kept —
    // a combinator without blame metadata simply isn't in the table (the
    // classifier treats absence as "no declared contract", not an error).
    let blame: HashMap<String, eucalypt::common::diagnostic_json::FrameKind> = desugar_phase_blame
        .into_iter()
        .filter(|(name, _)| name_to_slot.contains_key(name.as_str()))
        .map(|(name, spec)| {
            let kind = match spec {
                eucalypt::core::metadata::BlameSpec::Transparent => {
                    eucalypt::common::diagnostic_json::FrameKind::Transparent
                }
                eucalypt::core::metadata::BlameSpec::Boundary => {
                    eucalypt::common::diagnostic_json::FrameKind::Boundary
                }
            };
            (name, kind)
        })
        .collect();
    println!("  blame classifications retained in blob: {}", blame.len());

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
    println!("  foreign smid ceiling: {foreign_smid_ceiling}");

    // ── 10. Serialise and write ───────────────────────────────────────────────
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

    let bytes = blob.to_bytes().context("serialise PreludeBlob")?;
    std::fs::write(&blob_out, &bytes).with_context(|| format!("writing {}", blob_out.display()))?;

    let elapsed = t_start.elapsed();
    println!(
        "Wrote {} ({} bytes) in {:.2}s",
        blob_out.display(),
        bytes.len(),
        elapsed.as_secs_f64()
    );

    Ok(())
}

// ── Helpers ───────────────────────────────────────────────────────────────────

/// Find the workspace root by walking up from the xtask binary's directory.
fn workspace_root() -> Result<PathBuf> {
    // When run as `cargo xtask`, the working directory is the workspace root.
    let cwd = std::env::current_dir().context("current_dir")?;
    // Confirm there is a Cargo.toml (sanity check).
    if cwd.join("Cargo.toml").exists() {
        return Ok(cwd);
    }
    bail!("could not find workspace root (no Cargo.toml in {cwd:?})")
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
/// source-mode one, the hazard noted at `intrinsic_aliases` above.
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
) -> Result<RcExpr> {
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
        bail!("inline pass did not preserve the alias scope");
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

    /// A scratch workspace holding the blob's inputs from this one, with
    /// `extra` appended to its `lib/prelude.eu`.
    fn scratch_workspace(extra: &str) -> PathBuf {
        let real = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
        let dir = std::env::temp_dir().join(format!("eu-xtask-prelude-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&dir);
        let inputs = ["Cargo.toml", "build-meta.yaml", INTRINSIC_TABLE_PATH]
            .into_iter()
            .chain(DEMAND_ANALYSIS_PATHS.iter().copied());
        for rel in inputs {
            let to = dir.join(rel);
            std::fs::create_dir_all(to.parent().unwrap()).unwrap();
            std::fs::copy(real.join(rel), &to).unwrap();
        }
        let sources = read_stg_sources(&real)
            .unwrap()
            .into_iter()
            .chain(read_front_end_sources(&real).unwrap());
        for (rel, bytes) in sources {
            let to = dir.join(rel);
            std::fs::create_dir_all(to.parent().unwrap()).unwrap();
            std::fs::write(&to, bytes).unwrap();
        }
        let source = std::fs::read_to_string(real.join(PRELUDE_SOURCE_PATH)).unwrap();
        let prelude = dir.join(PRELUDE_SOURCE_PATH);
        std::fs::create_dir_all(prelude.parent().unwrap()).unwrap();
        std::fs::write(prelude, format!("{source}\n{extra}")).unwrap();
        dir
    }

    /// A plain string does not process `\"`, so a prelude doc string
    /// written with it ends at the `\` and leaves stray names behind. The
    /// blob compile rejects it, naming the first stray name, exactly as
    /// the source-prelude path does (the matching test is
    /// `source_prelude_rejects_doc_string_with_escaped_quote` in
    /// `src/driver/source.rs`; eu-oaz72.125).
    #[test]
    fn blob_compile_rejects_doc_string_with_escaped_quote() {
        let dir = scratch_workspace("` { doc: \"say \\\"hi\\\" now\" }\ndoc-probe: __NULL\n");
        let result = compile_prelude_in(&dir);
        let _ = std::fs::remove_dir_all(&dir);
        let message = format!("{:#}", result.expect_err("the blob compile must fail"));
        assert!(
            message.contains("unresolved variable: hi"),
            "unexpected error: {message}"
        );
    }
}
