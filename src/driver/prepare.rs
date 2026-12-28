//! Prepare core expression for evaluation
use crate::core::cook::fixity::untype_library_operators;
use crate::core::expr::RcExpr;
use crate::core::target::Target;
use crate::core::typecheck::resolve_typedata::resolve_typedata_aliases;
use crate::driver::error::EucalyptError;
use crate::driver::options::EucalyptOptions;
use crate::driver::source::ParsedAst;
use crate::driver::source::SourceLoader;
use crate::syntax::export::embed::Embed;
use crate::syntax::export::pretty::express;
use crate::syntax::input::{Input, Locator};
use crate::syntax::rowan::kind::SyntaxNode;
use crate::{common::prettify::prettify, core::export};
use rowan::ast::AstNode;
use std::collections::HashMap;
use std::io::{self, Write};
use std::time::Instant;

use super::statistics::Timings;

/// Whether to exit or continue on to later phases
pub enum Command {
    /// Continue to next phase
    Continue,
    /// Exit command line
    Exit,
}

/// Collect the type aliases that resolve s-string `TypeData` at run time,
/// from the pre-prune core expression.
///
/// In source mode the expression contains the prelude, so an unseeded check
/// sees its types. On the blob path the prelude is not merged in, so the
/// check is seeded with the blob's prelude type summary: otherwise every
/// prelude function and operator is free and an inferred `type-def` /
/// `result-def` alias records `any` for each field computed by one
/// (eu-porum). A `prelude:` override is merged in as source, so it takes
/// the unseeded check. The aliases' only consumer is
/// `resolve_typedata_aliases`, so a program without a `TypeData` literal
/// skips the seeded check and its prelude summary build.
fn collect_type_aliases(
    loader: &SourceLoader,
    core_expr: &RcExpr,
) -> HashMap<String, crate::core::typecheck::types::Type> {
    use crate::core::typecheck::check::type_check;

    if loader.prelude_override().is_none() {
        if let Some(blob) = loader.prelude_blob() {
            if !contains_typedata(core_expr) {
                return HashMap::new();
            }
            if let Some(summary) = crate::driver::check::blob_prelude_summary(blob) {
                return crate::core::typecheck::check::type_check_aliases_with_seed(
                    core_expr, &summary,
                );
            }
        }
    }

    type_check(core_expr).1
}

/// Whether `expr` contains a `TypeData` literal (an s-string).
fn contains_typedata(expr: &RcExpr) -> bool {
    use crate::core::expr::{Expr, Primitive};

    expr.any_node(|e| matches!(e, Expr::Literal(_, Primitive::TypeData(_))))
}

/// Use the loader to process the inputs according to the options
pub fn prepare(
    opt: &EucalyptOptions,
    loader: &mut SourceLoader,
    stats: &mut Timings,
) -> Result<Command, EucalyptError> {
    // `--collect-as` keeps these apart from the inputs it collects; otherwise
    // every input is merged alike.
    let (prologue_inputs, other_inputs) = if opt.collection().is_some() {
        let collected = [opt.explicit_inputs(), opt.epilogue_inputs()].concat();
        (opt.prologue_inputs().to_vec(), collected)
    } else {
        (opt.inputs(), Vec::new())
    };

    // When the pre-compiled prelude blob is active, skip loading the prelude
    // source entirely.  The blob provides operators (for cook seeding), type
    // summary (for type checking), and compiled globals (for STG Ref::G
    // resolution).  Removing the prelude from the input list means it is not
    // loaded, translated, or merged — the dominant latency saving.  A prelude
    // that `--collect-as` collects is wanted as data, so it is still loaded.
    let prologue_inputs = if loader.has_prelude_blob() {
        let default_prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
        prologue_inputs
            .into_iter()
            .filter(|i| i != &default_prelude)
            .collect()
    } else {
        prologue_inputs
    };

    let inputs = [prologue_inputs.as_slice(), other_inputs.as_slice()].concat();

    // Before the main load loop, check the explicit inputs for a `prelude:`
    // metadata key.  If found, the alternative prelude is loaded and stored
    // as a prelude override.  This pre-pass runs before any other loading so
    // that the override only applies to the primary invocation — not to
    // re-imports triggered by the test harness's validate phase.
    loader.detect_and_load_prelude_override(opt.explicit_inputs())?;

    {
        let t = Instant::now();
        let mut load_errors: Vec<EucalyptError> = Vec::new();

        for i in &inputs {
            if let Err(e) = loader.load(i) {
                // Only I/O and structural errors abort here; parse errors are
                // collected inside the loader and drained separately below.
                load_errors.push(e);
            }
        }

        stats.record("parse", t.elapsed());

        if !load_errors.is_empty() {
            diagnose_additional(loader, &load_errors);
            return Err(load_errors.into_iter().next().unwrap());
        }

        // Drain parse errors collected while loading.  The partial tree (with
        // ERROR_STOWAWAYS nodes) has been stored regardless of errors, so dump
        // and check modes can access it.  For evaluation we abort after
        // reporting all errors so the user receives complete diagnostic output.
        let parse_errors = loader.drain_parse_errors();
        if !parse_errors.is_empty() {
            // Dump and test modes can continue with the partial tree —
            // ErrEliminated sentinels are safe throughout the pipeline.
            let can_continue = opt.parse_only()
                || opt.dump_desugared()
                || opt.dump_cooked()
                || opt.dump_split()
                || opt.dump_inlined()
                || opt.dump_pruned()
                || opt.dump_demands()
                || opt.test();

            if can_continue {
                // Report ALL errors — we're not returning one to the caller.
                for e in &parse_errors {
                    let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
                    loader.diagnose_to_stderr(&diag);
                }
            } else {
                // Report errors beyond the first — error[0] will be printed
                // by the caller when it handles the returned Err.
                for e in parse_errors.iter().skip(1) {
                    let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
                    loader.diagnose_to_stderr(&diag);
                }
                return Err(parse_errors.into_iter().next().unwrap());
            }
        }
    }

    // If any loaded unit requested a prelude override, substitute it in the
    // inputs list for the translate and merge phases.  The default prelude
    // (`Resource("prelude")`) is replaced by the user-specified prelude.
    // If no default prelude was present (--no-prelude mode), the override is
    // prepended so it is still available for merging.
    let effective_prologue =
        substitute_prelude_override(&prologue_inputs, loader.prelude_override(), true);
    let effective_inputs = [effective_prologue.as_slice(), other_inputs.as_slice()].concat();

    // If we're dumping parses, dump every file read during the load
    if opt.parse_only() {
        let mut out = io::stdout().lock();
        for (loc, ast) in loader.asts() {
            writeln!(out, "--- {loc} ---\n")?;
            dump_ast(ast, opt, &mut out)?;
        }
        return Ok(Command::Exit);
    }

    // Consume the ASTs and transform into Core syntax
    {
        let t = Instant::now();
        let mut translate_errors: Vec<EucalyptError> = Vec::new();

        for i in &effective_inputs {
            if let Err(e) = loader.translate(i) {
                translate_errors.push(e);
            }
        }

        stats.record("translate", t.elapsed());

        if !translate_errors.is_empty() {
            diagnose_additional(loader, &translate_errors);
            return Err(translate_errors.into_iter().next().unwrap());
        }
    }

    // Optionally collect explicit inputs together
    {
        let t = Instant::now();

        if let Some(collection_name) = opt.collection() {
            loader.collect_and_merge_units(
                collection_name,
                opt.name_inputs(),
                &effective_prologue,
                opt.explicit_inputs(),
                opt.epilogue_inputs(),
            )?;
        } else {
            loader.merge_units(&effective_inputs)?;
        }

        stats.record("merge", t.elapsed());
    }

    // Replace body with reference to target if specified
    {
        let t = Instant::now();

        if let Some(target) = opt.target() {
            loader.retarget(target)?;
        } else if loader.core().has_target("main") && opt.evaluand().is_none() {
            loader.retarget("main")?;
        }

        stats.record("retarget", t.elapsed());
    }

    // List targets discovered
    if opt.list_targets() {
        let mut out = io::stdout().lock();
        writeln!(out, "Available targets\n")?;
        for t in format_target_table(loader.core().targets.iter()) {
            writeln!(out, "{t}")?;
        }

        writeln!(out, "\nFrom inputs\n")?;
        for i in &inputs {
            writeln!(out, "  - {i}")?;
        }
        return Ok(Command::Exit);
    }

    // Prior to further processing, dump?
    if opt.dump_desugared() {
        let c = loader.core();
        dump_core(&c.expr, loader, opt)?;
        return Ok(Command::Exit);
    }

    // Test plan analysis only needs desugaring (to discover targets).
    // Test *execution* (plan_only = false) continues to cook and beyond.
    if opt.plan_only() {
        return Ok(Command::Continue);
    }

    // Cook soup
    {
        let t = Instant::now();

        loader.cook()?;

        stats.record("cook", t.elapsed());
    }

    if opt.dump_cooked() {
        let c = loader.core();
        dump_core(&c.expr, loader, opt)?;
        return Ok(Command::Exit);
    }

    // Split LetRec scopes into minimal Let/LetRec via SCC decomposition.
    // This runs after cook (operator precedence resolution) so free
    // variable analysis is accurate, and before hoist/inline so that
    // downstream passes benefit from smaller, non-recursive scopes.
    {
        let t = Instant::now();

        loader.split_letrecs();

        stats.record("split-letrecs", t.elapsed());
    }

    if opt.dump_split() {
        let c = loader.core();
        dump_core(&c.expr, loader, opt)?;
        return Ok(Command::Exit);
    }

    // Collect type aliases from the full (unpruned) expression.
    //
    // Target pruning removes bindings whose `type-def:` / `result-def:`
    // metadata defines aliases used by s-string TypeData values.  Because
    // s-strings reference types by name (opaque to DCE), the aliases must
    // be captured before any elimination pass runs.
    //
    // They are also captured before namespace hoisting, so the checker sees
    // `str.of` as a lookup in the `str` namespace, as `eu check` and the
    // eval-path check do. On the blob path hoisting rewrites it to the blob
    // global `__str_of`, which no prelude type summary names (eu-porum).
    {
        let core_expr = loader.core().expr.clone();
        let aliases = collect_type_aliases(loader, &core_expr);
        if !aliases.is_empty() {
            loader.set_type_aliases(aliases);
        }
    }

    // Hoist inlinable namespace members to top-level bindings.
    //
    // This pass lifts `Lam(_, true, _)` and `Intrinsic` members of namespace
    // `DefaultBlockLet` bindings (e.g. `str.upper`) to named top-level bindings
    // (`__str_upper`) and rewrites `Lookup(Var(ns), member)` to direct `Var`
    // references.  The inliner can then work on individual functions without
    // distributing the whole namespace block.
    {
        let t = Instant::now();

        loader.hoist_namespaces()?;

        stats.record("hoist", t.elapsed());
    }

    // Prune unused bindings to reduce inline overhead
    if !opt.no_dce() {
        let t = Instant::now();

        loader.eliminate()?;

        stats.record("eliminate-1", t.elapsed());
    }

    // Check for assignment-style declarations (e.g. `result = 42`) before injecting
    // the blob's inline cores.  The verifier looks for `App(=, [Var::Free(name),
    // ...])` with `=` either free (blob path) or bound to the prelude's `=`
    // (source path), and treats a blob prelude global as defined, so both
    // prelude modes agree (eu-oaz72.134).  After injection the `=` combinator
    // is distributed and replaced, so on the blob path the pattern is only
    // visible here; the final verify below still catches it on the source path.
    {
        let errors = loader.verify()?;
        if !errors.is_empty() {
            let eu_errors: Vec<EucalyptError> =
                errors.into_iter().map(EucalyptError::Core).collect();
            diagnose_additional(loader, &eu_errors);
            return Err(eu_errors.into_iter().next().unwrap());
        }
    }

    // Eval-path type warnings are computed separately by `bin/eu.rs`, after
    // `prepare()` returns: the blob path calls
    // `run_type_checker_from_blob_core` (merged check against the blob's
    // baked prelude-side cores, no prelude source load); non-blob configs
    // call `run_type_checker` (eu-rb5n). An interim version of this check ran
    // here, seeded only with the blob's prelude type *summary* rather than
    // its definitions — that missed record-membership constraints that need
    // the actual prelude bindings (harness 065), so it was replaced.

    // Inject inlinable prelude combinators from blob before inline pass.
    // In the blob path the prelude is not loaded, so prelude function names
    // appear as Var::Free in user code.  Injecting the combinator lambdas as
    // a Let scope gives the inline pass visible definitions to distribute.
    // No-op when EU_SOURCE_PRELUDE=1 or no blob is active.
    loader.inject_prelude_inlinable_bindings();

    // Run inline pass
    {
        let t = Instant::now();

        for _ in 0..2 {
            loader.inline()?;
        }

        stats.record("inline", t.elapsed());
    }

    // Run destructure fusion pass: fold static Lookup(Block{...}, key) and
    // HEAD/TAIL(List[...]) patterns that arise after the inline pass
    // distributes destructuring lambdas to their call sites.
    {
        let t = Instant::now();
        loader.fuse_destructure()?;
        stats.record("fuse-destructure", t.elapsed());
    }

    if opt.dump_inlined() {
        let c = loader.core();
        dump_core(&c.expr, loader, opt)?;
        return Ok(Command::Exit);
    }

    // Prune unused bindings
    if !opt.no_dce() {
        let t = Instant::now();

        loader.eliminate()?;

        stats.record("eliminate-2", t.elapsed());
    }

    // Extract demand annotations AFTER the final eliminate pass so the
    // prune pass has populated CoreBinding::demand with cardinality
    // information.  This populates UnitInterface.demands for cross-unit
    // strictness signatures (W9 §3.7).
    loader.extract_demands();

    if opt.dump_pruned() {
        let c = loader.core();
        dump_core(&c.expr, loader, opt)?;
        return Ok(Command::Exit);
    }

    if opt.dump_demands() {
        let c = loader.core();
        // In blob mode the program's calls of prelude globals take the
        // signatures derived for them when the blob was built, as the
        // executor's analysis does (eu-oaz72.92), so the dump shows what
        // is compiled (eu-oaz72.105).
        let prelude =
            loader
                .prelude_blob()
                .map(|b| crate::core::analyse_demand::PreludeSignatures {
                    name_to_slot: &b.name_to_slot,
                    sigs: &b.demand_signatures,
                });
        let (annotated, sigs) =
            crate::core::analyse_demand::analyse_demands_with_prelude(&c.expr, prelude);
        dump_core(&annotated, loader, opt)?;
        // Print demand annotations for all let-bound names, with each
        // let-bound lambda's signature.
        let mut out = io::stdout().lock();
        writeln!(out, "\n-- demand annotations --")?;
        crate::core::analyse_demand::print_demands(&annotated, &mut out)?;
        // Print signature table summary.
        writeln!(out, "\n-- signature table ({} entries) --", sigs.len())?;
        for (key, sig) in &sigs {
            let demands: Vec<String> = sig
                .iter()
                .map(|d| format!("({:?},{:?})", d.strictness, d.cardinality))
                .collect();
            writeln!(out, "  {:016x}: [{}]", key, demands.join(", "))?;
        }
        return Ok(Command::Exit);
    }

    // Verify
    let errors = {
        let t = Instant::now();

        let errors = loader.verify()?;

        stats.record("eliminate", t.elapsed());

        errors
    };

    if !errors.is_empty() {
        // Content verifier errors (e.g. always-divergent self-assignments) are
        // fatal: continuing to evaluate would only produce a second, less
        // informative runtime error (e.g. "infinite loop detected") for the
        // same underlying problem.  Report all errors and stop.
        let eu_errors: Vec<EucalyptError> = errors.into_iter().map(EucalyptError::Core).collect();
        diagnose_additional(loader, &eu_errors);
        return Err(eu_errors.into_iter().next().unwrap());
    }

    Ok(Command::Continue)
}

/// Recursively print a Rowan SyntaxNode tree with indentation.
///
/// Interior nodes show their kind and text range.
/// Leaf tokens show their kind, text range, and quoted text content.
fn print_syntax_tree(node: &SyntaxNode, indent: usize, out: &mut dyn Write) -> io::Result<()> {
    let pad = "  ".repeat(indent);
    let range = node.text_range();
    writeln!(
        out,
        "{pad}{:?} {}..{}",
        node.kind(),
        u32::from(range.start()),
        u32::from(range.end())
    )?;
    for child in node.children_with_tokens() {
        match child {
            rowan::NodeOrToken::Node(n) => print_syntax_tree(&n, indent + 1, out)?,
            rowan::NodeOrToken::Token(t) => {
                let tr = t.text_range();
                writeln!(
                    out,
                    "{pad}  {:?} {}..{} {:?}",
                    t.kind(),
                    u32::from(tr.start()),
                    u32::from(tr.end()),
                    t.text()
                )?;
            }
        }
    }
    Ok(())
}

/// Dump AST expression using whatever format specified by options
fn dump_ast(ast: &ParsedAst, opt: &EucalyptOptions, out: &mut dyn Write) -> io::Result<()> {
    if opt.quote_embed() {
        match ast {
            ParsedAst::Unit(unit) => {
                let embedded = unit.embed();
                writeln!(out, "{}\n", express(&embedded))?;
            }
            ParsedAst::Soup(soup) => {
                let embedded = soup.embed();
                writeln!(out, "{}\n", express(&embedded))?;
            }
        }
    } else if opt.quote_debug() {
        writeln!(out, "{ast:#?}")?;
    } else {
        let node = match ast {
            ParsedAst::Unit(unit) => unit.syntax().clone(),
            ParsedAst::Soup(soup) => soup.syntax().clone(),
        };
        print_syntax_tree(&node, 0, out)?;
    }
    Ok(())
}

/// Dump core expression using whatever format specified by options
fn dump_core(
    expr: &RcExpr,
    loader: &SourceLoader,
    opt: &EucalyptOptions,
) -> Result<(), EucalyptError> {
    let mut out = io::stdout().lock();
    if opt.quote_embed() {
        // The definition of a type that `expr` names may have been pruned, so
        // write what the name stands for, as evaluation would use it.
        let expr = resolve_typedata_aliases(expr, loader.type_aliases())?;
        let expr = untype_library_operators(&expr, loader.source_map());
        let quoted = export::quote_embed_core_unit(&expr).map_err(|reason| {
            io::Error::other(format!(
                "this core expression cannot be written with --embed: {reason}"
            ))
        })?;
        write!(out, "{quoted}")?;
    } else if opt.quote_debug() {
        writeln!(out, "{expr:#?}")?;
    } else {
        // direct expression
        write!(out, "{}", prettify(expr))?;
    }
    Ok(())
}

/// Print diagnostics for all errors beyond the first.
///
/// The first error is returned to the caller which will print it
/// separately, so we only diagnose errors at index 1 onwards. This
/// allows the user to see all errors from a phase at once rather than
/// stopping at the first one.
fn diagnose_additional(loader: &SourceLoader, errors: &[EucalyptError]) {
    for e in errors.iter().skip(1) {
        let diag = e.to_diagnostic_with_source(loader.source_map(), loader.files());
        loader.diagnose_to_stderr(&diag);
    }
}

/// Substitute a prelude override for the default `Resource("prelude")` entry.
///
/// When `prepend_if_absent` is set and no default prelude was present
/// (`--no-prelude`), the override is prepended so it still participates in
/// the merge.  Shared by evaluation (`prepare`) and `eu check`.
pub(crate) fn substitute_prelude_override(
    inputs: &[Input],
    override_input: Option<&Input>,
    prepend_if_absent: bool,
) -> Vec<Input> {
    let Some(override_input) = override_input else {
        return inputs.to_vec();
    };
    let default_prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");
    let mut replaced = false;
    let mut result: Vec<Input> = inputs
        .iter()
        .map(|i| {
            if i == &default_prelude && !replaced {
                replaced = true;
                override_input.clone()
            } else {
                i.clone()
            }
        })
        .collect();
    if !replaced && prepend_if_absent {
        result.insert(0, override_input.clone());
    }
    result
}

/// Format the target list
fn format_target_table<'a>(targets: impl Iterator<Item = &'a Target>) -> Vec<String> {
    let mut pairs: Vec<(String, String)> = vec![];
    let mut len = 0;
    for t in targets {
        let prefix = format!(" - {t}");
        len = len.max(prefix.len());
        pairs.push((prefix, t.doc().clone()));
    }

    let doc_column = len + 2;
    let mut lines: Vec<String> = pairs
        .into_iter()
        .map(|(pre, doc)| format!("{pre:doc_column$}{doc}"))
        .collect();
    lines.sort();
    lines
}
