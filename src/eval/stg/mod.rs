//! An implementation of a spineless tagless G-machine variant plus a
//! compiler for core syntax that targets it.
//!
pub mod arena;
pub mod arith;
pub mod arity;
pub mod array;
#[cfg(not(target_arch = "wasm32"))]
pub mod blob;
pub mod block;
pub mod boolean;
pub mod compiler;
pub mod constant;
pub mod contract;
pub mod debug;
pub mod dict;
pub mod embed;
pub mod emit;
pub mod encoding;
pub mod eq;
pub mod expect;
pub mod force;
pub mod graph;
pub mod io;
pub mod json_to_stg;
pub mod list;
pub mod materialise;
pub mod meta;
pub mod null;
pub mod optimiser;
pub mod panic;
pub mod parallel;
pub mod parse_string;
pub mod platform;
pub mod pretty;
pub mod printf;
pub mod prng;
pub mod render;
pub mod render_to_string;
pub mod running;
pub mod runtime;
pub mod set;
pub mod stream;
pub mod stream_intrinsic;
pub mod stream_prng;
pub mod string;
pub mod support;
pub mod syntax;
pub mod tags;
pub(crate) mod testing;
pub mod time;
pub mod typedata;
pub mod vec;
pub mod version;
/// Single source of truth for the pre-compiled prelude blob's freshness
/// hash — the wire-format version constant, the paths that feed the hash,
/// and the staleness verdict.
///
/// This module's source file is also `include!`d verbatim by the crate-root
/// `build.rs`, so that `build.rs`, `cargo xtask prelude-compile` and the
/// enforcement tests share one definition rather than three that must be
/// hand-kept in step (eu-3skeg).
pub mod wire_format;
pub mod wrap;

use std::{collections::HashMap, fmt, rc::Rc, str::FromStr};

use crate::{common::sourcemap::SourceMap, core::expr::RcExpr};

use self::{compiler::CompileError, runtime::Runtime, syntax::StgSyn};

/// Build the standard runtime: every intrinsic's implementation, prepared
/// against `source_map`.
///
/// Fails with `ExecutionError::IntrinsicCatalogueTooLarge`, before any
/// wrapper is built, when the intrinsic catalogue outgrows `IntrinsicIndex`
/// (eu-4verz).
pub fn make_standard_runtime(
    source_map: &mut SourceMap,
) -> Result<Box<runtime::StandardRuntime>, crate::eval::error::ExecutionError> {
    build_standard_runtime(source_map, crate::eval::intrinsics::catalogue().len())
}

/// [`make_standard_runtime`] for a catalogue of `catalogue_len` entries.
/// The length is a parameter so a test can show that an oversize catalogue
/// stops the build with an error.
fn build_standard_runtime(
    source_map: &mut SourceMap,
    catalogue_len: usize,
) -> Result<Box<runtime::StandardRuntime>, crate::eval::error::ExecutionError> {
    crate::eval::intrinsics::check_catalogue_size(catalogue_len)?;
    let mut rt = runtime::StandardRuntime::default();
    rt.prepare(source_map);
    Ok(Box::new(rt))
}

/// What type of render-wrapping to apply to the compiled code
#[derive(Copy, Debug, Clone, PartialEq, Eq, Default)]
pub enum RenderType {
    /// No rendering - calculate only
    Headless,
    /// Render a fragment (suitable for -e flag)
    RenderFragment,
    /// Render an entire document (source must be a block)
    #[default]
    RenderDoc,
}

impl FromStr for RenderType {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "headless" => Ok(RenderType::Headless),
            "fragment" => Ok(RenderType::RenderFragment),
            "doc" => Ok(RenderType::RenderDoc),
            _ => Err("unknown STG render type".to_string()),
        }
    }
}

impl fmt::Display for RenderType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Headless => write!(f, "headless"),
            Self::RenderFragment => write!(f, "fragment"),
            Self::RenderDoc => write!(f, "doc"),
        }
    }
}

/// Settings to control compilation and execution of STG code
#[derive(Debug, Clone, Default)]
pub struct StgSettings {
    /// Generate annotations for stack traces in compiled output
    pub generate_annotations: bool,
    /// Trace steps during execution
    pub trace_steps: bool,
    /// Whether to generate a top-level render / render-doc call
    pub render_type: RenderType,
    /// Suppress thunks and updates (i.e call-by-name)
    pub suppress_updates: bool,
    /// Suppress inlining of intrinsic wrappers
    pub suppress_inlining: bool,
    /// Suppress optimiser
    pub suppress_optimiser: bool,
    /// Limit managed heap to SIZE MiB
    pub heap_limit_mib: Option<usize>,
    /// Dump heap to stderr at GC time for debugging
    pub heap_dump_at_gc: bool,
    /// Test mode: `__EXPECT` failures return false instead of panicking
    pub test_mode: bool,
    /// Prelude binding name → slot index (relative to `INTRINSIC_COUNT`).
    ///
    /// When set, `Var::Free(name)` references to prelude names are compiled to
    /// `Ref::G(intrinsic_count + slot)` rather than `CompileError::FreeVar`.
    /// Populated from `PreludeBlob.name_to_slot` when the blob path is active.
    pub prelude_globals: Option<HashMap<String, usize>>,
    /// Suppress the demand analysis pass (all demands remain at Unknown).
    pub suppress_demand_analysis: bool,
    /// Demand signatures of the prelude globals, by prelude slot, from
    /// `PreludeBlob::demand_signatures` (eu-oaz72.77). Used with
    /// `prelude_globals` for calls whose callee resolves to a prelude global.
    pub prelude_demand_sigs: compiler::PreludeDemandSignatures,
    /// Arities of the prelude globals, by prelude slot, from
    /// `PreludeBlob::arities` (eu-oaz72.80). Used with `prelude_globals` to
    /// choose `DirectApp` for calls whose callee resolves to a prelude
    /// global.
    pub prelude_arities: compiler::PreludeArities,
    /// Run-time annotations for the identity functions cook made of lone
    /// anaphors, by the lambda's own `Smid`
    /// (`SourceMap::lone_anaphor_annotations`, eu-fnhjw).
    pub lambda_annotations: compiler::LambdaAnnotations,
}

/// Compile core syntax to STG ready for execution
///
/// This mutates the STANDARD_RUNTIME with annotation info!
pub fn compile(
    settings: &StgSettings,
    expr: RcExpr,
    runtime: &dyn Runtime,
) -> Result<Rc<StgSyn>, CompileError> {
    let compiler = compiler::Compiler::new(
        settings.generate_annotations,
        settings.render_type,
        settings.suppress_updates,
        settings.suppress_inlining,
        settings.suppress_optimiser,
        runtime.intrinsics(),
        settings.prelude_globals.clone(),
    )
    .with_prelude_demand_sigs(settings.prelude_demand_sigs.clone())
    .with_prelude_arities(settings.prelude_arities.clone())
    .with_lambda_annotations(settings.lambda_annotations.clone());
    compiler.compile(expr)
}

/// Like `compile`, but with a self-recursion context for the compiled
/// expression (eu-e3c3i).
///
/// Used by `xtask prelude-compile` when compiling each peeled prelude
/// binding independently: the binding's recursive self-reference is
/// `Var::Free(<own name>)` after peeling, so demand analysis cannot mark
/// it `recursive`. Passing the binding's own name here lets the compiler
/// detect self-recursive call sites and set `eager_args` on them, which
/// prevents the per-iteration `Atom{Ref::L}` indirection-chain build-up
/// on lazily-threaded parameters (the O(N²) behind eu-e3c3i). See
/// `Compiler::compile_with_self_recurse`.
pub fn compile_named(
    settings: &StgSettings,
    expr: RcExpr,
    runtime: &dyn Runtime,
    self_recurse: Option<&str>,
) -> Result<Rc<StgSyn>, CompileError> {
    let compiler = compiler::Compiler::new(
        settings.generate_annotations,
        settings.render_type,
        settings.suppress_updates,
        settings.suppress_inlining,
        settings.suppress_optimiser,
        runtime.intrinsics(),
        settings.prelude_globals.clone(),
    )
    .with_prelude_demand_sigs(settings.prelude_demand_sigs.clone())
    .with_prelude_arities(settings.prelude_arities.clone())
    .with_lambda_annotations(settings.lambda_annotations.clone());
    compiler.compile_with_self_recurse(expr, self_recurse)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::eval::error::ExecutionError;
    use crate::eval::intrinsics::{catalogue, implementations, INTRINSIC_INDEX_LIMIT};
    use std::collections::HashSet;

    /// eu-4verz: building a runtime checks the catalogue size first, so a
    /// catalogue too large for `IntrinsicIndex` is an error, not a panic in
    /// a wrapper's index conversion.
    ///
    /// Fault injection: removing the `check_catalogue_size` call from
    /// `build_standard_runtime` fails this test.
    #[test]
    fn building_a_runtime_rejects_an_oversize_catalogue() {
        let mut source_map = SourceMap::new();
        assert!(build_standard_runtime(&mut source_map, catalogue().len()).is_ok());
        match build_standard_runtime(&mut source_map, INTRINSIC_INDEX_LIMIT + 1) {
            Err(ExecutionError::IntrinsicCatalogueTooLarge(count, limit)) => {
                assert_eq!(count, INTRINSIC_INDEX_LIMIT + 1);
                assert_eq!(limit, INTRINSIC_INDEX_LIMIT);
            }
            Ok(_) => panic!("an oversize catalogue must not build a runtime"),
            Err(e) => panic!("expected IntrinsicCatalogueTooLarge, found {e}"),
        }
    }

    /// Every row of the table has a name of its own, and its implementation
    /// knows which row it is (eu-xind0.9). A row cannot lack an
    /// implementation, and no two rows can share one.
    ///
    /// Fault injection: repeating a name in the table, or numbering the rows
    /// from 1 in `Position`, fails this test.
    #[test]
    fn every_row_has_a_name_and_knows_its_place() {
        let mut names = HashSet::new();
        for (position, implementation) in implementations().iter().enumerate() {
            let name = catalogue()[position].name();
            assert_eq!(implementation.index(), position, "{name}");
            assert_eq!(implementation.name(), name);
            assert!(names.insert(name), "{name} is in the table twice");
        }
        assert_eq!(names.len(), catalogue().len());
    }

    /// No wrapper boxes its intrinsic's result: a box made in a wrapper is
    /// closed over the wrapper's frames, so it keeps the call's arguments for
    /// as long as the result lives, and a loop whose state is such a result
    /// keeps every step (eu-awt2c). The intrinsic makes the box itself
    /// (`support::machine_return_str` and its like).
    ///
    /// Fault injection: boxing the call in `wrap::wrap`, or in the wrapper of
    /// `STR`, `JOIN`, `FMT`, `FROM_CODE_POINTS` or `ARRAY.GET`, fails this
    /// test.
    #[test]
    fn no_wrapper_returns_a_box_over_its_own_frames() {
        use crate::common::sourcemap::Smid;
        use syntax::{Ref, StgSyn};
        use tags::DataConstructor;

        /// Whether `syn` can return a boxed scalar whose content is in the
        /// frames around it.
        fn returns_local_box(syn: &StgSyn) -> bool {
            match syn {
                StgSyn::Cons { tag, args } => {
                    matches!(
                        DataConstructor::try_from(*tag),
                        Ok(DataConstructor::BoxedNumber
                            | DataConstructor::BoxedString
                            | DataConstructor::BoxedSymbol
                            | DataConstructor::BoxedZdt)
                    ) && args.iter().any(|a| matches!(a, Ref::L(_)))
                }
                StgSyn::Case {
                    branches, fallback, ..
                } => {
                    branches.iter().any(|(_, b)| returns_local_box(b))
                        || fallback.as_deref().is_some_and(returns_local_box)
                }
                StgSyn::Let { body, .. }
                | StgSyn::LetRec { body, .. }
                | StgSyn::Ann { body, .. }
                | StgSyn::Seq { body, .. } => returns_local_box(body),
                StgSyn::DeMeta {
                    handler, or_else, ..
                } => returns_local_box(handler) || returns_local_box(or_else),
                StgSyn::FusedPrimop { inner, .. } => returns_local_box(inner),
                StgSyn::Atom { .. }
                | StgSyn::App { .. }
                | StgSyn::DirectApp { .. }
                | StgSyn::Bif { .. }
                | StgSyn::Meta { .. }
                | StgSyn::LookupLit { .. }
                | StgSyn::BlackHole => false,
            }
        }

        let boxing: Vec<String> = crate::eval::intrinsics::implementations()
            .iter()
            .filter(|i| returns_local_box(i.wrapper(Smid::fake(0)).body()))
            .map(|i| i.name().to_string())
            .collect();
        assert!(
            boxing.is_empty(),
            "wrappers that box their result: {boxing:?}"
        );
    }

    /// `compile`, the entry point the driver calls, takes the prelude
    /// globals' arities from `StgSettings::prelude_arities`: a saturated
    /// call to a prelude global is a `DirectApp` with no demand signature
    /// for it, and a plain `App` with a signature but no arity
    /// (eu-oaz72.80).
    #[test]
    fn compile_takes_prelude_arities_from_settings() {
        use crate::common::sourcemap::Smid;
        use crate::core::demand::Demand;
        use crate::core::expr::{acore, core};

        let mut source_map = SourceMap::new();
        let runtime = make_standard_runtime(&mut source_map).unwrap();
        let call = core::app(
            Smid::fake(3),
            acore::var("pair".to_string()),
            vec![acore::num(1), acore::num(2)],
        );
        let compile_with = |arities: Vec<Option<usize>>, sigs: Vec<Option<Vec<Demand>>>| {
            let settings = StgSettings {
                prelude_globals: Some([("pair".to_string(), 0)].into_iter().collect()),
                prelude_arities: std::sync::Arc::new(arities),
                prelude_demand_sigs: std::sync::Arc::new(sigs),
                ..Default::default()
            };
            let stg = compile(&settings, call.clone(), runtime.as_ref()).unwrap();
            format!("{stg:?}").contains("DirectApp")
        };
        assert!(compile_with(vec![Some(2)], vec![]));
        assert!(!compile_with(
            vec![],
            vec![Some(vec![Demand::lazy_multi(), Demand::lazy_multi()])]
        ));
    }
}
