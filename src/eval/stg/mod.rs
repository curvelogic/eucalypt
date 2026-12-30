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
mod testing;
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

use crate::{
    common::sourcemap::SourceMap, core::expr::RcExpr, eval::machine::intrinsic::StgIntrinsic,
};

use self::{
    compiler::CompileError,
    runtime::{NativeVariant, Runtime},
    syntax::StgSyn,
};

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
    for intrinsic in standard_intrinsics() {
        rt.add(intrinsic);
    }
    rt.prepare(source_map);
    Ok(Box::new(rt))
}

/// The implementation of every entry in the intrinsic catalogue, once each.
fn standard_intrinsics() -> Vec<Box<dyn StgIntrinsic>> {
    let mut rt = Registrations(vec![]);
    rt.add(Box::new(arith::Add));
    rt.add(Box::new(arith::Sub));
    rt.add(Box::new(arith::Mul));
    rt.add(Box::new(arith::Div));
    rt.add(Box::new(arith::Mod));
    rt.add(Box::new(arith::Gt));
    rt.add(Box::new(arith::Lt));
    rt.add(Box::new(arith::Gte));
    rt.add(Box::new(arith::Lte));
    rt.add(Box::new(arith::Floor));
    rt.add(Box::new(arith::Ceil));
    rt.add(Box::new(arith::Pow));
    rt.add(Box::new(arith::PreciseDiv));
    rt.add(Box::new(arith::Quot));
    rt.add(Box::new(arith::Rem));
    rt.add(Box::new(eq::Eq));
    rt.add(Box::new(boolean::True));
    rt.add(Box::new(boolean::False));
    rt.add(Box::new(boolean::And));
    rt.add(Box::new(boolean::Or));
    rt.add(Box::new(boolean::Not));
    rt.add(Box::new(boolean::If));
    rt.add(Box::new(force::Seq));
    rt.add(Box::new(boolean::Cond));
    rt.add(Box::new(boolean::Clause));
    rt.add(Box::new(panic::Panic));
    rt.add(Box::new(contract::ContractFail));
    rt.add(Box::new(block::Block));
    rt.add(Box::new(block::Kv));
    rt.add(Box::new(block::Dekv));
    rt.add(Box::new(block::Elements));
    rt.add(Box::new(block::MatchesKey));
    rt.add(Box::new(block::ExtractValue));
    rt.add(Box::new(block::ExtractKey));
    rt.add(Box::new(block::PackPair));
    rt.add(Box::new(block::BlockPair));
    rt.add(Box::new(block::Merge));
    rt.add(Box::new(block::MergeFast));
    rt.add(Box::new(block::DistinctEntries));
    rt.add(Box::new(block::MergeWith));
    rt.add(Box::new(block::DeepMerge));
    rt.add(Box::new(block::LookupOr(NativeVariant::Boxed)));
    rt.add(Box::new(block::LookupOr(NativeVariant::Unboxed)));
    rt.add(Box::new(block::SafeLookup(NativeVariant::Boxed)));
    rt.add(Box::new(block::Lookup));
    rt.add(Box::new(emit::Emit0));
    rt.add(Box::new(emit::EmitT));
    rt.add(Box::new(emit::EmitF));
    rt.add(Box::new(emit::EmitNative));
    rt.add(Box::new(emit::EmitTagNative));
    rt.add(Box::new(emit::EmitSeqStart));
    rt.add(Box::new(emit::EmitTagSeqStart));
    rt.add(Box::new(emit::EmitSeqEnd));
    rt.add(Box::new(emit::EmitBlockStart));
    rt.add(Box::new(emit::EmitTagBlockStart));
    rt.add(Box::new(emit::EmitBlockEnd));
    rt.add(Box::new(emit::EmitDocStart));
    rt.add(Box::new(emit::EmitDocEnd));
    rt.add(Box::new(render::Render));
    rt.add(Box::new(render::RenderItems));
    rt.add(Box::new(render::RenderBlockItems));
    rt.add(Box::new(render::RenderKv));
    rt.add(Box::new(render::RenderOmit));
    rt.add(Box::new(render::MaySuppress));
    rt.add(Box::new(render::RenderDoc));
    rt.add(Box::new(render::Saturated));
    rt.add(Box::new(render::Suppresses));
    rt.add(Box::new(render::Tag));
    rt.add(Box::new(null::Null));
    rt.add(Box::new(list::Cons));
    rt.add(Box::new(list::Tail));
    rt.add(Box::new(list::Head));
    rt.add(Box::new(list::Nil));
    rt.add(Box::new(list::HeadEmptyErr));
    rt.add(Box::new(list::TailEmptyErr));
    rt.add(Box::new(list::NilP));
    rt.add(Box::new(string::Sym));
    rt.add(Box::new(string::Str));
    rt.add(Box::new(string::Join));
    rt.add(Box::new(string::Match));
    rt.add(Box::new(string::Matches));
    rt.add(Box::new(string::MatchesWith));
    rt.add(Box::new(string::Split));
    rt.add(Box::new(string::NumParse));
    rt.add(Box::new(string::Fmt));
    rt.add(Box::new(string::Letters));
    rt.add(Box::new(string::Dq));
    rt.add(Box::new(string::Upper));
    rt.add(Box::new(string::Lower));
    rt.add(Box::new(string::Replace));
    rt.add(Box::new(string::Contains));
    rt.add(Box::new(string::Trim));
    rt.add(Box::new(force::SeqStrList));
    rt.add(Box::new(meta::Meta));
    rt.add(Box::new(meta::RawMeta));
    rt.add(Box::new(meta::WithMeta));
    rt.add(Box::new(time::Zdt));
    rt.add(Box::new(time::ZdtFromEpoch));
    rt.add(Box::new(time::ZdtFields));
    rt.add(Box::new(time::ZdtIFields));
    rt.add(Box::new(time::ZdtParse8601));
    rt.add(Box::new(time::ZdtFormat8601));
    rt.add(Box::new(constant::KEmptyList));
    rt.add(Box::new(constant::KEmptyBlock));
    rt.add(Box::new(version::Requires));
    rt.add(Box::new(encoding::Base64Encode));
    rt.add(Box::new(encoding::Base64Decode));
    rt.add(Box::new(encoding::Sha256Hash));
    rt.add(Box::new(encoding::Md5Hash));
    rt.add(Box::new(string::CodePoints));
    rt.add(Box::new(string::FromCodePoints));
    rt.add(Box::new(string::CodePoint));
    rt.add(Box::new(string::OfCodePoint));
    rt.add(Box::new(set::SetEmpty));
    rt.add(Box::new(set::SetOf));
    rt.add(Box::new(set::SetToList));
    rt.add(Box::new(set::SetAdd));
    rt.add(Box::new(set::SetRemove));
    rt.add(Box::new(set::SetContains));
    rt.add(Box::new(set::SetSize));
    rt.add(Box::new(set::SetUnion));
    rt.add(Box::new(set::SetIntersect));
    rt.add(Box::new(set::SetDiff));
    rt.add(Box::new(block::IsBlock));
    rt.add(Box::new(list::IsList));
    rt.add(Box::new(stream_intrinsic::ProducerNext));
    rt.add(Box::new(stream_prng::StreamNew));
    rt.add(Box::new(stream_prng::StreamValue));
    rt.add(Box::new(stream_prng::StreamAdvance));
    rt.add(Box::new(stream_prng::StreamFloat));
    rt.add(Box::new(stream_prng::StreamInt));
    rt.add(Box::new(stream_prng::StreamSplit));
    rt.add(Box::new(block::LookupFail));
    rt.add(Box::new(force::SeqNumList));
    rt.add(Box::new(force::SeqList));
    rt.add(Box::new(list::SortNumList));
    rt.add(Box::new(graph::GraphUnionFind));
    rt.add(Box::new(graph::GraphTopoSort));
    rt.add(Box::new(graph::GraphKruskalEdges));
    rt.add(Box::new(arith::BitAnd));
    rt.add(Box::new(arith::BitOr));
    rt.add(Box::new(arith::BitXor));
    rt.add(Box::new(arith::BitNot));
    rt.add(Box::new(arith::Shl));
    rt.add(Box::new(arith::Shr));
    rt.add(Box::new(arith::PopCount));
    rt.add(Box::new(arith::Ctz));
    rt.add(Box::new(arith::Clz));
    rt.add(Box::new(running::RunningMax));
    rt.add(Box::new(running::RunningMin));
    rt.add(Box::new(running::RunningSum));
    rt.add(Box::new(list::ListNth));
    rt.add(Box::new(list::ListDrop));
    rt.add(Box::new(array::ArrayZeros));
    rt.add(Box::new(array::ArrayFill));
    rt.add(Box::new(array::ArrayFromFlat));
    rt.add(Box::new(array::ArrayGet));
    rt.add(Box::new(array::ArraySet));
    rt.add(Box::new(array::ArrayShape));
    rt.add(Box::new(array::ArrayRank));
    rt.add(Box::new(array::ArrayLength));
    rt.add(Box::new(array::ArrayToList));
    rt.add(Box::new(array::ArrayIsArray));
    rt.add(Box::new(array::ArrayTranspose));
    rt.add(Box::new(array::ArrayReshape));
    rt.add(Box::new(array::ArraySlice));
    rt.add(Box::new(array::ArrayAdd));
    rt.add(Box::new(array::ArraySub));
    rt.add(Box::new(array::ArrayMul));
    rt.add(Box::new(array::ArrayDiv));
    rt.add(Box::new(array::ArrayIndices));
    rt.add(Box::new(array::ArrayNeighbours));
    rt.add(Box::new(io::IoReturn));
    rt.add(Box::new(io::IoBind));
    rt.add(Box::new(io::IoAction));
    rt.add(Box::new(render_to_string::RenderToString));
    rt.add(Box::new(parse_string::ParseString));
    rt.add(Box::new(debug::DbgRepr));
    rt.add(Box::new(expect::Expect));
    rt.add(Box::new(debug::Dbg));
    rt.add(Box::new(debug::TraceEntry));
    rt.add(Box::new(debug::TraceExit));
    rt.add(Box::new(list::IsNumber));
    rt.add(Box::new(list::IsString));
    rt.add(Box::new(list::IsSymbol));
    rt.add(Box::new(list::IsBool));
    rt.add(Box::new(list::IsTypeData));
    rt.add(Box::new(list::IsZdt));
    rt.add(Box::new(vec::VecOf));
    rt.add(Box::new(vec::VecLen));
    rt.add(Box::new(vec::VecNth));
    rt.add(Box::new(vec::VecSlice));
    rt.add(Box::new(vec::VecSample));
    rt.add(Box::new(vec::VecShuffle));
    rt.add(Box::new(vec::VecToList));
    rt.add(Box::new(platform::Os));
    rt.add(Box::new(platform::Arch));
    rt.add(Box::new(set::SetSample));
    rt.add(Box::new(typedata::TypeToData));
    rt.add(Box::new(typedata::TypeFromString));
    rt.add(Box::new(parallel::intrinsic::ParMap));
    rt.add(Box::new(force::SeqSpine));
    rt.add(Box::new(force::SeqKey));
    rt.add(Box::new(force::SeqDictPairs));
    rt.add(Box::new(dict::DictOf));
    rt.add(Box::new(dict::DictToList));
    rt.add(Box::new(dict::DictGet));
    rt.add(Box::new(dict::DictGetOr));
    rt.add(Box::new(dict::DictAssoc));
    rt.add(Box::new(dict::DictDissoc));
    rt.add(Box::new(dict::DictContains));
    rt.add(Box::new(dict::DictSize));
    rt.add(Box::new(dict::DictKeys));
    rt.add(Box::new(dict::DictValues));
    rt.add(Box::new(dict::DictMin));
    rt.add(Box::new(dict::DictMax));
    rt.add(Box::new(dict::DictPopMin));
    rt.add(Box::new(dict::DictPopMax));
    rt.add(Box::new(dict::DictRange));
    rt.add(Box::new(dict::DictUpdate));
    rt.add(Box::new(dict::DictUpdateStrict));
    rt.add(Box::new(dict::DictMergeWith));
    rt.add(Box::new(dict::DictToBlock));
    rt.add(Box::new(dict::DictRenderView));
    rt.add(Box::new(arith::MulMod));
    rt.add(Box::new(arith::PowMod));
    rt.add(Box::new(arith::ModInv));
    rt.add(Box::new(dict::DictMergeWithStrict));
    rt.add(Box::new(force::SeqListThen));
    rt.add(Box::new(arith::Ln));
    rt.add(Box::new(arith::Log2));
    rt.add(Box::new(arith::Log10));
    rt.add(Box::new(arith::Exp));
    rt.add(Box::new(arith::Sqrt));
    rt.add(Box::new(arith::ILog));
    rt.add(Box::new(set::SetMin));
    rt.add(Box::new(set::SetMax));
    rt.add(Box::new(set::SetPopMin));
    rt.add(Box::new(set::SetPopMax));
    rt.add(Box::new(array::ArrayOf));
    rt.add(Box::new(array::ArrayPut));
    rt.add(Box::new(array::ArraySwap));
    rt.add(Box::new(array::ArrayDim));
    rt.add(Box::new(array::ArrayUnstack));
    rt.add(Box::new(array::ArrayStack));
    rt.add(Box::new(array::ArrayConcat));
    rt.add(Box::new(array::ArrayEye));
    rt.add(Box::new(arith::Round));
    rt.add(Box::new(arith::Trunc));
    rt.add(Box::new(array::ArraySum));
    rt.add(Box::new(array::ArrayMax));
    rt.add(Box::new(array::ArrayMin));
    rt.add(Box::new(array::ArrayArgMax));
    rt.add(Box::new(array::ArrayArgMin));
    rt.add(Box::new(array::ArrayAbs));
    rt.add(Box::new(array::ArrayNeg));
    rt.add(Box::new(array::ArrayDot));
    rt.add(Box::new(array::ArrayMatmul));
    rt.add(Box::new(array::ArrayClose));
    rt.0
}

/// The intrinsics registered so far, in the order they were added.
struct Registrations(Vec<Box<dyn StgIntrinsic>>);

impl Registrations {
    fn add(&mut self, intrinsic: Box<dyn StgIntrinsic>) {
        self.0.push(intrinsic);
    }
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
    use crate::eval::intrinsics::{catalogue, INTRINSIC_INDEX_LIMIT};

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

    /// Every catalogue entry has a name of its own and exactly one
    /// implementation: none is left to `Unimplemented`, and none is replaced
    /// by a second registration (eu-xind0.9).
    ///
    /// Fault injection: removing or repeating an `rt.add` line of
    /// `standard_intrinsics`, repeating a catalogue entry, or adding one that
    /// is not registered, fails this test.
    #[test]
    fn every_catalogue_entry_is_registered_exactly_once() {
        let mut counts: HashMap<String, (usize, usize)> = HashMap::new();
        for entry in catalogue() {
            counts.entry(entry.name().to_string()).or_default().0 += 1;
        }
        for intrinsic in standard_intrinsics() {
            counts.entry(intrinsic.name().to_string()).or_default().1 += 1;
        }
        counts.retain(|_, entries_and_registrations| *entries_and_registrations != (1, 1));
        assert!(
            counts.is_empty(),
            "not in the catalogue once and registered once: {counts:?}"
        );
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

        let boxing: Vec<String> = standard_intrinsics()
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
