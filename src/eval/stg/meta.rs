//! Metadata intrinsics

use crate::{
    common::sourcemap::Smid,
    eval::machine::intrinsic::{CallGlobal1, CallGlobal2, Const, StgIntrinsic},
};

use super::{
    block::combine_metadata,
    constant::KEmptyBlock,
    syntax::{
        dsl::{demeta, lambda, let_, local, lref, thunk, with_meta},
        LambdaForm,
    },
};

/// META(obj) - return metadata of object or empty block
///
/// A value may carry several stacked metadata layers, so META recurses
/// into the body and combines the result with the outermost layer.
/// Layers combine by the rule of [`combine_metadata`], which merges use too:
/// block layers merge, the outer (later applied) winning, and where either
/// layer is not a block, the outer stands alone. Non-block metadata is
/// *opaque*.
///
/// The opaque case is what makes `{ :sym … }` shorthand blocks work:
/// the shorthand attaches a bare symbol, and merging a symbol into a
/// block raised `expected block, found symbol` before the rule above
/// was introduced (eu-3aa6s).  Symbol-shaped metadata now passes
/// straight through, exactly as `RAWMETA` reports it.
///
/// Note the asymmetry with `RAWMETA`: `RAWMETA` never recurses, so it
/// always reports the outermost layer verbatim.  `META` reports the
/// outermost layer *deep-merged with everything beneath it*, which is
/// only a different answer when every layer involved is a block.
pub struct Meta;

impl StgIntrinsic for Meta {
    fn name(&self) -> &str {
        "META"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            1,
            demeta(
                local(0),
                // careful: body itself may have more metadata so merge...
                let_(
                    // [meta body] [...]
                    // a thunk, since it is read twice below: evaluated each
                    // time, it would double the work at every layer
                    vec![thunk(Meta.global(lref(1)))],
                    // [inner-meta meta body] [...]
                    combine_metadata(0, 1),
                ),
                KEmptyBlock.global(),
            ),
        )
    }
}

impl CallGlobal1 for Meta {}

/// RAWMETA(obj) - return immediate metadata of object without recursing
/// into inner layers. Unlike META which merges all nested metadata,
/// this returns only the outermost metadata block. Useful for
/// inspecting metadata without triggering infinite recursion when
/// metadata values themselves carry metadata.
pub struct RawMeta;

impl StgIntrinsic for RawMeta {
    fn name(&self) -> &str {
        "RAWMETA"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            1,
            demeta(
                local(0),
                // Return just the immediate metadata without recursing
                // [meta body] — return meta (local(0))
                local(0),
                KEmptyBlock.global(),
            ),
        )
    }
}

impl CallGlobal1 for RawMeta {}

/// WITHMETA(meta, obj) - add meta to obj
pub struct WithMeta;

impl StgIntrinsic for WithMeta {
    fn name(&self) -> &str {
        "WITHMETA"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(2, with_meta(lref(0), lref(1)))
    }
}

impl CallGlobal2 for WithMeta {}
