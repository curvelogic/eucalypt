//! The top-level render intrinsics

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::{
    emit::Emitter,
    error::ExecutionError,
    machine::intrinsic::{CallGlobal1, CallGlobal2, CallGlobal3, IntrinsicMachine, StgIntrinsic},
    memory::{mutator::MutatorHeapView, syntax::Ref},
    stg::support::call,
};

use std::rc::Rc;

use super::{
    block::LookupOrUnboxed,
    boolean::{And, Not, Or},
    dict::DictRenderView,
    emit::EmitNative,
    eq::Eq,
    panic::Panic,
    support::machine_return_bool,
    syntax::{dsl::*, LambdaForm, StgSyn},
    tags::DataConstructor,
};

/// The main entrypoint wrapper which renders the program's value
/// using the emit intrinsics
pub struct Render;

impl CustomWrapper for Render {
    /// Evaluate inspect and recur
    fn custom_wrapper(&self) -> LambdaForm {
        let dict_render_view = DictRenderView.bif_index();

        let suppressed = lambda(
            1,
            demeta(
                local(0),
                // [meta body] [arg]
                Suppresses.global(lref(0)),
                // no meta
                f(),
            ),
        );

        let tagfn = lambda(
            1,
            demeta(
                local(0),
                // [meta body] [arg]
                Tag.global(lref(0)),
                // no meta
                unit(),
            ),
        );

        let render = lambda(
            1,
            letrec_(
                vec![tagfn, value(app(lref(0), vec![lref(2)]))], // [tagfn tag] [x]
                case(
                    local(2),
                    vec![
                        (DataConstructor::Unit.tag(), call::bif::emit0()),
                        (DataConstructor::BoolTrue.tag(), call::bif::emitt()),
                        (DataConstructor::BoolFalse.tag(), call::bif::emitf()),
                        (
                            DataConstructor::BoxedNumber.tag(), // [num] [tagfn tag] [boxnum]
                            case(
                                local(2),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [num] [tagfn tag] [boxnum]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [num] [tagfn tag] [boxnum]
                            ),
                        ),
                        (
                            DataConstructor::BoxedSymbol.tag(), // [sym] [tagfn tag] [boxsym]
                            case(
                                local(2),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [sym] [tagfn tag] [boxsym]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [sym] [tagfn tag] [boxsym]
                            ),
                        ),
                        (
                            DataConstructor::BoxedString.tag(), // [str] [tagfn tag] [boxstr]
                            case(
                                local(2),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tagstr] [str] [tagfn tag] [boxstr]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [str] [boxstr] [tagfn tag]
                            ),
                        ),
                        (
                            DataConstructor::BoxedTypeData.tag(), // [str] [tagfn tag] [boxtd]
                            case(
                                local(2),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tagstr] [str] [tagfn tag] [boxtd]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [str] [boxtd] [tagfn tag]
                            ),
                        ),
                        (
                            DataConstructor::BoxedZdt.tag(), // [zdt] [tagfn tag] [boxzdt]
                            case(
                                local(2),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [zdt] [tagfn tag] [boxzdt]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [zdt] [tagfn tag] [boxzdt]
                            ),
                        ),
                        (
                            DataConstructor::ListCons.tag(), // [h t] [tagfn tag],
                            force(
                                // [h t] [tagfn tag]
                                case(
                                    local(3),
                                    vec![(
                                        DataConstructor::BoxedString.tag(), // [tagstr] [h t] [tagfn tag]
                                        force(call::bif::emit_tag_seq_start(lref(0)), unit()),
                                    )],
                                    call::bif::emit_seq_start(),
                                ), // [()] [h t] [tagfn tag] [cons],
                                force(RenderItems.global(lref(5)), call::bif::emit_seq_end()),
                            ),
                        ),
                        (
                            DataConstructor::ListNil.tag(), // [tagfn tag]
                            force(
                                case(
                                    local(1),
                                    vec![(
                                        DataConstructor::BoxedString.tag(), // // [tagstr] [] [lcons] [tagfn tag]
                                        force(call::bif::emit_tag_seq_start(lref(0)), unit()),
                                    )],
                                    call::bif::emit_seq_start(),
                                ),
                                call::bif::emit_seq_end(),
                            ),
                        ),
                        (
                            DataConstructor::Block.tag(), // [items index] [tagfn tag]
                            render_mapping(0, 3),
                        ),
                    ],
                    // [x] [tagfn tag] [x]: any other value. A dict renders
                    // as a mapping of its entries in key order (design note
                    // §8). Everything else is emitted as a native, with its
                    // tag: a bare number, as a built-in returns, comes here.
                    force(
                        app_bif(dict_render_view, vec![lref(0)]),
                        // [view] [x] [tagfn tag] [x]
                        case(
                            local(0),
                            vec![
                                (
                                    DataConstructor::ListCons.tag(), // [h t] [view] [x] [tagfn tag] [x]
                                    render_mapping(2, 5),
                                ),
                                (
                                    DataConstructor::ListNil.tag(), // [view] [x] [tagfn tag] [x]
                                    render_mapping(0, 3),
                                ),
                            ],
                            // [()] [view] [x] [tagfn tag] [x]
                            case(
                                local(4),
                                vec![(
                                    // [tagstr] [()] [view] [x] [tagfn tag] [x]
                                    DataConstructor::BoxedString.tag(),
                                    call::bif::emit_tag_native(lref(0), lref(3)),
                                )],
                                // [()] [()] [view] [x] [tagfn tag] [x]
                                EmitNative.global(lref(3)),
                            ),
                        ),
                    ),
                ),
            ),
        );

        lambda(
            1,
            let_(
                vec![suppressed, render], // [s r] [arg]
                switch(
                    app(lref(0), vec![lref(2)]),
                    vec![
                        (
                            DataConstructor::BoolFalse.tag(), // [] [s r] [arg]
                            app(lref(1), vec![lref(2)]),
                        ),
                        (DataConstructor::BoolTrue.tag(), unit()),
                    ],
                ),
            ),
        )
    }
}

impl StgIntrinsic for Render {}

impl CallGlobal1 for Render {}

/// Render the block items at `lref(items)` as a mapping, tagged by the
/// render tag at `lref(tag)` when that is a string: the block branch of the
/// render wrapper, shared with the dict branch, which renders a dict's
/// entries (`DICT.RENDER_VIEW`) the same way.
fn render_mapping(items: usize, tag: usize) -> Rc<StgSyn> {
    force(
        case(
            local(tag),
            vec![(
                DataConstructor::BoxedString.tag(), // [tagstr] ...
                force(call::bif::emit_tag_block_start(lref(0)), unit()),
            )],
            call::bif::emit_block_start(), // [()] ...
        ),
        // [()] ...: everything one deeper
        force(
            RenderBlockItems.global(lref(items + 1)),
            call::bif::emit_block_end(),
        ),
    )
}

/// Render as a document
pub struct RenderDoc;

impl CustomWrapper for RenderDoc {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1, // [renderee]
            force(
                call::bif::emit_doc_start(), // [()] [renderee]
                force(Render.global(lref(1)), call::bif::emit_doc_end()),
            ),
        )
    }
}

impl StgIntrinsic for RenderDoc {}

impl CallGlobal1 for RenderDoc {}

/// Sequentially render items from a list and return unit
pub struct RenderItems;

impl CustomWrapper for RenderItems {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1, // [cons]
            case(
                local(0),
                vec![
                    (
                        DataConstructor::ListCons.tag(), // [h t] [cons]
                        force(
                            Render.global(lref(0)),
                            RenderItems.global(lref(2)), // [()] [h t] [cons]
                        ),
                    ),
                    (
                        DataConstructor::ListNil.tag(), // [cons]
                        unit(),
                    ),
                ],
                call::bif::panic(str(
                    "improper list: a list must end with [] (nil), not a non-list value; \
                     check that '++' is used to concatenate two lists, not a list and a string",
                )),
            ),
        )
    }
}

impl StgIntrinsic for RenderItems {}

impl CallGlobal1 for RenderItems {}

/// Sequentially render items from a list and return unit
pub struct RenderBlockItems;

impl CustomWrapper for RenderBlockItems {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1, // [cons]
            case(
                local(0),
                vec![
                    (
                        DataConstructor::ListCons.tag(), // [h t] [cons]
                        force(
                            RenderKv.global(lref(0)),
                            RenderBlockItems.global(lref(2)), // [()] [h t] [cons]
                        ),
                    ),
                    (
                        DataConstructor::ListNil.tag(), // [cons]
                        unit(),
                    ),
                ],
                let_(
                    vec![value(box_str(
                        "improper list: a list must end with [] (nil), not a non-list value; \
                         check that '++' is used to concatenate two lists, not a list and a string",
                    ))],
                    Panic.global(lref(0)),
                ),
            ),
        )
    }
}

impl StgIntrinsic for RenderBlockItems {}

impl CallGlobal1 for RenderBlockItems {}

/// Test whether a reference is a saturated value (arity 0) rather
/// than a lambda.
///
/// In the standard STG machine, returning functions into case
/// continuations never happens because the type system prevents it.
/// In eucalypt's dynamically-typed variant, render may case any
/// value and discover it is a lambda. This intrinsic lets render
/// test first and suppress rendering of unsaturated closures.
pub struct Saturated;

impl StgIntrinsic for Saturated {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let closure = machine.resolve_closure(view, &args[0])?;
        machine_return_bool(machine, view, closure.arity() == 0)
    }
}

impl CallGlobal1 for Saturated {}

/// Determine whether the specified metadata suppresses render
pub struct Suppresses;

impl CustomWrapper for Suppresses {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1,
            let_(
                vec![value(box_sym("normal"))],
                case(
                    local(1), // [:normal] [arg]
                    vec![(
                        DataConstructor::Block.tag(),
                        // [xs index] [:normal] [arg]
                        unbox_sym(
                            LookupOrUnboxed.global(sym("export"), lref(2), lref(3)),
                            // [export_sym] [xs index] [:normal] [arg]
                            // Suppress if export is :suppress or :internal (M4).
                            let_(
                                vec![
                                    value(Eq.global(lref(0), sym("suppress"))),
                                    value(Eq.global(lref(0), sym("internal"))),
                                ],
                                // [eq_internal(0) eq_suppress(1) export_sym(2) ...]
                                Or.global(lref(0), lref(1)),
                            ),
                        ),
                    )],
                    f(),
                ),
            ),
        )
    }
}

impl StgIntrinsic for Suppresses {}

impl CallGlobal1 for Suppresses {}

/// Determine whether the specified metadata suppresses render
pub struct Tag;

impl CustomWrapper for Tag {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1,
            let_(
                vec![value(box_sym(""))],
                case(
                    local(1), // [:""] [arg]
                    vec![(
                        DataConstructor::Block.tag(),
                        // [xs index] [:""] [arg]
                        LookupOrUnboxed.global(sym("tag"), lref(2), lref(3)),
                    )],
                    // [arg] [:""] [arg]
                    local(1),
                ),
            ),
        )
    }
}

impl StgIntrinsic for Tag {}

impl CallGlobal1 for Tag {}

/// Render a key and a value from the provided "pair", so long as
/// output is not suppressed and the value is renderable (i.e. not a
/// lambda).
pub struct RenderKv;

impl CustomWrapper for RenderKv {
    fn custom_wrapper(&self) -> LambdaForm {
        let value_renderable = lambda(
            1,
            letrec_(
                // [saturated suppresses unsuppressed] [v]
                vec![
                    value(Saturated.global(lref(3))),
                    value(demeta(local(3), Suppresses.global(lref(0)), f())),
                    value(Not.global(lref(1))),
                ],
                And.global(lref(0), lref(2)),
            ),
        );

        lambda(
            1, // [kv]
            case(
                local(0),
                vec![
                    (
                        DataConstructor::BlockPair.tag(), // [k v] [kv]
                        switch(
                            let_(
                                vec![value_renderable],
                                // [v_r] [k v] [kv]
                                app(lref(0), vec![lref(2)]),
                            ),
                            vec![
                                (
                                    DataConstructor::BoolTrue.tag(),
                                    force(
                                        call::bif::emit_native(lref(0)), // [()] [k v] [kv]
                                        Render.global(lref(2)),
                                    ),
                                ),
                                (DataConstructor::BoolFalse.tag(), unit()),
                            ],
                        ),
                    ),
                    (
                        DataConstructor::BlockKvList.tag(), // [cons] [kv]
                        RenderItems.global(lref(0)),
                    ),
                ],
                unit(),
            ),
        )
    }
}

impl StgIntrinsic for RenderKv {}

impl CallGlobal1 for RenderKv {}

#[cfg(test)]
pub mod tests {

    use super::*;

    use crate::eval::{
        emit::{Event, RenderMetadata},
        primitive::Primitive,
        stg::{block::Kv, runtime::Runtime, testing},
    };

    pub fn runtime() -> Box<dyn Runtime> {
        testing::runtime()
    }

    #[test]
    pub fn test_render_zdt() {
        let syntax = letrec_(vec![value(box_num(42))], Render.global(lref(0)));

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_render_str() {
        let syntax = letrec_(vec![value(box_str("foo"))], Render.global(lref(0)));

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_render_sym() {
        let syntax = letrec_(vec![value(box_sym("bar"))], Render.global(lref(0)));

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_suppresses_true() {
        let syntax = letrec_(
            vec![
                value(box_sym("suppress")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("export"), lref(0)],
                )),
                value(Kv.global(lref(1))),
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(2), lref(3)],
                )),
                value(data(
                    DataConstructor::Block.tag(),
                    vec![lref(4), no_index()],
                )),
            ],
            Suppresses.global(lref(5)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(true));
    }

    #[test]
    pub fn test_suppresses_false() {
        let syntax = letrec_(
            vec![
                value(box_sym("suppress")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("normal"), lref(0)],
                )),
                value(Kv.global(lref(1))),
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(2), lref(3)],
                )),
                value(data(
                    DataConstructor::Block.tag(),
                    vec![lref(4), no_index()],
                )),
            ],
            Suppresses.global(lref(5)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(false));
    }

    #[test]
    pub fn test_suppresses_false_by_default() {
        let syntax = letrec_(
            vec![
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::Block.tag(),
                    vec![lref(0), no_index()],
                )),
            ],
            Suppresses.global(lref(1)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(false));
    }

    #[test]
    pub fn test_render_list() {
        let syntax = letrec_(
            vec![
                value(box_sym("foo")),
                value(box_sym("bar")),
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(1), lref(2)],
                )),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(0), lref(3)],
                )),
            ],
            Render.global(lref(4)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(200)).unwrap();
        assert_eq!(
            m.captures(),
            &[
                Event::OutputSequenceStart(RenderMetadata::empty()),
                Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("foo".to_string())),
                Event::OutputScalar(RenderMetadata::empty(), Primitive::Sym("bar".to_string())),
                Event::OutputSequenceEnd
            ]
        );
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_render_block() {
        let syntax = letrec_(
            vec![
                value(box_str("v1")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("k1"), lref(0)],
                )),
                value(Kv.global(lref(1))),
                value(box_str("v2")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("k2"), lref(0)],
                )),
                value(Kv.global(lref(4))),
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(5), lref(6)],
                )),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(2), lref(7)],
                )),
                value(data(
                    DataConstructor::Block.tag(),
                    vec![lref(8), no_index()],
                )),
            ],
            Render.global(lref(9)),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(300)).unwrap();
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_render_empty_block() {
        let syntax = letrec_(
            vec![
                value(box_str("v1")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("k1"), lref(0)],
                )),
                value(Kv.global(lref(1))),
                value(data(DataConstructor::ListNil.tag(), vec![])),
                value(data(
                    DataConstructor::ListCons.tag(),
                    vec![lref(2), lref(3)],
                )),
                value(data(
                    DataConstructor::Block.tag(),
                    vec![lref(4), no_index()],
                )),
            ],
            Render.global(lref(5)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(200)).unwrap();
        assert!(m.unit_return());
    }

    #[test]
    pub fn test_collect() {
        let syntax = let_(
            vec![value(unit())],
            switch(
                letrec_(vec![value(unit())], local(0)),
                vec![(DataConstructor::Unit.tag(), local(0))],
            ),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(300)).unwrap();
    }
}
