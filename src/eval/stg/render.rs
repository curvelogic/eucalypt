//! The top-level render intrinsics

use crate::eval::intrinsics::CustomWrapper;
use crate::eval::{
    emit::Emitter,
    error::ExecutionError,
    machine::intrinsic::{
        AbiClosure, CallGlobal1, CallGlobal2, CallGlobal3, IntrinsicMachine, Omission,
        OmittedValue, StgIntrinsic,
    },
    memory::{
        mutator::MutatorHeapView,
        syntax::{Native, Ref},
    },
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

        let render = lambda(
            1,
            let_(
                vec![value(Tag.global(lref(0)))], // [tag] [x]
                case(
                    local(1),
                    vec![
                        (DataConstructor::Unit.tag(), call::bif::emit0()),
                        (DataConstructor::BoolTrue.tag(), call::bif::emitt()),
                        (DataConstructor::BoolFalse.tag(), call::bif::emitf()),
                        (
                            DataConstructor::BoxedNumber.tag(), // [num] [tag] [boxnum]
                            case(
                                local(1),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [num] [tag] [boxnum]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [num] [tag] [boxnum]
                            ),
                        ),
                        (
                            DataConstructor::BoxedSymbol.tag(), // [sym] [tag] [boxsym]
                            case(
                                local(1),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [sym] [tag] [boxsym]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [sym] [tag] [boxsym]
                            ),
                        ),
                        (
                            DataConstructor::BoxedString.tag(), // [str] [tag] [boxstr]
                            case(
                                local(1),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tagstr] [str] [tag] [boxstr]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [str] [boxstr] [tag]
                            ),
                        ),
                        (
                            DataConstructor::BoxedTypeData.tag(), // [str] [tag] [boxtd]
                            case(
                                local(1),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tagstr] [str] [tag] [boxtd]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [str] [boxtd] [tag]
                            ),
                        ),
                        (
                            DataConstructor::BoxedZdt.tag(), // [zdt] [tag] [boxzdt]
                            case(
                                local(1),
                                vec![(
                                    DataConstructor::BoxedString.tag(), // [tag] [zdt] [tag] [boxzdt]
                                    force(call::bif::emit_tag_native(lref(0), lref(1)), unit()),
                                )],
                                force(EmitNative.global(lref(1)), unit()), // [()] [zdt] [tag] [boxzdt]
                            ),
                        ),
                        (
                            DataConstructor::ListCons.tag(), // [h t] [tag],
                            force(
                                // [h t] [tag]
                                case(
                                    local(2),
                                    vec![(
                                        DataConstructor::BoxedString.tag(), // [tagstr] [h t] [tag]
                                        force(call::bif::emit_tag_seq_start(lref(0)), unit()),
                                    )],
                                    call::bif::emit_seq_start(),
                                ), // [()] [h t] [tag] [cons],
                                force(RenderItems.global(lref(4)), call::bif::emit_seq_end()),
                            ),
                        ),
                        (
                            DataConstructor::ListNil.tag(), // [tag]
                            force(
                                case(
                                    local(0),
                                    vec![(
                                        DataConstructor::BoxedString.tag(), // // [tagstr] [] [lcons] [tag]
                                        force(call::bif::emit_tag_seq_start(lref(0)), unit()),
                                    )],
                                    call::bif::emit_seq_start(),
                                ),
                                call::bif::emit_seq_end(),
                            ),
                        ),
                        (
                            DataConstructor::Block.tag(), // [items] [tag]
                            render_mapping(0, 1),
                        ),
                    ],
                    // [x] [tag] [x]: any other value. A dict renders
                    // as a mapping of its entries in key order (design note
                    // §8). Everything else is emitted as a native, with its
                    // tag: a bare number, as a built-in returns, comes here.
                    force(
                        app_bif(dict_render_view, vec![lref(0)]),
                        // [view] [x] [tag] [x]
                        case(
                            local(0),
                            vec![
                                (
                                    DataConstructor::ListCons.tag(), // [h t] [view] [x] [tag] [x]
                                    render_mapping(2, 4),
                                ),
                                (
                                    DataConstructor::ListNil.tag(), // [view] [x] [tag] [x]
                                    render_mapping(0, 2),
                                ),
                            ],
                            // [()] [view] [x] [tag] [x]
                            case(
                                local(3),
                                vec![(
                                    // [tagstr] [()] [view] [x] [tag] [x]
                                    DataConstructor::BoxedString.tag(),
                                    call::bif::emit_tag_native(lref(0), lref(3)),
                                )],
                                // [()] [()] [view] [x] [tag] [x]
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
                vec![render], // [r] [arg]
                switch(
                    Suppresses.global(lref(1)),
                    vec![
                        (
                            DataConstructor::BoolFalse.tag(), // [] [r] [arg]
                            app(lref(0), vec![lref(1)]),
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

/// Within the handler of `demeta(v)`, `[meta body] [v]`: the value of `key` in
/// the metadata of `v`, or `none` if it has none. It is what `meta(v)` gives
/// for the key, found without building the combined metadata.
///
/// The outermost layer that has the key decides, and the metadata beneath it
/// is not evaluated. Metadata that is not a block ends the search, as it hides
/// the layers beneath it from `meta` (see
/// [`combine_metadata`](super::block::combine_metadata)).
fn from_metadata(key: &str, none: Rc<StgSyn>) -> Rc<StgSyn> {
    // [meta body] ...: the key in this layer, or else `deeper`, evaluated
    // with the metadata's fields before them: [xs] [meta body] ...
    let in_layer = |deeper: Rc<StgSyn>| {
        case(
            local(0),
            vec![(
                DataConstructor::Block.tag(),
                let_(
                    // used at most once, so not a thunk
                    vec![value(deeper)],
                    // [deeper] [xs] [meta body] ...
                    LookupOrUnboxed.global(sym(key), lref(0), lref(2)),
                ),
            )],
            // [meta'] [meta body] ...
            none.clone(),
        )
    };
    // The search from the second layer on, passed itself to recurse
    let find = lambda(
        2, // [v find]
        demeta(
            local(0),
            // [meta body] [v find]
            in_layer(app(lref(4), vec![lref(2), lref(4)])),
            // no more layers: [v'] [v find]
            none.clone(),
        ),
    );
    in_layer(
        // [xs] [meta body] [v]
        // `body` is a copy of the slot that holds the body, so work done in it
        // would be done again by the next reader. Evaluating `v` leaves the
        // results in the slots themselves, at every layer: doing it again at
        // each would take time in the square of the number of layers.
        seq(
            local(3),
            demeta(
                local(3),
                // [meta body'] [xs] [meta body] [v]
                let_(
                    vec![find],
                    // [find] [meta body'] ...
                    app(lref(0), vec![lref(2), lref(0)]),
                ),
                // never taken, as `v` has metadata
                none.clone(),
            ),
        ),
    )
}

/// Determine whether a value's metadata suppresses render
pub struct Suppresses;

impl CustomWrapper for Suppresses {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1, // [v]
            demeta(
                local(0),
                // [meta body] [v]
                unbox_sym(
                    from_metadata("export", box_sym("normal")),
                    // [export_sym] [meta body] [v]
                    // Suppress if export is :suppress or :internal (M4).
                    let_(
                        vec![
                            value(Eq.global(lref(0), sym("suppress"))),
                            value(Eq.global(lref(0), sym("internal"))),
                        ],
                        // [eq_suppress eq_internal] [export_sym] [meta body] [v]
                        Or.global(lref(0), lref(1)),
                    ),
                ),
                // no metadata: [v'] [v]
                f(),
            ),
        )
    }
}

impl StgIntrinsic for Suppresses {}

impl CallGlobal1 for Suppresses {}

/// The tag that a value's metadata gives it for output, or unit
pub struct Tag;

impl CustomWrapper for Tag {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1, // [v]
            demeta(
                local(0),
                // [meta body] [v]
                from_metadata("tag", unit()),
                // no metadata: [v'] [v]
                unit(),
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
                    value(Suppresses.global(lref(3))),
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
                                (
                                    DataConstructor::BoolFalse.tag(),
                                    RenderOmit.global(lref(2), lref(1)),
                                ),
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

/// RENDER_OMIT(kv, value): note a field that the output leaves out because
/// its value is a function, unless its metadata asks for that. An IO action
/// that nothing has performed is a function too, of the world.
///
/// The value has been evaluated already, to find that it is a function. Its
/// metadata has not, and evaluating it here could fail a run whose output
/// never needed it, so `MAY_SUPPRESS` does no evaluation that could fail.
pub struct RenderOmit;

impl CustomWrapper for RenderOmit {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2, // [kv v]
            demeta(
                local(1),
                // [meta body] [kv v]
                switch(
                    MaySuppress.global(lref(0)),
                    vec![
                        (DataConstructor::BoolTrue.tag(), unit()),
                        // The layers beneath have no say.
                        (
                            DataConstructor::BoolFalse.tag(),
                            force(
                                local(1),
                                // [body'] [meta body] [kv v]
                                app_bif(self.bif_index(), vec![lref(3), lref(0)]),
                            ),
                        ),
                        // The body can have metadata of its own.
                        (DataConstructor::Unit.tag(), self.global(lref(2), lref(1))),
                    ],
                ),
                // [body] [kv v]
                app_bif(self.bif_index(), vec![lref(1), lref(0)]),
            ),
        )
    }
}

impl StgIntrinsic for RenderOmit {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let kv = machine.resolve_closure(view, &args[0])?;
        let value = machine.resolve_closure(view, &args[1])?;
        if let (true, Some(Native::Sym(key))) =
            (value.arity() > 0, machine.field_native(view, &kv, 0))
        {
            let omission = Omission {
                key: machine.symbol_pool().resolve(key).to_string(),
                smid: machine.written_at(&kv),
                value: match machine.is_unperformed_io(view, &value) {
                    true => OmittedValue::IoAction,
                    false => OmittedValue::Function,
                },
            };
            machine.record_omission(omission);
        }
        machine.return_unit(view)
    }
}

impl CallGlobal2 for RenderOmit {}

/// MAY_SUPPRESS(meta): whether metadata asks for its value to be left out of
/// the output, or could if it were evaluated; or unit, if it says nothing and
/// leaves that to any metadata beneath it. It evaluates only code that
/// builds a block or a list: the metadata, and its `export` value. It leaves
/// alone what they hold otherwise, so it cannot fail.
pub struct MaySuppress;

/// The most entries of a metadata block that [`MaySuppress`] looks at.
const METADATA_ENTRY_LIMIT: usize = 1000;

/// The data or function that a closure stands for, unless finding it takes
/// evaluation that could fail or not end.
fn known_data(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    closure: &AbiClosure,
) -> Option<AbiClosure> {
    let mut data = machine.named_value(view, closure);
    if machine.only_builds_data(&data) {
        data = machine.force(data).ok()?;
    }
    let known = data.arity() > 0
        || machine.data_tag(view, &data).is_some()
        || machine.value_native(view, &data).is_some();
    known.then_some(data)
}

/// What metadata says of `export`.
enum Export {
    /// Nothing: any metadata beneath it decides.
    Absent,
    /// A value, or `None` for one that is not a scalar and for metadata that
    /// is not a block, which hides any beneath it.
    Settled(Option<Native>),
}

/// What metadata says of `export`: `None` if finding it takes evaluation that
/// could fail or not end.
fn known_export(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    meta: &AbiClosure,
) -> Option<Export> {
    let meta = known_data(machine, view, meta)?;
    if machine.data_tag(view, &meta) != Some(DataConstructor::Block.tag()) {
        // Metadata that is a list, a scalar or a function exports nothing.
        return Some(Export::Settled(None));
    }
    let mut entries = machine.named_value(view, &machine.data_field(view, &meta, 0)?);
    for _ in 0..METADATA_ENTRY_LIMIT {
        let tag = machine.data_tag(view, &entries)?;
        if tag == DataConstructor::ListNil.tag() {
            return Some(Export::Absent);
        }
        if tag != DataConstructor::ListCons.tag() {
            return None;
        }
        let pair = machine.named_value(view, &machine.data_field(view, &entries, 0)?);
        if machine.data_tag(view, &pair)? != DataConstructor::BlockPair.tag() {
            return None;
        }
        let key = machine.value_native(view, &machine.data_field(view, &pair, 0)?)?;
        if matches!(key, Native::Sym(id) if machine.symbol_pool().resolve(id) == "export") {
            let value = machine.data_field(view, &pair, 1)?;
            let value = known_data(machine, view, &value)?;
            return Some(Export::Settled(machine.value_native(view, &value)));
        }
        entries = machine.named_value(view, &machine.data_field(view, &entries, 1)?);
    }
    None
}

impl StgIntrinsic for MaySuppress {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let meta = machine.resolve_closure(view, &args[0])?;
        let may = match known_export(machine, view, &meta) {
            Some(Export::Absent) => return machine.return_unit(view),
            Some(Export::Settled(Some(Native::Sym(id)))) => {
                matches!(machine.symbol_pool().resolve(id), "suppress" | "internal")
            }
            Some(Export::Settled(_)) => false,
            None => true,
        };
        machine_return_bool(machine, view, may)
    }
}

impl CallGlobal1 for MaySuppress {}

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
                value(block(lref(4))),
                value(box_num(1)),
                value(with_meta(lref(5), lref(6))),
            ],
            Suppresses.global(lref(7)),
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
                value(block(lref(4))),
                value(box_num(1)),
                value(with_meta(lref(5), lref(6))),
            ],
            Suppresses.global(lref(7)),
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
                value(block(lref(0))),
                value(box_num(1)),
                value(with_meta(lref(1), lref(2))),
            ],
            Suppresses.global(lref(3)),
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
                value(block(lref(8))),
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
                value(block(lref(4))),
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
