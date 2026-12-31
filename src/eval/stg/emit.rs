//! Intrinsics for emitting data format events and debug / error
//! tracing

use crate::eval::{
    emit::{Emitter, Event, RenderMetadata},
    error::ExecutionError,
    machine::intrinsic::{CallGlobal0, CallGlobal1, CallGlobal2, IntrinsicMachine, StgIntrinsic},
    memory::{
        self,
        dict::{Dict, DictKey},
        mutator::MutatorHeapView,
        ndarray::HeapNdArray,
        set::{HeapSet, Primitive as SetPrimitive},
        syntax::{Ref, RefPtr},
        vec::HeapVec,
    },
    primitive::Primitive,
};
use crate::export::error::RenderError;

use super::support::machine_return_unit;
use regex::Regex;
use std::sync::OnceLock;

/// Emit a scalar, first checking the active emitter can represent it.
///
/// Output formats differ in what they can carry — a YAML or TOML integer is
/// bounded by `i64`, while JSON is not — so a value that arrived intact can
/// still be unrenderable in the requested format. Asking the emitter here,
/// rather than discovering it inside the serialiser, means the failure
/// carries the source location of the value being rendered and can be
/// reported as an ordinary diagnostic (eu-1tkk.7.20).
fn emit_scalar(
    machine: &dyn IntrinsicMachine,
    emitter: &mut dyn Emitter,
    metadata: &RenderMetadata,
    primitive: &Primitive,
) -> Result<(), ExecutionError> {
    if let Some(reason) = emitter.unrepresentable(primitive) {
        return Err(ExecutionError::UnrepresentableValue(
            machine.annotation(),
            emitter.format_name().to_string(),
            Box::new(reason),
        ));
    }
    emit_event(
        machine,
        emitter,
        Event::OutputScalar(metadata.clone(), primitive.clone()),
    )
}

/// Emit an event, first checking the active emitter accepts it here.
///
/// A format may demand a particular document shape rather than merely
/// limiting individual values — html renders hiccup markup and nothing
/// else. Asking the emitter before the event is consumed turns a shape
/// mismatch into an `ExecutionError` (eu-1tkk.7.24). The render pipeline has
/// no annotation of its own, so the error is located only by a user frame in
/// the traces (`ExecutionError::raised_by_internal_machinery`).
fn emit_event(
    machine: &dyn IntrinsicMachine,
    emitter: &mut dyn Emitter,
    event: Event,
) -> Result<(), ExecutionError> {
    if let Some(reason) = emitter.unacceptable(&event) {
        return Err(ExecutionError::UnrenderableShape(
            machine.annotation(),
            emitter.format_name().to_string(),
            Box::new(reason),
        ));
    }
    emitter.emit(event).map_err(|e| write_failure(machine, e))
}

/// Classify a write failure from an emitter.
///
/// A broken pipe becomes `OutputStreamClosed`, which the driver turns into a
/// silent exit 0 — the reader stopped listening, which is not an error.
/// Everything else (a full disk, a read-only target, a serialiser refusing
/// the document) becomes a reportable failure, deliberately kept distinct so
/// that handling the pipe case cannot swallow a real one (eu-1tkk.7.25).
fn write_failure(machine: &dyn IntrinsicMachine, error: RenderError) -> ExecutionError {
    if error.is_broken_pipe() {
        ExecutionError::OutputStreamClosed
    } else {
        ExecutionError::OutputWriteFailed(machine.annotation(), error.to_string())
    }
}

/// Convert a set primitive to a rendering primitive
fn set_primitive_to_render_primitive(
    prim: &SetPrimitive,
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
) -> Primitive {
    match prim {
        SetPrimitive::Null => Primitive::Null,
        SetPrimitive::Bool(b) => Primitive::Bool(*b),
        SetPrimitive::Num(n) => {
            Primitive::Num(n.to_number().unwrap_or_else(|| serde_json::Number::from(0)))
        }
        SetPrimitive::Str(s) => Primitive::Str(view.scoped(*s).as_str().to_string()),
        SetPrimitive::Sym(id) => Primitive::Sym(machine.symbol_pool().resolve(*id).to_string()),
    }
}

/// Emit a set as a sorted sequence: scalars, and nested sequences for
/// list elements.
fn emit_set(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    emitter: &mut dyn Emitter,
    set_ref: RefPtr<HeapSet>,
    metadata: &RenderMetadata,
) -> Result<(), ExecutionError> {
    let set: crate::eval::memory::alloc::ScopedPtr<'_, HeapSet> = view.scoped(set_ref);
    emit_event(
        machine,
        emitter,
        Event::OutputSequenceStart(metadata.clone()),
    )?;
    for key in set.elements(&Dict::new(view, machine.symbol_pool())) {
        emit_set_element(machine, view, emitter, &key)?;
    }
    emit_event(machine, emitter, Event::OutputSequenceEnd)
}

/// Emit one set element: a scalar, or a sequence for a list element.
fn emit_set_element(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    emitter: &mut dyn Emitter,
    key: &DictKey,
) -> Result<(), ExecutionError> {
    if let Some(prim) = key.to_primitive() {
        let prim = set_primitive_to_render_primitive(&prim, machine, view);
        return emit_scalar(machine, emitter, &RenderMetadata::empty(), &prim);
    }
    emit_event(
        machine,
        emitter,
        Event::OutputSequenceStart(RenderMetadata::empty()),
    )?;
    for k in key.list_in(&view).unwrap_or_default() {
        emit_set_element(machine, view, emitter, k)?;
    }
    emit_event(machine, emitter, Event::OutputSequenceEnd)
}

/// Convert an array element for rendering. An array may hold infinities
/// and NaN, but rendering one is an error (owner decision 81), not a
/// silent 0, as for any other read of an element as a number.
fn rendered_element(
    machine: &dyn IntrinsicMachine,
    val: f64,
) -> Result<serde_json::Number, ExecutionError> {
    serde_json::Number::from_f64(val).ok_or_else(|| {
        let what = super::array::non_finite_name(val);
        ExecutionError::MathFunction(
            machine.annotation(),
            format!(
                "rendering an array read an element that is {what}, not a finite number\n  \
                 help: an array may hold infinities and NaN (as from a division by zero), \
                 but rendering one is an error"
            ),
        )
    })
}

/// Emit an n-dimensional array as nested sequences, one level for each
/// dimension; an array of rank 0 is its one element.
///
/// The work and memory are those of the sequences emitted: an array may have
/// many thousands of dimensions, so nothing is copied or recursed on for each.
fn emit_ndarray_data(
    machine: &dyn IntrinsicMachine,
    emitter: &mut dyn Emitter,
    arr: ndarray::ArrayViewD<'_, f64>,
    metadata: &RenderMetadata,
) -> Result<(), ExecutionError> {
    let shape = arr.shape();
    let mut elements = arr.iter().copied();
    let Some(&outermost) = shape.first() else {
        let num = rendered_element(machine, elements.next().unwrap_or(0.0))?;
        return emit_scalar(machine, emitter, metadata, &Primitive::Num(num));
    };

    let start = |emitter: &mut dyn Emitter, metadata: &RenderMetadata| {
        emit_event(
            machine,
            emitter,
            Event::OutputSequenceStart(metadata.clone()),
        )
    };
    start(emitter, metadata)?;
    // For each open sequence, the items it still needs.
    let mut open = vec![outermost];
    while let Some(items) = open.last_mut() {
        if *items == 0 {
            emit_event(machine, emitter, Event::OutputSequenceEnd)?;
            open.pop();
            continue;
        }
        *items -= 1;
        if let Some(&inner) = shape.get(open.len()) {
            start(emitter, &RenderMetadata::empty())?;
            open.push(inner);
        } else {
            let num = rendered_element(machine, elements.next().unwrap_or(0.0))?;
            emit_scalar(
                machine,
                emitter,
                &RenderMetadata::empty(),
                &Primitive::Num(num),
            )?;
        }
    }
    Ok(())
}

/// Emit an NdArray from a heap pointer as nested sequences.
fn emit_ndarray(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    emitter: &mut dyn Emitter,
    arr_ref: RefPtr<HeapNdArray>,
    metadata: &RenderMetadata,
) -> Result<(), ExecutionError> {
    let arr: crate::eval::memory::alloc::ScopedPtr<'_, HeapNdArray> = view.scoped(arr_ref);
    emit_ndarray_data(machine, emitter, arr.view(), metadata)
}

/// Emit a vec as a sequence of scalars in element order.
fn emit_vec(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    emitter: &mut dyn Emitter,
    vec_ref: RefPtr<HeapVec>,
    metadata: &RenderMetadata,
) -> Result<(), ExecutionError> {
    let vec: crate::eval::memory::alloc::ScopedPtr<'_, HeapVec> = view.scoped(vec_ref);
    emit_event(
        machine,
        emitter,
        Event::OutputSequenceStart(metadata.clone()),
    )?;
    for elem in vec.elements() {
        let prim = set_primitive_to_render_primitive(elem, machine, view);
        emit_scalar(machine, emitter, &RenderMetadata::empty(), &prim)?;
    }
    emit_event(machine, emitter, Event::OutputSequenceEnd)
}

/// Interpret arg as tag if it exists otherwise None
fn tag_from_arg(
    arg: &Ref,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
) -> Option<String> {
    let tag_nat = machine.resolve_native(view, arg).ok();
    match tag_nat {
        Some(memory::syntax::Native::Sym(id)) => {
            Some(machine.symbol_pool().resolve(id).to_string())
        }
        Some(memory::syntax::Native::Str(s)) => Some(view.scoped(s).as_str().to_string()),
        _ => None,
    }
}

/// Metadata for a set, vec or array with `tag`, which is left out unless it is
/// sure to be read as a tag: `- important` before the items would make them
/// part of a string. So a few unusual YAML tags are left out too, such as one
/// with a character escaped as several bytes (`!caf%C3%A9`), which `eu` itself
/// may refuse.
fn collection_metadata(tag: Option<String>) -> RenderMetadata {
    RenderMetadata::new(tag.filter(|t| is_yaml_tag(t)))
}

/// Whether `tag` is a tag in YAML that readers agree on.
fn is_yaml_tag(tag: &str) -> bool {
    static TAG: OnceLock<Regex> = OnceLock::new();
    TAG.get_or_init(|| {
        Regex::new(
            r"(?x)^!(?:
                !? (?: [-A-Za-z0-9;/?:@&=+$_.~*'()] | %[2-7][0-9A-Fa-f] )+    # !T, !!set
              | < (?: [-A-Za-z0-9;/?:@&=+$_.~*'(),!] | %[2-7][0-9A-Fa-f] )+ >  # !<tag:a,b>
            )?$",
        )
        .expect("the pattern compiles")
    })
    .is_match(tag)
}

/// EMIT0
///
/// Emit a "null"
pub struct Emit0;

impl StgIntrinsic for Emit0 {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_scalar(machine, emitter, &RenderMetadata::empty(), &Primitive::Null)?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for Emit0 {}

/// EMITT
///
/// Emit a true
pub struct EmitT;

impl StgIntrinsic for EmitT {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_scalar(
            machine,
            emitter,
            &RenderMetadata::empty(),
            &Primitive::Bool(true),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitT {}

/// EMITF
///
/// Emit a false
pub struct EmitF;

impl StgIntrinsic for EmitF {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_scalar(
            machine,
            emitter,
            &RenderMetadata::empty(),
            &Primitive::Bool(false),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitF {}

/// EMITx
///
/// Emit a native
pub struct EmitNative;

impl StgIntrinsic for EmitNative {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let native = machine.resolve_native(view, &args[0])?;
        match native {
            memory::syntax::Native::Set(ptr) => {
                emit_set(machine, view, emitter, ptr, &RenderMetadata::empty())?;
            }
            memory::syntax::Native::NdArray(ptr) => {
                emit_ndarray(machine, view, emitter, ptr, &RenderMetadata::empty())?;
            }
            memory::syntax::Native::Vec(ptr) => {
                emit_vec(machine, view, emitter, ptr, &RenderMetadata::empty())?;
            }
            memory::syntax::Native::Sym(id) => {
                let primitive = Primitive::Sym(machine.symbol_pool().resolve(id).to_string());
                emit_scalar(machine, emitter, &RenderMetadata::empty(), &primitive)?;
            }
            memory::syntax::Native::Str(s) => {
                let primitive = Primitive::Str(view.scoped(s).as_str().to_string());
                emit_scalar(machine, emitter, &RenderMetadata::empty(), &primitive)?;
            }
            memory::syntax::Native::Num(n) => {
                emit_scalar(
                    machine,
                    emitter,
                    &RenderMetadata::empty(),
                    &Primitive::Num(n),
                )?;
            }
            memory::syntax::Native::Zdt(dt) => {
                emit_scalar(
                    machine,
                    emitter,
                    &RenderMetadata::empty(),
                    &Primitive::ZonedDateTime(dt),
                )?;
            }
            memory::syntax::Native::Dict(_) => {
                return Err(ExecutionError::DictNotRenderable(machine.annotation()));
            }
            memory::syntax::Native::Prng(_) | memory::syntax::Native::Producer(_) => {
                return Err(ExecutionError::NotScalar(machine.annotation()));
            }
        }
        machine_return_unit(machine, view)
    }
}

impl CallGlobal1 for EmitNative {}

/// EMITTAGx(tag, native)
///
/// Emit a native
pub struct EmitTagNative;

impl StgIntrinsic for EmitTagNative {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let tag = tag_from_arg(&args[0], machine, view);
        let native = machine.resolve_native(view, &args[1])?;
        match native {
            memory::syntax::Native::Set(ptr) => {
                emit_set(machine, view, emitter, ptr, &collection_metadata(tag))?;
            }
            memory::syntax::Native::NdArray(ptr) => {
                emit_ndarray(machine, view, emitter, ptr, &collection_metadata(tag))?;
            }
            memory::syntax::Native::Vec(ptr) => {
                emit_vec(machine, view, emitter, ptr, &collection_metadata(tag))?;
            }
            memory::syntax::Native::Sym(id) => {
                let primitive = Primitive::Sym(machine.symbol_pool().resolve(id).to_string());
                emit_scalar(machine, emitter, &RenderMetadata::new(tag), &primitive)?;
            }
            memory::syntax::Native::Str(s) => {
                let primitive = Primitive::Str(view.scoped(s).as_str().to_string());
                emit_scalar(machine, emitter, &RenderMetadata::new(tag), &primitive)?;
            }
            memory::syntax::Native::Num(n) => {
                emit_scalar(
                    machine,
                    emitter,
                    &RenderMetadata::new(tag),
                    &Primitive::Num(n),
                )?;
            }
            memory::syntax::Native::Zdt(dt) => {
                emit_scalar(
                    machine,
                    emitter,
                    &RenderMetadata::new(tag),
                    &Primitive::ZonedDateTime(dt),
                )?;
            }
            memory::syntax::Native::Dict(_) => {
                return Err(ExecutionError::DictNotRenderable(machine.annotation()));
            }
            memory::syntax::Native::Prng(_) | memory::syntax::Native::Producer(_) => {
                return Err(ExecutionError::NotScalar(machine.annotation()));
            }
        }
        machine_return_unit(machine, view)
    }
}

impl CallGlobal2 for EmitTagNative {}

/// EMIT[
///
/// Emit a sequence start
pub struct EmitSeqStart;

impl StgIntrinsic for EmitSeqStart {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(
            machine,
            emitter,
            Event::OutputSequenceStart(RenderMetadata::empty()),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitSeqStart {}

/// EMITTAG[
///
/// Emit a sequence start
pub struct EmitTagSeqStart;

impl StgIntrinsic for EmitTagSeqStart {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let tag = tag_from_arg(&args[0], machine, view);
        emit_event(
            machine,
            emitter,
            Event::OutputSequenceStart(RenderMetadata::new(tag)),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal1 for EmitTagSeqStart {}

/// EMIT]
///
/// Emit a sequence end
pub struct EmitSeqEnd;

impl StgIntrinsic for EmitSeqEnd {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(machine, emitter, Event::OutputSequenceEnd)?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitSeqEnd {}

/// EMIT{
///
/// Emit a block start
pub struct EmitBlockStart;

impl StgIntrinsic for EmitBlockStart {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(
            machine,
            emitter,
            Event::OutputBlockStart(RenderMetadata::empty()),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitBlockStart {}

/// EMITTAG{
///
/// Emit a block start
pub struct EmitTagBlockStart;

impl StgIntrinsic for EmitTagBlockStart {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let tag = tag_from_arg(&args[0], machine, view);
        emit_event(
            machine,
            emitter,
            Event::OutputBlockStart(RenderMetadata::new(tag)),
        )?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal1 for EmitTagBlockStart {}

/// EMIT}
///
/// Emit a block end
pub struct EmitBlockEnd;

impl StgIntrinsic for EmitBlockEnd {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(machine, emitter, Event::OutputBlockEnd)?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitBlockEnd {}

/// EMIT<
///
/// Emit a doc start
pub struct EmitDocStart;

impl StgIntrinsic for EmitDocStart {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(machine, emitter, Event::OutputDocumentStart)?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitDocStart {}

/// EMIT>
///
/// Emit a doc end
pub struct EmitDocEnd;

impl StgIntrinsic for EmitDocEnd {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        emitter: &mut dyn Emitter,
        _args: &[Ref],
    ) -> Result<(), ExecutionError> {
        emit_event(machine, emitter, Event::OutputDocumentEnd)?;
        machine_return_unit(machine, view)
    }
}

impl CallGlobal0 for EmitDocEnd {}

#[cfg(test)]
mod tests {
    use super::is_yaml_tag;
    use granit_parser::{Event, Parser};

    #[test]
    fn a_yaml_tag_can_be_read_before_a_list() {
        for tag in [
            "!",
            "!T",
            "!Fn::Join",
            "!a/b-c.d_e",
            "!!set",
            "!a%20b",
            "!<tag:a,b>",
        ] {
            assert!(is_yaml_tag(tag), "{tag}");
            let text = format!("- {tag}\n  - 1\n");
            let events: Result<Vec<_>, _> = Parser::new_from_str(&text).collect();
            let events = events.unwrap_or_else(|e| panic!("{tag}: {e}"));
            let starts = |e: &&(Event, _)| matches!(e.0, Event::SequenceStart { .. });
            assert_eq!(events.iter().filter(starts).count(), 2, "{tag}: {events:?}");
        }
    }

    #[test]
    fn other_text_is_not_a_yaml_tag() {
        for tag in [
            "", "T", "&a", "!a b", "! ", "!a!b", "!!", "!a,b", "![a]", "!{a}", "!a#", "!é",
            "!a\nb", "!a\n", "!a%zz", "!<a b>", "!<a", "!<>", " !a",
        ] {
            assert!(!is_yaml_tag(tag), "{tag:?}");
        }
    }
}
