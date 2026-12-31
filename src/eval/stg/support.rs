//! Support functions for writing intrinsics

use std::convert::TryInto;

use chrono::{DateTime, FixedOffset};
use indexmap::IndexMap;
use serde_json::Number;

use crate::eval::{
    error::{ExecutionError, NOT_VALUE_FUNCTION_APPLICATION},
    machine::intrinsic::*,
    memory::{
        alloc::{ScopedAllocator, ScopedPtr},
        mutator::MutatorHeapView,
        ndarray::HeapNdArray,
        set::HeapSet,
        string::HeapString,
        symbol::SymbolId,
        syntax::StgBuilder,
        vec::HeapVec,
    },
    stg::tags::DataConstructor,
};
use crate::{
    common::sourcemap::Smid,
    eval::{memory::syntax::*, types::IntrinsicType},
};

/// Format a native value for inclusion in error messages.
///
/// Returns a short human-readable description of the value, or `None` for
/// types that are not easily represented as a short string (arrays, vecs, etc.).
fn describe_native(
    native: &Native,
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
) -> Option<String> {
    match native {
        Native::Num(n) => Some(n.to_string()),
        Native::Str(s) => {
            let scoped = view.scoped(*s);
            let text = (*scoped).as_str();
            const MAX_LEN: usize = 40;
            if text.chars().count() > MAX_LEN {
                let truncated: String = text.chars().take(MAX_LEN).collect();
                Some(format!("\"{}…\"", truncated))
            } else {
                Some(format!("\"{text}\""))
            }
        }
        Native::Sym(id) => {
            let name = machine.symbol_pool().resolve(*id);
            Some(format!(":{name}"))
        }
        Native::Zdt(dt) => Some(dt.to_rfc3339()),
        _ => None,
    }
}

/// Map a resolved native value to its intrinsic type for error reporting
pub(crate) fn native_type(native: &Native) -> IntrinsicType {
    match native {
        Native::Num(_) => IntrinsicType::Number,
        Native::Str(_) => IntrinsicType::String,
        Native::Sym(_) => IntrinsicType::Symbol,
        Native::Zdt(_) => IntrinsicType::ZonedDateTime,
        Native::NdArray(_) => IntrinsicType::Array,
        Native::Vec(_) => IntrinsicType::Vec,
        Native::Set(_) => IntrinsicType::Set,
        Native::Dict(_) => IntrinsicType::Dict,
        Native::Prng(_) => IntrinsicType::RandomStream,
        Native::Producer(_) => IntrinsicType::Stream,
    }
}

/// The native inside a value: a bare native, or what a boxed scalar holds.
///
/// `value_native` reads the first field of any constructor, so a list or a
/// block is excluded before it is asked. So is type data, which holds a
/// string but is not one.
fn scalar_native(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
) -> Option<Native> {
    let tag = machine.data_tag(view, value).map(DataConstructor::try_from);
    matches!(
        tag,
        None | Some(Ok(DataConstructor::BoxedNumber
            | DataConstructor::BoxedString
            | DataConstructor::BoxedSymbol
            | DataConstructor::BoxedZdt))
    )
    .then(|| machine.value_native(view, value))
    .flatten()
}

/// The error for `value`, which is not of the type `expected`: always an
/// `EU-EVAL-TYPE`, located at the call, that says what was found.
///
/// Every helper below that reads an argument, or an element of one, reports
/// a value of the wrong type with this.
pub fn wrong_type(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
    expected: IntrinsicType,
) -> ExecutionError {
    let smid = machine.annotation();
    // A function (an unsaturated lambda or a partial application; the two
    // are indistinguishable at this layer) has no data tag, so its arity is
    // checked first. Its own annotation points at the under-applied call the
    // user must fix, not at the function it was handed to (eu-oaz72.121).
    if value.arity() > 0 {
        let expected = expected.name().unwrap_or("another type of value");
        return ExecutionError::UnexpectedFunction(smid, expected, value.annotation());
    }
    if let Some(native) = scalar_native(machine, view, value) {
        return ExecutionError::TypeMismatch(
            smid,
            Box::new((
                expected,
                native_type(&native),
                describe_native(&native, machine, view),
            )),
        );
    }
    let Some(tag) = machine.data_tag(view, value) else {
        // Not evaluated: the wrapper of the calling intrinsic is at fault.
        return ExecutionError::NotValue(smid, NOT_VALUE_FUNCTION_APPLICATION.to_string());
    };
    // Where the expected type has a constructor of its own, the error for a
    // `case` that has no branch for the value found carries notes on what to
    // do instead (e.g. "blocks cannot be used in arithmetic").
    let expected_tag = match expected {
        IntrinsicType::Number => Some(DataConstructor::BoxedNumber),
        IntrinsicType::String => Some(DataConstructor::BoxedString),
        IntrinsicType::Symbol => Some(DataConstructor::BoxedSymbol),
        IntrinsicType::ZonedDateTime => Some(DataConstructor::BoxedZdt),
        _ => None,
    };
    if let Some(expected_tag) = expected_tag {
        return ExecutionError::NoBranchForDataTag(smid, tag, vec![expected_tag.tag()]);
    }
    let found = match DataConstructor::try_from(tag) {
        Ok(DataConstructor::Block) => IntrinsicType::Record(Default::default()),
        Ok(DataConstructor::ListCons | DataConstructor::ListNil) => {
            IntrinsicType::List(Box::new(IntrinsicType::Any))
        }
        Ok(DataConstructor::BoolTrue | DataConstructor::BoolFalse) => IntrinsicType::Bool,
        Ok(DataConstructor::Unit) => IntrinsicType::Unit,
        Ok(DataConstructor::BoxedTypeData) => IntrinsicType::TypeData,
        Ok(DataConstructor::Clause) => IntrinsicType::Clause,
        // Forced only to its box, a scalar's inner value may still be a thunk.
        Ok(DataConstructor::BoxedNumber) => IntrinsicType::Number,
        Ok(DataConstructor::BoxedString) => IntrinsicType::String,
        Ok(DataConstructor::BoxedSymbol) => IntrinsicType::Symbol,
        Ok(DataConstructor::BoxedZdt) => IntrinsicType::ZonedDateTime,
        _ => IntrinsicType::Unknown,
    };
    ExecutionError::TypeMismatch(smid, Box::new((expected, found, None)))
}

/// Read the native argument `arg`, which must be of the type `expected`:
/// `extract` returns `None` for a native of any other type. A boxed scalar is
/// looked through.
fn native_arg<T>(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    expected: IntrinsicType,
    extract: impl Fn(Native) -> Option<T>,
) -> Result<T, ExecutionError> {
    if let Some(found) = machine.resolve_native(view, arg).ok().and_then(&extract) {
        return Ok(found);
    }
    let value = machine.resolve_closure(view, arg)?;
    scalar_native(machine, view, &value)
        .and_then(extract)
        .ok_or_else(|| wrong_type(machine, view, &value, expected))
}

/// Helper for intrinsics to access a numeric arg.
pub fn num_arg(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<Number, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Number, |n| match n {
        Native::Num(n) => Some(n),
        _ => None,
    })
}

/// Helper for intrinsics to access a str arg
pub fn str_arg(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<String, ExecutionError> {
    let ptr = str_ptr_arg(machine, view, arg)?;
    Ok((*view.scoped(ptr)).as_str().to_string())
}

/// The heap string a str arg names.
pub(in crate::eval) fn str_ptr_arg(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<RefPtr<HeapString>, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::String, |n| match n {
        Native::Str(s) => Some(s),
        _ => None,
    })
}

/// A string borrowed directly from the heap with its block pinned.
///
/// The `PinGuard` keeps the underlying heap block from being evacuated
/// during GC, so the `&str` remains valid even across allocations.
/// Derefs to `&str` for ergonomic use.
pub struct PinnedString {
    data: *const str,
    _guard: crate::eval::memory::mutator::PinGuard,
}

impl std::ops::Deref for PinnedString {
    type Target = str;
    fn deref(&self) -> &str {
        // SAFETY: The PinGuard keeps the heap block alive and unmoved.
        // The data pointer was obtained from a valid HeapString on the
        // heap, and the block cannot be evacuated while pinned.
        unsafe { &*self.data }
    }
}

impl AsRef<str> for PinnedString {
    fn as_ref(&self) -> &str {
        self
    }
}

/// Helper for intrinsics to borrow a str arg directly from the heap.
///
/// Returns a `PinnedString` that derefs to `&str` without cloning.
/// The underlying heap block is pinned for the lifetime of the
/// returned value, preventing GC evacuation.
pub fn str_arg_ref(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<PinnedString, ExecutionError> {
    let s = str_ptr_arg(machine, view, arg)?;
    let guard = view.pin(s);
    // SAFETY: The scoped pointer dereferences the HeapString on the
    // heap. We extract a raw pointer to the str slice, which remains
    // valid because the PinGuard prevents the block from moving.
    let str_ptr: *const str = (*view.scoped(s)).as_str() as *const str;
    Ok(PinnedString {
        data: str_ptr,
        _guard: guard,
    })
}

/// Helper for intrinsics to access a sym arg
pub fn sym_arg(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<String, ExecutionError> {
    let id = sym_id_arg(machine, view, arg)?;
    Ok(machine.symbol_pool().resolve(id).to_string())
}

/// The symbol a sym arg names.
pub(in crate::eval) fn sym_id_arg(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<SymbolId, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Symbol, |n| match n {
        Native::Sym(id) => Some(id),
        _ => None,
    })
}

/// Helper for intrinsics to access a zoned date time arg
pub fn zdt_arg(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<DateTime<FixedOffset>, ExecutionError> {
    native_arg(
        machine,
        view,
        arg,
        IntrinsicType::ZonedDateTime,
        |n| match n {
            Native::Zdt(dt) => Some(dt),
            _ => None,
        },
    )
}

/// The type of a list, as an error names it.
pub fn list_of_any() -> IntrinsicType {
    IntrinsicType::List(Box::new(IntrinsicType::Any))
}

/// Collect a (forced) list argument's elements into a `Vec<AbiClosure>`.
///
/// Walks the `ListCons`/`ListNil` spine through `data_tag`/`data_field`.
/// Eager rather than lazy, but the caller has already forced the spine so the
/// result is identical (and eucalypt lists are finite data).
pub fn data_list_arg(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: Ref,
) -> Result<Vec<AbiClosure>, ExecutionError> {
    let smid = machine.annotation();
    let mut out = Vec::new();
    let mut current = machine.resolve_closure(view, &arg)?;
    loop {
        match machine.data_tag(view, &current) {
            Some(tag) if tag == DataConstructor::ListCons.tag() => {
                let head = machine.data_field(view, &current, 0).ok_or_else(|| {
                    ExecutionError::Panic(smid, "malformed cons cell".to_string())
                })?;
                out.push(head);
                current = machine.data_field(view, &current, 1).ok_or_else(|| {
                    ExecutionError::Panic(smid, "malformed cons cell".to_string())
                })?;
            }
            Some(tag) if tag == DataConstructor::ListNil.tag() => break,
            _ => return Err(wrong_type(machine, view, &current, list_of_any())),
        }
    }
    Ok(out)
}

/// Collect a (forced, native-string) list argument into a `Vec<String>`.
///
/// Walks the `ListCons`/`ListNil` spine through `data_tag`, `data_field` and
/// `field_native`. Eager rather than lazy, but the spine is already forced by
/// the caller so the result is identical.
pub fn str_list_arg(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: Ref,
) -> Result<Vec<String>, ExecutionError> {
    let smid = machine.annotation();
    let mut out = Vec::new();
    let mut current = machine.resolve_closure(view, &arg)?;
    loop {
        match machine.data_tag(view, &current) {
            Some(tag) if tag == DataConstructor::ListCons.tag() => {
                let item = machine.data_field(view, &current, 0).ok_or_else(|| {
                    ExecutionError::Panic(smid, "malformed cons cell".to_string())
                })?;
                match scalar_native(machine, view, &item) {
                    Some(Native::Str(s)) => out.push((*view.scoped(s)).as_str().to_string()),
                    _ => return Err(wrong_type(machine, view, &item, IntrinsicType::String)),
                }
                current = machine.data_field(view, &current, 1).ok_or_else(|| {
                    ExecutionError::Panic(smid, "malformed cons cell".to_string())
                })?;
            }
            Some(tag) if tag == DataConstructor::ListNil.tag() => break,
            _ => return Err(wrong_type(machine, view, &current, list_of_any())),
        }
    }
    Ok(out)
}

/// What to return when the return should be ignored
pub fn machine_return_unit(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
) -> Result<(), ExecutionError> {
    machine.return_unit(view)
}

/// Return a number from an intrinsic, as a bare native.
///
/// Every consumer of a number accepts it bare or boxed, so nothing boxes it.
/// A wrapper must not box it: a box made in a wrapper is closed over the
/// wrapper's frames, and so keeps the call's arguments for as long as the
/// result lives (eu-awt2c).
pub fn machine_return_num(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    n: Number,
) -> Result<(), ExecutionError> {
    machine.return_native(view, Native::Num(n))
}

/// Return `native` from an intrinsic in its box.
///
/// The box is closed over a frame of its own, which holds only its content. A
/// box made in the intrinsic's wrapper would be closed over the wrapper's
/// frames, and so keep the call's arguments for as long as the result lives:
/// a loop whose state is such a result would keep every step (eu-awt2c).
fn return_boxed(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    native: Native,
) -> Result<(), ExecutionError> {
    let boxed = boxed_value(machine, view, native)?;
    machine.set_result(boxed)
}

/// Return a string from an intrinsic, boxed.
pub fn machine_return_str(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    s: String,
) -> Result<(), ExecutionError> {
    let native = match view.str_ref(s)? {
        Ref::V(n) => n,
        _ => unreachable!("str_ref always yields a V ref"),
    };
    machine_return_native_str(machine, view, native)
}

/// Return a string already on the heap from an intrinsic, boxed.
pub fn machine_return_native_str(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    native: Native,
) -> Result<(), ExecutionError> {
    debug_assert!(matches!(native, Native::Str(_)));
    return_boxed(machine, view, native)
}

/// Return a symbol from an intrinsic, boxed.
pub fn machine_return_sym(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    s: String,
) -> Result<(), ExecutionError> {
    let native = match view.sym_ref(machine.symbol_pool_mut(), s)? {
        Ref::V(n) => n,
        _ => unreachable!("sym_ref always yields a V ref"),
    };
    return_boxed(machine, view, native)
}

/// Return a zoned date time from an intrinsic, boxed.
pub fn machine_return_zdt(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    zdt: DateTime<FixedOffset>,
) -> Result<(), ExecutionError> {
    return_boxed(machine, view, Native::Zdt(zdt))
}

/// Return a number from an intrinsic, boxed, for one whose result may also be
/// something other than a number (`ARRAY.DOT`, say).
pub fn machine_return_boxed_num(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    n: Number,
) -> Result<(), ExecutionError> {
    machine.return_boxed_num(view, n)
}

/// Read type data's native from a Ref. Any scalar's native is returned, boxed
/// or not, for the caller to check. Anything else is reported as not being
/// type data, as is a box whose content is not evaluated (a datetime
/// literal's, say).
pub fn resolve_native_unboxing(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<Native, ExecutionError> {
    if let Ok(native) = machine.resolve_native(view, arg) {
        return Ok(native);
    }
    let value = machine.resolve_closure(view, arg)?;
    let is_type_data = machine.data_tag(view, &value) == Some(DataConstructor::BoxedTypeData.tag());
    is_type_data
        .then(|| machine.value_native(view, &value))
        .flatten()
        .or_else(|| scalar_native(machine, view, &value))
        .ok_or_else(|| wrong_type(machine, view, &value, IntrinsicType::TypeData))
}

/// Read the native value of an already-resolved value handle (a list
/// element, say), looking through boxed scalar constructors, type data's
/// included. Anything else is reported as not being type data: the caller
/// that takes any other boxed scalar has checked for one.
pub fn closure_native_unboxing(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    closure: &AbiClosure,
) -> Result<Native, ExecutionError> {
    let dc: Option<DataConstructor> = machine
        .data_tag(view, closure)
        .and_then(|tag| tag.try_into().ok());
    match dc {
        Some(
            DataConstructor::BoxedNumber
            | DataConstructor::BoxedString
            | DataConstructor::BoxedSymbol
            | DataConstructor::BoxedZdt
            | DataConstructor::BoxedTypeData,
        ) => machine
            .value_native(view, closure)
            .ok_or_else(|| ExecutionError::Panic(Smid::default(), "empty boxed value".to_string())),
        _ => Err(wrong_type(machine, view, closure, IntrinsicType::TypeData)),
    }
}

/// The value handle a program sees for a number, string, symbol or datetime:
/// its native in a box.
pub fn boxed_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    native: Native,
) -> Result<AbiClosure, ExecutionError> {
    let tag = match native {
        Native::Num(_) => DataConstructor::BoxedNumber,
        Native::Str(_) => DataConstructor::BoxedString,
        Native::Sym(_) => DataConstructor::BoxedSymbol,
        Native::Zdt(_) => DataConstructor::BoxedZdt,
        // Every other native goes unboxed.
        _ => return machine.native_value(view, native),
    }
    .tag();
    let content = machine.native_value(view, native)?;
    machine.data_value(view, tag, &[content])
}

/// Allocate `text` on the heap and box it, as [`boxed_value`] does.
pub fn boxed_text(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    text: String,
) -> Result<AbiClosure, ExecutionError> {
    let Ref::V(native) = view.str_ref(text)? else {
        unreachable!("str_ref yields a value ref")
    };
    boxed_value(machine, view, native)
}

/// Build a cons-list value handle from item handles.
///
/// Folds `ListCons` over the items from a `ListNil` tail using `data_value`.
/// Unlike `return_closure_list`, this returns the list as a value handle
/// rather than setting the machine result.
pub fn list_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    items: Vec<AbiClosure>,
) -> Result<AbiClosure, ExecutionError> {
    let mut acc = machine.data_value(view, DataConstructor::ListNil.tag(), &[])?;
    for item in items.into_iter().rev() {
        acc = machine.data_value(view, DataConstructor::ListCons.tag(), &[item, acc])?;
    }
    Ok(acc)
}

/// The article-prefixed name of an intrinsic type, for element errors
/// ("a list", "an array").
pub fn with_article(ty: &IntrinsicType) -> String {
    let name = ty.to_string();
    match name.chars().next() {
        Some('a' | 'e' | 'i' | 'o' | 'u') => format!("an {name}"),
        _ => format!("a {name}"),
    }
}

/// The error for a value that cannot be an element of `collection`
/// (`IntrinsicType::Set` or `IntrinsicType::Vec`), located at `smid`.
fn invalid_element(smid: Smid, collection: &IntrinsicType, found: String) -> ExecutionError {
    ExecutionError::InvalidElement(smid, Box::new((collection.clone(), found, None)))
}

/// Convert a native value to a set/vec element.
///
/// Numbers, strings and symbols are elements (booleans and null have no
/// native form: see [`closure_to_element`]); anything else raises
/// [`ExecutionError::InvalidElement`] for `collection` at `smid`. A
/// string element shares the argument's `HeapString` (no copy).
pub fn native_to_element(
    smid: Smid,
    native: &Native,
    collection: &IntrinsicType,
) -> Result<crate::eval::memory::set::Primitive, ExecutionError> {
    use crate::eval::memory::set::Primitive as SetPrim;
    match native {
        Native::Num(n) => Ok(SetPrim::from_number(n)),
        Native::Str(s) => Ok(SetPrim::Str(*s)),
        Native::Sym(id) => Ok(SetPrim::Sym(*id)),
        Native::Prng(_) => Err(invalid_element(
            smid,
            collection,
            "a random number stream".to_string(),
        )),
        Native::Producer(_) => Err(invalid_element(smid, collection, "a stream".to_string())),
        _ => Err(invalid_element(
            smid,
            collection,
            with_article(&native_type(native)),
        )),
    }
}

/// Convert an evaluated value handle (a list element, say) to a set/vec
/// element, looking through boxed scalars.
///
/// Anything but a number, string, symbol, boolean or null raises
/// [`ExecutionError::InvalidElement`] for `collection`, located at the
/// intrinsic's call site and naming what the element was.
pub fn closure_to_element(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    item: &AbiClosure,
    collection: &IntrinsicType,
) -> Result<crate::eval::memory::set::Primitive, ExecutionError> {
    use crate::eval::memory::set::Primitive as SetPrim;
    let smid = machine.annotation();
    let dc: Option<DataConstructor> = machine
        .data_tag(view, item)
        .and_then(|tag| tag.try_into().ok());
    // `value_native` looks through every box, type data's included, so
    // type data is excluded before it is asked.
    if !matches!(dc, Some(DataConstructor::BoxedTypeData)) {
        if let Some(native) = machine.value_native(view, item) {
            return native_to_element(smid, &native, collection);
        }
    }
    let found = match dc {
        Some(DataConstructor::BoolTrue) => return Ok(SetPrim::Bool(true)),
        Some(DataConstructor::BoolFalse) => return Ok(SetPrim::Bool(false)),
        Some(DataConstructor::Unit) => return Ok(SetPrim::Null),
        Some(
            DataConstructor::BoxedNumber
            | DataConstructor::BoxedString
            | DataConstructor::BoxedSymbol,
        ) => {
            let native = closure_native_unboxing(machine, view, item)?;
            return native_to_element(smid, &native, collection);
        }
        // Type data (`s"..."`) boxes a string, but it is not a string
        // value and is never an element (eu-oaz72.144).
        Some(DataConstructor::BoxedTypeData) => "type data".to_string(),
        // Forced only to its box, a datetime's inner value may still be a
        // thunk; it is never an element either way.
        Some(DataConstructor::BoxedZdt) => with_article(&IntrinsicType::ZonedDateTime),
        Some(DataConstructor::ListNil | DataConstructor::ListCons) => "a list".to_string(),
        Some(DataConstructor::Block) => "a block".to_string(),
        Some(_) => "a structured value".to_string(),
        // No data tag: an unsaturated lambda or partial application. Its
        // own annotation says where it was written, so the diagnostic can
        // tell which argument it came from (eu-sskt1).
        None => {
            let function = (item.arity() > 0).then(|| item.annotation());
            return Err(ExecutionError::InvalidElement(
                smid,
                Box::new((collection.clone(), "a function".to_string(), function)),
            ));
        }
    };
    Err(invalid_element(smid, collection, found))
}

/// The value handle a program sees for a boolean.
pub fn bool_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    b: bool,
) -> Result<AbiClosure, ExecutionError> {
    let tag = if b {
        DataConstructor::BoolTrue
    } else {
        DataConstructor::BoolFalse
    };
    machine.data_value(view, tag.tag(), &[])
}

/// The value handle a program sees for null.
pub fn null_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
) -> Result<AbiClosure, ExecutionError> {
    machine.data_value(view, DataConstructor::Unit.tag(), &[])
}

/// The value handle a program sees for a set/vec element.
pub fn primitive_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    prim: &crate::eval::memory::set::Primitive,
) -> Result<AbiClosure, ExecutionError> {
    use crate::eval::memory::set::Primitive as SetPrim;
    let native = match prim {
        SetPrim::Null => return null_value(machine, view),
        SetPrim::Bool(b) => return bool_value(machine, view, *b),
        SetPrim::Num(n) => {
            Native::Num(n.to_number().unwrap_or_else(|| serde_json::Number::from(0)))
        }
        SetPrim::Str(s) => Native::Str(*s),
        SetPrim::Sym(id) => Native::Sym(*id),
    };
    boxed_value(machine, view, native)
}

/// Helper for intrinsics to access a set arg
pub fn set_arg<'guard>(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'guard>,
    arg: &Ref,
) -> Result<ScopedPtr<'guard, HeapSet>, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Set, |n| match n {
        Native::Set(ptr) => Some(view.scoped(ptr)),
        _ => None,
    })
}

/// Helper for intrinsics to access a dict arg: the root of its tree.
pub fn dict_arg(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<crate::eval::memory::dict::Tree, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Dict, |n| match n {
        Native::Dict(root) => Some(root),
        _ => None,
    })
}

/// Helper for intrinsics to access a random number stream's state word.
pub fn prng_arg(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<u64, ExecutionError> {
    native_arg(
        machine,
        view,
        arg,
        IntrinsicType::RandomStream,
        |n| match n {
            Native::Prng(state) => Some(state),
            _ => None,
        },
    )
}

/// Convert the coordinate, axis, index or count `n`, which `function` knows
/// as `what`, to a `usize`. A fraction and a negative number are errors,
/// never rounded or clamped; an integral float such as `2.0` is accepted, and
/// a number above `usize::MAX` gives `usize::MAX`, which is out of bounds
/// wherever there is a bound.
pub fn index_value(
    function: &str,
    what: &str,
    n: f64,
    smid: Smid,
) -> Result<usize, ExecutionError> {
    require_integer(function, what, n, smid)?;
    if n < 0.0 {
        return Err(ExecutionError::NegativeIndex(
            smid,
            format!("{function} {what}"),
            n,
        ));
    }
    Ok(n as usize)
}

/// Reject a number `n` that is not an integer, naming `function` and what
/// `n` is to it.
pub fn require_integer(
    function: &str,
    what: &str,
    n: f64,
    smid: Smid,
) -> Result<(), ExecutionError> {
    if n.fract() == 0.0 {
        Ok(())
    } else {
        Err(ExecutionError::NonIntegerIndex(
            smid,
            format!("{function} {what}"),
            n,
        ))
    }
}

/// Return a set, with a fresh header, over the element tree `root`.
pub fn machine_return_set(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    root: crate::eval::memory::dict::Tree,
) -> Result<(), ExecutionError> {
    let ptr = view.alloc(HeapSet::new(root))?.as_ptr();
    machine.return_native(view, Native::Set(ptr))
}

/// A fresh set over `root` as a value (for a pop's `rest`), where
/// [`machine_return_set`] returns it.
pub fn set_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView,
    root: crate::eval::memory::dict::Tree,
) -> Result<AbiClosure, ExecutionError> {
    let ptr = view.alloc(HeapSet::new(root))?.as_ptr();
    machine.native_value(view, Native::Set(ptr))
}

/// Helper for intrinsics to access an ndarray arg
pub fn ndarray_arg<'guard>(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'guard>,
    arg: &Ref,
) -> Result<ScopedPtr<'guard, HeapNdArray>, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Array, |n| match n {
        Native::NdArray(ptr) => Some(view.scoped(ptr)),
        _ => None,
    })
}

/// Return an ndarray built directly in the heap by an intrinsic.
pub fn machine_return_heap_ndarray(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    arr: HeapNdArray,
) -> Result<(), ExecutionError> {
    let ptr = view.alloc(arr)?.as_ptr();
    machine.return_native(view, Native::NdArray(ptr))
}

/// Helper for intrinsics to access a vec arg.
pub fn vec_arg<'guard>(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'guard>,
    arg: &Ref,
) -> Result<ScopedPtr<'guard, HeapVec>, ExecutionError> {
    native_arg(machine, view, arg, IntrinsicType::Vec, |n| match n {
        Native::Vec(ptr) => Some(view.scoped(ptr)),
        _ => None,
    })
}

/// Return a vec from an intrinsic, copying `elements` into the heap.
pub fn machine_return_vec(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    elements: &[crate::eval::memory::set::Primitive],
) -> Result<(), ExecutionError> {
    let vec = HeapVec::from_slice(&view, elements)?;
    machine_return_heap_vec(machine, view, vec)
}

/// Return a vec already built in the heap.
pub fn machine_return_heap_vec(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    vec: HeapVec,
) -> Result<(), ExecutionError> {
    let ptr = view.alloc(vec)?.as_ptr();
    machine.return_native(view, Native::Vec(ptr))
}

/// Return boolean from intrinsic
///
/// Reuses the pre-allocated TRUE/FALSE global closures rather than
/// allocating a fresh Cons node on each call, saving one heap
/// allocation per boolean-returning intrinsic invocation.
pub fn machine_return_bool(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    b: bool,
) -> Result<(), ExecutionError> {
    machine.return_bool(view, b)
}

/// Extract f64 values from a concrete (forced) number list.
///
/// Works with both raw `Atom(Ref::V(Native::Num(...)))` items and
/// boxed `Cons { tag: BoxedNumber, args: [...] }` items, as produced
/// by `SeqNumList`.
pub fn collect_num_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    list_ref: Ref,
) -> Result<Vec<f64>, ExecutionError> {
    let numbers = collect_numbers(machine, view, list_ref)?;
    Ok(numbers.iter().map(|n| n.as_f64().unwrap_or(0.0)).collect())
}

/// Collect a list of numbers as they are, so that integers stay exact.
pub fn collect_numbers(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    list_ref: Ref,
) -> Result<Vec<Number>, ExecutionError> {
    data_list_arg(machine, view, list_ref)?
        .iter()
        .map(|item| match scalar_native(machine, view, item) {
            Some(Native::Num(n)) => Ok(n),
            _ => Err(wrong_type(machine, view, item, IntrinsicType::Number)),
        })
        .collect()
}

/// Return a list of number-lists from an intrinsic.
///
/// Used for `ARRAY.INDICES` which returns a list of coordinate lists.
pub fn machine_return_integer_lists(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    lists: impl Iterator<Item = Vec<usize>>,
) -> Result<(), ExecutionError> {
    // Build each inner list as a value handle via the neutral ABI, then the
    // outer list over those handles. The handles are not reserved up front:
    // the heap limit may stop the build long before the last one.
    let mut outer = Vec::new();
    for inner in lists {
        let items = inner
            .into_iter()
            .map(|x| boxed_value(machine, view, Native::Num(Number::from(x))))
            .collect::<Result<_, _>>()?;
        outer.push(list_value(machine, view, items)?);
    }
    machine.return_closure_list(view, outer)
}

/// Return a list of floats from an intrinsic.
pub fn machine_return_num_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    list: Vec<f64>,
) -> Result<(), ExecutionError> {
    let numbers = list
        .into_iter()
        .map(|x| Number::from_f64(x).unwrap_or_else(|| Number::from(0)));
    machine_return_numbers(machine, view, numbers)
}

/// Return a list of whole numbers, such as indices, from an intrinsic.
pub fn machine_return_integers(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    list: Vec<usize>,
) -> Result<(), ExecutionError> {
    machine_return_numbers(machine, view, list.into_iter().map(Number::from))
}

/// Return a list of numbers from an intrinsic, integers as integers.
pub fn machine_return_numbers(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    list: impl IntoIterator<Item = Number>,
) -> Result<(), ExecutionError> {
    let items = list
        .into_iter()
        .map(|n| boxed_value(machine, view, Native::Num(n)))
        .collect::<Result<_, _>>()?;
    machine.return_closure_list(view, items)
}

/// Return a list of strings from an intrinsic. Each is allocated on the heap
/// as it comes, so an iterator needs no `Vec` of them all.
pub fn machine_return_strings(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    list: impl IntoIterator<Item = String>,
) -> Result<(), ExecutionError> {
    let items = list
        .into_iter()
        .map(|s| boxed_text(machine, view, s))
        .collect::<Result<_, _>>()?;
    machine.return_closure_list(view, items)
}

/// Return a list of string-lists from an intrinsic.
///
/// Used for `MATCHES_WITH`, which returns one `[whole, g1, ...]` list per match.
pub fn machine_return_str_list_of_lists(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    lists: Vec<Vec<String>>,
) -> Result<(), ExecutionError> {
    let mut outer = Vec::with_capacity(lists.len());
    for inner in lists {
        let items = inner
            .into_iter()
            .map(|s| boxed_text(machine, view, s))
            .collect::<Result<_, _>>()?;
        outer.push(list_value(machine, view, items)?);
    }
    machine.return_closure_list(view, outer)
}

/// Return a block's kv-list (a cons-list of `BlockPair(sym, value)`) from an
/// intrinsic, engine-neutrally.
///
/// Each key is interned to a symbol native and each pair built via `data_value`;
/// the list is assembled with `return_closure_list` — no runtime code synthesis.
pub fn machine_return_block_pair_closure_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    block: IndexMap<String, AbiClosure>,
) -> Result<(), ExecutionError> {
    let block = block
        .into_iter()
        .map(|(k, value)| (machine.symbol_pool_mut().intern(&k), value))
        .collect();
    machine_return_symbol_block_pair_closure_list(machine, view, block)
}

/// [`machine_return_block_pair_closure_list`] for keys that are already
/// interned symbols, so no key is resolved to a string and back.
pub fn machine_return_symbol_block_pair_closure_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView,
    block: IndexMap<SymbolId, AbiClosure>,
) -> Result<(), ExecutionError> {
    let mut pairs = Vec::with_capacity(block.len());
    for (id, value) in block {
        let key = machine.native_value(view, Native::Sym(id))?;
        pairs.push(machine.data_value(view, DataConstructor::BlockPair.tag(), &[key, value])?);
    }
    machine.return_closure_list(view, pairs)
}

pub mod call {
    pub mod bif {
        use std::rc::Rc;

        use crate::eval::{
            intrinsics,
            stg::syntax::{dsl::app_bif, Ref, StgSyn},
        };

        /// A call to a STG intrinsic function
        fn call_bif(name: &str, args: &[Ref]) -> Rc<StgSyn> {
            app_bif(intrinsics::bif_index_of(name), args.to_vec())
        }

        pub fn eq(x: Ref, y: Ref) -> Rc<StgSyn> {
            call_bif("EQ", &[x, y])
        }

        pub fn emit0() -> Rc<StgSyn> {
            call_bif("EMIT0", &[])
        }

        pub fn emitt() -> Rc<StgSyn> {
            call_bif("EMITT", &[])
        }

        pub fn emitf() -> Rc<StgSyn> {
            call_bif("EMITF", &[])
        }

        pub fn emit_seq_start() -> Rc<StgSyn> {
            call_bif("EMIT[", &[])
        }

        pub fn emit_tag_seq_start(tag: Ref) -> Rc<StgSyn> {
            call_bif("EMITTAG[", &[tag])
        }

        pub fn emit_seq_end() -> Rc<StgSyn> {
            call_bif("EMIT]", &[])
        }

        pub fn emit_block_start() -> Rc<StgSyn> {
            call_bif("EMIT{", &[])
        }

        pub fn emit_tag_block_start(tag: Ref) -> Rc<StgSyn> {
            call_bif("EMITTAG{", &[tag])
        }

        pub fn emit_block_end() -> Rc<StgSyn> {
            call_bif("EMIT}", &[])
        }

        pub fn emit_doc_start() -> Rc<StgSyn> {
            call_bif("EMIT<", &[])
        }

        pub fn emit_doc_end() -> Rc<StgSyn> {
            call_bif("EMIT>", &[])
        }

        pub fn emit_native(x: Ref) -> Rc<StgSyn> {
            call_bif("EMITx", &[x])
        }

        pub fn emit_tag_native(tag: Ref, x: Ref) -> Rc<StgSyn> {
            call_bif("EMITTAGx", &[tag, x])
        }

        pub fn saturated(x: Ref) -> Rc<StgSyn> {
            call_bif("SATURATED", &[x])
        }

        pub fn join(list: Ref, sep: Ref) -> Rc<StgSyn> {
            call_bif("JOIN", &[list, sep])
        }

        pub fn from_code_points(list: Ref) -> Rc<StgSyn> {
            call_bif("FROM_CODE_POINTS", &[list])
        }

        pub fn contract_fail(headline: Ref, violations: Ref) -> Rc<StgSyn> {
            call_bif("CONTRACT_FAIL", &[headline, violations])
        }

        pub fn str(x: Ref) -> Rc<StgSyn> {
            call_bif("STR", &[x])
        }

        pub fn fmt(x: Ref, y: Ref) -> Rc<StgSyn> {
            call_bif("FMT", &[x, y])
        }

        pub fn panic(x: Ref) -> Rc<StgSyn> {
            call_bif("PANIC", &[x])
        }

        pub fn merge(list: Ref, sep: Ref) -> Rc<StgSyn> {
            call_bif("MERGE", &[list, sep])
        }

        pub fn sym(text: Ref) -> Rc<StgSyn> {
            call_bif("SYM", &[text])
        }

        pub fn distinct_entries(packed: Ref) -> Rc<StgSyn> {
            call_bif("DISTINCT_ENTRIES", &[packed])
        }

        pub fn merge_fast(l: Ref, r: Ref) -> Rc<StgSyn> {
            call_bif("MERGE_FAST", &[l, r])
        }

        pub fn merge_with(list: Ref, sep: Ref, f: Ref) -> Rc<StgSyn> {
            call_bif("MERGEWITH", &[list, sep, f])
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A stream handle is named as one, not by its internal type
    /// (eu-oaz72.144). No program can hand a raw producer handle to
    /// `set.of` or `vec.of` (streams are only reachable through the lazy
    /// list that wraps them), so this is pinned here rather than by an
    /// error fixture.
    #[test]
    fn stream_handles_are_named_as_streams() {
        for (native, found) in [
            (Native::Producer(0), "a stream"),
            (Native::Prng(0), "a random number stream"),
        ] {
            match native_to_element(Smid::default(), &native, &IntrinsicType::Set) {
                Err(ExecutionError::InvalidElement(_, detail)) => assert_eq!(detail.1, found),
                other => panic!("expected InvalidElement, got {other:?}"),
            }
        }
    }

    /// The one rule for an index: an integral number, however it is held, and
    /// not negative. Nothing is rounded or clamped into range.
    #[test]
    fn an_index_is_a_whole_number_from_zero() {
        let index = |n: f64| index_value("f", "index", n, Smid::default());
        assert_eq!(index(0.0).unwrap(), 0);
        assert_eq!(index(2.0).unwrap(), 2);
        assert_eq!(index(1e300).unwrap(), usize::MAX);
        assert!(matches!(
            index(-1.0),
            Err(ExecutionError::NegativeIndex(_, _, _))
        ));
        for n in [0.5, -0.5, f64::NAN, f64::INFINITY] {
            assert!(
                matches!(index(n), Err(ExecutionError::NonIntegerIndex(_, _, _))),
                "{n}"
            );
        }
    }
}
