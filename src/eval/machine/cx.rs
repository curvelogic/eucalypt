//! Rooted access to the heap for built-in functions.
//!
//! A built-in whose row in the table (`eval/intrinsics.rs`) is `Rooted` gets a
//! [`Cx`] in place of the machine and the raw heap view. A collection may run
//! whenever it allocates or evaluates something, and no convention keeps its
//! values safe: the types do.
//!
//! | Type | What it is | Good for |
//! |---|---|---|
//! | [`Cx`] | The root frame, and the only way to the heap | One call, or one nested frame |
//! | [`Handle`] | A slot in the frame, which the collector traces and updates | Until its frame ends |
//! | [`Peek`] | A value read out of the heap | Until the next `&mut cx` |
//! | [`NoCollect`] | What a builder is given: it allocates and cannot collect | The builder's closure |
//!
//! Whatever may collect takes `&mut Cx`, and a value read out of the heap
//! borrows the `Cx`. So a value read before an allocation cannot be used after
//! it. The four mistakes that matter do not compile.
//!
//! **Reading a value, allocating, then using the value.** The allocation may
//! move what was read:
//!
//! ```compile_fail,E0502
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn stale<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     let value = cx.peek(h);
//!     cx.alloc(|nc| nc.data(ListNil, &[]))?;
//!     Ok(value.is_native())
//! }
//! ```
//!
//! Read it again after the allocation instead:
//!
//! ```
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn fresh<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     cx.alloc(|nc| nc.data(ListNil, &[]))?;
//!     Ok(cx.peek(h).is_native())
//! }
//! ```
//!
//! **Collecting while an object is being built.** The builder holds raw
//! pointers:
//!
//! ```compile_fail,E0500
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn nested<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<Handle<'f>, ExecutionError> {
//!     cx.alloc(|nc| {
//!         let nil = cx.alloc(|nc| nc.data(ListNil, &[]))?;
//!         nc.data(ListCons, &[nc.peek(h), nc.peek(nil)])
//!     })
//! }
//! ```
//!
//! Make the parts first, or make them in the same builder:
//!
//! ```
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn in_turn<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<Handle<'f>, ExecutionError> {
//!     let nil = cx.alloc(|nc| nc.data(ListNil, &[]))?;
//!     cx.alloc(|nc| nc.data(ListCons, &[nc.peek(h), nc.peek(nil)]))
//! }
//!
//! fn together<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<Handle<'f>, ExecutionError> {
//!     cx.alloc(|nc| nc.data(ListCons, &[nc.peek(h), nc.data(ListNil, &[])?]))
//! }
//! ```
//!
//! **Keeping a handle after its frame ends.** Its slot is gone, or is another
//! value's by then:
//!
//! ```compile_fail
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}};
//! fn outlives<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     let mut kept = None;
//!     cx.frame(|cx| {
//!         kept = Some(cx.copy(h));
//!         Ok(())
//!     })?;
//!     Ok(kept.is_some_and(|k| cx.peek(k).is_native()))
//! }
//! ```
//!
//! Return the one that is wanted from [`Cx::scope`], which moves it to the
//! outer frame:
//!
//! ```
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}};
//! fn returned<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     let kept = cx.scope(|cx| Ok(cx.copy(h)))?;
//!     Ok(cx.peek(kept).is_native())
//! }
//! ```
//!
//! **Carrying a pointer out of a builder.**
//!
//! ```compile_fail,E0521
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn escapes<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     let mut out = None;
//!     cx.alloc(|nc| {
//!         out = Some(nc.peek(h));
//!         nc.data(ListNil, &[])
//!     })?;
//!     Ok(out.is_some_and(|p| p.is_native()))
//! }
//! ```
//!
//! Carry out something that is not a pointer:
//!
//! ```
//! # use eucalypt::eval::{error::ExecutionError, machine::cx::{Cx, Handle}, stg::tags::DataConstructor::*};
//! fn plain<'f>(cx: &mut Cx<'f, '_>, h: Handle<'f>) -> Result<bool, ExecutionError> {
//!     let mut out = false;
//!     cx.alloc(|nc| {
//!         out = nc.peek(h).is_native();
//!         nc.data(ListNil, &[])
//!     })?;
//!     Ok(out)
//! }
//! ```
//!
//! While some built-ins are still `Raw`, [`NoCollect`] also hands out the raw
//! machine and view, for the helpers they share. A raw pointer can escape
//! through those, so a builder that uses them is held to the rule by review
//! and by `EU_GC_INTRINSIC_COLLECT` (see `docs/development/debugging.md`).

use std::marker::PhantomData;

use chrono::{DateTime, FixedOffset};
use serde_json::Number;
use smallvec::SmallVec;

use crate::{
    common::sourcemap::Smid,
    eval::{
        bytecode::BcValue,
        error::ExecutionError,
        machine::intrinsic::{AbiClosure, IntrinsicMachine, Place},
        memory::{
            collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
            dict::{Dict, DictKey, Tree},
            mutator::MutatorHeapView,
            symbol::{SymbolId, SymbolPool},
            syntax::{Native, StgBuilder},
        },
        stg::{
            debug::render_evaluated,
            support::{boxed_value, dict_arg, list_of_any, num_arg, str_ptr_arg, sym_id_arg},
            tags::DataConstructor,
        },
    },
};

/// The most allocations one builder may make. A builder cannot be interrupted
/// by a collection, so its work has to be small: a few dozen tree nodes, say.
/// Bulk storage, such as a string's text, is one allocation of any size.
///
/// Checked when `EU_GC_INTRINSIC_COLLECT` is set.
pub const BUILDER_ALLOCATIONS: u64 = 1024;

// ── The root set ────────────────────────────────────────────────────────

/// What a slot of the root set holds: a value, or a dict key. A dict's list
/// key has no [`Native`] form, so it cannot be held as a value.
#[derive(Clone)]
pub enum Root {
    Value(BcValue),
    Key(DictKey),
}

impl GcScannable for Root {
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        match self {
            Root::Value(value) => value.scan(scope, marker, out),
            Root::Key(key) => key.scan(scope, marker, out),
        }
    }

    fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
        match self {
            Root::Value(value) => value.scan_and_update(heap),
            Root::Key(key) => key.update(heap),
        }
    }
}

/// Ties a handle to its frame. Invariant, so that no two frames' handles can
/// be taken for each other.
type Brand<'f> = PhantomData<fn(&'f ()) -> &'f ()>;

/// A rooted value: a slot in the frame `'f`.
#[derive(Clone, Copy)]
pub struct Handle<'f>(usize, Brand<'f>);

/// A rooted dict key: a slot in the frame `'f`.
#[derive(Clone, Copy)]
pub struct KeyHandle<'f>(usize, Brand<'f>);

// ── Values read out of the heap ─────────────────────────────────────────

/// A value read out of the heap, good until something may collect.
#[derive(Clone)]
pub struct Peek<'a>(BcValue, PhantomData<&'a ()>);

impl Peek<'_> {
    /// Whether this is a bare native: a number, a string or the like, outside
    /// any box.
    pub fn is_native(&self) -> bool {
        matches!(self.0, BcValue::Native(_))
    }

    /// The value as `Raw` built-ins' helpers take it.
    pub fn raw(&self) -> AbiClosure {
        AbiClosure::Byte(self.0.clone())
    }
}

/// A dict key read out of the heap, good until something may collect.
#[derive(Clone, Copy)]
pub struct PeekKey<'a>(DictKey, PhantomData<&'a ()>);

impl PeekKey<'_> {
    /// The key as `Raw` built-ins' helpers take it.
    pub fn raw(&self) -> DictKey {
        self.0
    }
}

/// The content of a native read out of the heap, good until something may
/// collect.
///
/// The kinds that hold no content here are read through the raw view until
/// the module they belong to is converted.
pub enum PeekNative<'a> {
    Num(Number),
    Str(&'a str),
    Sym(SymbolId),
    Zdt(DateTime<FixedOffset>),
    Set,
    Dict,
    NdArray,
    Vec,
    Prng,
    Producer,
}

/// The heap as a builder sees it: it can read and allocate, and nothing it can
/// do collects.
#[derive(Clone, Copy)]
pub struct NoCollect<'a> {
    machine: &'a dyn IntrinsicMachine,
    view: MutatorHeapView<'a>,
}

impl<'a> NoCollect<'a> {
    // ── Reading ─────────────────────────────────────────────────────

    /// Read the value in a slot.
    pub fn peek(self, h: Handle<'_>) -> Peek<'a> {
        match self.machine.root_get(h.0) {
            Root::Value(value) => Peek(value, PhantomData),
            Root::Key(_) => unreachable!("a value's slot holds a value"),
        }
    }

    /// Read the dict key in a slot.
    pub fn peek_key(self, h: KeyHandle<'_>) -> PeekKey<'a> {
        match self.machine.root_get(h.0) {
            Root::Key(key) => PeekKey(key, PhantomData),
            Root::Value(_) => unreachable!("a key's slot holds a key"),
        }
    }

    /// The constructor of an evaluated value, if it is data. A bare native and
    /// a function have none, nor does a value that is not evaluated.
    pub fn constructor(self, value: &Peek<'a>) -> Option<DataConstructor> {
        let tag = self.machine.data_tag(self.view, &value.raw())?;
        DataConstructor::try_from(tag).ok()
    }

    /// Field `i` of a data value, which may not be evaluated.
    pub fn field(self, value: &Peek<'a>, i: usize) -> Option<Peek<'a>> {
        self.machine
            .data_field(self.view, &value.raw(), i)
            .map(|field| self.adopt(field))
    }

    /// The content of a native, or of the box it is in.
    ///
    /// Any constructor's first field counts as its content, as in
    /// [`IntrinsicMachine::value_native`]: ask for the
    /// [`NoCollect::constructor`] first where that matters.
    pub fn native(self, value: &Peek<'a>) -> Option<PeekNative<'a>> {
        let native = self.machine.value_native(self.view, &value.raw())?;
        Some(match native {
            Native::Num(n) => PeekNative::Num(n),
            Native::Str(ptr) => PeekNative::Str(self.view.scoped(ptr).into_ref().as_str()),
            Native::Sym(id) => PeekNative::Sym(id),
            Native::Zdt(dt) => PeekNative::Zdt(dt),
            Native::Set(_) => PeekNative::Set,
            Native::Dict(_) => PeekNative::Dict,
            Native::NdArray(_) => PeekNative::NdArray,
            Native::Vec(_) => PeekNative::Vec,
            Native::Prng(_) => PeekNative::Prng,
            Native::Producer(_) => PeekNative::Producer,
        })
    }

    /// The names of the symbols. [`Cx::intern`] adds to them.
    pub fn symbols(self) -> &'a SymbolPool {
        self.machine.symbol_pool()
    }

    /// The tree of a dict, if that is what the value is.
    fn dict(self, value: &Peek<'a>) -> Option<Tree> {
        match value.0 {
            BcValue::Native(Native::Dict(tree)) => Some(tree),
            _ => None,
        }
    }

    // ── Building ────────────────────────────────────────────────────

    /// A bare number.
    pub fn num(self, n: Number) -> Peek<'a> {
        Peek(BcValue::Native(Native::Num(n)), PhantomData)
    }

    /// A bare symbol.
    pub fn sym(self, id: SymbolId) -> Peek<'a> {
        Peek(BcValue::Native(Native::Sym(id)), PhantomData)
    }

    /// A bare datetime.
    pub fn zdt(self, dt: DateTime<FixedOffset>) -> Peek<'a> {
        Peek(BcValue::Native(Native::Zdt(dt)), PhantomData)
    }

    /// A bare string.
    pub fn str(self, text: &str) -> Result<Peek<'a>, ExecutionError> {
        let view = self.view;
        let ptr = view.str(text)?.as_ptr();
        Ok(Peek(BcValue::Native(Native::Str(ptr)), PhantomData))
    }

    /// A native in the box a program sees it in: a number, string, symbol or
    /// datetime. Any other value is returned as it is.
    pub fn boxed(self, value: Peek<'a>) -> Result<Peek<'a>, ExecutionError> {
        match value.0 {
            BcValue::Native(native) => {
                boxed_value(self.machine, self.view, native).map(|boxed| self.adopt(boxed))
            }
            BcValue::Closure(_) => Ok(value),
        }
    }

    /// A data value.
    pub fn data(
        self,
        constructor: DataConstructor,
        fields: &[Peek<'a>],
    ) -> Result<Peek<'a>, ExecutionError> {
        let fields: SmallVec<[AbiClosure; 2]> = fields.iter().map(Peek::raw).collect();
        self.machine
            .data_value(self.view, constructor.tag(), &fields)
            .map(|value| self.adopt(value))
    }

    /// `body` with the metadata `meta`.
    pub fn meta(self, meta: Peek<'a>, body: Peek<'a>) -> Result<Peek<'a>, ExecutionError> {
        self.machine
            .meta_value(self.view, meta.raw(), body.raw())
            .map(|value| self.adopt(value))
    }

    /// The call `f(x)`, not yet evaluated.
    pub fn apply(self, f: Peek<'a>, x: Peek<'a>) -> Result<Peek<'a>, ExecutionError> {
        self.machine
            .apply1_thunk(self.view, f.raw(), x.raw())
            .map(|value| self.adopt(value))
    }

    // ── What `Raw` built-ins' helpers need ──────────────────────────
    //
    // These go when no built-in is `Raw`: a pointer can escape through them.

    /// The machine, for a helper shared with `Raw` built-ins.
    pub fn machine(self) -> &'a dyn IntrinsicMachine {
        self.machine
    }

    /// The raw heap view, for a helper shared with `Raw` built-ins.
    pub fn view(self) -> MutatorHeapView<'a> {
        self.view
    }

    /// Take what such a helper returned, which must have been made or read
    /// inside this builder.
    pub fn adopt(self, value: AbiClosure) -> Peek<'a> {
        Peek(value.expect_byte(), PhantomData)
    }

    /// Take a dict key such a helper returned, which must have been made or
    /// read inside this builder.
    pub fn adopt_key(self, key: DictKey) -> PeekKey<'a> {
        PeekKey(key, PhantomData)
    }
}

// ── Arguments ───────────────────────────────────────────────────────────

/// The arguments of a call: how many there are. [`Cx::arg`] and its like read
/// them by position, from the machine's own record of the call, which the
/// collector keeps up to date.
#[derive(Clone, Copy, Debug)]
pub struct Args(usize);

impl Args {
    /// How many arguments the call has.
    pub fn count(self) -> usize {
        self.0
    }

    /// The position of each argument, in order.
    pub fn iter(self) -> std::ops::Range<usize> {
        0..self.0
    }
}

// ── The context ─────────────────────────────────────────────────────────

/// How a walk along a list ended.
#[must_use]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Walked {
    /// At the end of the list.
    ToEnd,
    /// At something that is not a list.
    ToNonList,
}

/// A root frame, and the only way a `Rooted` built-in reaches the heap. See
/// the [module documentation](self).
pub struct Cx<'f, 'm> {
    machine: &'m mut dyn IntrinsicMachine,
    view: MutatorHeapView<'m>,
    _frame: Brand<'f>,
}

/// Run the body of a `Rooted` built-in called with `count` arguments, in a
/// frame of its own.
pub(in crate::eval) fn enter<R>(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    count: usize,
    body: impl for<'f> FnOnce(&mut Cx<'f, '_>, Args) -> Result<R, ExecutionError>,
) -> Result<R, ExecutionError> {
    let mut outer = Cx {
        machine,
        view,
        _frame: PhantomData,
    };
    outer.frame(|cx| body(cx, Args(count)))
}

impl<'f> Cx<'f, '_> {
    fn reader(&self) -> NoCollect<'_> {
        NoCollect {
            machine: &*self.machine,
            view: self.view,
        }
    }

    fn push(&mut self, value: BcValue) -> Handle<'f> {
        Handle(self.machine.root_push(Root::Value(value)), PhantomData)
    }

    fn set(&mut self, slot: Handle<'f>, value: BcValue) {
        self.machine.root_set(slot.0, Root::Value(value));
    }

    /// Run a builder. It cannot collect, so its work is limited to
    /// [`BUILDER_ALLOCATIONS`].
    fn build<T>(&self, builder: impl for<'a> FnOnce(NoCollect<'a>) -> T) -> T {
        if !self.view.intrinsic_collect() {
            return builder(self.reader());
        }
        let before = self.view.allocations();
        let built = builder(self.reader());
        let made = self.view.allocations() - before;
        assert!(
            made <= BUILDER_ALLOCATIONS,
            "a builder made {made} allocations, and may make {BUILDER_ALLOCATIONS}: \
             nothing can be collected while it runs"
        );
        built
    }

    // ── Reading ─────────────────────────────────────────────────────

    /// Read the value in a slot.
    pub fn peek(&self, h: Handle<'_>) -> Peek<'_> {
        self.reader().peek(h)
    }

    /// Read the dict key in a slot.
    pub fn peek_key(&self, h: KeyHandle<'_>) -> PeekKey<'_> {
        self.reader().peek_key(h)
    }

    /// The constructor of the evaluated value in a slot
    /// ([`NoCollect::constructor`]).
    pub fn constructor(&self, h: Handle<'_>) -> Option<DataConstructor> {
        let nc = self.reader();
        nc.constructor(&nc.peek(h))
    }

    /// The content of the native in a slot ([`NoCollect::native`]).
    pub fn native(&self, h: Handle<'_>) -> Option<PeekNative<'_>> {
        let nc = self.reader();
        nc.native(&nc.peek(h))
    }

    /// How many entries the dict in a slot has. `None` if it is not a dict.
    pub fn dict_size(&self, h: Handle<'_>) -> Option<usize> {
        let heap = self.reader();
        let tree = heap.dict(&heap.peek(h))?;
        Some(Dict::new(heap.view, heap.symbols()).size(tree) as usize)
    }

    /// The names of the symbols.
    pub fn symbols(&self) -> &SymbolPool {
        self.machine.symbol_pool()
    }

    /// The symbol called `name`.
    pub fn intern(&mut self, name: &str) -> SymbolId {
        self.machine.symbol_pool_mut().intern(name)
    }

    /// Where the program is, for an error.
    pub fn annotation(&self) -> Smid {
        self.machine.annotation()
    }

    /// Whether the machine is in test mode ([`IntrinsicMachine::test_mode`]).
    pub fn test_mode(&self) -> bool {
        self.machine.test_mode()
    }

    /// Report a message on stderr when the run ends
    /// ([`IntrinsicMachine::record_diagnostic`]).
    pub fn record_diagnostic(&mut self, message: String) {
        self.machine.record_diagnostic(message);
    }

    /// How many messages have been recorded to report when the run ends.
    pub fn diagnostic_count(&self) -> usize {
        self.machine.diagnostic_count()
    }

    /// Drop the messages recorded since [`Cx::diagnostic_count`] was `from`.
    pub fn forget_diagnostics(&mut self, from: usize) {
        self.machine.forget_diagnostics(from);
    }

    /// Whether a location is in a file the user wrote, not in the prelude.
    pub fn is_user_location(&self, smid: Smid) -> bool {
        self.machine.is_user_location(smid)
    }

    /// How many evaluations are waiting on this one, on the native stack.
    pub fn evaluation_depth(&self) -> usize {
        self.machine.evaluation_depth()
    }

    /// The evaluated value in a slot, as debug output shows it.
    pub fn debug_repr(&mut self, h: Handle<'_>) -> String {
        let value = self.peek(h).raw();
        render_evaluated(&mut *self.machine, self.view, &value)
    }

    /// Say that this process has just been forked, to do part of the work.
    pub fn forked(&mut self) {
        self.machine.forked();
    }

    // ── Rooting ─────────────────────────────────────────────────────

    /// Root something read out of the heap.
    pub fn root(&mut self, read: impl for<'a> FnOnce(NoCollect<'a>) -> Peek<'a>) -> Handle<'f> {
        let value = self.build(|nc| read(nc).0);
        self.push(value)
    }

    /// Root a dict key read out of the heap.
    pub fn root_key(
        &mut self,
        read: impl for<'a> FnOnce(NoCollect<'a>) -> PeekKey<'a>,
    ) -> KeyHandle<'f> {
        let key = self.build(|nc| read(nc).0);
        KeyHandle(self.machine.root_push(Root::Key(key)), PhantomData)
    }

    /// Root the value in a slot again, in this frame.
    pub fn copy(&mut self, h: Handle<'_>) -> Handle<'f> {
        self.root(|nc| nc.peek(h))
    }

    /// Root field `i` of the data value in a slot, as it is: it may not be
    /// evaluated, and evaluating it with [`Cx::force`] does not write the
    /// result back. `None` if there is no such field.
    pub fn field(&mut self, h: Handle<'_>, i: usize) -> Option<Handle<'f>> {
        let value = self.build(|nc| nc.field(&nc.peek(h), i).map(|field| field.0))?;
        Some(self.push(value))
    }

    // ── Allocating ──────────────────────────────────────────────────

    /// Put the value of entry `i` of the dict in a slot, counting in the order
    /// of the keys, in a slot already held. The value may not be evaluated.
    /// Says whether there is such an entry.
    pub fn dict_value_into(&mut self, slot: Handle<'f>, h: Handle<'_>, i: usize) -> bool {
        let heap = self.reader();
        let value = heap.dict(&heap.peek(h)).and_then(|tree| {
            let node = Dict::new(heap.view, heap.symbols()).nth(tree, i as u64)?;
            Some(heap.view.scoped(node).value().clone())
        });
        let Some(value) = value else {
            return false;
        };
        self.set(slot, value);
        true
    }

    /// Allocate, and root the result. A collection may run first; then the
    /// builder makes its value with none.
    pub fn alloc(
        &mut self,
        build: impl for<'a> FnOnce(NoCollect<'a>) -> Result<Peek<'a>, ExecutionError>,
    ) -> Result<Handle<'f>, ExecutionError> {
        self.machine.alloc_poll()?;
        let value = self.build(|nc| build(nc).map(|made| made.0))?;
        Ok(self.push(value))
    }

    /// [`Cx::alloc`], with the result put in a slot already held.
    pub fn alloc_into(
        &mut self,
        slot: Handle<'f>,
        build: impl for<'a> FnOnce(NoCollect<'a>) -> Result<Peek<'a>, ExecutionError>,
    ) -> Result<(), ExecutionError> {
        self.machine.alloc_poll()?;
        let value = self.build(|nc| build(nc).map(|made| made.0))?;
        self.set(slot, value);
        Ok(())
    }

    /// A list of `items`.
    pub fn list(&mut self, items: &[Handle<'_>]) -> Result<Handle<'f>, ExecutionError> {
        let list = self.alloc(|nc| nc.data(DataConstructor::ListNil, &[]))?;
        for item in items.iter().rev() {
            self.alloc_into(list, |nc| {
                nc.data(DataConstructor::ListCons, &[nc.peek(*item), nc.peek(list)])
            })?;
        }
        Ok(list)
    }

    // ── Evaluating ──────────────────────────────────────────────────

    /// Evaluate the value in a slot to weak head normal form, and root the
    /// result.
    ///
    /// The result is not written back to wherever the value came from. To
    /// evaluate a field of a data value, use [`Cx::force_field`], which does
    /// that; to go along a list, use [`Cx::each`], [`Cx::elements`] or
    /// [`Cx::nth`].
    pub fn force(&mut self, h: Handle<'_>) -> Result<Handle<'f>, ExecutionError> {
        let value = self.forced(h)?;
        Ok(self.push(value))
    }

    /// [`Cx::force`], with the result put in a slot already held. Given the
    /// slot being evaluated, that lets the unevaluated value go.
    pub fn force_into(&mut self, slot: Handle<'f>, h: Handle<'_>) -> Result<(), ExecutionError> {
        let value = self.forced(h)?;
        self.set(slot, value);
        Ok(())
    }

    fn forced(&mut self, h: Handle<'_>) -> Result<BcValue, ExecutionError> {
        self.machine.alloc_poll()?;
        let value = self.peek(h).raw();
        Ok(self.machine.force(value)?.expect_byte())
    }

    /// Evaluate field `i` of the data value in a slot, write the result back
    /// to the field, as ordinary evaluation does, and root it. `None` if there
    /// is no such field.
    ///
    /// A field that is only evaluated, and not written back, is evaluated
    /// again by its next reader. That is wasted work for most values and wrong
    /// for a stream, which can be read once (eu-14ya9).
    pub fn force_field(
        &mut self,
        h: Handle<'_>,
        i: usize,
    ) -> Result<Option<Handle<'f>>, ExecutionError> {
        Ok(self.forced_field(h, i)?.map(|value| self.push(value)))
    }

    /// [`Cx::force_field`], with the result put in a slot already held. Says
    /// whether there is such a field.
    pub fn force_field_into(
        &mut self,
        slot: Handle<'f>,
        h: Handle<'_>,
        i: usize,
    ) -> Result<bool, ExecutionError> {
        let Some(value) = self.forced_field(h, i)? else {
            return Ok(false);
        };
        self.set(slot, value);
        Ok(true)
    }

    fn forced_field(&mut self, h: Handle<'_>, i: usize) -> Result<Option<BcValue>, ExecutionError> {
        self.machine.alloc_poll()?;
        let value = self.peek(h).raw();
        Ok(self
            .machine
            .force_field(self.view, &value, i)?
            .map(AbiClosure::expect_byte))
    }

    /// Evaluate argument `i` to weak head normal form, write the result back,
    /// and root it. An IO action is a value like any other
    /// ([`IntrinsicMachine::force_any`]).
    pub fn force_arg_any(&mut self, i: usize) -> Result<Handle<'f>, ExecutionError> {
        self.machine.alloc_poll()?;
        match self.forced_any(Place::Arg(i))? {
            Some(value) => Ok(self.push(value)),
            None => self.arg(i),
        }
    }

    /// [`Cx::force_field_into`], for a field that may be an IO action.
    pub fn force_field_any_into(
        &mut self,
        slot: Handle<'f>,
        h: Handle<'_>,
        i: usize,
    ) -> Result<bool, ExecutionError> {
        self.machine.alloc_poll()?;
        let whole = self.peek(h).raw();
        let Some(value) = self.forced_any(Place::Field(&whole, i))? else {
            return Ok(false);
        };
        self.set(slot, value);
        Ok(true)
    }

    /// Evaluate what is in a slot already held, leaving the result there. It
    /// may be an IO action.
    pub fn force_any_into(&mut self, slot: Handle<'f>) -> Result<(), ExecutionError> {
        self.machine.alloc_poll()?;
        let value = self.peek(slot).raw();
        if let Some(value) = self.forced_any(Place::Value(value))? {
            self.set(slot, value);
        }
        Ok(())
    }

    /// Its caller polls the collector first, before it reads what `place` holds.
    fn forced_any(&mut self, place: Place<'_>) -> Result<Option<BcValue>, ExecutionError> {
        Ok(self
            .machine
            .force_any(self.view, place)?
            .map(AbiClosure::expect_byte))
    }

    /// The metadata the last evaluation took off its result, if any
    /// ([`IntrinsicMachine::take_stripped_meta`]).
    pub fn take_stripped_meta(&mut self) -> Option<Handle<'f>> {
        let meta = self.machine.take_stripped_meta()?.expect_byte();
        Some(self.push(meta))
    }

    // ── Going along a list ──────────────────────────────────────────
    //
    // Each of these takes an evaluated list, evaluates the rest of it one cell
    // at a time, and writes each cell back (`force_field`). It leaves the
    // elements alone.

    /// Call `body` with each element in turn, as it is, in a frame of its own.
    /// The rest of the list is not evaluated until `body` has returned.
    ///
    /// If `body` evaluates the element, the result is not written back. To
    /// evaluate the elements of a list that something else may read, use
    /// [`Cx::each_cell`].
    ///
    /// `list` is moved along as the walk goes, so that the walk does not hold
    /// on to what it has passed. To use the list again, walk a
    /// [`Cx::copy`] of it.
    pub fn each(
        &mut self,
        list: Handle<'f>,
        mut body: impl for<'i> FnMut(&mut Cx<'i, '_>, Handle<'i>) -> Result<(), ExecutionError>,
    ) -> Result<Walked, ExecutionError> {
        self.each_cell(list, |cx, cell| match cx.field(cell, 0) {
            Some(element) => body(cx, element),
            None => Err(cx.not_a_list(cell)),
        })
    }

    /// [`Cx::each`], with `body` given the cell that holds the element, so that
    /// it can evaluate the element with [`Cx::force_field`]: it is field 0.
    pub fn each_cell(
        &mut self,
        list: Handle<'f>,
        mut body: impl for<'i> FnMut(&mut Cx<'i, '_>, Handle<'i>) -> Result<(), ExecutionError>,
    ) -> Result<Walked, ExecutionError> {
        loop {
            match self.constructor(list) {
                Some(DataConstructor::ListNil) => return Ok(Walked::ToEnd),
                Some(DataConstructor::ListCons) => {
                    self.frame(|cx| {
                        let cell = cx.copy(list);
                        body(cx, cell)
                    })?;
                    if !self.force_field_into(list, list, 1)? {
                        return Ok(Walked::ToNonList);
                    }
                }
                _ => return Ok(Walked::ToNonList),
            }
        }
    }

    /// The elements of a list, each rooted in this frame.
    pub fn elements(&mut self, list: Handle<'_>) -> Result<Vec<Handle<'f>>, ExecutionError> {
        let rest = self.copy(list);
        let mut elements = Vec::new();
        loop {
            match self.constructor(rest) {
                Some(DataConstructor::ListNil) => return Ok(elements),
                Some(DataConstructor::ListCons) => {
                    let Some(element) = self.field(rest, 0) else {
                        return Err(self.not_a_list(rest));
                    };
                    elements.push(element);
                    if !self.force_field_into(rest, rest, 1)? {
                        return Err(self.not_a_list(rest));
                    }
                }
                _ => return Err(self.not_a_list(rest)),
            }
        }
    }

    /// Element `n` of a list, counting from 0, or `None` if the list is
    /// shorter. The list is evaluated no further than that element.
    pub fn nth(
        &mut self,
        list: Handle<'_>,
        n: usize,
    ) -> Result<Option<Handle<'f>>, ExecutionError> {
        let element = self.copy(list);
        for _ in 0..n {
            match self.constructor(element) {
                Some(DataConstructor::ListNil) => return Ok(None),
                Some(DataConstructor::ListCons)
                    if self.force_field_into(element, element, 1)? => {}
                _ => return Err(self.not_a_list(element)),
            }
        }
        match self.constructor(element) {
            Some(DataConstructor::ListNil) => Ok(None),
            Some(DataConstructor::ListCons) => match self.field(element, 0) {
                Some(found) => Ok(Some(found)),
                None => Err(self.not_a_list(element)),
            },
            _ => Err(self.not_a_list(element)),
        }
    }

    fn not_a_list(&self, h: Handle<'_>) -> ExecutionError {
        crate::eval::stg::support::wrong_type(
            &*self.machine,
            self.view,
            &self.peek(h).raw(),
            list_of_any(),
        )
    }

    // ── Frames ──────────────────────────────────────────────────────

    /// Run `body` in a nested frame, keeping only its result, which moves to
    /// this one. Everything else it rooted is let go, on an error too. Loops
    /// and recursion use this to keep the root set small.
    pub fn scope(
        &mut self,
        body: impl for<'i> FnOnce(&mut Cx<'i, '_>) -> Result<Handle<'i>, ExecutionError>,
    ) -> Result<Handle<'f>, ExecutionError> {
        let value = self.frame(|cx| {
            let result = body(cx)?;
            Ok(cx.peek(result).0.clone())
        })?;
        Ok(self.push(value))
    }

    /// Run `body` in a nested frame, for a result that is not a handle.
    pub fn frame<T>(
        &mut self,
        body: impl for<'i> FnOnce(&mut Cx<'i, '_>) -> Result<T, ExecutionError>,
    ) -> Result<T, ExecutionError> {
        let base = self.machine.root_len();
        let result = body(&mut Cx {
            machine: &mut *self.machine,
            view: self.view,
            _frame: PhantomData,
        });
        self.machine.root_truncate(base);
        result
    }

    // ── Arguments and result ────────────────────────────────────────

    /// Argument `i`, as it is.
    pub fn arg(&mut self, i: usize) -> Result<Handle<'f>, ExecutionError> {
        let arg = self.machine.arg(i)?;
        let value = self.machine.resolve_closure(self.view, &arg)?;
        Ok(self.push(value.expect_byte()))
    }

    /// Argument `i`, which must be something that can be called.
    pub fn callable(&mut self, i: usize) -> Result<Handle<'f>, ExecutionError> {
        let arg = self.machine.arg(i)?;
        let value = self.machine.resolve_callable_closure(self.view, &arg)?;
        Ok(self.push(value.expect_byte()))
    }

    /// Argument `i`, which must be a number.
    pub fn num(&self, i: usize) -> Result<Number, ExecutionError> {
        num_arg(&*self.machine, self.view, &self.machine.arg(i)?)
    }

    /// Argument `i`, which must be a string.
    pub fn str(&self, i: usize) -> Result<&str, ExecutionError> {
        let ptr = str_ptr_arg(&*self.machine, self.view, &self.machine.arg(i)?)?;
        Ok(self.reader().view.scoped(ptr).into_ref().as_str())
    }

    /// Argument `i`, which must be a symbol.
    pub fn sym(&self, i: usize) -> Result<SymbolId, ExecutionError> {
        sym_id_arg(&*self.machine, self.view, &self.machine.arg(i)?)
    }

    /// Argument `i`, which must be a dict.
    pub fn dict(&mut self, i: usize) -> Result<Handle<'f>, ExecutionError> {
        let root = dict_arg(&*self.machine, self.view, &self.machine.arg(i)?)?;
        Ok(self.push(BcValue::Native(Native::Dict(root))))
    }

    /// Make the value in a slot the result of the built-in.
    pub fn give(&mut self, h: Handle<'_>) -> Result<(), ExecutionError> {
        let value = self.peek(h).raw();
        self.machine.set_result(value)
    }
}
