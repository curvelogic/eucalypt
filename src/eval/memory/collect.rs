//! Collector support
//!
//! In contrast to the mutator, a collector needs facilities for
//! tracing, marking and potentially, in future, moving.
//!

use std::{collections::VecDeque, mem::size_of, ptr::NonNull};

use crate::eval::machine::{
    crash,
    metrics::{Clock, ThreadOccupation},
};

use super::{
    array::HeapBacked,
    header::AllocHeader,
    heap::{BlockBaseSet, Heap},
};

pub struct ScanPtr<'scope> {
    value: &'scope dyn GcScannable,
    /// True if this points to an independently heap-allocated object
    /// (with its own AllocHeader prefix), as opposed to an embedded
    /// reference within another allocation (e.g. array element).
    heap_object: bool,
}

impl<'scope> ScanPtr<'scope> {
    /// Create a ScanPtr for an embedded reference (e.g. array element).
    /// This object cannot be independently evacuated.
    pub fn new(
        _scope: &'scope dyn CollectorScope,
        value: &'scope dyn GcScannable,
    ) -> ScanPtr<'scope> {
        ScanPtr {
            value,
            heap_object: false,
        }
    }

    /// Create a ScanPtr for an independently heap-allocated object.
    /// This object has its own AllocHeader and can be evacuated.
    pub fn from_non_null<T: GcScannable + 'scope>(
        _guard: &'scope dyn CollectorScope,
        ptr: NonNull<T>,
    ) -> Self {
        // SAFETY: The dereference is valid because:
        // - NonNull<T> guarantees the pointer is non-null
        // - The pointer came from heap allocation during mutation
        // - The 'scope lifetime is tied to the CollectorScope (GC pause)
        // - During collection, the heap is not mutated (stop-the-world)
        ScanPtr {
            value: unsafe { &*ptr.as_ptr() },
            heap_object: true,
        }
    }

    pub fn get(&self) -> &'scope dyn GcScannable {
        self.value
    }

    /// Whether this points to an independently heap-allocated object
    /// that can be evacuated (has its own AllocHeader).
    pub fn is_heap_object(&self) -> bool {
        self.heap_object
    }
}

impl std::fmt::Debug for ScanPtr<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:p}", self.value)
    }
}

/// Anything that represents the collector scope (in contrast to MutatorScope)
pub trait CollectorScope {}

/// A sentinel type used to register raw heap byte allocations (e.g. `Array<T>`
/// backing buffers) as first-class heap objects in the GC scan queue.
///
/// The backing buffer of an `Array<T>` is allocated with an `AllocHeader`
/// prefix but has no vtable and is never queued for scanning on its own.
/// As a result, when the containing object (e.g. `EnvFrame`) is evacuated
/// from a candidate block to a new block, the backing buffer stays in the
/// candidate block.  After the mark state is flipped the backing's mark bit
/// is stale; at the next lazy sweep the backing's lines are recycled while
/// the evacuated copy of the parent still holds the old (now-dead) pointer.
///
/// By pushing the backing pointer as a `ScanPtr::from_non_null::<OpaqueHeapBytes>`
/// during the parent's `scan()` call, the evacuation loop calls `try_evacuate`
/// on the backing.  The parent's `scan_and_update` then calls
/// `forwarded_to(bindings.allocated_data())` and updates the stale pointer.
///
/// `scan` and `scan_and_update` are no-ops: the backing contains raw bytes
/// whose element-level pointer updates are handled by the parent's
/// `scan_and_update`.
pub struct OpaqueHeapBytes;

/// A heap object that scanned for references to other heap objects
pub trait GcScannable {
    /// Scan this object for references to other heap objects.
    /// Pushes newly discovered grey objects to the provided buffer.
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    );

    /// Update any forwarded pointers in this object in place.
    ///
    /// Called during the update phase of an evacuating collection.
    /// Default implementation does nothing (for types with no
    /// rewritable pointers).
    fn scan_and_update(&mut self, _heap: &CollectorHeapView<'_>) {}

    /// Clear any weak reference whose target marking did not reach.
    ///
    /// Called on the roots once, after the mark phase and before any
    /// verification or update phase, in both collectors. A weak reference
    /// is one `scan` deliberately does not mark through; once marking is
    /// complete an unmarked target is garbage, so the reference must be
    /// cleared before the target is swept. The bytecode engine's `Update`
    /// continuation is the one weak reference (eu-x4ygj). Default: none.
    fn process_weak(&mut self, _heap: &CollectorHeapView<'_>) {}
}

impl GcScannable for OpaqueHeapBytes {
    fn scan<'a>(
        &'a self,
        _scope: &'a dyn CollectorScope,
        _marker: &mut CollectorHeapView<'a>,
        _out: &mut Vec<ScanPtr<'a>>,
    ) {
        // No sub-objects: element-level pointer updates are handled by the
        // parent object's scan_and_update.
    }
}

impl<T: GcScannable> GcScannable for Vec<NonNull<T>> {
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        for p in self {
            if marker.mark(*p) {
                out.push(ScanPtr::from_non_null(scope, *p))
            }
        }
    }

    fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
        for p in self.iter_mut() {
            if let Some(new_ptr) = heap.forwarded_to(*p) {
                *p = new_ptr;
            }
        }
    }
}

/// What marking checks about forwarded headers (eu-oaz72.136).
///
/// Every scan site marks a heap object before pushing it, and only pushed
/// heap objects are evacuated, so an object forwarded in this collection
/// is always marked with the current mark state. Any other forwarded
/// header that marking meets is an old copy reached through a pointer an
/// update phase missed. Since eu-oaz72.108 frees an evacuated block's lines
/// in the collection that evacuates it, such a pointer is a use-after-free
/// as soon as the line is reused.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ForwardingCheck {
    /// No check.
    Off,
    /// Mark phase of an evacuating collection: a forwarded header is
    /// legitimate only if this collection marked (and so forwarded) it.
    Unmarked,
    /// Mark-in-place collection, or after the update phase: no live
    /// pointer may reach a forwarded header.
    Any,
}

/// View of the heap available to the collector
pub struct CollectorHeapView<'guard> {
    heap: &'guard mut Heap,
    /// Whether `mark` calls [`Self::debug_mark`] at all: poison or a
    /// forwarding check is on. Computed once per view, so with no
    /// `EU_GC_*` debug variable set `mark` tests this one flag.
    debug_checks: bool,
    /// `EU_GC_POISON` is set.
    poison: bool,
    /// The forwarding check marking applies.
    forwarding: ForwardingCheck,
    /// The GC verification level (`Heap::gc_verify_level`).
    verify: u8,
    /// During the post-update forwarding traversal only: the objects it
    /// has visited. Marking then leaves the heap's marks alone and
    /// reports an object as new on its first visit.
    visited: Option<std::collections::HashSet<usize>>,
}

impl<'guard> CollectorHeapView<'guard> {
    /// A view that marks with no forwarding check.
    pub fn new(heap: &'guard mut Heap) -> Self {
        Self::with_forwarding_check(heap, ForwardingCheck::Off)
    }

    /// A view whose marking applies `check` when the heap's verification
    /// level is 1 or more.
    fn with_forwarding_check(heap: &'guard mut Heap, check: ForwardingCheck) -> Self {
        let verify = heap.gc_verify_level();
        let poison = super::gc_debug::poison_enabled();
        let forwarding = if verify >= 1 {
            check
        } else {
            ForwardingCheck::Off
        };
        CollectorHeapView {
            heap,
            debug_checks: poison || forwarding != ForwardingCheck::Off,
            poison,
            forwarding,
            verify,
            visited: None,
        }
    }

    /// A view for the post-update forwarding traversal: marking checks
    /// that nothing reached is forwarded and records visits in a private
    /// set, leaving mark bits, line maps and live bytes unchanged.
    fn forwarding_traversal(heap: &'guard mut Heap) -> Self {
        let verify = heap.gc_verify_level();
        CollectorHeapView {
            heap,
            debug_checks: true,
            poison: super::gc_debug::poison_enabled(),
            forwarding: ForwardingCheck::Any,
            verify,
            visited: Some(Default::default()),
        }
    }
}

impl<'a> CollectorHeapView<'a> {
    /// Mark a container's backing buffer and, if it was not already
    /// marked, queue it as opaque bytes so the evacuating collector can
    /// move it (the backing has its own header but no tracing of its own).
    ///
    /// Returns whether the backing was newly marked. A caller whose
    /// elements hold heap pointers traces them only then, so a backing
    /// shared by several arrays is traced once, through whichever reaches
    /// it first. That is sound only if every array sharing a backing of
    /// traced elements has the same length. Environment frames share a
    /// backing only at full length (`EnvironmentFrame::shared_bindings_full`
    /// and `cell`); `EnvironmentFrame::shared_bindings(n)` can return a
    /// shorter view and must not be used to share traced bindings. A
    /// reshaped `HeapNdArray` shares a backing of `f64`s, which has nothing
    /// to trace.
    pub fn scan_backing<B: HeapBacked>(
        &mut self,
        backed: &B,
        scope: &'a dyn CollectorScope,
        out: &mut Vec<ScanPtr<'a>>,
    ) -> bool {
        let Some(backing) = backed.allocated_data() else {
            return false;
        };
        let newly = self.mark_backing(backing, B::MARK_KIND);
        if newly {
            out.push(ScanPtr::from_non_null(
                scope,
                backing.cast::<OpaqueHeapBytes>(),
            ));
        }
        newly
    }

    /// Rewrite a container's backing pointer if the collector evacuated
    /// its buffer: the update-phase half of [`Self::scan_backing`].
    ///
    /// Callers that hold traced elements update them after this, so they
    /// read the elements at the new location.
    pub fn update_backing<B: HeapBacked>(&self, backed: &mut B) {
        if let Some(old_ptr) = backed.allocated_data() {
            if let Some(new_ptr) = self.forwarded_to(old_ptr) {
                // SAFETY: `new_ptr` is the evacuated copy of the same backing
                // allocation, with the same capacity and element layout.
                unsafe { backed.set_backing_bytes(new_ptr) };
            }
        }
    }
}

impl CollectorHeapView<'_> {
    pub fn reset(&mut self) {
        self.heap.reset_region_marks();
    }

    /// The debug checks marking makes before it marks (`EU_GC_POISON`,
    /// `EU_GC_VERIFY`). Panics on a violation. Returns `Some(newly)` when
    /// this is the post-update traversal, which must not mark: whether
    /// `ptr` is new to it. Returns `None` when marking should proceed.
    #[cold]
    #[inline(never)]
    fn debug_mark(&mut self, ptr: NonNull<u8>, type_name: &str, poison: bool) -> Option<bool> {
        // Poison check: verify the object doesn't sit in swept (poisoned)
        // memory.  This catches use-after-free where a live pointer
        // references memory that was already reclaimed.
        if poison && self.poison {
            unsafe {
                if super::gc_debug::looks_poisoned(ptr) {
                    panic!(
                        "GC POISON: use-after-free detected!\n\
                         Object at {:p} (type {type_name}) sits in poisoned (swept) memory.\n\
                         A live GC root references memory that was reclaimed by lazy sweep.",
                        ptr.as_ptr(),
                    );
                }
            }
        }

        if self.forwarding != ForwardingCheck::Off {
            self.check_not_forwarded(ptr, type_name);
        }

        self.visited
            .as_mut()
            .map(|visited| visited.insert(ptr.as_ptr() as usize))
    }

    /// Panic if marking `ptr` meets a forwarded header it may not
    /// (see [`ForwardingCheck`]).
    fn check_not_forwarded(&self, ptr: NonNull<u8>, type_name: &str) {
        // SAFETY: every pointer marking is given has an AllocHeader prefix;
        // read-only access during stop-the-world collection.
        let header = unsafe { &*self.heap.header_ptr_mut(ptr) };
        if !header.is_forwarded() {
            return;
        }
        // Only an object in one of this collection's candidate blocks can
        // have been forwarded by it. The mark test alone admits an old copy
        // forwarded two collections earlier (the mark state alternates), so
        // the candidate test closes that gap unless its block is a
        // candidate again.
        let legitimate = self.forwarding == ForwardingCheck::Unmarked
            && header.is_marked_with_state(self.heap.mark_state())
            && self.heap.is_in_evacuation_candidate(ptr);
        if !legitimate {
            let phase = match (self.forwarding, self.visited.is_some()) {
                (_, true) => "after the update phase",
                (ForwardingCheck::Unmarked, _) => {
                    "while marking an evacuating collection, unmarked or outside its candidate blocks (forwarded by an earlier collection)"
                }
                _ => "while marking a non-evacuating collection",
            };
            panic!(
                "GC VERIFY: marking met a forwarded header {phase}.\n\
                 Object at {:p} (type {type_name}) was evacuated to {:?}, but a live \
                 pointer still refers to the old copy: an update phase (scan_and_update) \
                 missed it. The old copy's lines are freed in the collection that \
                 evacuates it, so this pointer is a use-after-free.",
                ptr.as_ptr(),
                header.forwarded_to(),
            );
        }
    }

    /// Panic if the backing at `ptr` sits in swept memory (`EU_GC_POISON`).
    ///
    /// Tests the backing's header, not its payload: sweeping poisons the
    /// header with the rest of the allocation, while element data may hold
    /// poison bytes legitimately. Only the header's length and forwarding
    /// fields are read (never its padding). A live header never has both
    /// all poison: its forwarding field is empty or a real address.
    fn check_backing_not_poisoned(&self, ptr: NonNull<u8>, kind: &'static str) {
        // SAFETY: every backing marking is given has an AllocHeader prefix.
        // Every bit pattern is a valid value of each of its fields, so a
        // poisoned header is still readable through a reference; read-only
        // access during stop-the-world collection.
        let header = unsafe { &*self.heap.header_ptr_mut(ptr) };
        let poison32 = u32::from_ne_bytes([super::gc_debug::POISON_BYTE; 4]);
        let poison_addr = usize::from_ne_bytes([super::gc_debug::POISON_BYTE; size_of::<usize>()]);
        let forwarding = header.forwarded_to().map_or(0, |p| p.as_ptr() as usize);
        if header.length() == poison32 && forwarding == poison_addr {
            panic!(
                "GC POISON: use-after-free detected!\n\
                 Backing at {:p} (type {kind}) sits in poisoned (swept) memory.\n\
                 A live GC root references memory that was reclaimed by lazy sweep.",
                ptr.as_ptr(),
            );
        }
    }

    /// Turn the `EU_GC_POISON` checks on for this view (test-only: the
    /// variable is read once per process).
    #[cfg(test)]
    fn force_poison_check(&mut self) {
        self.poison = true;
        self.debug_checks = true;
    }

    /// Mark object if not already marked and return whether marked
    pub fn mark<T>(&mut self, obj: NonNull<T>) -> bool {
        debug_assert!(obj != NonNull::dangling());
        debug_assert!(obj.as_ptr() as usize != usize::MAX);

        if self.debug_checks && obj != NonNull::dangling() {
            if let Some(newly) = self.debug_mark(obj.cast(), std::any::type_name::<T>(), true) {
                return newly;
            }
        }

        if obj != NonNull::dangling() && !self.heap.is_marked(obj) {
            self.heap.mark_object(obj);
            self.heap.mark_line(obj);
            self.heap.note_live_bytes(self.heap.allocation_bytes(obj));

            let verify = self.verify;
            if verify >= 2 {
                // Level 2: full header + line consistency check
                super::gc_verify::verify_marked_object(self.heap, obj);
            } else if verify >= 1 {
                // Level 1: just verify mark persisted
                debug_assert!(
                    self.heap.is_marked(obj),
                    "GC BUG: mark_object({:p}) did not persist! mark_state={}",
                    obj.as_ptr(),
                    self.heap.mark_state(),
                );
            }

            true
        } else {
            false
        }
    }

    /// Mark a raw byte allocation (e.g. a `RawArray<u8>` backing buffer)
    /// if not already marked, covering all lines spanned by the bytes.
    ///
    /// Returns `true` if the object was newly marked (i.e. it should be
    /// pushed onto the scan queue as an `OpaqueHeapBytes` object).
    pub fn mark_raw_bytes(&mut self, ptr: NonNull<u8>) -> bool {
        self.mark_backing(ptr, "raw bytes")
    }

    /// Mark a separately allocated backing buffer, covering every line its
    /// bytes span; `kind` names it in forwarding-check panics.
    fn mark_backing(&mut self, ptr: NonNull<u8>, kind: &'static str) -> bool {
        debug_assert!(ptr != NonNull::dangling());
        debug_assert!(ptr.as_ptr() as usize != usize::MAX);
        if self.debug_checks {
            if self.poison {
                self.check_backing_not_poisoned(ptr, kind);
            }
            // `mark`'s poison test reads the payload, which for a backing
            // is element data that may legitimately be poison bytes, so
            // `debug_mark` skips it here.
            if let Some(newly) = self.debug_mark(ptr, kind, false) {
                return newly;
            }
        }
        if !self.heap.is_marked(ptr) {
            self.heap.mark_object(ptr);
            self.heap.mark_lines_for_bytes(ptr);
            self.heap.note_live_bytes(self.heap.allocation_bytes(ptr));
            true
        } else {
            false
        }
    }

    pub fn is_marked<T>(&self, obj: NonNull<T>) -> bool {
        self.heap.is_marked(obj)
    }

    pub fn defer_sweep(&mut self) {
        self.heap.defer_sweep();
    }

    /// Allocate space in the evacuation target block during collection.
    ///
    /// Returns None if no space is available (target block full and no
    /// replacement can be acquired).
    pub fn evacuate_alloc(&mut self, size: usize) -> Option<NonNull<u8>> {
        self.heap.bump_allocate_in_target(size)
    }

    /// If the object at `ptr` has been forwarded, return the new location.
    /// Otherwise return None.
    pub fn forwarded_to<T>(&self, ptr: NonNull<T>) -> Option<NonNull<T>> {
        let header_ptr = self.heap.header_ptr_mut(ptr);
        // SAFETY: header_ptr is valid (from heap allocation with AllocHeader
        // prefix). Read-only access during stop-the-world collection.
        let header = unsafe { &*header_ptr };
        if header.is_forwarded() {
            // SAFETY: The forwarded_to pointer was set by evacuate() and
            // points to a valid copy of the same type T in an evacuation
            // target block.
            Some(unsafe {
                NonNull::new_unchecked(
                    header
                        .forwarded_to()
                        .expect("forwarded bit set implies pointer present")
                        .as_ptr() as *mut T,
                )
            })
        } else {
            None
        }
    }

    /// Check whether the block containing `ptr` is currently pinned.
    pub fn is_pinned<T>(&self, ptr: NonNull<T>) -> bool {
        self.heap.is_ptr_in_pinned_block(ptr)
    }

    /// Check whether an object resides in a candidate block.
    pub fn is_in_candidate_block<T>(
        &self,
        ptr: NonNull<T>,
        candidate_bases: &BlockBaseSet,
    ) -> bool {
        self.heap.is_in_candidate_block(ptr, candidate_bases)
    }

    /// Evacuate an object from a candidate block to the evacuation target.
    ///
    /// Copies the object (header + payload) to a fresh allocation in the
    /// evacuation target block, sets the forwarding pointer in the old
    /// header, and marks the new copy.
    ///
    /// Returns the new location, or None if evacuation failed (e.g.
    /// target block full and no replacement available).
    pub fn evacuate<T>(&mut self, obj: NonNull<T>) -> Option<NonNull<T>> {
        let header_ptr = self.heap.header_ptr_mut(obj);
        // SAFETY: header_ptr is valid (from heap allocation). Mutable
        // access is safe during stop-the-world collection — no concurrent
        // readers or writers.
        let header = unsafe { &mut *header_ptr };

        // The forwarding check relies on this: an object is evacuated only
        // after this collection has marked it (eu-oaz72.136). Checked in
        // release builds too when verification is on, so the GC-verified
        // harness enforces it.
        if self.verify >= 1 {
            assert!(
                header.is_marked_with_state(self.heap.mark_state()),
                "GC VERIFY: evacuating an object this collection has not marked ({:p})",
                obj.as_ptr(),
            );
        } else {
            debug_assert!(
                header.is_marked_with_state(self.heap.mark_state()),
                "evacuating an object this collection has not marked"
            );
        }

        // Already forwarded — return existing new location
        if header.is_forwarded() {
            // SAFETY: forwarded_to was set by a previous evacuate() call
            // and points to a valid T in an evacuation target block.
            return Some(unsafe {
                NonNull::new_unchecked(
                    header
                        .forwarded_to()
                        .expect("forwarded bit set implies pointer present")
                        .as_ptr() as *mut T,
                )
            });
        }

        let payload_size = header.length() as usize;
        // Round up to 16-byte alignment to match the normal allocation path
        // (Heap::alloc_size_of). The bump block must receive aligned sizes so
        // that consecutive evacuated objects remain 16-byte aligned.
        const ALIGN: usize = 16;
        let alloc_size = (size_of::<AllocHeader>() + payload_size + ALIGN - 1) & !(ALIGN - 1);

        // Allocate space in evacuation target
        let new_raw = self.heap.bump_allocate_in_target(alloc_size)?;

        // SAFETY: Byte-level copy of the header + payload (excluding alignment
        // padding, which need not be copied).
        //
        // Invariants:
        // 1. Source (`src`) is the start of the AllocHeader, which is
        //    `obj - size_of::<AllocHeader>()`. Valid because all heap objects
        //    are allocated with an AllocHeader prefix by `Heap::alloc()`.
        // 2. Destination (`new_raw`) is freshly bump-allocated in the
        //    evacuation target block, guaranteed non-overlapping with the
        //    source (different block). `alloc_size` is >= `copy_size`.
        // 3. `copy_size = size_of::<AllocHeader>() + header.length()` covers
        //    the header and all payload bytes. `header.length()` stores the
        //    object's payload size, set by `alloc<T>()` to `size_of::<T>()`.
        //    The remaining `alloc_size - copy_size` bytes are alignment padding
        //    and need not be initialised.
        //
        // If violated: partial copy would leave the evacuated object with
        // uninitialised fields, causing segfaults when `scan_and_update`
        // reads internal pointers.
        unsafe {
            let src = (obj.as_ptr() as *const u8).sub(size_of::<AllocHeader>());
            // Copy only header + payload, not the alignment padding
            let copy_size = size_of::<AllocHeader>() + payload_size;
            std::ptr::copy_nonoverlapping(src, new_raw.as_ptr(), copy_size);
        }

        // Compute new object pointer (after the copied header)
        // SAFETY: new_raw points to the start of the copied header.
        // Adding size_of::<AllocHeader>() yields the object pointer,
        // which is valid and non-null (bump allocation succeeded).
        let new_obj = unsafe {
            NonNull::new_unchecked(new_raw.as_ptr().add(size_of::<AllocHeader>()) as *mut T)
        };

        // Set forwarding pointer in the OLD header
        // SAFETY: header_ptr is the same valid header we read above.
        // Mutable access is safe during stop-the-world collection.
        let old_header = unsafe { &mut *self.heap.header_ptr_mut(obj) };
        old_header.set_forwarded(new_obj.cast());

        // Mark the new copy as live.
        //
        // Use `mark_lines_for_bytes` rather than `mark_line<T>` so that the
        // actual payload length (stored in the AllocHeader) is used to mark all
        // lines spanned by the evacuation copy.  `mark_line<T>` uses
        // `size_of::<T>()` which is 0 for ZST types like `OpaqueHeapBytes`:
        // that would leave lines 1..N of a large backing store unmarked, making
        // them visible to `lazy_sweep_next()` as reclaimable holes — corrupting
        // live data on the next allocation.
        self.heap.mark_object(new_obj);
        self.heap.mark_lines_for_bytes(new_obj.cast::<u8>());

        Some(new_obj)
    }
}

pub struct Scope();
impl CollectorScope for Scope {}

pub fn collect(roots: &mut dyn GcScannable, heap: &mut Heap, clock: &mut Clock, dump_heap: bool) {
    // Decide collection strategy based on fragmentation analysis
    let strategy = heap.analyze_collection_strategy();
    let candidates = strategy.candidates();

    if !candidates.is_empty() {
        return collect_with_evacuation(roots, heap, clock, &candidates, dump_heap);
    }

    collect_mark_in_place(roots, heap, clock, dump_heap);
}

/// The mark queue, seeded with the roots `scan_buffer` holds. The queue
/// takes over the buffer's allocation rather than copying it, so the buffer
/// does not keep room for every root through the whole mark phase
/// (eu-rskpd).
fn roots_queue<'a>(scan_buffer: &mut Vec<ScanPtr<'a>>) -> VecDeque<ScanPtr<'a>> {
    VecDeque::from(std::mem::take(scan_buffer))
}

/// Bytes a mark phase's queue and scan buffer (of `buffer_capacity`
/// entries) hold. Neither shrinks during the phase, so at its end this is
/// its peak (eu-rskpd).
fn mark_working_bytes(queue: &VecDeque<ScanPtr>, buffer_capacity: usize) -> usize {
    (queue.capacity() + buffer_capacity) * size_of::<ScanPtr>()
}

// The heap budgets an evacuating collection's live-object record at
// `LIVE_RECORD_BYTES` an object (eu-rskpd).
const _: () = assert!(size_of::<(*const u8, *const ())>() == super::heap::LIVE_RECORD_BYTES);

/// The non-evacuating mark-and-sweep half of [`collect`]: mark reachable
/// objects, then defer sweep to allocation time.
///
/// Factored out so [`collect`] (which first consults
/// `analyze_collection_strategy` — including its `EU_GC_STRESS` override,
/// see that method's doc comment) and the `#[cfg(test)]`-only
/// `collect_mark_in_place_for_test` (which deliberately bypasses strategy
/// analysis, so test scaffolding that needs a deterministic non-evacuating
/// pass isn't subject to the ambient stress flag — eu-swbz) share one
/// implementation rather than drifting apart.
fn collect_mark_in_place(
    roots: &mut dyn GcScannable,
    heap: &mut Heap,
    clock: &mut Clock,
    dump_heap: bool,
) {
    if dump_heap {
        eprintln!("GC!");
    }

    crash::record_gc_start(0);
    clock.switch(ThreadOccupation::CollectorMark);

    {
        // Nothing is evacuated: no live pointer may reach a forwarded header.
        let mut heap_view =
            CollectorHeapView::with_forwarding_check(&mut *heap, ForwardingCheck::Any);

        // clear line maps
        heap_view.reset();

        let mut scan_buffer = Vec::new();

        let scope = Scope();

        // find and queue the roots
        roots.scan(&scope, &mut heap_view, &mut scan_buffer);
        let mut queue = roots_queue(&mut scan_buffer);

        while let Some(scanptr) = queue.pop_front() {
            scanptr.get().scan(&scope, &mut heap_view, &mut scan_buffer);
            queue.extend(scan_buffer.drain(..));
        }
        heap_view
            .heap
            .note_collector_bytes(mark_working_bytes(&queue, scan_buffer.capacity()));
        crash::record_gc_marked(heap_view.heap.live_objects());
    }

    // Marking is complete: clear weak references to unmarked objects.
    let mut heap_view = CollectorHeapView::with_forwarding_check(heap, ForwardingCheck::Any);
    roots.process_weak(&heap_view);

    if dump_heap {
        eprintln!("Heap after mark:\n\n{:?}", heap_view.heap)
    }

    // Post-mark verification (level 2 already verified inline during mark)
    let verify = heap_view.heap.gc_verify_level();
    if verify >= 1 {
        verify_mark_integrity(roots, heap_view.heap, ForwardingCheck::Any);
    }

    clock.switch(ThreadOccupation::CollectorSweep);

    // Defer sweep to allocation time (lazy sweeping)
    heap_view.defer_sweep();
    // Large objects are freed eagerly: they have no line map to sweep
    heap_view.heap.sweep_large_objects();

    // Post-sweep verification (level 2)
    if verify >= 2 {
        super::gc_verify::verify_post_sweep(heap_view.heap);
    }

    if dump_heap {
        eprintln!("Heap after defer_sweep:\n\n{:?}", heap_view.heap)
    }

    // Record collection count and update peak blocks
    heap_view.heap.record_collection();
    crash::record_gc_end(&heap_view.heap.stats());

    // After collection, flip mark state ready for next collection
    heap_view.heap.flip_mark_state();
}

/// Test-only entry point for a deterministic, non-evacuating mark-and-sweep
/// pass that never consults `analyze_collection_strategy` (and so is never
/// subject to `EU_GC_STRESS`'s force-evacuate-everything override).
///
/// Some tests use a "settling" collection purely as scaffolding — to pack
/// live objects into `rest` blocks before the test's *own* deliberate,
/// explicitly-candidated evacuation begins — and are not testing the
/// strategy heuristic itself (that's what
/// `heap::tests::test_collection_strategy_*` and
/// `collect::tests::test_no_evacuation_when_not_fragmented` are for). Routing
/// that scaffolding through plain `collect()` made such a test's setup
/// non-deterministic under `EU_GC_STRESS=1` (eu-swbz,
/// `test_evacuation_target_block_has_marked_lines_after_collection`): the
/// settling pass would itself force-evacuate, changing how many pre-existing
/// `rest` blocks the test's own explicit evacuation then had to distinguish
/// from genuine targets — including, in the presence of the exact
/// evacuation-target-recycling bug this test exists to catch, corrupting the
/// test's own setup before its assertion ever ran (silently passing instead
/// of failing). Use this whenever a test needs "pack objects into `rest`,
/// deterministically, regardless of the ambient stress flag" rather than
/// "collect with whatever strategy is currently in effect".
#[cfg(test)]
pub fn collect_mark_in_place_for_test(
    roots: &mut dyn GcScannable,
    heap: &mut Heap,
    clock: &mut Clock,
) {
    collect_mark_in_place(roots, heap, clock, false)
}

/// Perform a collecting GC cycle with selective evacuation of fragmented blocks.
///
/// This extends the basic mark-sweep with Immix-style opportunistic evacuation:
/// 1. Mark phase: trace live objects as normal
/// 2. Evacuate phase: copy marked objects from candidate blocks to target blocks
/// 3. Update phase: rewrite all pointers to forwarded objects
/// 4. Release: redraw each candidate block's line map without the old
///    copies' lines (eu-oaz72.108), so evacuated space is reclaimed in this
///    collection, not the next
/// 5. Sweep phase: defer sweep
///
/// Objects are evacuated via `CollectorHeapView::evacuate()` which does a
/// byte-level copy (header + payload) and sets a forwarding pointer in the
/// old header. The update phase calls `scan_and_update()` on all live objects
/// to rewrite any pointers that now point to forwarded locations.
pub fn collect_with_evacuation(
    roots: &mut dyn GcScannable,
    heap: &mut Heap,
    clock: &mut Clock,
    candidates: &[usize],
    dump_heap: bool,
) {
    if dump_heap {
        eprintln!("GC (evacuating)!");
    }

    crash::record_gc_start(candidates.len());
    clock.switch(ThreadOccupation::CollectorMark);

    // --- Mark phase ---
    // Record all visited heap objects as raw pointers for the update phase.
    // Only heap objects (with AllocHeader prefix) are recorded — embedded
    // references (e.g. array elements) are updated via their parent object's
    // scan_and_update implementation.
    let mut live_heap_objects: Vec<(*const u8, *const ())> = Vec::new();

    // Candidate indices resolved to block base addresses once, before the
    // mark phase moves anything (eu-oaz72.4).
    let candidate_bases = heap.candidate_block_bases(candidates);
    // Record the line marks made in candidate blocks so the old copies'
    // lines can be freed once pointers are updated (eu-oaz72.108).
    heap.begin_evacuation_record(candidate_bases.clone());

    {
        // Objects this collection forwards are marked first, so only an
        // unmarked forwarded header is a stale pointer here.
        let mut heap_view =
            CollectorHeapView::with_forwarding_check(&mut *heap, ForwardingCheck::Unmarked);
        heap_view.reset();

        let mut scan_buffer = Vec::new();
        let scope = Scope();

        roots.scan(&scope, &mut heap_view, &mut scan_buffer);
        let mut queue = roots_queue(&mut scan_buffer);

        while let Some(scanptr) = queue.pop_front() {
            let obj = scanptr.get();

            if scanptr.is_heap_object() {
                // Record data pointer and vtable for the update phase
                let (data_ptr, vtable_ptr) = raw_parts_of(obj);
                live_heap_objects.push((data_ptr, vtable_ptr));

                // Evacuate if in a candidate block. The old copy is still
                // scanned normally — its data is intact.
                try_evacuate(&mut heap_view, data_ptr, &candidate_bases);
            }

            obj.scan(&scope, &mut heap_view, &mut scan_buffer);
            queue.extend(scan_buffer.drain(..));
        }
        heap_view
            .heap
            .note_collector_bytes(mark_working_bytes(&queue, scan_buffer.capacity()));
        crash::record_gc_marked(heap_view.heap.live_objects());

        if dump_heap {
            eprintln!("Heap after mark:\n\n{:?}", heap_view.heap)
        }
    }

    // Marking is complete: clear weak references to unmarked objects
    // before verification and the update phase rewrites the live ones.
    roots.process_weak(&CollectorHeapView::new(&mut *heap));

    let verify = heap.gc_verify_level();

    // Checkpoint 1 — Post-mark (level 2 already verified inline during mark)
    if verify >= 1 {
        verify_mark_integrity(roots, heap, ForwardingCheck::Unmarked);
    }

    // Checkpoint 2 — Post-evacuate
    if verify >= 2 {
        super::gc_verify::verify_post_evacuate(heap);
    }

    // --- Update phase ---
    // Rewrite forwarded pointers in roots and all live heap objects.
    {
        let heap_view = CollectorHeapView::new(&mut *heap);

        // Update root pointers (MachineState: globals, closure, stack)
        roots.scan_and_update(&heap_view);

        // Update all live heap objects via reconstructed fat pointers.
        // The fat pointer is reconstructed from the data pointer (possibly
        // resolved to the forwarded copy) and the original vtable pointer.
        for &(data_ptr, vtable_ptr) in &live_heap_objects {
            let Some(ptr) = NonNull::new(data_ptr as *mut u8) else {
                continue;
            };

            // Determine the target: if evacuated, update the NEW copy
            let target = if let Some(new_ptr) = heap_view.forwarded_to(ptr) {
                new_ptr.as_ptr()
            } else {
                data_ptr as *mut u8
            };

            // SAFETY: Reconstruct a `&mut dyn GcScannable` fat pointer from
            // its raw components (data pointer + vtable pointer).
            //
            // Invariants:
            // 1. `target` is a valid data pointer: either the original heap
            //    object (if not evacuated) or a byte-for-byte copy in the
            //    evacuation target block (if evacuated). In both cases the
            //    memory is live and correctly laid out for the concrete type.
            // 2. `vtable_ptr` was extracted by `raw_parts_of()` from a real
            //    `&dyn GcScannable` trait object during the mark phase. It
            //    points to the correct vtable in static/code memory, which
            //    is unaffected by heap evacuation.
            // 3. The concrete type's layout matches between old and new
            //    locations because `evacuate()` does a byte-level copy of
            //    header + payload (via `copy_nonoverlapping`).
            // 4. Mutable access is safe: during stop-the-world collection
            //    no concurrent readers or writers exist.
            //
            // If violated: calling through a mismatched vtable would
            // invoke the wrong `scan_and_update`, likely corrupting heap
            // pointers or segfaulting.
            unsafe {
                let obj_ref: &mut dyn GcScannable =
                    std::mem::transmute::<[usize; 2], &mut dyn GcScannable>([
                        target as usize,
                        vtable_ptr as usize,
                    ]);
                obj_ref.scan_and_update(&heap_view);
            }
        }

        // Checkpoint 3a — Post-update, before the old copies are freed:
        // no live pointer may still reach one (eu-oaz72.136).
        if verify >= 2 {
            verify_no_forwarded_references(roots, heap_view.heap);
        }

        // No pointer to an old copy remains: free the evacuated lines of
        // the candidate blocks now rather than at the next collection
        // (eu-oaz72.108), then integrate the target blocks.
        heap_view.heap.release_evacuated_lines();
        heap_view.heap.finalise_evacuation();
    }

    // Checkpoint 3 — Post-update
    if verify >= 2 {
        super::gc_verify::verify_post_update(heap);
    }

    clock.switch(ThreadOccupation::CollectorSweep);

    // Defer sweep to allocation time (lazy sweeping)
    {
        let mut heap_view = CollectorHeapView::new(heap);
        heap_view.defer_sweep();
    }
    // Large objects are freed eagerly: they have no line map to sweep
    heap.sweep_large_objects();

    // Checkpoint 4 — Post-sweep
    if verify >= 2 {
        super::gc_verify::verify_post_sweep(heap);
    }

    heap.record_collection();
    crash::record_gc_end(&heap.stats());
    heap.flip_mark_state();
}

/// Verify mark integrity after the mark phase.
///
/// Re-runs the full mark traversal from roots.  Since all live objects
/// should already be marked, `mark()` should return false (already marked)
/// for every object.  If it returns true (freshly marked), that object was
/// missed by the original mark phase and would have been swept — a bug.
///
/// This works by counting how many new objects `mark()` finds.  The
/// `mark()` function marks-and-returns-true for new objects, false for
/// already-marked ones.  After a correct mark phase, the re-traversal
/// should find zero new objects.
///
/// Enabled by `EU_GC_VERIFY=1`. `forwarding` is the forwarding check of
/// the mark phase it verifies.
fn verify_mark_integrity(roots: &dyn GcScannable, heap: &mut Heap, forwarding: ForwardingCheck) {
    let scope = Scope();
    let mut heap_view = CollectorHeapView::with_forwarding_check(heap, forwarding);
    let mut queue = VecDeque::default();
    let mut scan_buffer = Vec::new();
    let mut total = 0usize;

    // Track how many times mark() returns true (object was newly marked).
    // After a complete mark phase, this should be zero — every reachable
    // object should already be marked.
    let mark_count_before = heap_view.heap.mark_count();

    // Re-scan from roots using the same scan/mark mechanism.
    roots.scan(&scope, &mut heap_view, &mut scan_buffer);
    queue.extend(scan_buffer.drain(..));

    while let Some(scanptr) = queue.pop_front() {
        total += 1;
        scanptr.get().scan(&scope, &mut heap_view, &mut scan_buffer);
        queue.extend(scan_buffer.drain(..));
    }

    let newly_marked = heap_view.heap.mark_count() - mark_count_before;

    if newly_marked > 0 {
        panic!(
            "GC mark integrity violation: {newly_marked} reachable objects were not marked \
             ({total} objects in re-traversal)"
        );
    }
}

/// Verify that no live pointer reaches a forwarded header once the update
/// phase has run (eu-oaz72.136).
///
/// Traverses everything reachable from `roots`, through the same `scan`
/// methods as marking, with a private visited set in place of mark bits
/// (every object is already marked, so marking alone would visit nothing).
/// Every pointer `scan` reports passes through `mark`, `mark_raw_bytes` or
/// `scan_backing`, which panic if it still points at an old copy: one that
/// `scan` reports but `scan_and_update` does not rewrite. Runs before
/// `release_evacuated_lines`, so the old copies are still intact.
///
/// Enabled by `EU_GC_VERIFY=2`.
fn verify_no_forwarded_references(roots: &dyn GcScannable, heap: &mut Heap) {
    let scope = Scope();
    let mut heap_view = CollectorHeapView::forwarding_traversal(heap);
    let mut queue = VecDeque::default();
    let mut scan_buffer = Vec::new();

    roots.scan(&scope, &mut heap_view, &mut scan_buffer);
    queue.extend(scan_buffer.drain(..));

    while let Some(scanptr) = queue.pop_front() {
        scanptr.get().scan(&scope, &mut heap_view, &mut scan_buffer);
        queue.extend(scan_buffer.drain(..));
    }
}

/// Extract data pointer and vtable pointer from a trait object reference.
///
/// Returns `(data_ptr, vtable_ptr)` which can be used to reconstruct the
/// fat pointer later via `transmute::<[usize; 2], &mut dyn GcScannable>`.
///
/// This is used during evacuating collection to record live objects in the
/// mark phase and reconstruct mutable references in the update phase.
fn raw_parts_of(obj: &dyn GcScannable) -> (*const u8, *const ()) {
    // SAFETY: `&dyn Trait` is a fat pointer `(data_ptr, vtable_ptr)` on all
    // Rust targets (guaranteed by the Rust ABI for trait objects).
    // Transmuting to `[usize; 2]` extracts both components.
    //
    // The data pointer (fat[0]) points to the concrete object in heap memory.
    // The vtable pointer (fat[1]) points to the type's vtable in static memory.
    //
    // If violated: the ABI representation of trait objects changes, which would
    // be a fundamental Rust ABI break affecting all dynamic dispatch.
    let fat: [usize; 2] = unsafe { std::mem::transmute(obj) };
    (fat[0] as *const u8, fat[1] as *const ())
}

/// Attempt to evacuate an object at `data_ptr` if it resides in a candidate block.
fn try_evacuate(
    heap_view: &mut CollectorHeapView<'_>,
    data_ptr: *const u8,
    candidate_bases: &BlockBaseSet,
) {
    if candidate_bases.is_empty() {
        return;
    }
    let Some(ptr) = NonNull::new(data_ptr as *mut u8) else {
        return;
    };
    if !heap_view.is_in_candidate_block(ptr, candidate_bases) {
        return;
    }
    // Skip evacuation for pinned blocks
    if heap_view.is_pinned(ptr) {
        return;
    }
    // Evacuate: copy header + payload, set forwarding pointer in old header
    let _ = heap_view.evacuate(ptr);
}

#[cfg(test)]
pub mod tests {
    use std::iter::repeat_with;

    use crate::eval::memory::array::Array;

    use crate::eval::memory::{
        alloc::{ScopedAllocator, StgObject},
        mutator::MutatorHeapView,
        syntax::RefPtr,
    };

    use super::*;

    /// Minimal `GcScannable` fixture used to exercise the collector
    /// (mark, scan, evacuate, forwarding) without coupling GC unit tests to
    /// any specific runtime value representation (HeapSyn, bytecode, or
    /// otherwise). The variants mirror the pointer shapes the collector
    /// must handle generically: no pointers, one embedded pointer (an
    /// App/Ann-style body reference), an array of pointers (a Cons/Bif-style
    /// args array), and an array-plus-body pair (a Let-style bindings array
    /// with a separate body reference).
    #[derive(Debug, Clone)]
    enum TestObj {
        /// No heap pointers.
        Leaf(i64),
        /// A single heap-pointer child.
        Ptr(RefPtr<TestObj>),
        /// An array of heap-pointer children, no separate body.
        Many(Array<RefPtr<TestObj>>),
        /// An array of heap-pointer children plus a separate body pointer
        /// (mirrors `HeapSyn::Let { bindings, body }`).
        Compound(Array<RefPtr<TestObj>>, RefPtr<TestObj>),
        /// A child pointer that `scan` reports but `scan_and_update`
        /// deliberately leaves stale: the missed-update bug the forwarding
        /// check exists to catch (eu-oaz72.136).
        Unupdated(RefPtr<TestObj>),
        /// A pointer array whose `scan_and_update` rewrites the backing
        /// pointer but not the elements (eu-oaz72.136).
        StaleElements(Array<RefPtr<TestObj>>),
        /// A pointer array whose `scan_and_update` rewrites the elements
        /// but not the backing pointer (eu-oaz72.136).
        StaleBacking(Array<RefPtr<TestObj>>),
        /// Raw bytes (as a `HeapString`'s) whose `scan_and_update` leaves
        /// the backing pointer stale (eu-oaz72.136).
        StaleBytes(Array<u8>),
    }

    impl StgObject for TestObj {}

    impl GcScannable for TestObj {
        fn scan<'a>(
            &'a self,
            scope: &'a dyn CollectorScope,
            marker: &mut CollectorHeapView<'a>,
            out: &mut Vec<ScanPtr<'a>>,
        ) {
            match self {
                TestObj::Leaf(_) => {}
                TestObj::Ptr(p) | TestObj::Unupdated(p) => {
                    if marker.mark(*p) {
                        out.push(ScanPtr::from_non_null(scope, *p));
                    }
                }
                TestObj::Many(arr) | TestObj::StaleElements(arr) | TestObj::StaleBacking(arr) => {
                    scan_ptr_array(arr, scope, marker, out);
                }
                TestObj::StaleBytes(bytes) => {
                    if let Some(ptr) = bytes.allocated_data() {
                        if marker.mark_raw_bytes(ptr) {
                            out.push(ScanPtr::from_non_null(scope, ptr.cast::<OpaqueHeapBytes>()));
                        }
                    }
                }
                TestObj::Compound(arr, body) => {
                    scan_ptr_array(arr, scope, marker, out);
                    if marker.mark(*body) {
                        out.push(ScanPtr::from_non_null(scope, *body));
                    }
                }
            }
        }

        fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
            match self {
                TestObj::Leaf(_) | TestObj::Unupdated(_) | TestObj::StaleBytes(_) => {}
                TestObj::StaleElements(arr) => {
                    heap.update_backing(arr);
                }
                TestObj::StaleBacking(arr) => {
                    for p in arr.iter_mut() {
                        if let Some(new) = heap.forwarded_to(*p) {
                            *p = new;
                        }
                    }
                }
                TestObj::Ptr(p) => {
                    if let Some(new) = heap.forwarded_to(*p) {
                        *p = new;
                    }
                }
                TestObj::Many(arr) => {
                    update_ptr_array(arr, heap);
                }
                TestObj::Compound(arr, body) => {
                    update_ptr_array(arr, heap);
                    if let Some(new) = heap.forwarded_to(*body) {
                        *body = new;
                    }
                }
            }
        }
    }

    fn scan_ptr_array<'a>(
        arr: &'a Array<RefPtr<TestObj>>,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        if marker.scan_backing(arr, scope, out) {
            for p in arr.iter() {
                if marker.mark(*p) {
                    out.push(ScanPtr::from_non_null(scope, *p));
                }
            }
        }
    }

    fn update_ptr_array(arr: &mut Array<RefPtr<TestObj>>, heap: &CollectorHeapView<'_>) {
        heap.update_backing(arr);
        for p in arr.iter_mut() {
            if let Some(new) = heap.forwarded_to(*p) {
                *p = new;
            }
        }
    }

    /// Allocate `n` fresh leaf objects and collect their pointers into an
    /// array (the `TestObj` analogue of a `Let`'s bindings array).
    fn leaf_array(view: MutatorHeapView, n: usize) -> Array<RefPtr<TestObj>> {
        let ptrs: Vec<RefPtr<TestObj>> =
            repeat_with(|| view.alloc(TestObj::Leaf(0)).unwrap().as_ptr())
                .take(n)
                .collect();
        view.array(ptrs.as_slice()).unwrap()
    }

    /// Allocate a `Many` whose pointer array is a large object: `n`
    /// leaves numbered from `seed`, the array itself over `BLOCK_SIZE_BYTES`.
    fn large_many(view: MutatorHeapView, seed: i64, n: usize) -> RefPtr<TestObj> {
        let ptrs: Vec<RefPtr<TestObj>> = (0..n)
            .map(|i| view.alloc(TestObj::Leaf(seed + i as i64)).unwrap().as_ptr())
            .collect();
        view.alloc(TestObj::Many(view.array(ptrs.as_slice()).unwrap()))
            .unwrap()
            .as_ptr()
    }

    /// Check a `large_many` object still holds leaves `seed..seed + n`.
    fn assert_large_many_intact(obj: RefPtr<TestObj>, seed: i64, n: usize) {
        match unsafe { &*obj.as_ptr() } {
            TestObj::Many(arr) => {
                assert_eq!(arr.len(), n, "large array length changed");
                for (i, leaf) in arr.iter().enumerate() {
                    match unsafe { &*leaf.as_ptr() } {
                        TestObj::Leaf(v) => assert_eq!(*v, seed + i as i64),
                        other => panic!("large array element {i} corrupted: {other:?}"),
                    }
                }
            }
            other => panic!("expected Many, got {other:?}"),
        }
    }

    /// Large-object churn (eu-oaz72.55): each round allocates a large
    /// array and drops the previous one. Collection must free the dead
    /// large object blocks — before the fix `HeapState::lobs` only grew,
    /// one block per round — and must keep the live one intact.
    #[test]
    pub fn test_large_object_churn_frees_blocks() {
        // 5000 pointers: 40 000 bytes, a large object
        const N: usize = 5000;
        const ROUNDS: i64 = 40;

        // Under a small heap limit, as `--heap-limit-mib 8`.
        let mut heap = Heap::with_limit(8);
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        let first = large_many(MutatorHeapView::new(&heap), 0, N);
        assert_eq!(
            heap.stats().lobs_allocated,
            1,
            "fixture must be a large object"
        );
        let mut roots = vec![first];

        for round in 1..=ROUNDS {
            let seed = round * 10_000;
            roots[0] = large_many(MutatorHeapView::new(&heap), seed, N);
            collect(&mut roots, &mut heap, &mut clock, false);
            clock.switch(ThreadOccupation::Mutator);

            // Only the rooted large object survives a collection.
            assert_eq!(
                heap.stats().lobs_allocated,
                1,
                "round {round}: dead large object blocks were not freed"
            );
            assert_large_many_intact(roots[0], seed, N);
        }

        // Marking a large object never goes looking for a bump block's
        // line map (eu-y6fx): every line mark found its block.
        assert_eq!(heap.mark_misses(), 0, "a line mark found no block");

        // A collection with no roots frees the last one too.
        roots.clear();
        collect(&mut roots, &mut heap, &mut clock, false);
        assert_eq!(heap.stats().lobs_allocated, 0);
    }

    /// A large object reachable only through another heap object stays
    /// live across repeated collections (and evacuations of the bump
    /// blocks around it), and marking it touches no line map (eu-y6fx).
    #[test]
    pub fn test_large_object_reachable_via_heap_survives() {
        const N: usize = 5000;
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        let holder = {
            let view = MutatorHeapView::new(&heap);
            let inner = large_many(view, 7, N);
            view.alloc(TestObj::Ptr(inner)).unwrap().as_ptr()
        };
        let mut roots = vec![holder];

        for _ in 0..5 {
            // Garbage around it, large and small
            let _ = large_many(MutatorHeapView::new(&heap), -1, N);
            let _ = leaf_array(MutatorHeapView::new(&heap), 1024);
            collect(&mut roots, &mut heap, &mut clock, false);
            clock.switch(ThreadOccupation::Mutator);
            heap.flush_unswept();
            let rest = heap.rest_block_count();
            if rest > 0 {
                let candidates: Vec<usize> = (2..2 + rest).collect();
                collect_with_evacuation(&mut roots, &mut heap, &mut clock, &candidates, false);
                clock.switch(ThreadOccupation::Mutator);
            }
            assert_eq!(heap.stats().lobs_allocated, 1);
            match unsafe { &*roots[0].as_ptr() } {
                TestObj::Ptr(inner) => assert_large_many_intact(*inner, 7, N),
                other => panic!("expected Ptr, got {other:?}"),
            }
        }
        assert_eq!(
            heap.mark_misses(),
            0,
            "a line mark found no block (eu-y6fx)"
        );
    }

    #[test]
    pub fn test_simple_collection() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();

        clock.switch(ThreadOccupation::Mutator);

        let let_ptr = {
            let view = MutatorHeapView::new(&heap);
            // A bunch of garbage, plus a body reference.
            let bindings = leaf_array(view, 1024);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        clock.switch(ThreadOccupation::Mutator);

        let bif_ptr = {
            let view = MutatorHeapView::new(&heap);
            view.alloc(TestObj::Many(view.array(&[]).unwrap()))
                .unwrap()
                .as_ptr()
        };

        // A collection may move its roots: read them back from the root
        // set rather than reuse the stale locals.
        let mut roots = vec![let_ptr, bif_ptr];
        collect(&mut roots, &mut heap, &mut clock, true);
        let bif_ptr = roots[1];

        // Flush lazy sweep so recycled counts are deterministic
        heap.flush_unswept();
        let stats_a = heap.stats();

        {
            collect(&mut vec![bif_ptr], &mut heap, &mut clock, true);
        }

        heap.flush_unswept();
        let stats_b = heap.stats();

        clock.switch(ThreadOccupation::Mutator);

        let let_ptr2 = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 256);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        {
            collect(&mut vec![let_ptr2], &mut heap, &mut clock, true);
        }

        heap.flush_unswept();
        let stats_c = heap.stats();
        eprintln!("Final stats: {:?}", stats_c);

        // Original test logic: removing let_ptr root should cause more blocks to be recycled
        assert!(stats_a.recycled < stats_b.recycled,
               "Second collection should recycle more blocks after removing let_ptr root. stats_a.recycled ({}) < stats_b.recycled ({})",
               stats_a.recycled, stats_b.recycled);
    }

    /// eu-oaz72.4: the live volume a collection measures counts each live
    /// object once — the same whether or not it is evacuated (an evacuated
    /// copy re-marks its lines, so line marks would count it twice) — and
    /// excludes garbage.
    #[test]
    pub fn test_live_volume_counted_once_under_evacuation() {
        let measure = |evacuate: bool| -> (usize, usize) {
            let mut heap = Heap::new();
            let mut clock = Clock::default();
            clock.switch(ThreadOccupation::Mutator);
            // Every other object is rooted; the rest is garbage.
            let live: Vec<_> = {
                let view = MutatorHeapView::new(&heap);
                (0..4000)
                    .map(|i| view.alloc(TestObj::Leaf(i)).unwrap().as_ptr())
                    .step_by(2)
                    .collect()
            };
            let expected: usize = live.iter().map(|p| heap.allocation_bytes(*p)).sum();
            let mut roots = live.clone();
            if evacuate {
                let candidates: Vec<usize> = (0..2 + heap.rest_block_count()).collect();
                collect_with_evacuation(&mut roots, &mut heap, &mut clock, &candidates, false);
            } else {
                collect_mark_in_place_for_test(&mut roots, &mut heap, &mut clock);
            }
            (heap.marked_live_bytes(), expected)
        };
        let (in_place, expected) = measure(false);
        assert_eq!(in_place, expected);
        let (evacuated, expected) = measure(true);
        assert_eq!(evacuated, expected);
    }

    /// Test that the transmute-based fat pointer reconstruction works for
    /// scan_and_update by manually creating an object, extracting its
    /// fat pointer components, and calling scan_and_update via transmute.
    #[test]
    pub fn test_transmute_scan_and_update() {
        let mut heap = Heap::new();
        let let_ptr = {
            let view = MutatorHeapView::new(&heap);

            // Create a simple single-pointer object on the heap.
            let body = view.alloc(TestObj::Leaf(1)).unwrap().as_ptr();
            view.alloc(TestObj::Ptr(body)).unwrap().as_ptr()
        };

        // Get a trait object reference
        let obj: &dyn GcScannable = unsafe { &*let_ptr.as_ptr() };

        // Extract fat pointer parts
        let (data_ptr, vtable_ptr) = raw_parts_of(obj);

        eprintln!(
            "data_ptr={:p} vtable_ptr={:p} let_ptr={:p}",
            data_ptr,
            vtable_ptr,
            let_ptr.as_ptr()
        );

        // Verify data_ptr matches the actual pointer
        assert_eq!(data_ptr as usize, let_ptr.as_ptr() as usize);

        // Reconstruct via transmute and call scan_and_update (no-op since
        // nothing is forwarded, but verifies the transmute doesn't crash)
        let heap_view = CollectorHeapView::new(&mut heap);
        unsafe {
            let obj_ref: &mut dyn GcScannable =
                std::mem::transmute::<[usize; 2], &mut dyn GcScannable>([
                    data_ptr as usize,
                    vtable_ptr as usize,
                ]);
            obj_ref.scan_and_update(&heap_view);
        }
        eprintln!("transmute + scan_and_update succeeded");
    }

    /// Test full evacuation cycle with pointer updating.
    #[test]
    pub fn test_evacuation_with_pointer_update() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // Allocate enough objects to span multiple blocks
        let root_ptr = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 512);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        // Do a normal collection first; it may move the root
        let mut roots = vec![root_ptr];
        collect(&mut roots, &mut heap, &mut clock, false);
        let root_ptr = roots[0];
        heap.flush_unswept();

        let rest_before = heap.rest_block_count();
        let unswept_before = heap.unswept_block_count();
        eprintln!("After first collection: rest={rest_before} unswept={unswept_before}");

        // Allocate more objects (these go into new/recycled blocks)
        clock.switch(ThreadOccupation::Mutator);
        let ptr2 = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 128);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        let rest_after_alloc = heap.rest_block_count();
        eprintln!("After second allocation: rest={rest_after_alloc}");

        // Force evacuation of all rest blocks
        let candidate_count = rest_after_alloc;
        if candidate_count == 0 {
            eprintln!("No rest blocks to evacuate, skipping test");
            return;
        }
        let candidates: Vec<usize> = (2..2 + candidate_count).collect();
        eprintln!("Forcing evacuation of candidates: {:?}", candidates);

        collect_with_evacuation(
            &mut vec![root_ptr, ptr2],
            &mut heap,
            &mut clock,
            &candidates,
            true,
        );

        eprintln!("Evacuation collection completed successfully");
    }

    /// Root `n` leaves numbered from 0, allocated among `n * 4` dead ones in
    /// one fresh heap's head block, and return the roots and that block's
    /// base address.
    fn sparse_head_block(heap: &Heap, n: usize) -> (Vec<RefPtr<TestObj>>, usize) {
        let view = MutatorHeapView::new(heap);
        let mut roots = Vec::new();
        for i in 0..n {
            roots.push(view.alloc(TestObj::Leaf(i as i64)).unwrap().as_ptr());
            for _ in 0..4 {
                let _ = view.alloc(TestObj::Leaf(-1)).unwrap();
            }
        }
        let base = crate::eval::memory::bump::block_base_of(roots[0]);
        assert!(
            roots
                .iter()
                .all(|r| crate::eval::memory::bump::block_base_of(*r) == base),
            "fixture must fit in one block"
        );
        (roots, base)
    }

    fn assert_leaves_intact(roots: &[RefPtr<TestObj>]) {
        for (i, r) in roots.iter().enumerate() {
            match unsafe { &*r.as_ptr() } {
                TestObj::Leaf(v) => assert_eq!(*v, i as i64, "leaf {i} corrupted"),
                other => panic!("leaf {i} corrupted: {other:?}"),
            }
        }
    }

    /// An evacuated block's lines are freed in the collection that
    /// evacuates it (eu-oaz72.108). The mark phase line-marks each object
    /// before evacuating it; those lines once stayed marked until the next
    /// collection, so the block was freed a collection late and stress mode
    /// held about twice the live data.
    #[test]
    pub fn test_evacuated_block_lines_freed_in_same_collection() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (mut roots, base) = sparse_head_block(&heap, 32);

        // Candidate 0 is the head block
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[0], false);

        assert!(
            roots
                .iter()
                .all(|r| crate::eval::memory::bump::block_base_of(*r) != base),
            "every root must have been evacuated"
        );
        assert_leaves_intact(&roots);
        assert_eq!(
            heap.bump_block_marked_lines(base),
            Some(0),
            "the evacuated block still has marked lines: its old copies keep \
             it until the next collection (HeapState::release_evacuated_lines)"
        );
    }

    /// Roots whose `scan` reports every pointer but whose
    /// `scan_and_update` rewrites none: a root set the update phase misses
    /// (eu-oaz72.136).
    struct UnupdatedRoots(Vec<RefPtr<TestObj>>);

    impl GcScannable for UnupdatedRoots {
        fn scan<'a>(
            &'a self,
            scope: &'a dyn CollectorScope,
            marker: &mut CollectorHeapView<'a>,
            out: &mut Vec<ScanPtr<'a>>,
        ) {
            self.0.scan(scope, marker, out)
        }
    }

    /// The forwarding checks pass a correct evacuating collection, and
    /// the mark-in-place and evacuating collections after it, with
    /// verification forced on (eu-oaz72.136).
    #[test]
    pub fn test_forwarding_check_passes_correct_evacuation() {
        let mut heap = Heap::new();
        heap.set_gc_verify_level(2);
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (mut roots, base) = sparse_head_block(&heap, 32);
        let holder = MutatorHeapView::new(&heap)
            .alloc(TestObj::Ptr(roots[1]))
            .unwrap()
            .as_ptr();
        roots.push(holder);
        let many = {
            let view = MutatorHeapView::new(&heap);
            view.alloc(TestObj::Many(view.array(&roots[2..6]).unwrap()))
                .unwrap()
                .as_ptr()
        };
        roots.push(many);

        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[0], false);
        assert!(roots
            .iter()
            .all(|r| crate::eval::memory::bump::block_base_of(*r) != base));
        collect_mark_in_place_for_test(&mut roots, &mut heap, &mut clock);
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[], false);
        assert_leaves_intact(&roots[..32]);
    }

    /// A root the update phase misses trips the post-update forwarding
    /// traversal before the old copies are freed (eu-oaz72.136).
    #[test]
    #[should_panic(expected = "GC VERIFY: marking met a forwarded header after the update phase")]
    pub fn test_forwarding_check_catches_unupdated_root() {
        let mut heap = Heap::new();
        heap.set_gc_verify_level(2);
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (roots, _) = sparse_head_block(&heap, 32);
        let mut roots = UnupdatedRoots(roots);

        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[0], false);
    }

    /// A heap object whose `scan_and_update` misses a child pointer trips
    /// the post-update forwarding traversal (eu-oaz72.136).
    #[test]
    #[should_panic(expected = "GC VERIFY: marking met a forwarded header after the update phase")]
    pub fn test_forwarding_check_catches_unupdated_heap_pointer() {
        let mut heap = Heap::new();
        heap.set_gc_verify_level(2);
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (leaves, _) = sparse_head_block(&heap, 32);
        let holder = MutatorHeapView::new(&heap)
            .alloc(TestObj::Unupdated(leaves[0]))
            .unwrap()
            .as_ptr();
        let mut roots = vec![holder];

        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[0], false);
    }

    /// Evacuate the head block holding `holder` and what it points to,
    /// with verification forced to level 2.
    fn evacuate_head_block_verified(heap: &mut Heap, holder: TestObj) {
        heap.set_gc_verify_level(2);
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let holder = MutatorHeapView::new(heap).alloc(holder).unwrap().as_ptr();
        let mut roots = vec![holder];
        collect_with_evacuation(&mut roots, heap, &mut clock, &[0], false);
    }

    /// A stale element of a pointer array is reached only because
    /// `scan_backing` records its backing as visited in the post-update
    /// traversal (everything is already marked) (eu-oaz72.136).
    #[test]
    #[should_panic(expected = "GC VERIFY: marking met a forwarded header after the update phase")]
    pub fn test_forwarding_check_catches_stale_array_element() {
        let mut heap = Heap::new();
        let (leaves, _) = sparse_head_block(&heap, 32);
        let arr = MutatorHeapView::new(&heap).array(&leaves[..8]).unwrap();
        evacuate_head_block_verified(&mut heap, TestObj::StaleElements(arr));
    }

    /// A stale array backing pointer trips `scan_backing`'s check
    /// (eu-oaz72.136).
    #[test]
    #[should_panic(expected = "(type array backing) was evacuated")]
    pub fn test_forwarding_check_catches_stale_array_backing() {
        let mut heap = Heap::new();
        let (leaves, _) = sparse_head_block(&heap, 32);
        let arr = MutatorHeapView::new(&heap).array(&leaves[..8]).unwrap();
        evacuate_head_block_verified(&mut heap, TestObj::StaleBacking(arr));
    }

    /// A stale raw-bytes backing pointer trips `mark_raw_bytes`'s check
    /// (eu-oaz72.136).
    #[test]
    #[should_panic(expected = "(type raw bytes) was evacuated")]
    pub fn test_forwarding_check_catches_stale_raw_bytes() {
        let mut heap = Heap::new();
        let _ = sparse_head_block(&heap, 32);
        let bytes = MutatorHeapView::new(&heap).array(&[7u8; 64]).unwrap();
        evacuate_head_block_verified(&mut heap, TestObj::StaleBytes(bytes));
    }

    /// Miss an update with verification off, so the stale roots survive
    /// the evacuating collection pointing at the freed old copies (whose
    /// headers are intact: nothing has been allocated since), then turn
    /// verification on at `level` for the next collection.
    fn stale_roots_after_unverified_evacuation(heap: &mut Heap, level: u8) -> UnupdatedRoots {
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (roots, _) = sparse_head_block(heap, 32);
        let mut roots = UnupdatedRoots(roots);
        heap.set_gc_verify_level(0);
        collect_with_evacuation(&mut roots, heap, &mut clock, &[0], false);
        heap.set_gc_verify_level(level);
        roots
    }

    /// A stale pointer that survives into a later mark-in-place
    /// collection trips the mark-time check (eu-oaz72.136).
    #[test]
    #[should_panic(
        expected = "GC VERIFY: marking met a forwarded header while marking a non-evacuating collection"
    )]
    pub fn test_forwarding_check_catches_stale_pointer_in_mark_in_place() {
        let mut heap = Heap::new();
        let mut roots = stale_roots_after_unverified_evacuation(&mut heap, 1);
        let mut clock = Clock::default();
        collect_mark_in_place_for_test(&mut roots, &mut heap, &mut clock);
    }

    /// A stale pointer that survives into a later evacuating collection
    /// trips the mark-time check: the old copy is forwarded but not marked
    /// by this collection (eu-oaz72.136).
    #[test]
    #[should_panic(
        expected = "GC VERIFY: marking met a forwarded header while marking an evacuating collection"
    )]
    pub fn test_forwarding_check_catches_stale_pointer_in_evacuating_mark() {
        let mut heap = Heap::new();
        let mut roots = stale_roots_after_unverified_evacuation(&mut heap, 1);
        let mut clock = Clock::default();
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[], false);
    }

    /// A stale pointer to an old copy forwarded two collections earlier
    /// trips an evacuating mark even though the alternating mark state
    /// makes the old copy read as marked: it is outside this collection's
    /// candidate blocks (eu-oaz72.142).
    #[test]
    #[should_panic(expected = "outside its candidate blocks")]
    pub fn test_forwarding_check_catches_stale_pointer_two_collections_on() {
        let mut heap = Heap::new();
        let mut roots = stale_roots_after_unverified_evacuation(&mut heap, 0);
        let mut clock = Clock::default();
        // A collection that never reaches the old copies flips the mark
        // state back to the one they were marked with.
        collect_mark_in_place_for_test(&mut Vec::<RefPtr<TestObj>>::new(), &mut heap, &mut clock);
        let header = unsafe { &*heap.header_ptr_mut(roots.0[0]) };
        assert!(
            header.is_forwarded() && header.is_marked_with_state(heap.mark_state()),
            "fixture: the old copy must be forwarded and read as marked by the next collection"
        );
        heap.set_gc_verify_level(1);
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[], false);
    }

    /// Evacuating an object this collection has not marked panics with
    /// the verification message when verification is on: the check that
    /// runs in release builds, not the debug-build `debug_assert!`, whose
    /// message lacks the `GC VERIFY` prefix (eu-oaz72.142).
    #[test]
    #[should_panic(expected = "GC VERIFY: evacuating an object this collection has not marked")]
    pub fn test_evacuating_unmarked_object_panics_under_verify() {
        let mut heap = Heap::new();
        heap.set_gc_verify_level(1);
        let leaf = MutatorHeapView::new(&heap)
            .alloc(TestObj::Leaf(1))
            .unwrap()
            .as_ptr();
        let mut view = CollectorHeapView::new(&mut heap);
        let _ = view.evacuate(leaf);
    }

    /// Under `EU_GC_POISON`, marking a backing whose header has been
    /// swept (poisoned) panics, as marking a swept object does
    /// (eu-oaz72.142).
    #[test]
    #[should_panic(expected = "(type raw bytes) sits in poisoned (swept) memory")]
    pub fn test_poison_check_catches_swept_backing() {
        let mut heap = Heap::new();
        let bytes = MutatorHeapView::new(&heap).array(&[7u8; 64]).unwrap();
        let backing = bytes.allocated_data().unwrap();
        unsafe {
            super::super::gc_debug::poison_region(
                heap.header_ptr_mut(backing) as *mut u8,
                size_of::<AllocHeader>(),
            )
        };
        let mut view = CollectorHeapView::new(&mut heap);
        view.force_poison_check();
        view.mark_raw_bytes(backing);
    }

    /// The backing poison check reads the header, so a live backing whose
    /// data is all poison bytes marks normally (eu-oaz72.142).
    #[test]
    pub fn test_poison_check_passes_backing_of_poison_bytes() {
        let mut heap = Heap::new();
        let bytes = MutatorHeapView::new(&heap)
            .array(&[super::super::gc_debug::POISON_BYTE; 64])
            .unwrap();
        let backing = bytes.allocated_data().unwrap();
        let mut view = CollectorHeapView::new(&mut heap);
        view.force_poison_check();
        assert!(view.mark_raw_bytes(backing));
    }

    /// Mark misses are reported at the heap's own verification level, not
    /// the process-wide `EU_GC_VERIFY` (eu-oaz72.142).
    #[test]
    pub fn test_mark_miss_reporting_follows_heap_verify_level() {
        let mut heap = Heap::new();
        heap.set_gc_verify_level(1);
        assert!(heap.reports_mark_misses());
        heap.set_gc_verify_level(0);
        assert_eq!(
            heap.reports_mark_misses(),
            super::super::gc_debug::poison_enabled()
        );
    }

    /// A candidate block's objects that are not evacuated keep their lines
    /// (eu-oaz72.108): here the block is pinned, so `try_evacuate` leaves
    /// every object in place.
    #[test]
    pub fn test_unevacuated_candidate_objects_keep_lines() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);
        let (mut roots, base) = sparse_head_block(&heap, 32);
        let before = roots.clone();

        heap.pin_block(roots[0]);
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &[0], false);
        heap.unpin_block(base);

        assert_eq!(roots, before, "a pinned block's objects must not move");
        assert_leaves_intact(&roots);
        // Each live leaf is five allocations from the next, more than a
        // line apart, so every one keeps a line of its own
        let marked = heap.bump_block_marked_lines(base).unwrap();
        assert!(
            marked >= 32,
            "only {marked} lines still marked for 32 live objects left in a \
             candidate block"
        );
    }

    /// Test that a single evacuated object is accessible via the forwarding
    /// pointer and that its data is intact after evacuation.
    #[test]
    pub fn test_evacuate_single_object() {
        let mut heap = Heap::new();
        let view = MutatorHeapView::new(&heap);

        // Allocate a simple leaf object
        let atom_ptr = view.alloc(TestObj::Leaf(42)).unwrap().as_ptr();
        let original_addr = atom_ptr.as_ptr() as usize;

        // Manually perform evacuation via CollectorHeapView
        let mut heap_view = CollectorHeapView::new(&mut heap);

        // Mark the object so evacuation recognises it as live
        heap_view.mark(atom_ptr);

        // Evacuate
        let new_ptr = heap_view
            .evacuate(atom_ptr)
            .expect("evacuation should succeed");
        let new_addr = new_ptr.as_ptr() as usize;

        // New location must differ from original
        assert_ne!(
            original_addr, new_addr,
            "evacuated copy should be at a different address"
        );

        // Forwarding pointer should point to the new location
        let forwarded = heap_view.forwarded_to(atom_ptr);
        assert!(
            forwarded.is_some(),
            "original should have a forwarding pointer"
        );
        assert_eq!(
            forwarded.unwrap().as_ptr() as usize,
            new_addr,
            "forwarding pointer should match new location"
        );

        // Data at new location should be intact
        let new_obj: &TestObj = unsafe { &*new_ptr.as_ptr() };
        match new_obj {
            TestObj::Leaf(42) => {} // correct
            other => panic!("evacuated object has wrong data: {:?}", other),
        }
    }

    /// Test that evacuation preserves data integrity for various `TestObj`
    /// variants (leaf, array).
    #[test]
    pub fn test_evacuate_preserves_data() {
        let mut heap = Heap::new();
        let view = MutatorHeapView::new(&heap);

        // Create several different types of objects
        let atom_ptr = view.alloc(TestObj::Leaf(7)).unwrap().as_ptr();
        let elem = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
        let app_ptr = view
            .alloc(TestObj::Many(view.array(&[elem]).unwrap()))
            .unwrap()
            .as_ptr();

        let mut heap_view = CollectorHeapView::new(&mut heap);

        // Mark and evacuate both
        heap_view.mark(atom_ptr);
        heap_view.mark(app_ptr);

        let new_atom = heap_view.evacuate(atom_ptr).expect("atom evacuation");
        let new_app = heap_view.evacuate(app_ptr).expect("app evacuation");

        // Verify atom data
        let atom_obj: &TestObj = unsafe { &*new_atom.as_ptr() };
        match atom_obj {
            TestObj::Leaf(7) => {}
            other => panic!("evacuated atom has wrong data: {:?}", other),
        }

        // Verify array data structure
        let app_obj: &TestObj = unsafe { &*new_app.as_ptr() };
        match app_obj {
            TestObj::Many(args) => {
                assert_eq!(args.len(), 1);
            }
            other => panic!("evacuated array object has wrong data: {:?}", other),
        }
    }

    /// Test that no evacuation occurs when the heap is densely packed.
    ///
    /// A heap where all blocks are densely occupied should produce
    /// MarkInPlace strategy, not evacuation.
    #[test]
    pub fn test_no_evacuation_when_not_fragmented() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // Allocate many objects to densely fill blocks
        let ptrs: Vec<_> = {
            let view = MutatorHeapView::new(&heap);
            (0..400)
                .map(|i| view.alloc(TestObj::Leaf(i)).unwrap().as_ptr())
                .collect()
        };

        // After collection with all objects as roots, blocks should be dense
        collect(&mut ptrs.clone(), &mut heap, &mut clock, false);

        let strategy = heap.analyze_collection_strategy();
        let candidates = strategy.candidates();

        // eu-swbz: EU_GC_STRESS=1 makes `analyze_collection_strategy` skip
        // its fragmentation analysis entirely and unconditionally select
        // every unpinned block for evacuation, so that evacuation
        // pointer-update bugs surface on every platform (see that method's
        // stress-mode branch). "A dense heap has no evacuation candidates"
        // is a real property of the non-stressed heuristic this test is
        // meant to exercise, not of stress mode's deliberate override —
        // branch on the flag so the test still exercises something real
        // (the override firing correctly) under stress, instead of failing
        // on an assumption stress mode is designed to violate.
        if heap.gc_stress() {
            assert!(
                !candidates.is_empty(),
                "EU_GC_STRESS=1 must select every unpinned block for evacuation \
                 even when the heap is densely packed, got an empty candidate list"
            );
        } else {
            // When all blocks are dense, strategy should be MarkInPlace
            // (or at worst, the candidate list should be empty)
            assert!(
                candidates.is_empty(),
                "densely packed heap should not have evacuation candidates, got {:?}",
                candidates
            );
        }
    }

    /// Test that evacuation correctly updates internal pointers.
    ///
    /// Create a `Compound` object whose body points to another `TestObj`.
    /// Evacuate the body object. After the update phase, verify the
    /// `Compound`'s body pointer has been rewritten to the new location.
    #[test]
    pub fn test_evacuate_with_internal_refs() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // We need the *live* structure itself to span multiple blocks so
        // that some of them survive the first collection into `rest` —
        // `rest_count` reflects blocks holding surviving (marked) content,
        // not raw allocation volume, so unrooted garbage (however much of
        // it) contributes nothing here. Use a large bindings array, the
        // same technique `test_evacuation_target_lines_marked_after_collection`
        // relies on to reliably produce `rest` candidates.
        let (let_ptr, body_addr) = {
            let view = MutatorHeapView::new(&heap);

            // Create a body object
            let body = view.alloc(TestObj::Leaf(99)).unwrap();
            let body_addr = body.as_ptr().as_ptr() as usize;

            // Create a Compound that references the body
            let bindings = leaf_array(view, 512);
            let let_ptr = view
                .alloc(TestObj::Compound(bindings, body.as_ptr()))
                .unwrap()
                .as_ptr();

            (let_ptr, body_addr)
        };

        // Perform a normal collection then an evacuating collection. Use a
        // named root Vec (not a throwaway `vec![...]` per call) so that
        // `scan_and_update` — which the collector runs on every marked
        // object it holds, including this root vector's own contents — can
        // rewrite `roots[0]` if `let_ptr` itself gets evacuated. Reading
        // back through `roots[0]` afterwards, rather than the original
        // `let_ptr`, is what makes the body-integrity check below
        // meaningful instead of accidentally reading through a stale
        // pre-evacuation pointer.
        let mut roots = vec![let_ptr];
        collect(&mut roots, &mut heap, &mut clock, false);
        heap.flush_unswept();

        let rest_count = heap.rest_block_count();
        if rest_count > 0 {
            let candidates: Vec<usize> = (2..2 + rest_count).collect();
            collect_with_evacuation(&mut roots, &mut heap, &mut clock, &candidates, false);
        }
        heap.flush_unswept();

        // Allocate aggressively to pressure-fill any hole a missed mark on
        // `body` would have left behind (mirrors
        // `test_evacuation_target_lines_marked_after_collection`'s
        // technique). Without this, an unmarked-but-not-yet-reclaimed `body`
        // can still coincidentally read back correctly — nothing has
        // actually overwritten its bytes yet — so the check below would
        // pass vacuously on the very bug it exists to catch.
        clock.switch(ThreadOccupation::Mutator);
        {
            let view = MutatorHeapView::new(&heap);
            let _ = leaf_array(view, 1024);
        }

        // The real assertion: the Compound's `body` field — a pointer
        // embedded in the *parent* object, not a root itself — must still
        // resolve to live, correct data. A `scan()` that fails to report
        // `body` as reachable (as HeapSyn's own `Let { bindings, body }`
        // scan must, and as a regression in this fixture's Compound arm
        // could silently fail to) lets the block backing `body` go
        // unmarked; lazy sweep then treats it as a hole, the subsequent
        // allocation burst above reuses it, and the Compound's own
        // (never-rewritten, since it was never forwarded) `body` pointer
        // now reads through to unrelated live data instead of `Leaf(99)`.
        let final_ptr = roots[0];
        let compound: &TestObj = unsafe { &*final_ptr.as_ptr() };
        match compound {
            TestObj::Compound(_, body) => {
                let body_obj: &TestObj = unsafe { &*body.as_ptr() };
                assert!(
                    matches!(body_obj, TestObj::Leaf(99)),
                    "Compound's body pointer does not resolve to the expected \
                     Leaf(99) after collection — body was not properly marked, \
                     evacuated, or forwarded: {body_obj:?}"
                );
            }
            other => panic!("expected Compound after collection, got {other:?}"),
        }
        let _ = body_addr; // used only to seed the pre-collection address for setup
    }

    /// Direct, deterministic counterpart to `test_evacuate_with_internal_refs`:
    /// calls `Compound`'s `scan` and `scan_and_update` directly rather than
    /// going through `collect`/`collect_with_evacuation`'s block-eviction
    /// heuristics, which — depending on allocator layout — do not
    /// reliably select the block holding an isolated `body` object as an
    /// evacuation target on every run. This test instead pins down the
    /// exact property a correct `Compound::scan` must have: the `body`
    /// pointer is reported for marking (`scan`) and rewritten when
    /// forwarded (`scan_and_update`), the same way its `arr` elements are.
    #[test]
    pub fn test_compound_scan_reports_body_for_marking_and_forwarding() {
        let mut heap = Heap::new();
        let (compound_ptr, body_ptr) = {
            let view = MutatorHeapView::new(&heap);
            let body_ptr = view.alloc(TestObj::Leaf(99)).unwrap().as_ptr();
            let bindings = view.array(&[]).unwrap();
            let compound_ptr = view
                .alloc(TestObj::Compound(bindings, body_ptr))
                .unwrap()
                .as_ptr();
            (compound_ptr, body_ptr)
        };

        let scope = Scope();
        let mut heap_view = CollectorHeapView::new(&mut heap);

        // scan() must mark body and report it as a reachable object to scan.
        heap_view.mark(compound_ptr);
        let compound_obj: &TestObj = unsafe { &*compound_ptr.as_ptr() };
        let mut out = Vec::new();
        compound_obj.scan(&scope, &mut heap_view, &mut out);
        assert!(
            heap_view.is_marked(body_ptr),
            "Compound::scan must mark its body pointer, not just its bindings array"
        );
        assert!(
            out.iter().any(|sp| std::ptr::eq(
                sp.get() as *const dyn GcScannable as *const (),
                body_ptr.as_ptr() as *const ()
            )),
            "Compound::scan must push its body pointer onto the scan queue"
        );

        // scan_and_update() must forward body if it was evacuated. Simulate
        // evacuation by evacuating body directly, then check the Compound's
        // own scan_and_update rewrites its stored body pointer to match.
        let new_body_ptr = heap_view.evacuate(body_ptr).expect("evacuate body");
        let compound_mut: &mut TestObj = unsafe { &mut *compound_ptr.as_ptr() };
        compound_mut.scan_and_update(&heap_view);
        match compound_mut {
            TestObj::Compound(_, body) => {
                assert_eq!(
                    *body, new_body_ptr,
                    "Compound::scan_and_update must forward an evacuated body pointer"
                );
            }
            other => panic!("expected Compound, got {other:?}"),
        }
    }

    #[test]
    pub fn test_per_heap_mark_state_isolation() {
        // Test that each heap has its own independent mark state
        let mut heap1 = Heap::new();
        let heap2 = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // Both heaps should start with the same mark state
        assert_eq!(heap1.mark_state(), heap2.mark_state());
        let initial_state = heap1.mark_state();

        // Perform collection on heap1 only
        let mut empty_roots: Vec<NonNull<TestObj>> = vec![];
        collect(&mut empty_roots, &mut heap1, &mut clock, true);

        // heap1's mark state should have flipped, heap2's should remain unchanged
        assert_ne!(heap1.mark_state(), initial_state);
        assert_eq!(heap2.mark_state(), initial_state);
        assert_ne!(heap1.mark_state(), heap2.mark_state());
    }

    #[test]
    pub fn test_simple_collection_with_isolation() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();

        clock.switch(ThreadOccupation::Mutator);

        let let_ptr = {
            let view = MutatorHeapView::new(&heap);
            // A bunch of garbage, plus a body reference.
            let bindings = leaf_array(view, 1024);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        clock.switch(ThreadOccupation::Mutator);

        let bif_ptr = {
            let view = MutatorHeapView::new(&heap);
            view.alloc(TestObj::Many(view.array(&[]).unwrap()))
                .unwrap()
                .as_ptr()
        };

        // A collection may move its roots: read them back from the root
        // set rather than reuse the stale locals.
        let mut roots = vec![let_ptr, bif_ptr];
        collect(&mut roots, &mut heap, &mut clock, true);
        let bif_ptr = roots[1];

        // Flush lazy sweep so recycled counts are deterministic
        heap.flush_unswept();
        let stats_a = heap.stats();

        {
            collect(&mut vec![bif_ptr], &mut heap, &mut clock, true);
        }

        heap.flush_unswept();
        let stats_b = heap.stats();

        clock.switch(ThreadOccupation::Mutator);

        let let_ptr2 = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 256);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        {
            collect(&mut vec![let_ptr2], &mut heap, &mut clock, true);
        }

        heap.flush_unswept();
        let stats_c = heap.stats();
        eprintln!("Final stats: {:?}", stats_c);

        // Original test logic: removing let_ptr root should cause more blocks to be recycled
        assert!(stats_a.recycled < stats_b.recycled,
               "Second collection should recycle more blocks after removing let_ptr root. stats_a.recycled ({}) < stats_b.recycled ({})",
               stats_a.recycled, stats_b.recycled);
    }
    /// Test that a pinned block is NOT evacuated during collection.
    #[test]
    pub fn test_pinned_block_not_evacuated() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        let pinned_ptr = {
            let view = MutatorHeapView::new(&heap);
            for _ in 0..512 {
                view.alloc(TestObj::Leaf(0)).unwrap();
            }
            let pinned = view.alloc(TestObj::Leaf(42)).unwrap().as_ptr();
            for _ in 0..256 {
                view.alloc(TestObj::Leaf(0)).unwrap();
            }
            pinned
        };

        let original_addr = pinned_ptr.as_ptr() as usize;

        let _pin_guard = {
            let view = MutatorHeapView::new(&heap);
            view.pin(pinned_ptr)
        };

        collect(&mut vec![pinned_ptr], &mut heap, &mut clock, false);
        heap.flush_unswept();

        let rest_count = heap.rest_block_count();
        if rest_count > 0 {
            let candidates: Vec<usize> = (0..rest_count + 2).collect();
            collect_with_evacuation(
                &mut vec![pinned_ptr],
                &mut heap,
                &mut clock,
                &candidates,
                false,
            );
        }

        let final_addr = pinned_ptr.as_ptr() as usize;
        assert_eq!(
            original_addr, final_addr,
            "pinned object should not have been evacuated"
        );

        let obj: &TestObj = unsafe { &*pinned_ptr.as_ptr() };
        match obj {
            TestObj::Leaf(42) => {}
            other => panic!("pinned object has wrong data: {:?}", other),
        }
    }

    /// Test that evacuated objects' lines in the target block are correctly
    /// marked, preventing the target block from being recycled by lazy sweep.
    ///
    /// Without the fix (evacuation_target not searched in mark_region_in_block),
    /// the target block has zero line marks after finalise_evacuation(). When
    /// flush_unswept() processes it, recycle() sees a large hole and moves the
    /// block to `recycled`. Subsequent allocations overwrite the evacuated data.
    ///
    /// With the fix, all lines containing evacuated objects are marked, so
    /// recycle() cannot find a hole spanning the occupied lines, and the data
    /// is preserved.
    #[test]
    pub fn test_evacuation_target_lines_marked_after_collection() {
        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // Allocate enough objects to fill several blocks, producing at least
        // one `rest` block which can be used as an evacuation candidate.
        let root_ptr = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 512);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        // First mark-in-place collection to establish rest blocks.
        // Use a named Vec so scan_and_update updates our pointer if needed.
        let mut roots = vec![root_ptr];
        collect(&mut roots, &mut heap, &mut clock, false);
        heap.flush_unswept();

        let rest_count = heap.rest_block_count();
        if rest_count == 0 {
            eprintln!(
                "test_evacuation_target_lines_marked: no rest blocks after first GC, skipping"
            );
            return;
        }

        // Force evacuation of all rest blocks.  After this call, roots[0] is
        // updated to the post-evacuation pointer by scan_and_update.
        let candidates: Vec<usize> = (2..2 + rest_count).collect();
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &candidates, false);
        // roots[0] is now the pointer into the evacuation target block.
        let evacuated_ptr = roots[0];

        // Flush unswept forces lazy sweep of all blocks including the evacuation
        // target (target → rest → unswept via finalise_evacuation + defer_sweep).
        // Without the fix: target has zero line marks → recycle() finds a huge hole
        // → block goes to `recycled` → subsequent allocations overwrite it.
        heap.flush_unswept();

        // Allocate aggressively to fill any recycled space.  If the evacuation
        // target was recycled, these allocations will overwrite the evacuated objects.
        clock.switch(ThreadOccupation::Mutator);
        {
            let view = MutatorHeapView::new(&heap);
            let _ = leaf_array(view, 1024);
        }

        // Verify the evacuated object is still a valid Compound node.
        // If the evacuation target block was recycled and overwritten, reading
        // evacuated_ptr gives garbage — a wrong TestObj variant or garbage fields.
        let evacuated_obj: &TestObj = unsafe { &*evacuated_ptr.as_ptr() };
        assert!(
            matches!(evacuated_obj, TestObj::Compound(..)),
            "evacuation target corruption: expected Compound node, got {:?}",
            evacuated_obj
        );
    }

    /// Deterministic invariant test: after `collect_with_evacuation`, the block
    /// that was used as the evacuation target must have at least one marked line.
    ///
    /// This test is designed to FAIL on the unfixed code and PASS on the fix.
    ///
    /// ## The invariant
    ///
    /// `mark_region_in_block` must search `evacuation_target` and
    /// `filled_evacuation_blocks` so that lines containing evacuated objects
    /// are marked.  Without this, the target block enters the block lifecycle
    /// with zero marks and `lazy_sweep_next()` can recycle the entire block,
    /// overwriting live evacuated data.
    ///
    /// ## Lifecycle of the evacuation target
    ///
    /// After `collect_with_evacuation` returns:
    ///   1. `finalise_evacuation()` moves the target → `rest`
    ///   2. `defer_sweep()` moves ALL of `rest` → `unswept`
    ///
    /// Therefore `rest` is always empty on return.  The former evacuation
    /// target is in `unswept`.  The test captures `unswept` base addresses
    /// before and after the evacuation GC pass to find the new block.
    ///
    /// `finalise_evacuation()` only *adds* target block(s) to `rest` (see its
    /// doc comment) — it never removes the pre-existing candidate blocks that
    /// were already in `rest` going into the evacuation pass. If the
    /// "settling" collection below ever left more than one pre-existing
    /// `rest` block for this test's own (always-evacuate-every-rest-block)
    /// candidate list to evacuate simultaneously, a fully-drained *source*
    /// block would legitimately end up with zero marked lines too (nothing
    /// should mark a block whose entire live content was copied elsewhere)
    /// and ride into `unswept` alongside the genuine target(s) — making "new
    /// in `unswept`" alone insufficient to identify a target, and (eu-swbz,
    /// confirmed via Wicket's fault injection during review) *indistinguishable
    /// from the exact bug this test exists to catch*: with the bug present,
    /// the settling pass's own evacuation target is itself silently
    /// unmarked, so it looks exactly like a legitimately-drained source by
    /// the time this test's explicit phase runs — an address-based exclusion
    /// added to handle the legitimate case ends up hiding the buggy one too,
    /// letting the bug pass silently under `EU_GC_STRESS=1` instead of
    /// failing. Rather than trying to make that distinction more precise,
    /// the settling collection below is deliberately routed through
    /// `collect_mark_in_place_for_test` — which never evacuates, regardless
    /// of the ambient stress flag — so this test's own setup is always
    /// exactly one pre-existing `rest` block in both configurations, and the
    /// original single-candidate assertion logic is correct without any
    /// address-exclusion mechanism at all.
    ///
    /// ## Pass/fail criterion
    ///
    /// - **With the fix**: `mark_region_in_block` searched `evacuation_target`
    ///   during marking, so the block's line map has >0 marked lines.
    /// - **Without the fix**: `mark_region_in_block` silently skipped the
    ///   evacuation target, so the block has 0 marked lines → the assertion
    ///   fails.
    #[test]
    pub fn test_evacuation_target_block_has_marked_lines_after_collection() {
        use std::collections::HashSet;

        let mut heap = Heap::new();
        let mut clock = Clock::default();
        clock.switch(ThreadOccupation::Mutator);

        // Allocate enough objects to fill multiple blocks so we have rest
        // candidates to evacuate.
        let root_ptr = {
            let view = MutatorHeapView::new(&heap);
            let bindings = leaf_array(view, 512);
            let body = view.alloc(TestObj::Leaf(0)).unwrap().as_ptr();
            view.alloc(TestObj::Compound(bindings, body))
                .unwrap()
                .as_ptr()
        };

        // Mark-in-place collection to settle live objects into rest blocks.
        // Deliberately NOT `collect()`: this is test scaffolding, not the
        // strategy heuristic under test, and must stay deterministic
        // (exactly one resulting rest block) regardless of EU_GC_STRESS —
        // see the doc comment above for why routing it through `collect()`
        // made this test's own setup non-deterministic, and in the presence
        // of the very bug it guards against, silently un-testing it.
        let mut roots = vec![root_ptr];
        collect_mark_in_place_for_test(&mut roots, &mut heap, &mut clock);
        heap.flush_unswept();

        let rest_count = heap.rest_block_count();
        if rest_count == 0 {
            // Nothing to evacuate — test is inconclusive, skip rather than fail.
            return;
        }

        // Capture unswept addresses BEFORE the evacuation pass so we can
        // identify the newly-added evacuation target block afterwards.
        let unswept_before: HashSet<usize> = heap.unswept_block_base_addresses();
        // The candidates themselves also reach unswept, emptied by
        // evacuation (eu-oaz72.108): they are not targets.
        let candidates_before: HashSet<usize> = heap.rest_block_base_addresses();

        // Force evacuation of all rest blocks (indices 2..2+rest_count is a
        // conventional way to include every block in the evacuation candidate
        // set — the exact indices do not matter as long as all rest blocks
        // are selected).
        let candidates: Vec<usize> = (2..2 + rest_count).collect();
        collect_with_evacuation(&mut roots, &mut heap, &mut clock, &candidates, false);

        // After collect_with_evacuation:
        //   finalise_evacuation() → target to rest
        //   defer_sweep()         → rest (including target) to unswept
        // So rest is empty and the former target is in unswept.
        let unswept_after: HashSet<usize> = heap.unswept_block_base_addresses();
        let new_blocks: Vec<usize> = unswept_after
            .difference(&unswept_before)
            .filter(|base| !candidates_before.contains(base))
            .copied()
            .collect();

        // If no new block appeared in unswept, the evacuation target was never
        // allocated (nothing was actually evacuated).  Skip rather than fail.
        if new_blocks.is_empty() {
            return;
        }

        // Each new block that appeared in unswept after the evacuation pass is
        // either the active evacuation target or one of the
        // `filled_evacuation_blocks`.  ALL of them must have at least one
        // marked line; a zero-marked block would be fully recycled by
        // `lazy_sweep_next()`, overwriting live evacuated data.
        for &target_base in &new_blocks {
            let marked = heap
                .unswept_block_marked_lines(target_base)
                .expect("former evacuation target block must be in unswept");

            assert!(
                marked > 0,
                "evacuation target block {:#x} has 0 marked lines after collection: \
                 mark_region_in_block did not search evacuation_target / \
                 filled_evacuation_blocks.  Without the fix in heap.rs, \
                 lazy_sweep_next() will recycle this block and overwrite the \
                 live evacuated data (test119 / monad_utility crash on aarch64).",
                target_base
            );
        }
    }
}
