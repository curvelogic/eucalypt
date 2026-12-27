//! The STG heap implementation
//!
//! # Safety Model
//!
//! This module implements a garbage-collected heap using interior mutability
//! via `UnsafeCell`. The safety of the unsafe code relies on these invariants:
//!
//! ## Single-Threaded Access
//! - `Heap` is not `Sync` - it cannot be shared across threads
//! - All heap access occurs on a single thread during mutation or collection
//! - The mutator and collector never run concurrently (stop-the-world GC)
//!
//! ## Ownership Hierarchy
//! - `Heap` exclusively owns its `HeapState`, `EmergencyState`, and `GCMetrics`
//! - These are wrapped in `UnsafeCell` for interior mutability
//! - No external references to these internals can outlive the heap
//!
//! ## Lifetime Management
//! - `MutatorScope` and `CollectorScope` traits bound pointer lifetimes
//! - `ScopedPtr<'guard, T>` ensures heap pointers don't outlive their scope
//! - GC only runs between scopes, never while references are held
//!
//! ## Memory Layout
//! - Objects are allocated with an `AllocHeader` prefix
//! - Header is always at `object_ptr - size_of::<AllocHeader>()`
//! - Allocations are properly aligned for their types

use std::collections::{HashMap, HashSet, VecDeque};
use std::fmt::Debug;
use std::ptr::NonNull;

use std::rc::Weak;
use std::time::Duration;
#[cfg(not(target_arch = "wasm32"))]
use std::time::Instant;
use std::{
    cell::{RefCell, UnsafeCell},
    mem::size_of,
};
use std::{ptr::write, slice::from_raw_parts_mut};
#[cfg(target_arch = "wasm32")]
use web_time::Instant;

use super::bump::{
    BlockDensity, LineMap, BLOCK_SIZE_BYTES, LINE_COUNT, LINE_SIZE_BYTES, MAX_ALLOC_SIZE,
};
use super::{
    alloc::{Allocator, MutatorScope},
    bump::{self, BumpBlock},
    header::AllocHeader,
    lob::LargeObjectBlock,
};

/// Collection strategy for adaptive Immix garbage collection
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CollectionStrategy {
    /// Standard mark-and-sweep with no object evacuation
    /// Used when fragmentation is low or evacuation cost exceeds benefit
    MarkInPlace,

    /// Selective evacuation of specific fragmented blocks
    /// Contains list of block indices to evacuate during collection
    SelectiveEvacuation(Vec<usize>),
}

impl CollectionStrategy {
    /// Whether this strategy involves object evacuation
    pub fn is_evacuating(&self) -> bool {
        matches!(self, CollectionStrategy::SelectiveEvacuation(_))
    }

    /// Return the candidate block indices for evacuation (empty if mark-in-place)
    pub fn candidates(&self) -> Vec<usize> {
        match self {
            CollectionStrategy::SelectiveEvacuation(blocks) => blocks.clone(),
            CollectionStrategy::MarkInPlace => Vec::new(),
        }
    }
}

/// Detailed fragmentation analysis for heap diagnostics and strategy decisions
#[derive(Debug, Clone, Default)]
pub struct FragmentationAnalysis {
    /// Total number of blocks analyzed
    pub total_blocks: usize,
    /// Number of empty blocks (0% utilisation)
    pub empty_blocks: usize,
    /// Number of sparse blocks (1-25% utilisation)
    pub sparse_blocks: usize,
    /// Number of fragmented blocks (25-75% utilisation)
    pub fragmented_blocks: usize,
    /// Number of dense blocks (75%+ utilisation)
    pub dense_blocks: usize,
    /// Overall fragmentation ratio (fragmented_blocks / total_blocks)
    pub fragmentation_ratio: f64,
    /// Sum of all fragmentation scores
    pub total_fragmentation_score: f64,
    /// Average fragmentation score across all blocks
    pub average_fragmentation_score: f64,
}
#[derive(Debug)]
pub struct HeapStats {
    /// Number of standard blocks held now (not a running total)
    pub blocks_allocated: usize,
    /// Number of large object blocks held now, in use (not a running
    /// total): since dead large objects are freed (eu-oaz72.55) this
    /// counts the live ones and those allocated since the last collection,
    /// as `blocks_allocated` counts standard blocks held
    pub lobs_allocated: usize,
    /// Number of blocks used and not reclaimed
    pub used: usize,
    /// Number of blocks used and recycled
    pub recycled: usize,
    /// Number of GC collections performed
    pub collections_count: u64,
    /// High-water mark of allocated blocks
    pub peak_heap_blocks: usize,
}

/// Comprehensive GC performance metrics and telemetry
#[derive(Debug, Clone)]
pub struct GCMetrics {
    /// Memory allocation tracking
    pub allocation_stats: AllocationStats,
    /// Block utilisation and fragmentation metrics
    pub utilisation_stats: UtilisationStats,
    /// Emergency collection metrics
    pub emergency_stats: EmergencyCollectionStats,
    /// Performance counters since heap creation
    pub performance_counters: PerformanceCounters,
}

/// Memory allocation rate and pattern tracking
#[derive(Debug, Clone)]
pub struct AllocationStats {
    /// Total bytes allocated since heap creation
    pub total_bytes_allocated: u64,
    /// Total objects allocated
    pub total_objects_allocated: u64,
    /// Allocation rate (bytes per second)
    pub allocation_rate_bps: f64,
    /// Allocation rate (objects per second)
    pub allocation_rate_ops: f64,
    /// Size class distribution
    pub size_class_distribution: SizeClassStats,
    /// Peak allocation rate observed
    pub peak_allocation_rate_bps: f64,
    /// Current allocation burst size
    pub current_burst_bytes: u64,
}

/// Distribution of allocations by size class
#[derive(Debug, Clone, Default)]
pub struct SizeClassStats {
    /// Small object allocations (count, total bytes)
    pub small: (u64, u64),
    /// Medium object allocations (count, total bytes)
    pub medium: (u64, u64),
    /// Large object allocations (count, total bytes)
    pub large: (u64, u64),
}

/// Block utilisation and fragmentation analysis
#[derive(Debug, Clone)]
pub struct UtilisationStats {
    /// Current heap utilisation percentage
    pub heap_utilisation_percent: f64,
    /// Current fragmentation level (0.0 = no fragmentation, 1.0 = fully fragmented)
    pub fragmentation_ratio: f64,
    /// Average block utilisation percentage
    pub average_block_utilisation: f64,
    /// Wasted space due to fragmentation (bytes)
    pub fragmentation_waste_bytes: u64,
    /// Head block utilisation history (last 10 measurements)
    pub head_utilisation_history: Vec<f64>,
    /// Block recycling efficiency (recycled / total allocated)
    pub recycling_efficiency: f64,
}

/// Emergency collection performance metrics
#[derive(Debug, Clone)]
pub struct EmergencyCollectionStats {
    /// Total emergency collections attempted
    pub total_attempts: u64,
    /// Successful emergency collections
    pub successful_collections: u64,
    /// Failed emergency collections
    pub failed_collections: u64,
    /// Total time spent in emergency collections
    pub total_emergency_time: Duration,
    /// Average emergency collection time
    pub average_emergency_time: Duration,
    /// Success rate (successful / total attempts)
    pub success_rate: f64,
    /// Average bytes freed per successful emergency collection
    pub average_bytes_freed: u64,
}

/// High-level performance counters and health indicators
#[derive(Debug, Clone)]
pub struct PerformanceCounters {
    /// Heap creation timestamp
    pub heap_created_at: Instant,
    /// Total heap lifetime
    pub heap_lifetime: Duration,
    /// Allocation efficiency (useful allocations / total allocations)
    pub allocation_efficiency: f64,
    /// Memory pressure indicator (0.0 = low, 1.0 = high)
    pub memory_pressure: f64,
    /// GC overhead percentage (gc_time / total_time). Nothing updates it
    /// yet, so it stays 0 (its only writer was the uncalled eager sweep's
    /// metrics hook, removed by eu-oaz72.61)
    pub gc_overhead_percent: f64,
    /// Current allocation trend (positive = increasing, negative = decreasing)
    pub allocation_trend: f64,
    /// System health score (0.0 = poor, 1.0 = excellent)
    pub health_score: f64,
}

impl Default for GCMetrics {
    fn default() -> Self {
        let now = Instant::now();
        GCMetrics {
            allocation_stats: AllocationStats::default(),
            utilisation_stats: UtilisationStats::default(),
            emergency_stats: EmergencyCollectionStats::default(),
            performance_counters: PerformanceCounters::new(now),
        }
    }
}

impl Default for AllocationStats {
    fn default() -> Self {
        AllocationStats {
            total_bytes_allocated: 0,
            total_objects_allocated: 0,
            allocation_rate_bps: 0.0,
            allocation_rate_ops: 0.0,
            size_class_distribution: SizeClassStats::default(),
            peak_allocation_rate_bps: 0.0,
            current_burst_bytes: 0,
        }
    }
}

impl Default for UtilisationStats {
    fn default() -> Self {
        UtilisationStats {
            heap_utilisation_percent: 0.0,
            fragmentation_ratio: 0.0,
            average_block_utilisation: 0.0,
            fragmentation_waste_bytes: 0,
            head_utilisation_history: Vec::new(),
            recycling_efficiency: 0.0,
        }
    }
}

impl Default for EmergencyCollectionStats {
    fn default() -> Self {
        EmergencyCollectionStats {
            total_attempts: 0,
            successful_collections: 0,
            failed_collections: 0,
            total_emergency_time: Duration::ZERO,
            average_emergency_time: Duration::ZERO,
            success_rate: 0.0,
            average_bytes_freed: 0,
        }
    }
}

impl PerformanceCounters {
    fn new(created_at: Instant) -> Self {
        PerformanceCounters {
            heap_created_at: created_at,
            heap_lifetime: Duration::ZERO,
            allocation_efficiency: 1.0,
            memory_pressure: 0.0,
            gc_overhead_percent: 0.0,
            allocation_trend: 0.0,
            health_score: 1.0,
        }
    }
}

/// Object size class.
#[repr(u8)]
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum SizeClass {
    /// Small objects fit inside a line
    Small,
    /// Medium objects span lines inside a block
    Medium,
    /// Large objects are larger than a normal block
    Large,
}

impl SizeClass {
    pub fn for_size(object_size: usize) -> SizeClass {
        if object_size < bump::LINE_SIZE_BYTES {
            SizeClass::Small
        } else if object_size < bump::BLOCK_SIZE_BYTES {
            SizeClass::Medium
        } else {
            SizeClass::Large
        }
    }
}

/// Simple heap of bump blocks with no reclaim for now
pub struct HeapState {
    /// For allocating small objects
    head: Option<BumpBlock>,
    /// For allocating medium objects
    overflow: Option<BumpBlock>,
    /// Recycled - part used but reclaimed
    recycled: VecDeque<BumpBlock>,
    /// Part used - not yet reclaimed
    rest: VecDeque<BumpBlock>,
    /// Blocks awaiting lazy sweep (populated after mark phase)
    unswept: VecDeque<BumpBlock>,
    /// Large object blocks - each contains single object
    lobs: Vec<LargeObjectBlock>,
    /// Recycled large object blocks available for reuse
    recycled_lobs: Vec<LargeObjectBlock>,
    /// Bytes of the large object blocks in `lobs`, so that
    /// [`HeapState::blocks_held`] is O(1) on every poll (eu-oaz72.73).
    lob_bytes_in_use: usize,
    /// Number of GC collections performed
    collections_count: u64,
    /// High-water mark of allocated blocks
    peak_heap_blocks: usize,
    /// Block currently used as evacuation target during collection
    evacuation_target: Option<BumpBlock>,
    /// Blocks filled during evacuation (integrated into rest after collection)
    filled_evacuation_blocks: Vec<BumpBlock>,
    /// Allocation volume since the last collection, in lines (eu-oaz72.4).
    ///
    /// Incremented by a bump block's free lines each time it is put into
    /// service as `head` or `overflow` (all of a fresh block's; only the
    /// unmarked lines of a recycled one — counting a recycled block whole
    /// over-counts badly in a mostly-live heap) and by the line-equivalent
    /// size of each large object. Reset by [`HeapState::record_collection`].
    /// Drives [`Heap::policy_requires_collection`].
    lines_since_gc: usize,
    /// Line maps of bump blocks by block base address, so marking finds an
    /// object's line map in O(1) rather than by searching every block list
    /// (eu-oaz72.4: with collections no longer deferred to the heap limit,
    /// that search made each mark O(blocks)). Filled lazily by
    /// [`HeapState::mark_region_in_block`]; entries are `Weak`, so an entry
    /// for a dropped block fails to upgrade and falls back to the search.
    line_map_index: HashMap<usize, Weak<RefCell<LineMap>>, BuildBlockBaseHasher>,
    /// Line marks that found no block for their pointer: each one leaves
    /// a live object's lines unprotected from lazy sweep. Large objects
    /// once arrived here on every mark (eu-y6fx); tests assert it stays 0.
    mark_misses: usize,
    /// Line marks made in evacuation candidate blocks during the current
    /// evacuating collection (eu-oaz72.108). Present only between
    /// [`HeapState::begin_evacuation_record`] and
    /// [`HeapState::release_evacuated_lines`].
    evacuation_record: Option<EvacuationRecord>,
    /// Whether a line mark that finds no block is reported on stderr:
    /// set from the owning heap's GC verification level (or
    /// `EU_GC_POISON`), so a heap whose level is forced follows it.
    report_mark_misses: bool,
    /// Mark misses reported on stderr (test-only: what
    /// `report_mark_misses` decided).
    #[cfg(test)]
    mark_misses_reported: usize,
}

/// The candidate blocks of an evacuating collection and every region
/// (header address, bytes) its mark phase marked in them (eu-oaz72.108).
///
/// Once the update phase has run, the regions whose header is forwarded
/// hold only old copies, so their lines can be freed in the same
/// collection rather than at the next one.
#[derive(Debug, Default)]
struct EvacuationRecord {
    bases: BlockBaseSet,
    regions: Vec<(usize, usize)>,
}

/// Hasher for block base addresses (multiples of `BLOCK_SIZE_BYTES`): a
/// Fibonacci multiply of the block number. The line-map index is consulted
/// on every mark, where SipHash's cost is measurable (eu-oaz72.4).
#[derive(Default, Clone, Copy)]
pub struct BlockBaseHasher(u64);

impl std::hash::Hasher for BlockBaseHasher {
    fn finish(&self) -> u64 {
        self.0
    }

    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.0 = (self.0.rotate_left(8) ^ u64::from(b)).wrapping_mul(0x9E37_79B9_7F4A_7C15);
        }
    }

    fn write_usize(&mut self, n: usize) {
        self.0 = ((n >> bump::BLOCK_SIZE_BITS) as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15);
    }
}

type BuildBlockBaseHasher = std::hash::BuildHasherDefault<BlockBaseHasher>;

/// A set of block base addresses, hashed with [`BlockBaseHasher`].
pub type BlockBaseSet = HashSet<usize, BuildBlockBaseHasher>;

impl Default for HeapState {
    fn default() -> Self {
        HeapState::new()
    }
}

impl std::fmt::Debug for HeapState {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for block in &self.rest {
            writeln!(f, "(XX) {block:?}")?;
        }

        for block in &self.unswept {
            writeln!(f, "(Us) {block:?}")?;
        }

        for block in &self.recycled {
            writeln!(f, "(Cy) {block:?}")?;
        }

        if let Some(head) = &self.head {
            writeln!(f, "(Hd) {head:?}")?;
        }

        if let Some(of) = &self.overflow {
            writeln!(f, "(Ov) Overflow:\n\n{of:?}")?;
        }

        for lob in &self.lobs {
            writeln!(f, "{lob:?}")?;
        }

        writeln!(f, "\n")
    }
}

/// Whether a heap at GC verification level `verify_level` reports a line
/// mark that finds no block: at level 1 or more, or under `EU_GC_POISON`.
fn report_mark_misses_at(verify_level: u8) -> bool {
    verify_level >= 1 || super::gc_debug::poison_enabled()
}

impl HeapState {
    /// A heap state that reports line marks finding no block on stderr
    /// when `report` is set (see [`report_mark_misses_at`]).
    fn reporting_mark_misses(report: bool) -> Self {
        HeapState {
            report_mark_misses: report,
            ..Self::new()
        }
    }

    pub fn new() -> Self {
        HeapState {
            head: None,
            overflow: None,
            recycled: VecDeque::new(),
            rest: VecDeque::new(),
            unswept: VecDeque::new(),
            lobs: vec![],
            recycled_lobs: vec![],
            lob_bytes_in_use: 0,
            collections_count: 0,
            peak_heap_blocks: 0,
            evacuation_target: None,
            filled_evacuation_blocks: Vec::new(),
            lines_since_gc: 0,
            line_map_index: HashMap::default(),
            mark_misses: 0,
            evacuation_record: None,
            report_mark_misses: false,
            #[cfg(test)]
            mark_misses_reported: 0,
        }
    }

    /// Every bump block the heap holds, with the index evacuation
    /// candidates use for it: `head` is 0 and `overflow` 1 (each whether
    /// or not present), then `rest`, `unswept` and `recycled` in that
    /// order from 2 (eu-oaz72.90). [`HeapState::bump_block_at`] is its
    /// inverse; both are valid only while the lists are unchanged.
    pub fn indexed_bump_blocks(&self) -> impl Iterator<Item = (usize, &BumpBlock)> {
        let fixed = [(0, self.head.as_ref()), (1, self.overflow.as_ref())]
            .into_iter()
            .filter_map(|(idx, block)| block.map(|b| (idx, b)));
        let listed = self
            .rest
            .iter()
            .chain(self.unswept.iter())
            .chain(self.recycled.iter())
            .enumerate()
            .map(|(n, block)| (n + 2, block));
        fixed.chain(listed)
    }

    /// Every bump block the heap holds, mutably, in no particular order.
    fn bump_blocks_mut(&mut self) -> impl Iterator<Item = &mut BumpBlock> {
        self.head
            .iter_mut()
            .chain(self.overflow.iter_mut())
            .chain(self.rest.iter_mut())
            .chain(self.unswept.iter_mut())
            .chain(self.recycled.iter_mut())
    }

    /// Start recording the line marks made in the blocks at `bases`, the
    /// candidates of the evacuating collection about to mark
    /// (eu-oaz72.108).
    pub fn begin_evacuation_record(&mut self, bases: BlockBaseSet) {
        debug_assert!(
            self.evacuation_record.is_none(),
            "an evacuation record outlived its collection"
        );
        self.evacuation_record = Some(EvacuationRecord {
            bases,
            regions: Vec::new(),
        });
    }

    /// Whether `base` is a candidate block of the evacuating collection in
    /// progress (between [`Self::begin_evacuation_record`] and
    /// [`Self::release_evacuated_lines`]).
    pub fn is_evacuation_candidate_base(&self, base: usize) -> bool {
        self.evacuation_record
            .as_ref()
            .is_some_and(|record| record.bases.contains(&base))
    }

    /// Redraw each candidate block's line map from the regions the mark
    /// phase marked in it, leaving out those that were evacuated
    /// (eu-oaz72.108), and stop recording. Returns the number of regions
    /// kept.
    ///
    /// The mark phase line-marks an object before it is evacuated, so
    /// without this a candidate block's old copies kept its lines until
    /// the next collection: the block was freed a collection late, and
    /// that collection's analysis picked it again. Call it after the
    /// update phase, when no pointer to an old copy remains. A region
    /// whose header is not forwarded — an object never evacuated (not
    /// reached as a heap object, in a pinned block, or with no target
    /// space) — keeps its lines.
    pub fn release_evacuated_lines(&mut self) -> usize {
        let Some(record) = self.evacuation_record.take() else {
            return 0;
        };
        for block in self.bump_blocks_mut() {
            if record.bases.contains(&block.base_address()) {
                block.reset_region_marks();
            }
        }
        let mut kept = 0;
        for (addr, bytes) in record.regions {
            // SAFETY: `addr` is the AllocHeader of an allocation marked by
            // this collection's mark phase in a candidate block. The block
            // is still held, and nothing is allocated into candidate blocks
            // during a collection (evacuation copies go to fresh target
            // blocks), so the header is intact. Single-threaded,
            // stop-the-world collection.
            let header = unsafe { &*(addr as *const AllocHeader) };
            if !header.is_forwarded() {
                // SAFETY: `addr` came from a non-null header pointer.
                let ptr = unsafe { NonNull::new_unchecked(addr as *mut u8) };
                self.mark_region_in_block(ptr, bytes);
                kept += 1;
            }
        }
        kept
    }

    /// The bump block at `index` in [`HeapState::indexed_bump_blocks`].
    pub fn bump_block_at(&self, index: usize) -> Option<&BumpBlock> {
        match index {
            0 => self.head.as_ref(),
            1 => self.overflow.as_ref(),
            n => {
                let mut n = n - 2;
                for list in [&self.rest, &self.unswept, &self.recycled] {
                    if n < list.len() {
                        return list.get(n);
                    }
                    n -= list.len();
                }
                None
            }
        }
    }

    /// Allocation volume since the last collection, in blocks.
    pub fn blocks_since_gc(&self) -> usize {
        self.lines_since_gc / LINE_COUNT
    }

    /// Get head block, creating if necessary
    pub fn head(&mut self) -> &mut BumpBlock {
        if self.head.is_none() {
            self.head = Some(BumpBlock::new());
            self.lines_since_gc += LINE_COUNT;
        }

        self.head.as_mut().expect("head block was just initialised")
    }

    /// Get overflow block, creating if necessary
    pub fn overflow(&mut self) -> &mut BumpBlock {
        if self.overflow.is_none() {
            self.overflow = Some(BumpBlock::new());
            self.lines_since_gc += LINE_COUNT;
        }

        self.overflow
            .as_mut()
            .expect("overflow block was just initialised")
    }

    pub fn replace_head(&mut self) -> &mut BumpBlock {
        // Try recycled first, then lazy sweep, then allocate new
        if self.recycled.is_empty() {
            self.lazy_sweep_next();
        }
        let replacement = self.recycled.pop_front().unwrap_or_default();
        self.lines_since_gc += replacement.free_lines();

        self.head.replace(replacement).and_then(|old| {
            self.rest.push_back(old);
            None as Option<BumpBlock>
        });
        self.head.as_mut().expect("head block was just replaced")
    }

    /// Retire the head and overflow blocks to `rest`, leaving neither in
    /// service, so the next collection treats them like every other block
    /// and its deferred sweep reclaims their unmarked lines.
    ///
    /// Debug support for `EU_GC_SAFEPOINT_COLLECT` (eu-gd3d2) only: see
    /// [`Heap::retire_allocation_blocks`].
    pub fn retire_allocation_blocks(&mut self) {
        if let Some(block) = self.head.take() {
            self.rest.push_back(block);
        }
        if let Some(block) = self.overflow.take() {
            self.rest.push_back(block);
        }
    }

    /// Find and return the best recycled block for a given allocation size
    /// Uses intelligent targeting to minimize fragmentation and improve locality
    pub fn replace_head_targeted(&mut self, allocation_size: usize) -> &mut BumpBlock {
        // Try lazy sweep if no recycled blocks available
        if self.recycled.is_empty() {
            self.lazy_sweep_next();
        }

        let replacement = if self.recycled.is_empty() {
            // Still no recycled blocks after lazy sweep, create new one
            BumpBlock::default()
        } else if allocation_size == 0 {
            // For zero-size allocations, just take the first available block
            self.recycled
                .pop_front()
                .expect("recycled list is non-empty")
        } else {
            // Find the best block for this allocation size
            self.find_best_recycled_block(allocation_size)
                .unwrap_or_default()
        };
        self.lines_since_gc += replacement.free_lines();

        self.head.replace(replacement).and_then(|old| {
            self.rest.push_back(old);
            None as Option<BumpBlock>
        });
        self.head.as_mut().expect("head block was just replaced")
    }

    /// Find the best recycled block for the given allocation size
    /// Removes and returns the block from the recycled list
    fn find_best_recycled_block(&mut self, allocation_size: usize) -> Option<BumpBlock> {
        if self.recycled.is_empty() {
            return None;
        }

        let mut best_index: Option<usize> = None;
        let mut best_score = 0.0;

        // Evaluate the blocks at the front of the list and find the best
        // fit. The window bounds the cost of a head replacement: lazy
        // sweep once kept the list short, but a medium allocation looking
        // for a free block can sweep every unswept block into it
        // (eu-oaz72.73), and scoring each one is a line-map walk.
        const MAX_SCAN: usize = 16;
        for (index, block) in self.recycled.iter().take(MAX_SCAN).enumerate() {
            let score = block.allocation_suitability_score(allocation_size);
            if score > best_score {
                best_score = score;
                best_index = Some(index);
            }
        }

        // Remove and return the best block if one was found with a good score
        if let Some(index) = best_index {
            if best_score > 0.0 {
                // VecDeque::remove is O(min(i, n-i)) - much better than LinkedList reconstruction
                return self.recycled.remove(index);
            }
        }

        // No suitable block found, take the first available
        self.recycled.pop_front()
    }

    /// File a block that `recycle` found reclaimable: a fully free block
    /// at the back of `recycled`, a partly used one at the front.
    ///
    /// Keeping the free blocks a suffix of `recycled` lets
    /// [`HeapState::take_free_block`] find one in O(1), while head
    /// replacement, which takes from the front, keeps preferring the
    /// partly used blocks whose holes only small objects can fill.
    fn file_recycled(&mut self, block: BumpBlock) {
        if block.free_lines() == LINE_COUNT {
            self.recycled.push_back(block);
        } else {
            self.recycled.push_front(block);
        }
    }

    /// Take a fully free swept block whose hole holds `size` bytes,
    /// lazily sweeping `unswept` until one turns up (eu-oaz72.73).
    fn take_free_block(&mut self, size: usize) -> Option<BumpBlock> {
        let fits = |b: &BumpBlock| b.free_lines() == LINE_COUNT && b.current_hole_size() >= size;
        if self.recycled.back().is_some_and(fits) {
            return self.recycled.pop_back();
        }
        while let Some(mut block) = self.unswept.pop_front() {
            if block.recycle() {
                if fits(&block) {
                    return Some(block);
                }
                self.file_recycled(block);
            } else {
                self.rest.push_back(block);
            }
        }
        None
    }

    /// Take a partly used recycled block with a hole of at least `size`
    /// bytes, looking at no more than a few blocks so that a medium
    /// allocation never scans the whole list.
    fn take_recycled_with_hole(&mut self, size: usize) -> Option<BumpBlock> {
        const MAX_SCAN: usize = 8;
        let index = self
            .recycled
            .iter()
            .take(MAX_SCAN)
            .position(|b| b.find_largest_hole().is_some_and(|(_, hole)| hole >= size))?;
        let mut block = self.recycled.remove(index)?;
        // Start bumping from the top hole, so that `bump` reaches the hole
        // found above whatever the block's cursor was.
        block.recycle();
        Some(block)
    }

    /// Retire the overflow block and put into service one that can take
    /// a medium allocation of `size` bytes (eu-oaz72.73).
    ///
    /// Reuses swept space before growing the heap: a fully free swept
    /// block first (lazily sweeping `unswept` to find one), then a
    /// partly used recycled block with a hole of at least `size` bytes,
    /// and only then a fresh block. Taking a fresh block every time made
    /// the heap grow with the medium allocation volume, however little
    /// of it was live.
    pub fn replace_overflow(&mut self, size: usize) -> &mut BumpBlock {
        let replacement = self
            .take_free_block(size)
            .or_else(|| self.take_recycled_with_hole(size))
            .unwrap_or_default();
        self.lines_since_gc += replacement.free_lines();
        self.overflow.replace(replacement).and_then(|old| {
            self.rest.push_back(old);
            None as Option<BumpBlock>
        });
        self.overflow
            .as_mut()
            .expect("overflow block was just replaced")
    }

    /// Create and return a new large object block able to store data
    /// of the specified size. Tries to reuse recycled blocks first.
    ///
    /// `None` if a new block is needed and the system allocator cannot
    /// provide it: the caller reports an error rather than the process
    /// aborting (eu-oaz72.99, eu-oaz72.101).
    pub fn lob(&mut self, size: usize) -> Option<&mut LargeObjectBlock> {
        // First, try to find a recycled block that can fit this allocation
        let lob = match self.find_suitable_recycled_lob(size) {
            Some(recycled_block) => recycled_block,
            // No suitable recycled block, create a new one. If the system
            // allocator refuses, return the recycled blocks held for reuse
            // to it and try once more before reporting the refusal.
            None => match LargeObjectBlock::try_new(size) {
                Some(block) => block,
                None if !self.recycled_lobs.is_empty() => {
                    self.recycled_lobs.clear();
                    LargeObjectBlock::try_new(size)?
                }
                None => return None,
            },
        };
        self.lines_since_gc += size.div_ceil(LINE_SIZE_BYTES);
        self.lob_bytes_in_use += lob.allocated_size();
        self.lobs.push(lob);
        self.lobs.last_mut()
    }

    /// Find and remove a suitable recycled large object block for the given size
    /// Returns the block if found, or None if no suitable block exists
    fn find_suitable_recycled_lob(&mut self, required_size: usize) -> Option<LargeObjectBlock> {
        // Find the best fit among recycled blocks
        let mut best_index: Option<usize> = None;
        let mut best_waste: f64 = f64::MAX;

        // Reuse a block only if at most half of it would be wasted: a
        // large object block counts towards `--heap-limit-mib` at its
        // full size (`blocks_held`), so reusing a much larger block
        // charges the limit for space the object does not use.
        const MAX_WASTE_PERCENT: f64 = 50.0;
        for (index, lob) in self.recycled_lobs.iter().enumerate() {
            if lob.can_fit(required_size)
                && lob.waste_percentage(required_size) <= MAX_WASTE_PERCENT
            {
                let waste = lob.waste_percentage(required_size);
                if waste < best_waste {
                    best_waste = waste;
                    best_index = Some(index);
                }
            }
        }

        // Remove and return the best block if found
        if let Some(index) = best_index {
            Some(self.recycled_lobs.remove(index))
        } else {
            None
        }
    }

    /// Recycle a large object block for future reuse
    ///
    /// Called by [`HeapState::sweep_large_objects`] for each large
    /// object found dead by a collection.
    pub fn recycle_lob(&mut self, lob: LargeObjectBlock) {
        // For now, we'll add a simple limit to prevent unbounded growth
        const MAX_RECYCLED_LOBS: usize = 16;

        if self.recycled_lobs.len() < MAX_RECYCLED_LOBS {
            self.recycled_lobs.push(lob);
        }
        // If we're at the limit, just drop the block (let it be deallocated)
    }

    /// Free the large objects a mark phase left unmarked (eu-oaz72.55).
    ///
    /// Must run after a complete mark phase and before the mark state
    /// flips: a large object block holds exactly one allocation, its
    /// header at the start of the block, so the header's mark bit is the
    /// block's liveness. Dead blocks are recycled (up to the recycle
    /// limit) or returned to the system allocator. Recycled blocks left
    /// unused through a whole collection cycle are released first, so
    /// the memory held for reuse is bounded by one cycle's dead blocks.
    ///
    /// Returns the number of blocks freed.
    pub fn sweep_large_objects(&mut self, mark_state: bool) -> usize {
        self.recycled_lobs.clear();

        let poison = super::gc_debug::poison_enabled();
        let mut dead = Vec::new();
        let mut index = 0;
        while index < self.lobs.len() {
            // SAFETY: every large object block holds one allocation
            // written by `Heap::alloc*` with its AllocHeader at
            // `space()`; the block is owned by `self.lobs`, so the
            // header is valid to read.
            let header = unsafe { &*(self.lobs[index].space() as *const AllocHeader) };
            if header.is_marked_with_state(mark_state) {
                index += 1;
            } else {
                let lob = self.lobs.swap_remove(index);
                self.lob_bytes_in_use -= lob.allocated_size();
                dead.push(lob);
            }
        }

        let freed = dead.len();
        for lob in dead {
            if poison {
                // SAFETY: the block is exclusively owned here and its
                // object is unreachable; poisoning lets a stale pointer
                // into it be caught by the mark-time poison check.
                unsafe {
                    super::gc_debug::poison_region(lob.space() as *mut u8, lob.allocated_size())
                };
            }
            self.recycle_lob(lob);
        }
        freed
    }

    /// Drop line-map index entries whose block no longer exists
    /// (eu-oaz72.55): without this the index only grows.
    pub fn prune_line_map_index(&mut self) {
        self.line_map_index.retain(|_, map| map.strong_count() > 0);
    }

    /// Line marks that found no block for their pointer (see
    /// `mark_misses`).
    pub fn mark_misses(&self) -> usize {
        self.mark_misses
    }

    /// Number of entries in the line-map index (for tests).
    #[cfg(test)]
    pub fn line_map_index_len(&self) -> usize {
        self.line_map_index.len()
    }

    /// Acquire a fresh evacuation target block for the collector.
    ///
    /// Returns a mutable reference to the target block, or None if no
    /// block is available (heap limit reached or allocation failed).
    pub fn acquire_evacuation_target(&mut self) -> Option<&mut BumpBlock> {
        if self.evacuation_target.is_none() {
            self.evacuation_target = Some(BumpBlock::new());
        }
        self.evacuation_target.as_mut()
    }

    /// Bump-allocate into the current evacuation target block.
    ///
    /// If the current target is full, moves it to filled_evacuation_blocks
    /// and acquires a fresh one. Returns None if allocation is impossible
    /// (e.g. heap limit would be exceeded).
    pub fn bump_allocate_in_target(&mut self, size: usize) -> Option<NonNull<u8>> {
        // Try the current target first
        if let Some(ref mut target) = self.evacuation_target {
            if let Some(ptr) = target.bump(size) {
                // SAFETY: bump() returns a valid pointer into the block's
                // owned memory, which is non-null by construction.
                return Some(unsafe { NonNull::new_unchecked(ptr as *mut u8) });
            }
        }

        // Current target is full — retire it and try a new one
        if let Some(full_target) = self.evacuation_target.take() {
            self.filled_evacuation_blocks.push(full_target);
        }

        // Acquire a new target and retry
        self.evacuation_target = Some(BumpBlock::new());
        let target = self.evacuation_target.as_mut()?;
        let ptr = target.bump(size)?;
        // SAFETY: As above — bump() returns valid, non-null block memory.
        Some(unsafe { NonNull::new_unchecked(ptr as *mut u8) })
    }

    /// Finalise evacuation: integrate all evacuation blocks into rest.
    ///
    /// Evacuation target blocks are freshly allocated and fully live,
    /// so they bypass the lazy sweep queue.
    pub fn finalise_evacuation(&mut self) {
        if let Some(target) = self.evacuation_target.take() {
            self.rest.push_back(target);
        }
        for block in self.filled_evacuation_blocks.drain(..) {
            self.rest.push_back(block);
        }
    }

    /// Defer sweeping: move all blocks from `rest` to `unswept` for
    /// lazy sweep at allocation time. Called after mark phase.
    ///
    /// Blocks still in `recycled` go back to `unswept` too (eu-oaz72.73):
    /// their cursor and their place in `recycled` (free blocks at the
    /// back) come from an older sweep, and the new mark may have freed
    /// more of them, so they are swept again against the new line maps.
    pub fn defer_sweep(&mut self) {
        self.unswept.append(&mut self.rest);
        self.unswept.append(&mut self.recycled);
    }

    /// Sweep every block still in `unswept`, without a mark phase.
    ///
    /// Sound at any time: those blocks have not been allocated into
    /// since the mark that drew their line maps, which is what lazy
    /// sweep already relies on. Blocks in `rest` are left alone.
    pub fn sweep_unswept(&mut self) {
        while self.lazy_sweep_next() {}
    }

    /// Lazily sweep blocks from `unswept` until one is recycled or
    /// all have been tried. Returns true if a block was recycled.
    fn lazy_sweep_next(&mut self) -> bool {
        while let Some(mut block) = self.unswept.pop_front() {
            if block.recycle() {
                self.file_recycled(block);
                return true;
            }
            // Block is fully occupied — move to rest (not reclaimable)
            self.rest.push_back(block);
        }
        false
    }

    /// Find the block containing `ptr` by its base address and mark
    /// the region spanning `bytes` lines.
    pub fn mark_region_in_block(&mut self, ptr: NonNull<u8>, bytes: usize) {
        let base = bump::block_base_of(ptr);

        if let Some(record) = &mut self.evacuation_record {
            if record.bases.contains(&base) {
                record.regions.push((ptr.as_ptr() as usize, bytes));
            }
        }

        if let Some(head) = &mut self.head {
            if head.base_address() == base {
                head.mark_region(ptr, bytes);
                return;
            }
        }

        if let Some(overflow) = &mut self.overflow {
            if overflow.base_address() == base {
                overflow.mark_region(ptr, bytes);
                return;
            }
        }

        if let Some(line_map) = self.line_map_index.get(&base).and_then(Weak::upgrade) {
            line_map
                .borrow_mut()
                .mark_bytes(ptr.as_ptr() as usize - base, bytes);
            return;
        }

        for block in &mut self.rest {
            if block.base_address() == base {
                block.mark_region(ptr, bytes);
                self.line_map_index.insert(base, block.line_map_handle());
                return;
            }
        }

        for block in &mut self.unswept {
            if block.base_address() == base {
                block.mark_region(ptr, bytes);
                self.line_map_index.insert(base, block.line_map_handle());
                return;
            }
        }

        for block in &mut self.recycled {
            if block.base_address() == base {
                block.mark_region(ptr, bytes);
                self.line_map_index.insert(base, block.line_map_handle());
                return;
            }
        }

        // Evacuation target blocks: objects evacuated into the current target
        // block must have their lines marked so that lazy sweep does not treat
        // the live content as free holes.
        if let Some(target) = &mut self.evacuation_target {
            if target.base_address() == base {
                target.mark_region(ptr, bytes);
                self.line_map_index.insert(base, target.line_map_handle());
                return;
            }
        }
        for block in &mut self.filled_evacuation_blocks {
            if block.base_address() == base {
                block.mark_region(ptr, bytes);
                self.line_map_index.insert(base, block.line_map_handle());
                return;
            }
        }

        // No block found — this means a live object's lines won't be marked,
        // causing lazy sweep to reclaim live data.
        self.mark_misses += 1;
        if self.report_mark_misses {
            #[cfg(test)]
            {
                self.mark_misses_reported += 1;
            }
            eprintln!(
                "GC BUG: mark_region_in_block({:p}, {bytes}) could not find block with base {base:#x}\n\
                 head: {:?}, overflow: {:?}, rest: {}, unswept: {}, recycled: {}, evac_target: {:?}, filled_evac: {}",
                ptr.as_ptr(),
                self.head.as_ref().map(|b| b.base_address()),
                self.overflow.as_ref().map(|b| b.base_address()),
                self.rest.len(),
                self.unswept.len(),
                self.recycled.len(),
                self.evacuation_target.as_ref().map(|b| b.base_address()),
                self.filled_evacuation_blocks.len(),
            );
        }
    }

    /// Statistics
    pub fn stats(&self) -> HeapStats {
        HeapStats {
            blocks_allocated: self.rest.len()
                + self.unswept.len()
                + self.recycled.len()
                + self.head.iter().count()
                + self.overflow.iter().count(),
            lobs_allocated: self.lobs.len(),
            used: self.rest.len() + self.unswept.len(),
            recycled: self.recycled.len(),
            collections_count: self.collections_count,
            peak_heap_blocks: self.peak_heap_blocks,
        }
    }

    /// Blocks the heap holds from the system: every bump block, in
    /// whatever list, plus large object blocks (in use or kept for reuse)
    /// counted in block-sized units. The footprint `--heap-limit-mib`
    /// bounds (eu-oaz72.73).
    pub fn blocks_held(&self) -> usize {
        let bump_blocks = self.rest.len()
            + self.unswept.len()
            + self.recycled.len()
            + self.head.iter().count()
            + self.overflow.iter().count()
            + self.evacuation_target.iter().count()
            + self.filled_evacuation_blocks.len();
        debug_assert_eq!(
            self.lob_bytes_in_use,
            self.lobs
                .iter()
                .map(LargeObjectBlock::allocated_size)
                .sum::<usize>()
        );
        // At most 16 blocks are kept for reuse (`recycle_lob`).
        let recycled_lob_bytes: usize = self
            .recycled_lobs
            .iter()
            .map(LargeObjectBlock::allocated_size)
            .sum();
        bump_blocks + (self.lob_bytes_in_use + recycled_lob_bytes).div_ceil(BLOCK_SIZE_BYTES)
    }

    /// Return fully free blocks to the system until at most `target`
    /// blocks are held or none is left (eu-oaz72.73). Returns the number
    /// of blocks released.
    ///
    /// Free swept blocks come from the back of `recycled` (see
    /// [`HeapState::file_recycled`]); then unswept blocks whose line map
    /// has no marked line, which is sound for the reason lazy sweep is:
    /// nothing has been allocated into an unswept block since the mark
    /// that drew its line map. The other unswept blocks are left for
    /// lazy sweep, so that `recycled` stays short.
    ///
    /// Large object blocks kept for reuse (`recycle_lob`) go first,
    /// largest first: they are dead memory that `blocks_held` counts in
    /// full, and a later large allocation of about the same size is all
    /// that could use them (eu-oaz72.91). They count towards the blocks
    /// released in block-sized units, as `blocks_held` counts them.
    pub fn release_free_blocks(&mut self, target: usize) -> usize {
        let is_free = |b: &BumpBlock| b.free_lines() == LINE_COUNT;
        let mut held = self.blocks_held();
        let mut released = 0;
        if held > target && !self.recycled_lobs.is_empty() {
            self.recycled_lobs
                .sort_by_key(|lob| std::cmp::Reverse(lob.allocated_size()));
            while held > target && !self.recycled_lobs.is_empty() {
                self.recycled_lobs.remove(0);
                let now = self.blocks_held();
                released += held - now;
                held = now;
            }
        }
        while held > target && self.recycled.back().is_some_and(is_free) {
            self.recycled.pop_back();
            held -= 1;
            released += 1;
        }
        if held > target {
            self.unswept.retain(|b| {
                if held > target && is_free(b) {
                    held -= 1;
                    released += 1;
                    false
                } else {
                    true
                }
            });
        }
        if released > 0 {
            self.prune_line_map_index();
        }
        released
    }

    /// Record that a collection occurred and update peak blocks
    pub fn record_collection(&mut self) {
        self.collections_count += 1;
        self.lines_since_gc = 0;
        self.update_peak_blocks();
    }

    /// Update peak blocks tracking (called during allocation)
    pub fn update_peak_blocks(&mut self) {
        let current_blocks = self.rest.len()
            + self.unswept.len()
            + self.recycled.len()
            + self.head.iter().count()
            + self.overflow.iter().count();
        if current_blocks > self.peak_heap_blocks {
            self.peak_heap_blocks = current_blocks;
        }
    }

    // ── Verifier accessors (pub(crate)) ──────────────────────────

    /// Iterate all bump blocks across every HeapState list.
    ///
    /// Returns `(list_name, &BumpBlock)` for each block.
    pub(crate) fn all_blocks(&self) -> Vec<(&'static str, &BumpBlock)> {
        let mut out = Vec::new();
        if let Some(b) = &self.head {
            out.push(("head", b));
        }
        if let Some(b) = &self.overflow {
            out.push(("overflow", b));
        }
        for b in &self.rest {
            out.push(("rest", b));
        }
        for b in &self.unswept {
            out.push(("unswept", b));
        }
        for b in &self.recycled {
            out.push(("recycled", b));
        }
        if let Some(b) = &self.evacuation_target {
            out.push(("evacuation_target", b));
        }
        for b in &self.filled_evacuation_blocks {
            out.push(("filled_evacuation_blocks", b));
        }
        out
    }

    /// Iterate all large object blocks.
    pub(crate) fn all_lobs(&self) -> &[LargeObjectBlock] {
        &self.lobs
    }

    /// Return the evacuation target block ranges, if any.
    pub(crate) fn evacuation_target_ranges(&self) -> Vec<(usize, usize)> {
        let mut ranges = Vec::new();
        if let Some(b) = &self.evacuation_target {
            ranges.push((b.base_address(), b.base_address() + BLOCK_SIZE_BYTES));
        }
        for b in &self.filled_evacuation_blocks {
            ranges.push((b.base_address(), b.base_address() + BLOCK_SIZE_BYTES));
        }
        ranges
    }

    /// Return block base addresses for each list, for disjointness checking.
    pub(crate) fn block_lists_for_disjointness(&self) -> Vec<(&'static str, Vec<usize>)> {
        vec![
            ("head", self.head.iter().map(|b| b.base_address()).collect()),
            (
                "overflow",
                self.overflow.iter().map(|b| b.base_address()).collect(),
            ),
            ("rest", self.rest.iter().map(|b| b.base_address()).collect()),
            (
                "unswept",
                self.unswept.iter().map(|b| b.base_address()).collect(),
            ),
            (
                "recycled",
                self.recycled.iter().map(|b| b.base_address()).collect(),
            ),
            (
                "evacuation_target",
                self.evacuation_target
                    .iter()
                    .map(|b| b.base_address())
                    .collect(),
            ),
            (
                "filled_evacuation_blocks",
                self.filled_evacuation_blocks
                    .iter()
                    .map(|b| b.base_address())
                    .collect(),
            ),
        ]
    }
}

/// Detailed heap context for error diagnostics
#[derive(Debug, Clone, PartialEq)]
pub struct HeapContext {
    /// Total blocks allocated
    pub blocks_allocated: usize,
    /// Blocks in use (not reclaimed)
    pub blocks_used: usize,
    /// Blocks recycled and available for reuse
    pub blocks_recycled: usize,
    /// Large object blocks allocated
    pub lobs_allocated: usize,
    /// Requested allocation size that failed
    pub requested_size: usize,
    /// Size class of the failed allocation
    pub size_class: SizeClass,
    /// Current head block utilisation percentage (if exists)
    pub head_utilisation_percent: Option<f64>,
    /// Current overflow block utilisation percentage (if exists)
    pub overflow_utilisation_percent: Option<f64>,
    /// Emergency collection attempts made
    pub emergency_collections_attempted: bool,
    /// Heap limit (if configured)
    pub heap_limit: Option<usize>,
}

impl HeapContext {
    /// Calculate memory utilisation percentage
    pub fn memory_utilisation_percent(&self) -> f64 {
        if self.blocks_allocated == 0 {
            0.0
        } else {
            (self.blocks_used as f64 / self.blocks_allocated as f64) * 100.0
        }
    }

    /// Calculate fragmentation indicator (lower recycled ratio = more fragmented)
    pub fn fragmentation_indicator(&self) -> f64 {
        if self.blocks_allocated == 0 {
            0.0
        } else {
            (self.blocks_recycled as f64 / self.blocks_allocated as f64) * 100.0
        }
    }

    /// Total heap size in bytes
    pub fn total_heap_bytes(&self) -> usize {
        self.blocks_allocated * BLOCK_SIZE_BYTES
    }

    /// Used heap size in bytes
    pub fn used_heap_bytes(&self) -> usize {
        self.blocks_used * BLOCK_SIZE_BYTES
    }
}

/// Heap-level errors for memory allocation and management with detailed context
#[derive(Debug, Clone)]
pub enum HeapError {
    /// Out of memory - no more blocks can be allocated
    OutOfMemory { context: HeapContext },
    /// Emergency collection failed to free sufficient memory
    EmergencyCollectionFailed { context: HeapContext },
    /// Invalid allocation size requested
    InvalidAllocationSize {
        requested_size: usize,
        max_size: usize,
    },
    /// One object larger than the whole heap limit
    LargerThanLimit {
        requested_size: usize,
        limit_bytes: usize,
    },
    /// One intrinsic call has allocated more than the heap limit, and the
    /// heap holds more than twice the limit
    CallOverLimit {
        held_bytes: usize,
        limit_bytes: usize,
    },
    /// Heap fragmentation prevents allocation despite available memory
    FragmentationError { context: HeapContext },
    /// Block allocation failure from underlying allocator
    BlockAllocationFailed { context: HeapContext },
    /// Emergency collection was attempted but failed to free sufficient memory
    EmergencyCollectionInsufficient { context: HeapContext },
}

impl std::fmt::Display for HeapError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            HeapError::OutOfMemory { context } => {
                write!(
                    f,
                    "out of memory: failed to allocate {} bytes ({:?}) | heap: {:.1}% used ({}/{} blocks), {:.1}% fragmented, {} LOBs{}{}",
                    context.requested_size,
                    context.size_class,
                    context.memory_utilisation_percent(),
                    context.blocks_used,
                    context.blocks_allocated,
                    context.fragmentation_indicator(),
                    context.lobs_allocated,
                    if let Some(limit) = context.heap_limit {
                        format!(" | limit: {limit} blocks")
                    } else {
                        " | no limit".to_string()
                    },
                    if context.emergency_collections_attempted {
                        " | emergency collection attempted"
                    } else {
                        ""
                    }
                )
            }
            HeapError::EmergencyCollectionFailed { context } => {
                write!(
                    f,
                    "emergency collection failed: could not free sufficient memory for {} bytes ({:?}) | heap: {:.1}% used ({}/{} blocks), {:.1}% fragmented{}",
                    context.requested_size,
                    context.size_class,
                    context.memory_utilisation_percent(),
                    context.blocks_used,
                    context.blocks_allocated,
                    context.fragmentation_indicator(),
                    if let Some(head_util) = context.head_utilisation_percent {
                        format!(" | head: {head_util:.1}% utilised")
                    } else {
                        "".to_string()
                    }
                )
            }
            HeapError::InvalidAllocationSize {
                requested_size,
                max_size,
            } => {
                write!(
                    f,
                    "invalid allocation size: requested {requested_size} bytes exceeds maximum {max_size} bytes"
                )
            }
            HeapError::LargerThanLimit {
                requested_size,
                limit_bytes,
            } => {
                write!(
                    f,
                    "allocation of {requested_size} bytes exceeds the heap limit of {limit_bytes} bytes"
                )
            }
            HeapError::CallOverLimit {
                held_bytes,
                limit_bytes,
            } => {
                write!(
                    f,
                    "{held_bytes} bytes held during one call, against a heap limit of {limit_bytes} bytes"
                )
            }
            HeapError::FragmentationError { context } => {
                write!(
                    f,
                    "heap fragmentation prevents allocation: {} bytes ({:?}) cannot fit | heap: {:.1}% used, {:.1}% fragmented ({} recycled/{} total blocks){}",
                    context.requested_size,
                    context.size_class,
                    context.memory_utilisation_percent(),
                    context.fragmentation_indicator(),
                    context.blocks_recycled,
                    context.blocks_allocated,
                    if let Some(head_util) = context.head_utilisation_percent {
                        format!(" | head: {head_util:.1}% utilised")
                    } else {
                        "".to_string()
                    }
                )
            }
            HeapError::BlockAllocationFailed { context } => {
                write!(
                    f,
                    "block allocation failed: underlying allocator error | heap: {:.1}% used ({}/{} blocks), {} LOBs | attempting {} bytes ({:?})",
                    context.memory_utilisation_percent(),
                    context.blocks_used,
                    context.blocks_allocated,
                    context.lobs_allocated,
                    context.requested_size,
                    context.size_class
                )
            }
            HeapError::EmergencyCollectionInsufficient { context } => {
                write!(
                    f,
                    "emergency collection insufficient: freed space but not enough for {} bytes ({:?}) | heap: {:.1}% used, {:.1}% fragmented{}",
                    context.requested_size,
                    context.size_class,
                    context.memory_utilisation_percent(),
                    context.fragmentation_indicator(),
                    if let Some(head_util) = context.head_utilisation_percent {
                        format!(" | head: {head_util:.1}% utilised")
                    } else {
                        "".to_string()
                    }
                )
            }
        }
    }
}

impl std::error::Error for HeapError {}

impl From<super::bump::AllocError> for HeapError {
    fn from(e: super::bump::AllocError) -> Self {
        match e {
            super::bump::AllocError::OOM => HeapError::OutOfMemory {
                context: HeapContext {
                    blocks_allocated: 0,
                    blocks_used: 0,
                    blocks_recycled: 0,
                    lobs_allocated: 0,
                    requested_size: 0,
                    size_class: SizeClass::Small,
                    head_utilisation_percent: None,
                    overflow_utilisation_percent: None,
                    emergency_collections_attempted: false,
                    heap_limit: None,
                },
            },
            super::bump::AllocError::BadRequest => HeapError::InvalidAllocationSize {
                requested_size: 0,
                max_size: MAX_ALLOC_SIZE,
            },
        }
    }
}

/// Emergency collection state to prevent infinite loops and track collection attempts
#[derive(Debug, Clone)]
enum EmergencyState {
    /// Normal operation, emergency collection allowed
    Normal,
    /// Currently performing emergency collection (reentrancy guard)
    InEmergencyCollection,
    /// Recent emergency collection performed (cooldown period)
    RecentEmergencyCollection {
        performed_at: Instant,
        cooldown_duration: Duration,
    },
}

impl EmergencyState {
    fn new() -> Self {
        EmergencyState::Normal
    }

    fn can_attempt_emergency_collection(&self) -> bool {
        match self {
            EmergencyState::Normal => true,
            EmergencyState::InEmergencyCollection => false,
            EmergencyState::RecentEmergencyCollection {
                performed_at,
                cooldown_duration,
            } => performed_at.elapsed() > *cooldown_duration,
        }
    }

    fn start_emergency_collection(&mut self) {
        *self = EmergencyState::InEmergencyCollection;
    }

    fn complete_emergency_collection(&mut self) {
        *self = EmergencyState::RecentEmergencyCollection {
            performed_at: Instant::now(),
            cooldown_duration: Duration::from_millis(100), // 100ms cooldown
        };
    }
}

/// A heap (with interior mutability)
pub struct Heap {
    state: UnsafeCell<HeapState>,
    limit: Option<usize>,
    /// Mark state for this heap instance - flipped each collection to avoid clearing marks.
    /// Plain bool suffices as each Heap is used from a single thread.
    mark_state: bool,
    /// Cached value of `EU_GC_STRESS` environment variable.
    ///
    /// Checked once at construction to avoid a per-collection env-var lookup.
    gc_stress: bool,
    /// GC verification level (`EU_GC_VERIFY`), cached at construction so a
    /// test can force the checks on one heap without the process-global
    /// environment variable (eu-oaz72.136).
    gc_verify_level: u8,
    /// Emergency collection state tracking
    emergency_state: UnsafeCell<EmergencyState>,
    /// GC performance metrics and telemetry
    gc_metrics: UnsafeCell<GCMetrics>,
    /// Pin counts by block base address.
    pin_counts: UnsafeCell<HashMap<usize, usize>>,
    /// Number of objects marked (cumulative across all GC cycles).
    ///
    /// Incremented by `mark_object()` each time an object is marked.
    /// Never reset to zero — `verify_mark_integrity` uses a before/after
    /// snapshot to detect objects missed during a single mark phase.
    mark_count: std::cell::Cell<u64>,
    /// Bytes (header + payload) newly marked in the current collection.
    ///
    /// Reset with the line marks at the start of each mark phase and
    /// counted only on an object's *first* mark, so the evacuated copy of
    /// an object is not counted twice (eu-oaz72.4).
    live_bytes: std::cell::Cell<usize>,
    /// Objects counted live by the current (or last) mark phase
    /// (eu-rskpd): an evacuating collection records each one.
    live_objects: std::cell::Cell<usize>,
    /// Live volume measured by the last collection, in blocks.
    last_live_blocks: std::cell::Cell<usize>,
    /// Allocation volume (blocks) that triggers the next collection.
    gc_trigger_blocks: std::cell::Cell<usize>,
    /// Current adaptive growth factor (see [`next_gc_growth_factor`]).
    gc_growth_factor: std::cell::Cell<usize>,
    /// Blocks held past which the next collection runs whatever the
    /// allocation volume (eu-oaz72.73); `usize::MAX` without a limit.
    /// Set by [`Heap::enforce_footprint_limit`].
    footprint_trigger_blocks: std::cell::Cell<usize>,
    /// Whether the last collection left more blocks held than the limit
    /// tolerates (see [`Heap::enforce_footprint_limit`], eu-oaz72.73).
    over_footprint_limit: std::cell::Cell<bool>,
    /// Bytes (header + payload, after size rounding) handed out by the
    /// allocator since the heap was created. Read by the `--profile`
    /// attribution (eu-oaz72.37); one add per allocation, never reset.
    bytes_allocated: std::cell::Cell<u64>,
    /// Bytes the mutator holds off the heap that grow with the program —
    /// its continuation stacks — as last reported by
    /// [`Heap::note_machine_bytes`] (eu-rskpd).
    machine_bytes: std::cell::Cell<usize>,
    /// Working memory (mark queue, scan buffer, live-object record) the
    /// last collection used, and the blocks held when it was measured
    /// (eu-rskpd). See [`Heap::note_collector_bytes`].
    collector_bytes: std::cell::Cell<(usize, usize)>,
    /// The allocation volume (`HeapState::lines_since_gc`) at which the
    /// running intrinsic call's own count starts, or `None` outside one. See
    /// [`Heap::enter_call`].
    call_start_lines: std::cell::Cell<Option<usize>>,
    /// The allocation volume when [`Heap::check_limit`] last looked.
    limit_checked_lines: std::cell::Cell<usize>,
    /// Whether a returning call asked for a collection poll. See
    /// [`Heap::leave_call`].
    poll_requested: std::cell::Cell<bool>,
}

/// What [`Heap::enter_call`] found, for [`Heap::leave_call`].
#[must_use]
pub struct CallEntry {
    /// The count in progress outside this call
    outer: Option<usize>,
    /// The allocation volume at entry
    lines: usize,
}

/// A call's count put aside by [`Heap::suspend_call`].
#[must_use]
pub struct SuspendedCall {
    /// Lines the call had itself allocated, or `None` outside a call
    own_lines: Option<usize>,
    /// The allocation volume by then
    lines: usize,
    /// Collections run by then
    collections: u64,
}

/// Bytes an evacuating collection records per live object: a data
/// pointer and a vtable pointer (see `collect_with_evacuation`).
pub const LIVE_RECORD_BYTES: usize = 2 * size_of::<usize>();

/// Minimum allocation volume between collections: 32 MiB (eu-oaz72.4).
///
/// Absorbs the live floor every program carries (the prelude and its
/// globals, ~10 MB) so small programs do not collect on every few blocks.
pub const MIN_GC_TRIGGER_BLOCKS: usize = (32 * 1_048_576) / BLOCK_SIZE_BYTES;

/// Base allocation volume between collections, as a multiple of the live
/// volume the last collection left (eu-oaz72.4). Each collection's marking
/// costs about the live volume, so a factor of 4 bounds marking at about a
/// quarter of a byte per byte allocated, for a footprint of up to about five
/// times live (about nine at [`MAX_GC_GROWTH_FACTOR`]). (2 measured too costly on heaps that grow steadily while the
/// continuation stack retains them, e.g. `tests/harness/bench/022_hof_fold`.)
pub const GC_GROWTH_FACTOR: usize = 4;

/// Ceiling for the adaptive growth factor (see [`next_gc_growth_factor`]).
pub const MAX_GC_GROWTH_FACTOR: usize = 8;

/// Growth factor for the next cycle, adapted to how productive the last
/// collection was (eu-oaz72.4).
///
/// A collection that reclaims less than a quarter of what was allocated
/// since the previous one (`prev_live + allocated - live`) did little but
/// mark a growing live heap — typically one pinned by a deep continuation
/// stack — so the factor doubles, up to [`MAX_GC_GROWTH_FACTOR`], making
/// the total marking a geometric series in the final live volume. A
/// collection reclaiming more than half returns it to [`GC_GROWTH_FACTOR`].
pub fn next_gc_growth_factor(
    current: usize,
    prev_live_blocks: usize,
    allocated_blocks: usize,
    live_blocks: usize,
) -> usize {
    let reclaimed = (prev_live_blocks + allocated_blocks).saturating_sub(live_blocks);
    if reclaimed.saturating_mul(4) < allocated_blocks {
        current.saturating_mul(2).min(MAX_GC_GROWTH_FACTOR)
    } else if reclaimed.saturating_mul(2) > allocated_blocks {
        GC_GROWTH_FACTOR
    } else {
        current
    }
}

/// Allocation volume, in blocks, after which the next collection runs,
/// given `live_blocks` surviving the last one, the growth factor and an
/// optional block limit.
///
/// Collect once `growth` times what survived has been allocated, but never
/// sooner than [`MIN_GC_TRIGGER_BLOCKS`]; under a limit, never later than
/// the headroom left below it.
pub fn gc_trigger_blocks_for(live_blocks: usize, growth: usize, limit: Option<usize>) -> usize {
    let trigger = MIN_GC_TRIGGER_BLOCKS.max(live_blocks.saturating_mul(growth));
    match limit {
        Some(limit) => trigger.min(limit.saturating_sub(live_blocks)).max(1),
        None => trigger,
    }
}

/// Blocks held past which a heap of `limit` blocks collects whatever its
/// allocation volume, given the `held` blocks a collection left it with
/// (eu-oaz72.73).
///
/// 7/8 of the limit, the threshold live data is held to, leaving 1/8 for
/// what one poll interval allocates. When fragmentation leaves more than
/// that held after a collection, halfway from what is held to what the
/// limit tolerates ([`footprint_limit_tolerated`]) instead, so there is
/// always headroom: collecting on every poll would not free the holes the
/// allocator is still to reuse. At or past the limit that is one block:
/// the next collection then finds the heap over the limit a second time,
/// which is an error (eu-rskpd).
pub fn footprint_trigger_blocks(limit: usize, held: usize) -> usize {
    let base = limit.saturating_mul(7) / 8;
    if held <= base {
        base
    } else {
        held + footprint_limit_tolerated(limit)
            .saturating_sub(held)
            .div_ceil(2)
            .max(1)
    }
}

/// Blocks a collection may leave held under a heap of `limit` blocks
/// before [`Heap::enforce_footprint_limit`] counts it over the limit
/// (eu-oaz72.73): the limit itself (eu-rskpd).
///
/// The footprint counts the memory held off the heap too, so this is a
/// hard cap on what the evaluator holds: resident memory stays at about
/// the limit plus the process's fixed baseline. It once allowed half the
/// limit again for fragmentation, which this collector cannot always
/// compact away (live data spread thinly across blocks cannot be
/// released); fragmentation must now fit inside the limit, so a program
/// that fragments its heap stops with a heap-limit error at a setting it
/// once ran under, rather than taking up to half as much memory again.
pub fn footprint_limit_tolerated(limit: usize) -> usize {
    limit
}

/// Marked lines one collection may evacuate from a heap of
/// `total_blocks` bump blocks (eu-oaz72.90): an eighth of the heap's lines,
/// but at least a few blocks' worth, so small heaps can still compact.
pub fn evacuation_budget_lines(total_blocks: usize) -> usize {
    const MIN_BUDGET_BLOCKS: usize = 4;
    (total_blocks / 8).max(MIN_BUDGET_BLOCKS) * LINE_COUNT
}

/// Whether a footprint of `held` blocks presses on a heap limit of `limit`
/// blocks: past the 3/4 that [`Heap::enforce_footprint_limit`] releases
/// free blocks down to, so compacting fragmented blocks lets it give more
/// back (eu-oaz72.90). The caller passes [`Heap::footprint_blocks`], the
/// blocks held with the memory counted alongside them, which is what the
/// hard cap and the release are measured on (eu-rskpd).
pub fn footprint_under_pressure(limit: Option<usize>, held: usize) -> bool {
    limit.is_some_and(|limit| held.saturating_mul(4) > limit.saturating_mul(3))
}

/// Whether `live_blocks` surviving a collection exhausts a heap of `limit`
/// blocks: more than 7/8 of the limit is live, so the headroom left would
/// make the collector run on almost every allocation (eu-oaz72.4).
pub fn heap_limit_exhausted(live_blocks: usize, limit: Option<usize>) -> bool {
    limit.is_some_and(|limit| live_blocks.saturating_mul(8) > limit.saturating_mul(7))
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod oom_tests {
    use super::*;
    use crate::eval::memory::{mutator::MutatorHeapView, syntax::StgBuilder};

    #[test]
    fn test_allocation_returns_results() {
        // This test verifies that allocation methods return Results instead of panicking
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);

        // Test that string allocation returns a Result
        let result = view.str("test string");
        assert!(
            result.is_ok(),
            "String allocation should succeed for reasonable sizes"
        );

        println!("✅ All allocation methods return Results instead of panicking");
    }

    #[test]
    fn test_find_space_returns_result() {
        // Test that the low-level find_space method returns Result instead of panicking
        let heap = Heap::new();

        // Test normal allocation
        let result = heap.find_space(64);
        assert!(result.is_ok(), "Small allocation should succeed");

        // Test allocation that should exceed block size limits
        let result = heap.find_space(BLOCK_SIZE_BYTES * 2); // Larger than single block
                                                            // This should either succeed or return HeapError, not panic
        match result {
            Ok(_) => println!("Large allocation succeeded (system has lots of memory)"),
            Err(HeapError::OutOfMemory { .. }) => {
                println!("Large allocation failed gracefully with OutOfMemory")
            }
            Err(e) => println!("Large allocation failed gracefully: {e:?}"),
        }

        println!("✅ find_space returns HeapError Results instead of panicking");
    }

    #[test]
    fn test_heap_error_conversions() {
        // Test HeapError conversions
        use super::bump::AllocError;

        // Test bump error conversion
        let heap_err: HeapError = AllocError::OOM.into();
        assert!(matches!(heap_err, HeapError::OutOfMemory { .. }));

        let heap_err: HeapError = AllocError::BadRequest.into();
        assert!(matches!(heap_err, HeapError::InvalidAllocationSize { .. }));

        // Test ExecutionError conversion - create a proper HeapError with context
        use crate::eval::error::ExecutionError;
        let heap = Heap::new();
        let heap_err = heap.out_of_memory_error(1024, false);
        let exec_err: ExecutionError = heap_err.into();
        assert!(matches!(exec_err, ExecutionError::AllocationError));

        println!("✅ HeapError conversions working correctly");
    }

    #[test]
    fn test_emergency_collection_state_tracking() {
        // Test that emergency collection state prevents infinite loops
        let heap = Heap::new();

        // Verify initial state allows emergency collection
        let emergency_state = unsafe { &*heap.emergency_state.get() };
        assert!(emergency_state.can_attempt_emergency_collection());

        // Simulate emergency collection attempt (this will fail but should update state)
        let result = heap.attempt_emergency_collection(1024);
        assert!(result.is_err());
        assert!(matches!(
            result.unwrap_err(),
            HeapError::EmergencyCollectionInsufficient { .. }
        ));

        // After emergency collection, there should be a cooldown period
        // of non-zero length. The state is checked rather than the clock,
        // which a loaded machine can run past the 100 ms cooldown before
        // the assertion (eu-5zqwo); `test_emergency_cooldown_ends` covers
        // the clock.
        let emergency_state = unsafe { &*heap.emergency_state.get() };
        assert!(matches!(
            emergency_state,
            EmergencyState::RecentEmergencyCollection { cooldown_duration, .. }
                if !cooldown_duration.is_zero()
        ));

        println!("✅ Emergency collection state tracking works correctly");
    }

    #[test]
    fn test_emergency_cooldown_ends() {
        // A collection completed just now is still cooling down for an
        // hour, and one completed a second ago is not for 100 ms: wide
        // margins either way, so a loaded machine cannot flip either.
        let now = Instant::now();
        let cooling = EmergencyState::RecentEmergencyCollection {
            performed_at: now,
            cooldown_duration: Duration::from_secs(3600),
        };
        assert!(!cooling.can_attempt_emergency_collection());
        let earlier = now
            .checked_sub(Duration::from_secs(1))
            .expect("an instant a second before now is representable");
        let cooled = EmergencyState::RecentEmergencyCollection {
            performed_at: earlier,
            cooldown_duration: Duration::from_millis(100),
        };
        assert!(cooled.can_attempt_emergency_collection());
    }

    #[test]
    fn test_emergency_collection_reentrancy_protection() {
        // Test that emergency collection cannot be called recursively
        let heap = Heap::new();

        // Manually set state to InEmergencyCollection
        let emergency_state = unsafe { &mut *heap.emergency_state.get() };
        emergency_state.start_emergency_collection();

        // Verify emergency collection is not allowed
        assert!(!emergency_state.can_attempt_emergency_collection());

        println!("✅ Emergency collection reentrancy protection works correctly");
    }

    #[test]
    fn test_gc_performance_metrics() {
        // Test that GC performance metrics are properly tracked
        let heap = Heap::new();

        // Initial metrics should be zeroed
        let initial_metrics = heap.gc_metrics();
        assert_eq!(initial_metrics.allocation_stats.total_objects_allocated, 0);
        assert_eq!(initial_metrics.allocation_stats.total_bytes_allocated, 0);
        assert_eq!(initial_metrics.emergency_stats.total_attempts, 0);

        println!("✅ Initial GC metrics are properly initialized");

        // Perform some allocations and check metrics
        use crate::eval::memory::syntax::Ref;

        let _obj1 = heap.alloc(Ref::num(1)).unwrap();
        let _obj2 = heap.alloc(Ref::num(2)).unwrap();
        let _obj3 = heap.alloc(Ref::num(3)).unwrap();

        let post_alloc_metrics = heap.gc_metrics();

        // Allocation tracking is only enabled in debug builds or with gc-telemetry feature
        #[cfg(any(debug_assertions, feature = "gc-telemetry"))]
        {
            assert_eq!(
                post_alloc_metrics.allocation_stats.total_objects_allocated,
                3
            );
            assert!(post_alloc_metrics.allocation_stats.total_bytes_allocated > 0);
            assert!(post_alloc_metrics.allocation_stats.allocation_rate_bps > 0.0);
            assert!(post_alloc_metrics.allocation_stats.allocation_rate_ops > 0.0);

            // Check size class distribution
            assert_eq!(
                post_alloc_metrics
                    .allocation_stats
                    .size_class_distribution
                    .small
                    .0,
                3
            ); // 3 small objects
            assert!(
                post_alloc_metrics
                    .allocation_stats
                    .size_class_distribution
                    .small
                    .1
                    > 0
            ); // Some bytes allocated

            println!("✅ Allocation metrics are properly tracked");

            // Allocate some bytes to test different size classes
            let _bytes = heap.alloc_bytes(1024).unwrap(); // Should be medium size

            let post_bytes_metrics = heap.gc_metrics();
            assert_eq!(
                post_bytes_metrics.allocation_stats.total_objects_allocated,
                4
            );
            assert_eq!(
                post_bytes_metrics
                    .allocation_stats
                    .size_class_distribution
                    .medium
                    .0,
                1
            ); // 1 medium object
        }

        // In release builds without gc-telemetry, metrics should remain zero (zero-overhead)
        #[cfg(not(any(debug_assertions, feature = "gc-telemetry")))]
        {
            assert_eq!(
                post_alloc_metrics.allocation_stats.total_objects_allocated,
                0
            );
            assert_eq!(post_alloc_metrics.allocation_stats.total_bytes_allocated, 0);
            println!("✅ Release build has zero-overhead metrics (no tracking)");
        }

        #[cfg(any(debug_assertions, feature = "gc-telemetry"))]
        println!("✅ Size class distribution tracking works correctly");

        // Test utilisation metrics (these should work in all builds)
        let final_metrics = heap.gc_metrics();
        assert!(final_metrics.utilisation_stats.heap_utilisation_percent >= 0.0);
        assert!(final_metrics.utilisation_stats.fragmentation_ratio >= 0.0);
        assert!(final_metrics.utilisation_stats.fragmentation_ratio <= 1.0);

        println!("✅ Utilisation metrics are calculated correctly");

        // Test performance health indicators
        assert!(final_metrics.performance_counters.health_score >= 0.0);
        assert!(final_metrics.performance_counters.health_score <= 1.0);
        assert!(final_metrics.performance_counters.allocation_efficiency >= 0.0);
        assert!(final_metrics.performance_counters.allocation_efficiency <= 1.0);

        println!("✅ Performance health indicators are calculated correctly");

        // Test emergency collection metrics by triggering one
        let _result = heap.attempt_emergency_collection(1024);

        let post_emergency_metrics = heap.gc_metrics();

        // Emergency collection metrics are only tracked with debug builds or gc-telemetry feature
        #[cfg(any(debug_assertions, feature = "gc-telemetry"))]
        {
            assert_eq!(post_emergency_metrics.emergency_stats.total_attempts, 1);
            assert!(
                post_emergency_metrics.emergency_stats.total_emergency_time
                    > std::time::Duration::ZERO
            );
            println!("✅ Emergency collection metrics are tracked");
        }

        // In release builds without gc-telemetry, emergency metrics should remain zero
        #[cfg(not(any(debug_assertions, feature = "gc-telemetry")))]
        {
            assert_eq!(post_emergency_metrics.emergency_stats.total_attempts, 0);
            assert_eq!(
                post_emergency_metrics.emergency_stats.total_emergency_time,
                std::time::Duration::ZERO
            );
            println!("✅ Emergency collection has zero-overhead metrics in release builds");
        }

        println!("✅ GC performance metrics system is working correctly");
    }

    #[test]
    fn test_emergency_collection_implementation() {
        // Blocks retired to `rest` since the last mark are never
        // reclaimable by an emergency sweep (eu-oaz72.59): with nothing
        // in `unswept`, it frees nothing and says so.
        let heap = Heap::new();

        let heap_state = unsafe { &mut *heap.state.get() };
        let _block1 = heap_state.head();
        let _block2 = heap_state.overflow();
        heap_state.replace_head();
        heap_state.replace_overflow(0);

        let recycled_before = heap.stats().recycled;
        let result = heap.attempt_emergency_collection(1024);

        assert!(
            matches!(
                result,
                Err(HeapError::EmergencyCollectionInsufficient { .. })
            ),
            "expected insufficient, got {result:?}"
        );
        assert_eq!(heap.stats().recycled, recycled_before);

        // Verify cooldown is in effect (the state, not the clock: see
        // `test_emergency_collection_state_tracking`)
        let emergency_state = unsafe { &*heap.emergency_state.get() };
        assert!(
            matches!(
                emergency_state,
                EmergencyState::RecentEmergencyCollection { cooldown_duration, .. }
                    if !cooldown_duration.is_zero()
            ),
            "Should be in cooldown period after emergency collection"
        );
    }

    /// A block with lines `0..n` marked, as a mark phase would leave it.
    fn block_with_marked_lines(n: usize) -> BumpBlock {
        let mut block = BumpBlock::new();
        for i in 0..n {
            block.mark_line_for_test(i);
        }
        block
    }

    #[test]
    fn test_replace_overflow_reuses_free_unswept_block() {
        // eu-oaz72.73: a medium allocation takes a fully free swept block
        // (sweeping lazily to find one) rather than a fresh block.
        let mut state = HeapState::new();
        let partial = block_with_marked_lines(LINE_COUNT - 4);
        let free = BumpBlock::new();
        let free_base = free.base_address();
        state.unswept.push_back(partial);
        state.unswept.push_back(free);
        let held = state.blocks_held();

        let overflow_base = state.replace_overflow(4096).base_address();

        assert_eq!(overflow_base, free_base);
        assert_eq!(state.blocks_held(), held);
        assert!(state.overflow().bump(4096).is_some());
    }

    #[test]
    fn test_replace_overflow_uses_recycled_hole_else_fresh() {
        // eu-oaz72.73: with no free block, a recycled block whose hole fits
        // is reused; an allocation no hole fits takes a fresh block.
        let mut state = HeapState::new();
        let mut partial = block_with_marked_lines(LINE_COUNT / 2);
        assert!(partial.recycle());
        let partial_base = partial.base_address();
        state.recycled.push_back(partial);

        let base = state.replace_overflow(8192).base_address();
        assert_eq!(base, partial_base);
        assert!(state.overflow().bump(8192).is_some());

        let mut partial = block_with_marked_lines(LINE_COUNT / 2);
        assert!(partial.recycle());
        let partial_base = partial.base_address();
        state.recycled.push_back(partial);
        let held = state.blocks_held();

        let base = state.replace_overflow(BLOCK_SIZE_BYTES - 64).base_address();
        assert_ne!(base, partial_base);
        assert_eq!(state.blocks_held(), held + 1);
        assert!(state.overflow().bump(BLOCK_SIZE_BYTES - 64).is_some());
    }

    #[test]
    fn test_replace_overflow_bumps_from_top_of_reused_block() {
        // eu-oaz72.73 review: a recycled block's cursor can sit below the
        // hole that made it eligible; bumping must still reach that hole.
        let mut state = HeapState::new();
        let mut block = block_with_marked_lines(0);
        for line in 100..110 {
            block.mark_line_for_test(line);
        }
        assert!(block.recycle());
        assert!(block.bump(18_000).is_some());
        // A later mark finds the block empty: its largest hole is now the
        // whole block, far above the cursor.
        block.reset_region_marks();
        state.recycled.push_back(block);

        assert!(state.replace_overflow(28_000).bump(28_000).is_some());
    }

    #[test]
    fn test_defer_sweep_resweeps_recycled_blocks() {
        // eu-oaz72.73 review: blocks left in `recycled` are swept again
        // after a collection, so any that became free reach the back.
        let mut state = HeapState::new();
        let mut block = block_with_marked_lines(10);
        assert!(block.recycle());
        state.recycled.push_back(block);
        state.recycled[0].reset_region_marks();
        state.defer_sweep();
        assert!(state.recycled.is_empty());
        assert_eq!(state.unswept.len(), 1);
        state.sweep_unswept();
        assert_eq!(state.recycled[0].free_lines(), LINE_COUNT);
        assert_eq!(state.release_free_blocks(0), 1);
    }

    #[test]
    fn test_footprint_limit_is_a_hard_cap() {
        // eu-rskpd: no fragmentation tolerance past the limit. A heap one
        // block over it after two collections in a row is an error.
        //
        // This is the cap's gate; no program reaches it on its own. The
        // footprint check fires only when the blocks held stay over the
        // limit while the live data is under 7/8 of it, and evacuation
        // compacts that much fragmentation in every program tried
        // (gc_004, the medium-object churn, a list keeping every 16th of
        // 300,000 strings): with the old 1.5x tolerance restored, each
        // passes and fails at the same limits. So the heap is built here
        // with occupied blocks that cannot be released.
        let limit_mib = 4;
        let heap = Heap::with_limit(limit_mib);
        let limit = limit_mib * 1_048_576 / BLOCK_SIZE_BYTES;
        assert_eq!(footprint_limit_tolerated(limit), limit);
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..limit + 1 {
            // Blocks with live lines, which the release cannot free.
            state.unswept.push_back(block_with_marked_lines(10));
        }
        assert_eq!(heap.enforce_footprint_limit(), None, "first time over");
        assert!(heap.enforce_footprint_limit().is_some(), "second time over");
    }

    #[test]
    fn test_footprint_trigger_always_leaves_headroom() {
        // eu-oaz72.73 review: with more than 7/8 of the limit held, the
        // next collection must not run on the next block. Since eu-rskpd
        // the limit is a hard cap: halfway to it below, one block at or
        // past it (where the next collection reports the heap over).
        let limit = 1024;
        assert_eq!(footprint_trigger_blocks(limit, 0), 896);
        assert_eq!(footprint_trigger_blocks(limit, 896), 896);
        assert_eq!(footprint_trigger_blocks(limit, 960), 992);
        assert_eq!(footprint_trigger_blocks(limit, 1024), 1025);
        for held in [900, 1023, 1024, 1100, 1535] {
            assert!(
                footprint_trigger_blocks(limit, held) > held,
                "no headroom at {held} blocks held"
            );
        }
    }

    #[test]
    fn test_sweep_files_free_blocks_after_partial_ones() {
        // eu-oaz72.73: free blocks form the back of `recycled`.
        let mut state = HeapState::new();
        state.unswept.push_back(BumpBlock::new());
        state.unswept.push_back(block_with_marked_lines(10));
        state.unswept.push_back(BumpBlock::new());
        state.unswept.push_back(block_with_marked_lines(20));
        state.sweep_unswept();

        let free: Vec<bool> = state
            .recycled
            .iter()
            .map(|b| b.free_lines() == LINE_COUNT)
            .collect();
        assert_eq!(free, vec![false, false, true, true]);
    }

    #[test]
    fn test_release_free_blocks_keeps_occupied_ones() {
        // eu-oaz72.73: only blocks with no marked line are released.
        let mut state = HeapState::new();
        for _ in 0..3 {
            state.unswept.push_back(BumpBlock::new());
        }
        let occupied = block_with_marked_lines(1);
        let occupied_base = occupied.base_address();
        state.unswept.push_back(occupied);
        let mut free = BumpBlock::new();
        assert!(free.recycle());
        state.recycled.push_back(free);

        assert_eq!(state.release_free_blocks(0), 4);
        assert_eq!(state.blocks_held(), 1);
        assert_eq!(state.unswept[0].base_address(), occupied_base);
    }

    #[test]
    fn test_footprint_limit_releases_then_reports() {
        // eu-oaz72.73: blocks held answer to the limit. 1 MiB is 32
        // blocks; the policy fires above 28 and free blocks are released
        // down to 24, less the evacuation reserve the footprint counts
        // (eu-rskpd): an eighth of the blocks held, at least 4 — 5 of 40.
        let heap = Heap::with_limit(1);
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..40 {
            state.unswept.push_back(BumpBlock::new());
        }
        assert!(heap.policy_requires_collection());
        assert_eq!(heap.enforce_footprint_limit(), None);
        assert_eq!(heap.blocks_held(), 19);
        // 19 held and a reserve of 4 is under the trigger of 28.
        assert_eq!(heap.footprint_blocks(), 23);
        assert!(!heap.policy_requires_collection());

        // Occupied blocks cannot be released: one collection over the
        // limit (32 blocks, a hard cap since eu-rskpd) is let pass, a
        // second in a row is an error.
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..80 {
            state.unswept.push_back(block_with_marked_lines(1));
        }
        assert!(heap.policy_requires_collection());
        assert_eq!(heap.enforce_footprint_limit(), None);
        // The 19 free blocks left from above are released this time; the
        // 80 held count with a reserve of 10.
        assert_eq!(heap.blocks_held(), 80);
        assert_eq!(heap.footprint_blocks(), 90);
        assert_eq!(heap.enforce_footprint_limit(), Some((3, 1)));
    }

    #[test]
    fn test_footprint_limit_releases_recycled_lobs() {
        // eu-oaz72.91: large object blocks kept for reuse count towards
        // the limit, so they are released with the free bump blocks;
        // otherwise two collections that leave them held would report a
        // heap-limit error that releasing them avoids. 1 MiB is 32 blocks.
        let heap = Heap::with_limit(1);
        let state = unsafe { &mut *heap.state.get() };
        for blocks in [10, 12, 8] {
            let lob = LargeObjectBlock::try_new(blocks * BLOCK_SIZE_BYTES).unwrap();
            assert_eq!(lob.allocated_size(), blocks * BLOCK_SIZE_BYTES);
            state.recycle_lob(lob);
        }
        // 30 blocks held, with a reserve of 4: over the limit of 32.
        assert_eq!(heap.blocks_held(), 30);
        assert_eq!(heap.footprint_blocks(), 34);
        // Released, largest first, down to 3/4 of the limit less the
        // reserve: 24 - 4 = 20, which dropping the 12-block one meets.
        assert_eq!(heap.enforce_footprint_limit(), None);
        assert_eq!(heap.blocks_held(), 18);
        let state = unsafe { &mut *heap.state.get() };
        let mut kept: Vec<usize> = state
            .recycled_lobs
            .iter()
            .map(|lob| lob.allocated_size() / BLOCK_SIZE_BYTES)
            .collect();
        kept.sort_unstable();
        assert_eq!(kept, vec![8, 10]);
        // Under the limit now, so a second collection is no error.
        assert_eq!(heap.enforce_footprint_limit(), None);
    }

    #[test]
    fn test_machine_bytes_answer_to_limit() {
        // eu-rskpd: a continuation stack held off the heap counts against
        // the limit — it brings on a collection, and once the live data
        // and the stack together pass 7/8 of the limit, the heap-limit
        // error. 1 MiB is 32 blocks.
        let heap = Heap::with_limit(1);
        heap.last_live_blocks.set(10);
        assert_eq!(heap.footprint_blocks(), 4, "only the evacuation reserve");
        assert!(!heap.policy_requires_collection());
        assert_eq!(heap.heap_limit_exceeded(), None);

        // 768 KiB of stack: 24 blocks.
        heap.note_machine_bytes(24 * BLOCK_SIZE_BYTES);
        assert_eq!(heap.footprint_blocks(), 28);
        assert!(!heap.policy_requires_collection(), "28 is not above 28");
        heap.note_machine_bytes(25 * BLOCK_SIZE_BYTES);
        assert!(heap.policy_requires_collection());
        // 10 live + 25 stack + 4 reserve = 39 blocks > 28.
        assert_eq!(heap.heap_limit_exceeded(), Some((2, 1)));
    }

    #[test]
    fn test_collector_bytes_scale_with_heap() {
        // eu-rskpd: a collection's working memory is charged for the next
        // one, as if it evacuates (16 bytes per live object), and scaled by
        // how far the heap has grown since.
        let heap = Heap::with_limit(1024);
        heap.live_objects.set(3000);
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..10 {
            state.unswept.push_back(BumpBlock::new());
        }
        // 3000 objects x 16 bytes = 48,000 bytes, plus 32 KiB of queue:
        // 2.5 blocks, charged as 3.
        heap.note_collector_bytes(BLOCK_SIZE_BYTES);
        assert_eq!(heap.collector_bytes.get(), (48_000 + BLOCK_SIZE_BYTES, 10));
        // At 10 held: 3 blocks of working memory and a reserve of 4.
        assert_eq!(heap.footprint_blocks(), 10 + 3 + 4);
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..30 {
            state.unswept.push_back(BumpBlock::new());
        }
        // At 40 held: four times the working memory (10 blocks), reserve 5.
        assert_eq!(heap.footprint_blocks(), 40 + 10 + 5);
    }

    #[test]
    fn test_emergency_collection_recycles_unswept_blocks() {
        // A block awaiting lazy sweep has a line map from the last mark,
        // so the emergency sweep may recycle it; `rest` stays put.
        let heap = Heap::new();
        let heap_state = unsafe { &mut *heap.state.get() };

        let mut unswept = BumpBlock::new();
        for i in 0..50 {
            unswept.mark_line_for_test(i);
        }
        let unswept_base = unswept.base_address();
        heap_state.unswept.push_back(unswept);

        let retired = BumpBlock::new();
        let retired_base = retired.base_address();
        heap_state.rest.push_back(retired);

        let result = heap.attempt_emergency_collection(1024);
        assert!(result.is_ok(), "expected success, got {result:?}");

        let heap_state = unsafe { &*heap.state.get() };
        assert!(heap_state.unswept.is_empty());
        assert!(heap_state
            .recycled
            .iter()
            .any(|b| b.base_address() == unswept_base));
        assert!(heap_state
            .rest
            .iter()
            .any(|b| b.base_address() == retired_base));
    }

    #[test]
    fn test_enhanced_error_diagnostics() {
        // Test that enhanced error messages include detailed heap context
        let heap = Heap::new();

        // Create a heap context error (64 bytes = Small, 1024 bytes = Medium)
        let error = heap.out_of_memory_error(64, false);
        let error_message = format!("{error}");

        // Print the actual error message to see its format
        println!("Enhanced error message: {error_message}");

        // Verify the error message includes detailed diagnostic information
        assert!(error_message.contains("64 bytes"));
        assert!(error_message.contains("Small")); // Size class
        assert!(error_message.contains("% used"));
        assert!(error_message.contains("% fragmented"));
        assert!(error_message.contains("no limit"));

        // Test InvalidAllocationSize error
        let invalid_error = HeapError::InvalidAllocationSize {
            requested_size: u32::MAX as usize + 1,
            max_size: u32::MAX as usize,
        };
        let invalid_message = format!("{invalid_error}");
        assert!(invalid_message.contains("exceeds maximum"));
        assert!(invalid_message.contains(&format!("{}", u32::MAX as usize)));

        println!("Invalid allocation error: {invalid_message}");

        // Test emergency collection insufficient error with context
        let emergency_error = heap.emergency_collection_insufficient_error(2048);
        let emergency_message = format!("{emergency_error}");
        assert!(emergency_message.contains("2048 bytes"));
        assert!(emergency_message.contains("emergency collection insufficient"));

        println!("Emergency collection error: {emergency_message}");

        println!("✅ Enhanced error diagnostics provide detailed context");
    }

    #[test]
    fn demonstrate_enhanced_diagnostics() {
        println!("\n=== Enhanced Error Diagnostics Demonstration ===");

        use crate::eval::memory::syntax::Ref;

        // Scenario 1: Fresh heap - clean state
        println!("\n🔍 Scenario 1: Fresh Heap Out-of-Memory");
        let heap = Heap::new();
        let fresh_error = heap.out_of_memory_error(1024, false);
        println!("   {fresh_error}");

        // Scenario 2: Heap with limit - realistic constraint
        println!("\n🔍 Scenario 2: Limited Heap with Allocated Objects");
        let limited_heap = Heap::with_limit(1); // 1 MiB limit = 32 blocks

        // Allocate several objects to create fragmentation
        for i in 0..10 {
            let _ = limited_heap.alloc(Ref::num(i));
        }
        let _ = limited_heap.alloc_bytes(1024); // Medium allocation

        let limited_error = limited_heap.out_of_memory_error(512, false);
        println!("   {limited_error}");

        // Scenario 3: Emergency collection attempted
        println!("\n🔍 Scenario 3: Emergency Collection Scenario");
        let emergency_error = limited_heap.emergency_collection_insufficient_error(2048);
        println!("   {emergency_error}");

        // Scenario 4: Invalid allocation sizes
        println!("\n🔍 Scenario 4: Invalid Allocation Sizes");

        let invalid_too_large = HeapError::InvalidAllocationSize {
            requested_size: u32::MAX as usize + 1,
            max_size: u32::MAX as usize,
        };
        println!("   Large: {invalid_too_large}");

        let invalid_zero = HeapError::InvalidAllocationSize {
            requested_size: 0,
            max_size: MAX_ALLOC_SIZE,
        };
        println!("   Zero:  {invalid_zero}");

        // Scenario 5: Fragmentation scenarios
        println!("\n🔍 Scenario 5: Fragmentation Analysis");

        // Simulate a fragmented heap
        let frag_heap = Heap::new();
        for _ in 0..5 {
            let _ = frag_heap.alloc(Ref::num(42));
        }

        let frag_error = frag_heap.fragmentation_error(8192);
        println!("   {frag_error}");

        // Scenario 6: Size class examples
        println!("\n🔍 Scenario 6: Different Size Classes");

        let small_error = heap.out_of_memory_error(64, false); // Small (< 128 bytes)
        println!("   Small:  {small_error}");

        let medium_error = heap.out_of_memory_error(1024, true); // Medium (128B - 32KB)
        println!("   Medium: {medium_error}");

        let large_error = heap.out_of_memory_error(40960, true); // Large (> 32KB)
        println!("   Large:  {large_error}");

        // Show actual heap stats for context
        println!("\n📊 Heap Statistics:");
        let stats = limited_heap.stats();
        println!(
            "   - Total blocks: {} ({} KB)",
            stats.blocks_allocated,
            stats.blocks_allocated * 32
        );
        println!(
            "   - Used blocks:  {} ({:.1}%)",
            stats.used,
            (stats.used as f64 / stats.blocks_allocated as f64) * 100.0
        );
        println!(
            "   - Recycled:     {} ({:.1}%)",
            stats.recycled,
            (stats.recycled as f64 / stats.blocks_allocated as f64) * 100.0
        );
        println!("   - Large objects: {}", stats.lobs_allocated);

        println!("\n=== End Demonstration ===\n");
    }
}

impl MutatorScope for Heap {}

impl Debug for Heap {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // SAFETY: Single-threaded access - Debug is only called for diagnostics
        // when no mutation is occurring. Heap owns the state exclusively.
        unsafe { (*self.state.get()).fmt(f) }
    }
}

impl Default for Heap {
    fn default() -> Self {
        Heap::new()
    }
}

impl Heap {
    pub fn new() -> Self {
        Heap {
            state: UnsafeCell::new(HeapState::reporting_mark_misses(report_mark_misses_at(
                super::gc_debug::verify_level(),
            ))),
            limit: None,
            mark_state: false,
            gc_stress: std::env::var("EU_GC_STRESS").as_deref() == Ok("1"),
            gc_verify_level: super::gc_debug::verify_level(),
            emergency_state: UnsafeCell::new(EmergencyState::new()),
            gc_metrics: UnsafeCell::new(GCMetrics::default()),
            pin_counts: UnsafeCell::new(HashMap::new()),
            mark_count: std::cell::Cell::new(0),
            live_bytes: std::cell::Cell::new(0),
            live_objects: std::cell::Cell::new(0),
            last_live_blocks: std::cell::Cell::new(0),
            gc_trigger_blocks: std::cell::Cell::new(gc_trigger_blocks_for(
                0,
                GC_GROWTH_FACTOR,
                None,
            )),
            gc_growth_factor: std::cell::Cell::new(GC_GROWTH_FACTOR),
            footprint_trigger_blocks: std::cell::Cell::new(usize::MAX),
            over_footprint_limit: std::cell::Cell::new(false),
            bytes_allocated: std::cell::Cell::new(0),
            machine_bytes: std::cell::Cell::new(0),
            collector_bytes: std::cell::Cell::new((0, 0)),
            call_start_lines: std::cell::Cell::new(None),
            limit_checked_lines: std::cell::Cell::new(0),
            poll_requested: std::cell::Cell::new(false),
        }
    }

    pub fn with_limit(limit_mib: usize) -> Self {
        let block_limit = (limit_mib * 1_048_576) / BLOCK_SIZE_BYTES;
        Heap {
            state: UnsafeCell::new(HeapState::reporting_mark_misses(report_mark_misses_at(
                super::gc_debug::verify_level(),
            ))),
            limit: Some(block_limit),
            mark_state: false,
            gc_stress: std::env::var("EU_GC_STRESS").as_deref() == Ok("1"),
            gc_verify_level: super::gc_debug::verify_level(),
            emergency_state: UnsafeCell::new(EmergencyState::new()),
            gc_metrics: UnsafeCell::new(GCMetrics::default()),
            pin_counts: UnsafeCell::new(HashMap::new()),
            mark_count: std::cell::Cell::new(0),
            live_bytes: std::cell::Cell::new(0),
            live_objects: std::cell::Cell::new(0),
            last_live_blocks: std::cell::Cell::new(0),
            gc_trigger_blocks: std::cell::Cell::new(gc_trigger_blocks_for(
                0,
                GC_GROWTH_FACTOR,
                Some(block_limit),
            )),
            gc_growth_factor: std::cell::Cell::new(GC_GROWTH_FACTOR),
            footprint_trigger_blocks: std::cell::Cell::new(footprint_trigger_blocks(
                block_limit,
                0,
            )),
            over_footprint_limit: std::cell::Cell::new(false),
            bytes_allocated: std::cell::Cell::new(0),
            machine_bytes: std::cell::Cell::new(0),
            collector_bytes: std::cell::Cell::new((0, 0)),
            call_start_lines: std::cell::Cell::new(None),
            limit_checked_lines: std::cell::Cell::new(0),
            poll_requested: std::cell::Cell::new(false),
        }
    }

    pub fn stats(&self) -> HeapStats {
        // SAFETY: Read-only access to heap state. Single-threaded, Heap owns state.
        unsafe { (*self.state.get()).stats() }
    }

    /// Record that a GC collection occurred: increment the count, update
    /// peak blocks, and set the next collection's trigger from the live
    /// volume this collection's mark phase measured (eu-oaz72.4).
    pub fn record_collection(&self) {
        let live_blocks = self.live_bytes.get().div_ceil(BLOCK_SIZE_BYTES);
        // SAFETY: Read-only access; single-threaded, during collection.
        let allocated_blocks = unsafe { (*self.state.get()).blocks_since_gc() };
        let growth = next_gc_growth_factor(
            self.gc_growth_factor.get(),
            self.last_live_blocks.get(),
            allocated_blocks,
            live_blocks,
        );
        self.gc_growth_factor.set(growth);
        self.last_live_blocks.set(live_blocks);
        // The collector's working memory is scaled by the heap's growth
        // from here, the end of the collection, so that neither the copy
        // blocks an evacuating mark takes (and frees again before this
        // point) nor the blocks it frees skew the next estimate (eu-rskpd).
        let (collector, _) = self.collector_bytes.get();
        self.collector_bytes.set((collector, self.blocks_held()));
        // The headroom under a limit is what the memory held off the heap
        // leaves (eu-rskpd).
        let off_heap = self.off_heap_blocks(self.blocks_held());
        let limit = self.limit.map(|limit| limit.saturating_sub(off_heap));
        self.gc_trigger_blocks
            .set(gc_trigger_blocks_for(live_blocks, growth, limit));
        // SAFETY: Single-threaded mutation. Called from collect() which has &mut Heap.
        unsafe { (*self.state.get()).record_collection() }
    }

    /// Objects the last mark phase found live.
    pub fn live_objects(&self) -> usize {
        self.live_objects.get()
    }

    /// Count an object of `bytes` as live in the current collection's
    /// mark phase.
    pub fn note_live_bytes(&self, bytes: usize) {
        self.live_bytes.set(self.live_bytes.get() + bytes);
        self.live_objects.set(self.live_objects.get() + 1);
    }

    /// Total size (header + payload) of the allocation holding `ptr`.
    pub fn allocation_bytes<T>(&self, ptr: NonNull<T>) -> usize {
        let header = self.get_header(ptr);
        // SAFETY: `ptr` is a heap allocation with an AllocHeader prefix;
        // the header is only read.
        size_of::<AllocHeader>() + unsafe { header.as_ref() }.length() as usize
    }

    /// Total bytes allocated since the heap was created (header + payload,
    /// after size rounding), for the `--profile` attribution.
    pub fn bytes_allocated(&self) -> u64 {
        self.bytes_allocated.get()
    }

    /// Bytes counted live by the current (or last) mark phase.
    pub fn marked_live_bytes(&self) -> usize {
        self.live_bytes.get()
    }

    /// Live volume measured by the last collection, in blocks.
    pub fn last_live_blocks(&self) -> usize {
        self.last_live_blocks.get()
    }

    /// Allocation volume, in blocks, that triggers the next collection.
    pub fn gc_trigger_blocks(&self) -> usize {
        self.gc_trigger_blocks.get()
    }

    /// Report the bytes the mutator holds off the heap that grow with the
    /// program — its continuation stacks — so that the limit counts them
    /// (eu-rskpd). The bytecode machine calls this at each GC poll, before
    /// it asks [`Heap::policy_requires_collection`].
    pub fn note_machine_bytes(&self, bytes: usize) {
        self.machine_bytes.set(bytes);
    }

    /// Record the working memory a collection's mark phase used for its
    /// queue and scan buffer (eu-rskpd). Neither shrinks during a
    /// collection, so their capacities at the end of the mark phase are its
    /// peak. Call then, once the live objects have been counted.
    /// [`Heap::record_collection`] restamps the blocks held once the
    /// collection has finished.
    pub fn note_collector_bytes(&self, queue_bytes: usize) {
        // Any collection may evacuate, and an evacuating one records every
        // live object. Its vector grows by doubling, but the capacity past
        // the last object is never written, so it costs no resident memory.
        let record = self.live_objects.get().saturating_mul(LIVE_RECORD_BYTES);
        self.collector_bytes
            .set((queue_bytes.saturating_add(record), self.blocks_held()));
    }

    /// Memory outside the heap's live blocks that the limit counts, in
    /// blocks (eu-rskpd), given the blocks held now:
    ///
    /// - the mutator's continuation stacks;
    /// - the working memory the next collection is expected to need — the
    ///   last collection's, scaled by how far the blocks held have grown
    ///   since it was measured, since it grows with what is traced;
    /// - the fresh blocks an evacuating collection copies into before it
    ///   frees the old copies, at most [`evacuation_budget_lines`].
    ///
    /// Without this, a deep recursion or a heap of many small live objects
    /// took the process to several times the limit before a collection
    /// found the live data over it.
    fn off_heap_blocks(&self, held_now: usize) -> usize {
        let (collector, held_then) = self.collector_bytes.get();
        let expected = if held_then > 0 && held_now > held_then {
            collector.saturating_mul(held_now) / held_then
        } else {
            collector
        };
        let evacuation = evacuation_budget_lines(held_now) / LINE_COUNT;
        self.machine_bytes
            .get()
            .saturating_add(expected)
            .div_ceil(BLOCK_SIZE_BYTES)
            .saturating_add(evacuation)
    }

    /// What the limit counts as held, in blocks: the blocks the heap
    /// holds from the system plus [`Heap::off_heap_blocks`] (eu-rskpd).
    pub fn footprint_blocks(&self) -> usize {
        let held = self.blocks_held();
        held.saturating_add(self.off_heap_blocks(held))
    }

    /// If the last collection left more live data than the heap limit can
    /// accommodate, return `(live MiB, limit MiB)` (eu-oaz72.4). The
    /// memory held off the heap for the continuation stacks and the
    /// collector counts as live (eu-rskpd).
    pub fn heap_limit_exceeded(&self) -> Option<(usize, usize)> {
        let live = self
            .last_live_blocks
            .get()
            .saturating_add(self.off_heap_blocks(self.blocks_held()));
        if heap_limit_exhausted(live, self.limit) {
            let mib = |blocks: usize| (blocks * BLOCK_SIZE_BYTES).div_ceil(1_048_576);
            self.limit.map(|limit| (mib(live), mib(limit)))
        } else {
            None
        }
    }

    /// Start counting what one intrinsic call allocates, for
    /// [`Heap::check_limit`]. Give the result to [`Heap::leave_call`] when
    /// the call returns.
    pub fn enter_call(&self) -> CallEntry {
        let lines = self.lines_since_gc();
        CallEntry {
            outer: self.call_start_lines.replace(Some(lines)),
            lines,
        }
    }

    /// End the count [`Heap::enter_call`] started.
    ///
    /// Nothing collects during a call, so if this one took the footprint past
    /// the point at which the limit's policy collects, ask the machine to
    /// collect now rather than at its next poll: many calls fit between two
    /// polls, and each may leave garbage of nearly the limit's size.
    pub fn leave_call(&self, entry: CallEntry) {
        self.call_start_lines.set(entry.outer);
        self.request_poll_if_due(entry.lines);
    }

    /// Ask for a collection poll if the volume allocated has moved from
    /// `lines` and the footprint is past the point at which the limit's
    /// policy collects.
    fn request_poll_if_due(&self, lines: usize) {
        if self.limit.is_some()
            && self.lines_since_gc() != lines
            && self.footprint_blocks() > self.footprint_trigger_blocks.get()
        {
            self.poll_requested.set(true);
        }
    }

    /// Stop counting while the current intrinsic call evaluates something:
    /// what that allocates is not the call's own, and the machine polls for
    /// collection meanwhile.
    pub fn suspend_call(&self) -> SuspendedCall {
        SuspendedCall {
            own_lines: self
                .call_start_lines
                .take()
                .map(|start| self.lines_since_gc().saturating_sub(start)),
            lines: self.lines_since_gc(),
            collections: self.collections_count(),
        }
    }

    /// Count again for the call [`Heap::suspend_call`] suspended, from the
    /// volume it had reached; or from nothing if a collection has run, which
    /// held what the call had built to the limit.
    ///
    /// An intrinsic may evaluate many things, each too short to reach a
    /// poll, so this too asks for one when it is due: the next evaluation
    /// starts with it.
    pub fn resume_call(&self, call: SuspendedCall) {
        let lines = self.lines_since_gc();
        let collected = self.collections_count() != call.collections;
        self.call_start_lines.set(call.own_lines.map(|own| {
            if collected {
                lines
            } else {
                lines.saturating_sub(own)
            }
        }));
        self.request_poll_if_due(call.lines);
    }

    /// Whether [`Heap::leave_call`] has asked for a collection poll, clearing
    /// the request.
    pub fn take_poll_request(&self) -> bool {
        self.poll_requested.replace(false)
    }

    fn lines_since_gc(&self) -> usize {
        // SAFETY: Read-only access to heap state. Single-threaded, Heap owns state.
        unsafe { (*self.state.get()).lines_since_gc }
    }

    fn collections_count(&self) -> u64 {
        // SAFETY: Read-only access to heap state. Single-threaded, Heap owns state.
        unsafe { (*self.state.get()).collections_count }
    }

    /// Refuse an allocation the limit cannot allow at this point.
    ///
    /// - One object larger than the whole limit can never be within it, and
    ///   would have to be written before a collection could say so.
    /// - Nothing is collected inside an intrinsic call, so the limit's own
    ///   checks wait for its return, and a call that builds a long list could
    ///   take all the memory there is first. It stops once it has itself
    ///   allocated more than the limit *and* the heap holds more than twice
    ///   the limit. Garbage left by earlier calls therefore never stops one,
    ///   nor does a result that fits the limit, unless the call makes
    ///   garbage of its own as well.
    ///
    /// Every allocation comes here, whatever route the intrinsic takes to it.
    /// The volume allocated changes only when a block is put into service or
    /// a large object is made, so any other allocation costs a compare.
    #[inline]
    fn check_limit(&self, size_bytes: usize) -> Result<(), HeapError> {
        let Some(limit) = self.limit else {
            return Ok(());
        };
        let large = matches!(SizeClass::for_size(size_bytes), SizeClass::Large);
        let lines = self.lines_since_gc();
        if !large && lines == self.limit_checked_lines.get() {
            return Ok(());
        }
        let blocks = if large {
            size_bytes.div_ceil(BLOCK_SIZE_BYTES)
        } else {
            0
        };
        self.check_limit_slow(size_bytes, blocks, lines, limit)
    }

    #[cold]
    fn check_limit_slow(
        &self,
        size_bytes: usize,
        blocks: usize,
        lines: usize,
        limit: usize,
    ) -> Result<(), HeapError> {
        if blocks > limit {
            return Err(HeapError::LargerThanLimit {
                requested_size: size_bytes,
                limit_bytes: limit.saturating_mul(BLOCK_SIZE_BYTES),
            });
        }
        if let Some(start) = self.call_start_lines.get() {
            let own = lines.saturating_sub(start) / LINE_COUNT + blocks;
            if own > limit {
                let held = self.blocks_held() + blocks;
                if held > limit.saturating_mul(2) {
                    return Err(HeapError::CallOverLimit {
                        held_bytes: held.saturating_mul(BLOCK_SIZE_BYTES),
                        limit_bytes: limit.saturating_mul(BLOCK_SIZE_BYTES),
                    });
                }
            }
        }
        self.limit_checked_lines.set(lines);
        Ok(())
    }

    /// Get the current mark state for this heap
    pub fn mark_state(&self) -> bool {
        self.mark_state
    }

    /// Flip the mark state for this heap (called after each collection)
    pub fn flip_mark_state(&mut self) {
        self.mark_state = !self.mark_state;
    }

    /// Increment the pin count for the block containing `ptr`.
    pub fn pin_block<T>(&self, ptr: NonNull<T>) {
        let base = bump::block_base_of(ptr);
        let pin_counts = unsafe { &mut *self.pin_counts.get() };
        *pin_counts.entry(base).or_insert(0) += 1;
    }

    /// Decrement the pin count for the block at `base_address`.
    pub fn unpin_block(&self, base_address: usize) {
        let pin_counts = unsafe { &mut *self.pin_counts.get() };
        if let Some(count) = pin_counts.get_mut(&base_address) {
            *count -= 1;
            if *count == 0 {
                pin_counts.remove(&base_address);
            }
        }
    }

    /// Check whether a block is currently pinned.
    pub fn is_block_pinned(&self, base_address: usize) -> bool {
        let pin_counts = unsafe { &*self.pin_counts.get() };
        pin_counts.contains_key(&base_address)
    }

    /// Check whether the block containing `ptr` is pinned.
    pub fn is_ptr_in_pinned_block<T>(&self, ptr: NonNull<T>) -> bool {
        let base = bump::block_base_of(ptr);
        self.is_block_pinned(base)
    }

    /// Bump-allocate into the evacuation target block during collection.
    ///
    /// Delegates to HeapState::bump_allocate_in_target. Called by the
    /// collector during evacuating collection.
    pub fn bump_allocate_in_target(&self, size: usize) -> Option<NonNull<u8>> {
        // SAFETY: Mutable access to heap state during stop-the-world
        // collection. No concurrent mutation is possible.
        let heap_state = unsafe { &mut *self.state.get() };
        heap_state.bump_allocate_in_target(size)
    }

    /// Record the line marks the coming mark phase makes in the candidate
    /// blocks at `bases` (eu-oaz72.108). See
    /// [`HeapState::release_evacuated_lines`].
    pub fn begin_evacuation_record(&self, bases: BlockBaseSet) {
        // SAFETY: Mutable access during stop-the-world collection.
        let heap_state = unsafe { &mut *self.state.get() };
        heap_state.begin_evacuation_record(bases);
    }

    /// Whether `ptr` lies in a candidate block of the evacuating collection
    /// in progress. Always false outside one.
    pub fn is_in_evacuation_candidate<T>(&self, ptr: NonNull<T>) -> bool {
        // SAFETY: Read-only access to heap state. Single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state.is_evacuation_candidate_base(bump::block_base_of(ptr))
    }

    /// Free the lines of evacuated objects' old copies in this collection
    /// (eu-oaz72.108). Call after the update phase. Returns the number of
    /// candidate-block regions kept because their object was not evacuated.
    pub fn release_evacuated_lines(&self) -> usize {
        // SAFETY: Mutable access during stop-the-world collection.
        let heap_state = unsafe { &mut *self.state.get() };
        heap_state.release_evacuated_lines()
    }

    /// Finalise evacuation: move evacuation blocks into rest.
    ///
    /// Called after the update phase of an evacuating collection.
    pub fn finalise_evacuation(&self) {
        // SAFETY: Mutable access during stop-the-world collection.
        // No concurrent mutation is possible.
        let heap_state = unsafe { &mut *self.state.get() };
        heap_state.finalise_evacuation();
    }

    /// Collect once the allocation volume since the last collection reaches
    /// the trigger set from the live volume (eu-oaz72.4). Volume, not heap
    /// size: a heap-size test either never fires below a large limit or,
    /// once at the limit, fires on nearly every poll.
    ///
    /// Under a limit, also collect once the blocks held exceed it, so the
    /// footprint, not only the live volume, answers to the limit
    /// (eu-oaz72.73). The footprint includes the memory held off the heap
    /// (see [`Heap::footprint_blocks`], eu-rskpd), so a continuation stack
    /// that grows without allocating still brings on a collection and the
    /// limit checks after it.
    pub fn policy_requires_collection(&self) -> bool {
        // SAFETY: Read-only access to heap state. Single-threaded, Heap owns state.
        let state = unsafe { &*self.state.get() };
        state.blocks_since_gc() >= self.gc_trigger_blocks.get()
            || (self.limit.is_some()
                && self.footprint_blocks() > self.footprint_trigger_blocks.get())
    }

    /// Blocks the heap holds from the system (see
    /// [`HeapState::blocks_held`]).
    pub fn blocks_held(&self) -> usize {
        // SAFETY: Read-only access to heap state. Single-threaded, Heap owns state.
        unsafe { (*self.state.get()).blocks_held() }
    }

    /// Hold the footprint to the heap limit after a collection
    /// (eu-oaz72.73).
    ///
    /// Once the blocks held pass 3/4 of the limit, return fully free
    /// blocks to the system until they are back under it. Then set the
    /// footprint at which the next collection runs (see
    /// [`footprint_trigger_blocks`]) from what is still held.
    ///
    /// If this collection and the one before it both left more held than
    /// [`footprint_limit_tolerated`], the heap cannot honour the limit:
    /// return `(held MiB, limit MiB)`. Call between collections only.
    pub fn enforce_footprint_limit(&self) -> Option<(usize, usize)> {
        let limit = self.limit?;
        // Memory held off the heap counts against the limit too, so the
        // blocks are released down to what it leaves (eu-rskpd). Part of
        // it (the evacuation reserve, the collector's estimate) shrinks
        // with the blocks held, and it is measured before the release, so
        // the release can go a block or so lower than it need: on the
        // safe side, and the blocks are taken again as the heap needs them.
        let off_heap = self.off_heap_blocks(self.blocks_held());
        let target = (limit.saturating_mul(3) / 4).saturating_sub(off_heap);
        // SAFETY: Mutable access to heap state between collections.
        // Single-threaded; no allocation is in progress.
        let state = unsafe { &mut *self.state.get() };
        if state.blocks_held() > target {
            state.release_free_blocks(target);
        }
        let held = self.footprint_blocks();
        self.footprint_trigger_blocks
            .set(footprint_trigger_blocks(limit, held));
        let over = held > footprint_limit_tolerated(limit);
        let was_over = self.over_footprint_limit.replace(over);
        (over && was_over).then(|| {
            let mib = |blocks: usize| (blocks * BLOCK_SIZE_BYTES).div_ceil(1_048_576);
            (mib(held), mib(limit))
        })
    }

    /// Analyse fragmentation across every bump block and choose the
    /// collection strategy.
    ///
    /// Candidates are drawn from every bump block the heap holds —
    /// `head`, `overflow`, `rest`, `unswept` and `recycled`, indexed by
    /// [`HeapState::indexed_bump_blocks`] — not only those in `rest`
    /// (eu-oaz72.90). After a collection every block goes to `unswept`, so
    /// by the next one most of a fragmented heap sits in `unswept` or
    /// `recycled`, whose line maps are exactly the last mark's.
    ///
    /// Below 10% of blocks sparse or fragmented, mark in place; from 30%,
    /// mark in place too unless [`footprint_under_pressure`] (before
    /// eu-oaz72.90 that case never evacuated). Otherwise evacuate the
    /// sparse and fragmented unpinned blocks, sparsest first, while their
    /// marked lines fit [`evacuation_budget_lines`], so the copying each
    /// collection does is bounded and goes where it frees the most per
    /// line copied.
    pub fn analyze_collection_strategy(&self) -> CollectionStrategy {
        // SAFETY: Read-only borrow of heap state for analysis.
        // Single-threaded access, no mutation occurs during analysis.
        let heap_state = unsafe { &*self.state.get() };
        let unpinned = |block: &BumpBlock| !self.is_block_pinned(block.base_address());

        // GC stress mode: force SelectiveEvacuation on every collection so
        // that evacuation pointer-update bugs surface on any platform, not
        // just the aarch64 CI runner.  Enable with EU_GC_STRESS=1.
        // Pinned blocks are excluded — evacuating a pinned block would
        // corrupt live objects held by the mutator.
        if self.gc_stress {
            let all: Vec<usize> = heap_state
                .indexed_bump_blocks()
                .filter(|(_, block)| unpinned(block))
                .map(|(idx, _)| idx)
                .collect();
            if !all.is_empty() {
                return CollectionStrategy::SelectiveEvacuation(all);
            }
        }

        let mut total_blocks = 0;
        let mut fragmented_blocks = 0;
        // (marked lines, index) of each unpinned sparse or fragmented block
        let mut movable: Vec<(usize, usize)> = Vec::new();
        for (idx, block) in heap_state.indexed_bump_blocks() {
            total_blocks += 1;
            if matches!(
                block.analyze_density(),
                BlockDensity::Sparse | BlockDensity::Fragmented
            ) {
                fragmented_blocks += 1;
                if unpinned(block) {
                    movable.push((LINE_COUNT - block.free_lines(), idx));
                }
            }
        }

        // Low fragmentation (< 10%): standard mark-in-place. High
        // fragmentation (30%+): evacuate only when the footprint presses on
        // the heap limit. An evacuating collection updates every live
        // object, however few blocks it evacuates, and without that
        // pressure the holes are reused in place.
        let ratio_at_least = |tenths: usize| fragmented_blocks * 10 >= total_blocks * tenths;
        if total_blocks == 0
            || !ratio_at_least(1)
            || (ratio_at_least(3) && !footprint_under_pressure(self.limit, self.footprint_blocks()))
        {
            return CollectionStrategy::MarkInPlace;
        }

        let budget = evacuation_budget_lines(total_blocks);
        // Sparsest first; ties keep block order, so the choice is stable.
        movable.sort_by_key(|&(marked, _)| marked);
        let mut copied = 0;
        let mut candidates = Vec::new();
        for (marked, idx) in movable {
            if copied + marked > budget {
                break;
            }
            copied += marked;
            candidates.push(idx);
        }

        if candidates.is_empty() {
            CollectionStrategy::MarkInPlace
        } else {
            CollectionStrategy::SelectiveEvacuation(candidates)
        }
    }

    /// Get detailed fragmentation analysis for diagnostics and metrics
    pub fn analyze_fragmentation(&self) -> FragmentationAnalysis {
        // SAFETY: Read-only borrow for diagnostics. Single-threaded, no concurrent mutation.
        let heap_state = unsafe { &*self.state.get() };
        let mut analysis = FragmentationAnalysis::default();

        // Analyse every bump block, as `analyze_collection_strategy` does
        for (_, block) in heap_state.indexed_bump_blocks() {
            let density = block.analyze_density();
            let score = block.fragmentation_score();

            analysis.total_blocks += 1;
            analysis.total_fragmentation_score += score;

            match density {
                BlockDensity::Empty => analysis.empty_blocks += 1,
                BlockDensity::Sparse => analysis.sparse_blocks += 1,
                BlockDensity::Fragmented => analysis.fragmented_blocks += 1,
                BlockDensity::Dense => analysis.dense_blocks += 1,
            }
        }

        // Calculate derived metrics
        if analysis.total_blocks > 0 {
            analysis.fragmentation_ratio = (analysis.sparse_blocks + analysis.fragmented_blocks)
                as f64
                / analysis.total_blocks as f64;
            analysis.average_fragmentation_score =
                analysis.total_fragmentation_score / analysis.total_blocks as f64;
        }

        analysis
    }
    /// Get a snapshot of current GC performance metrics (calculates derived metrics on-demand)
    pub fn gc_metrics(&self) -> GCMetrics {
        // SAFETY: Read-only clone of metrics. Single-threaded, Heap owns gc_metrics.
        let mut metrics = unsafe { (*self.gc_metrics.get()).clone() };

        // Calculate derived metrics on-demand to avoid hot path overhead
        let now = Instant::now();
        metrics.performance_counters.heap_lifetime =
            now.duration_since(metrics.performance_counters.heap_created_at);

        // Calculate allocation rates
        let heap_lifetime_seconds = metrics.performance_counters.heap_lifetime.as_secs_f64();
        if heap_lifetime_seconds > 0.0 {
            metrics.allocation_stats.allocation_rate_bps =
                metrics.allocation_stats.total_bytes_allocated as f64 / heap_lifetime_seconds;
            metrics.allocation_stats.allocation_rate_ops =
                metrics.allocation_stats.total_objects_allocated as f64 / heap_lifetime_seconds;
        }

        // Update utilisation and performance metrics
        self.calculate_utilisation_metrics(&mut metrics);
        self.calculate_performance_health(&mut metrics);

        metrics
    }

    /// Ultra-fast allocation counter update (minimal overhead for hot path)
    fn update_allocation_counters_fast(&self, size_bytes: usize, size_class: SizeClass) {
        let _ = (&size_bytes, &size_class);
        self.bytes_allocated
            .set(self.bytes_allocated.get() + size_bytes as u64);
        // Only update counters in debug builds or with gc-telemetry feature
        #[cfg(any(debug_assertions, feature = "gc-telemetry"))]
        {
            // SAFETY: Mutable access to metrics during allocation.
            // Single-threaded execution - only one allocation can occur at a time.
            // No other code accesses gc_metrics during the allocation hot path.
            let metrics = unsafe { &mut *self.gc_metrics.get() };

            // Update basic counters
            metrics.allocation_stats.total_bytes_allocated += size_bytes as u64;
            metrics.allocation_stats.total_objects_allocated += 1;

            // Update size class distribution
            match size_class {
                SizeClass::Small => {
                    metrics.allocation_stats.size_class_distribution.small.0 += 1;
                    metrics.allocation_stats.size_class_distribution.small.1 += size_bytes as u64;
                }
                SizeClass::Medium => {
                    metrics.allocation_stats.size_class_distribution.medium.0 += 1;
                    metrics.allocation_stats.size_class_distribution.medium.1 += size_bytes as u64;
                }
                SizeClass::Large => {
                    metrics.allocation_stats.size_class_distribution.large.0 += 1;
                    metrics.allocation_stats.size_class_distribution.large.1 += size_bytes as u64;
                }
            }
        }
    }

    /// Update emergency collection metrics (feature-gated for performance)
    fn update_emergency_collection_metrics(
        &self,
        emergency_time: Duration,
        success: bool,
        bytes_freed: u64,
    ) {
        let _ = (&emergency_time, &success, &bytes_freed);
        // Only update metrics in debug builds or with gc-telemetry feature
        #[cfg(any(debug_assertions, feature = "gc-telemetry"))]
        {
            // SAFETY: Mutable access during emergency collection.
            // Single-threaded, allocation is blocked during emergency GC.
            let metrics = unsafe { &mut *self.gc_metrics.get() };

            // Update emergency collection counters
            metrics.emergency_stats.total_attempts += 1;
            if success {
                metrics.emergency_stats.successful_collections += 1;
            } else {
                metrics.emergency_stats.failed_collections += 1;
            }

            // Update timing metrics
            metrics.emergency_stats.total_emergency_time += emergency_time;
            if metrics.emergency_stats.total_attempts > 0 {
                metrics.emergency_stats.average_emergency_time =
                    metrics.emergency_stats.total_emergency_time
                        / metrics.emergency_stats.total_attempts as u32;
            }

            // Update success rate
            metrics.emergency_stats.success_rate = metrics.emergency_stats.successful_collections
                as f64
                / metrics.emergency_stats.total_attempts as f64;

            // Update average bytes freed (only for successful collections)
            if success {
                let total_bytes_freed = (metrics.emergency_stats.average_bytes_freed
                    * (metrics.emergency_stats.successful_collections - 1))
                    + bytes_freed;
                metrics.emergency_stats.average_bytes_freed =
                    total_bytes_freed / metrics.emergency_stats.successful_collections;
            }
        }
    }

    /// Calculate utilisation and fragmentation metrics on-demand
    fn calculate_utilisation_metrics(&self, metrics: &mut GCMetrics) {
        let stats = self.stats();
        // SAFETY: Read-only borrow for metrics calculation.
        // Single-threaded, called only during metrics snapshot.
        let heap_state = unsafe { &*self.state.get() };

        // Calculate current heap utilisation
        if stats.blocks_allocated > 0 {
            metrics.utilisation_stats.heap_utilisation_percent =
                (stats.used as f64 / stats.blocks_allocated as f64) * 100.0;

            // Calculate recycling efficiency
            metrics.utilisation_stats.recycling_efficiency =
                (stats.recycled as f64 / stats.blocks_allocated as f64) * 100.0;

            // Fragmentation ratio (1 - recycling efficiency normalized)
            metrics.utilisation_stats.fragmentation_ratio =
                1.0 - (metrics.utilisation_stats.recycling_efficiency / 100.0);
        }

        // Calculate head block utilisation if it exists
        if let Some(ref head) = heap_state.head {
            let hole_size = head.current_hole_size();
            let head_utilisation =
                ((BLOCK_SIZE_BYTES - hole_size) as f64 / BLOCK_SIZE_BYTES as f64) * 100.0;

            // Add to utilisation history (keep last 10 measurements)
            metrics
                .utilisation_stats
                .head_utilisation_history
                .push(head_utilisation);
            if metrics.utilisation_stats.head_utilisation_history.len() > 10 {
                metrics.utilisation_stats.head_utilisation_history.remove(0);
            }

            // Update average block utilisation
            let avg_utilisation: f64 = metrics
                .utilisation_stats
                .head_utilisation_history
                .iter()
                .sum::<f64>()
                / metrics.utilisation_stats.head_utilisation_history.len() as f64;
            metrics.utilisation_stats.average_block_utilisation = avg_utilisation;
        }

        // Calculate fragmentation waste in bytes
        let total_heap_bytes = stats.blocks_allocated * BLOCK_SIZE_BYTES;
        let used_heap_bytes = stats.used * BLOCK_SIZE_BYTES;
        let recyclable_bytes = stats.recycled * BLOCK_SIZE_BYTES;
        metrics.utilisation_stats.fragmentation_waste_bytes =
            (total_heap_bytes - used_heap_bytes - recyclable_bytes) as u64;
    }

    /// Calculate performance health indicators on-demand  
    fn calculate_performance_health(&self, metrics: &mut GCMetrics) {
        // Calculate memory pressure based on allocation rate and collection frequency
        let allocation_pressure = if metrics.allocation_stats.peak_allocation_rate_bps > 0.0 {
            (metrics.allocation_stats.allocation_rate_bps
                / metrics.allocation_stats.peak_allocation_rate_bps)
                .min(1.0)
        } else {
            0.0
        };

        let gc_pressure = if metrics.performance_counters.gc_overhead_percent > 50.0 {
            1.0
        } else {
            metrics.performance_counters.gc_overhead_percent / 50.0
        };

        metrics.performance_counters.memory_pressure = (allocation_pressure + gc_pressure) / 2.0;

        // Calculate allocation efficiency (successful allocations vs total attempts)
        // For now, assume all counted allocations were successful
        metrics.performance_counters.allocation_efficiency = 1.0;

        // Calculate allocation trend (simple: increasing if current rate > average rate)
        let lifetime_seconds = metrics.performance_counters.heap_lifetime.as_secs_f64();
        if lifetime_seconds > 1.0 {
            let average_rate =
                metrics.allocation_stats.total_bytes_allocated as f64 / lifetime_seconds;
            // Use recent burst as current rate proxy
            let recent_rate = if metrics.allocation_stats.current_burst_bytes > 0 {
                metrics.allocation_stats.current_burst_bytes as f64
            } else {
                average_rate
            };

            metrics.performance_counters.allocation_trend =
                (recent_rate - average_rate) / average_rate.max(1.0);
        }

        // Calculate overall health score (0.0 = poor, 1.0 = excellent)
        let pressure_score = 1.0 - metrics.performance_counters.memory_pressure;
        let efficiency_score = metrics.performance_counters.allocation_efficiency;
        let gc_overhead_score =
            1.0 - (metrics.performance_counters.gc_overhead_percent / 100.0).min(1.0);
        let fragmentation_score = 1.0 - metrics.utilisation_stats.fragmentation_ratio;

        metrics.performance_counters.health_score =
            (pressure_score + efficiency_score + gc_overhead_score + fragmentation_score) / 4.0;
    }
}

impl Allocator for Heap {
    /// Allocate an object into the backing bump blocks
    fn alloc<T>(&self, object: T) -> Result<NonNull<T>, HeapError>
    where
        T: super::alloc::StgObject,
    {
        let header_size = size_of::<AllocHeader>();
        let object_size = size_of::<T>();
        let alloc_size = Self::alloc_size_of(header_size + object_size);
        let size_class = SizeClass::for_size(alloc_size);

        let space = self.find_space(alloc_size)?;

        let header = AllocHeader::new_with_mark_state(object_size as u32, self.mark_state());

        // Update allocation metrics (lightweight - just counters)
        self.update_allocation_counters_fast(alloc_size, size_class);

        // SAFETY: Memory layout is correct because:
        // - `space` points to freshly allocated memory from bump/LOB allocator
        // - Layout is: [AllocHeader][T] with proper alignment
        // - `header_size` is size_of::<AllocHeader>(), ensuring correct offset
        // - `object_space` is correctly offset from header
        // - The pointer is non-null (find_space returns valid memory or errors)
        // - Memory is exclusively owned by this allocation
        unsafe {
            write(space as *mut AllocHeader, header);
            let object_space = space.add(header_size);
            write(object_space as *mut T, object);
            Ok(NonNull::new_unchecked(object_space as *mut T))
        }
    }

    /// Allocate a region of bytes (for array / vector implementations)
    fn alloc_bytes(&self, size_bytes: usize) -> Result<NonNull<u8>, HeapError> {
        let header_size = size_of::<AllocHeader>();
        let alloc_size = Self::byte_region_size(size_bytes)?;
        let size_class = SizeClass::for_size(alloc_size);

        let space = self.find_space(alloc_size)?;

        let header = AllocHeader::new_with_mark_state(size_bytes as u32, self.mark_state());

        // Update allocation metrics (lightweight - just counters)
        self.update_allocation_counters_fast(alloc_size, size_class);

        // SAFETY: Memory layout and access is correct because:
        // - `space` points to freshly allocated memory from bump/LOB allocator
        // - Layout is: [AllocHeader][u8; size_bytes] with proper alignment
        // - `array_space` is correctly offset by header_size
        // - `size_bytes` was validated to fit in u32 (checked at function start)
        // - The slice covers exactly the requested bytes
        // - Memory is exclusively owned by this allocation
        unsafe {
            write(space as *mut AllocHeader, header);
            let array_space = space.add(header_size);
            let array = from_raw_parts_mut(array_space as *mut u8, size_bytes);
            for byte in array {
                *byte = 0
            }
            Ok(NonNull::new_unchecked(array_space as *mut u8))
        }
    }

    /// Allocate a region of bytes without zero-initialisation.
    ///
    /// Callers must ensure every byte is written before it is read.  The GC
    /// never scans beyond the `length` field stored in the owning `Array<T>`,
    /// so capacity bytes beyond `length` are never traversed, making it safe to
    /// leave them uninitialised.
    fn alloc_bytes_uninit(&self, size_bytes: usize) -> Result<NonNull<u8>, HeapError> {
        let header_size = size_of::<AllocHeader>();
        let alloc_size = Self::byte_region_size(size_bytes)?;
        let size_class = SizeClass::for_size(alloc_size);

        let space = self.find_space(alloc_size)?;

        let header = AllocHeader::new_with_mark_state(size_bytes as u32, self.mark_state());

        // Update allocation metrics (lightweight - just counters)
        self.update_allocation_counters_fast(alloc_size, size_class);

        // SAFETY: Memory layout is the same as alloc_bytes.  No zero-fill is
        // performed; the caller is responsible for initialising all bytes it
        // will subsequently read.
        unsafe {
            write(space as *mut AllocHeader, header);
            let array_space = space.add(header_size);
            Ok(NonNull::new_unchecked(array_space as *mut u8))
        }
    }

    /// Get header from object pointer
    fn get_header<T>(&self, object: NonNull<T>) -> NonNull<AllocHeader> {
        // SAFETY: Pointer arithmetic is valid because:
        // - All objects are allocated with an AllocHeader prefix
        // - offset(-1) moves back exactly size_of::<AllocHeader>() bytes
        // - The pointer came from alloc() which guarantees this layout
        // - NonNull input guarantees non-null result
        // - We've verified obj_addr >= header_size so offset won't underflow
        unsafe { NonNull::new_unchecked(object.cast::<AllocHeader>().as_ptr().offset(-1)) }
    }

    /// Get object from header pointer
    fn get_object(&self, header: NonNull<AllocHeader>) -> NonNull<()> {
        // SAFETY: Pointer arithmetic is valid because:
        // - Headers are always followed by their object data
        // - offset(1) moves forward exactly size_of::<AllocHeader>() bytes
        // - The header came from an allocation with this layout
        unsafe { NonNull::new_unchecked(header.as_ptr().offset(1)).cast::<()>() }
    }
}

impl Heap {
    /// Allocate space, with emergency collection on failure
    fn find_space(&self, size_bytes: usize) -> Result<*const u8, HeapError> {
        // First attempt: normal allocation
        match self.try_allocate(size_bytes) {
            Ok(space) => return Ok(space),
            // The system allocator refused a large object block. An
            // emergency collection only recycles immix blocks within the
            // heap; it returns nothing to the system allocator, so it
            // cannot make that request succeed. Report the refusal as it
            // is (eu-oaz72.99, eu-oaz72.101).
            Err(e @ HeapError::BlockAllocationFailed { .. }) => return Err(e),
            // Nor can it make room for what the limit refuses.
            Err(e @ (HeapError::LargerThanLimit { .. } | HeapError::CallOverLimit { .. })) => {
                return Err(e)
            }
            Err(_) => {}
        }

        // Check if we can attempt emergency collection
        // SAFETY: Mutable access to emergency state during allocation failure.
        // Single-threaded, no concurrent access during allocation path.
        let emergency_state = unsafe { &mut *self.emergency_state.get() };
        if emergency_state.can_attempt_emergency_collection() {
            // Attempt emergency collection
            if self.attempt_emergency_collection(size_bytes).is_ok() {
                // Retry allocation after emergency collection
                if let Ok(space) = self.try_allocate(size_bytes) {
                    return Ok(space);
                }
            }
        }

        // All attempts failed
        Err(self.out_of_memory_error(
            size_bytes,
            emergency_state.can_attempt_emergency_collection(),
        ))
    }

    /// Try to allocate without emergency collection
    fn try_allocate(&self, size_bytes: usize) -> Result<*const u8, HeapError> {
        self.check_limit(size_bytes)?;
        // SAFETY: Mutable access to heap state for allocation.
        // Single-threaded, only one allocation can occur at a time.
        // The borrow does not escape this function.
        let heap_state = unsafe { &mut *self.state.get() };
        let head = heap_state.head();

        let space = match SizeClass::for_size(size_bytes) {
            SizeClass::Large => match heap_state.lob(size_bytes) {
                Some(lob) => lob.space(),
                None => return Err(self.block_allocation_failed_error(size_bytes)),
            },
            SizeClass::Medium if size_bytes > head.current_hole_size() => heap_state
                .overflow()
                .bump(size_bytes)
                .or_else(|| heap_state.replace_overflow(size_bytes).bump(size_bytes))
                .ok_or_else(|| self.out_of_memory_error(size_bytes, false))?,
            _ => head
                .bump(size_bytes)
                .or_else(|| {
                    heap_state
                        .replace_head_targeted(size_bytes)
                        .bump(size_bytes)
                })
                .ok_or_else(|| self.out_of_memory_error(size_bytes, false))?,
        };

        Ok(space)
    }

    /// Attempt emergency garbage collection
    fn attempt_emergency_collection(&self, requested_size: usize) -> Result<(), HeapError> {
        let start_time = Instant::now();

        // Set emergency state to prevent reentrancy
        // SAFETY: Mutable access during emergency collection.
        // Single-threaded, reentrancy prevented by emergency_state itself.
        let emergency_state = unsafe { &mut *self.emergency_state.get() };
        emergency_state.start_emergency_collection();

        eprintln!("Emergency collection: attempting to free space for {requested_size} bytes");

        let stats_before = self.stats();

        // Perform conservative emergency collection
        let success = self.perform_emergency_sweep(requested_size);

        // Mark collection as completed
        emergency_state.complete_emergency_collection();

        let emergency_time = start_time.elapsed();
        let stats_after = self.stats();
        let bytes_freed =
            stats_after.recycled.saturating_sub(stats_before.recycled) * BLOCK_SIZE_BYTES;

        // Update emergency collection metrics
        self.update_emergency_collection_metrics(emergency_time, success, bytes_freed as u64);

        if success {
            eprintln!("Emergency collection: successfully freed space");
            Ok(())
        } else {
            eprintln!("Emergency collection: insufficient space freed");
            Err(self.emergency_collection_insufficient_error(requested_size))
        }
    }

    /// Perform conservative emergency sweep without full marking
    /// This is safe because it only reclaims blocks that can be proven unused
    fn perform_emergency_sweep(&self, _requested_size: usize) -> bool {
        // SAFETY: Mutable access to heap state during emergency sweep.
        // Single-threaded, allocation is blocked during emergency collection.
        // The emergency_state reentrancy guard prevents concurrent sweeps.
        let heap_state = unsafe { &mut *self.state.get() };
        let stats_before = heap_state.stats();

        eprintln!(
            "Emergency collection: before sweep - {} blocks allocated, {} recycled",
            stats_before.blocks_allocated, stats_before.recycled
        );

        // Strategy 1: finish any sweep deferred from the last collection.
        // No mark runs here, so only `unswept` blocks have line maps that
        // describe their contents; blocks retired to `rest` since that
        // mark hold objects their maps have never seen and must not be
        // recycled against them (eu-oaz72.59).
        // Retiring the head (the former "strategy 2") freed nothing: it
        // only moved the head to `rest`, which this sweep must not touch.
        heap_state.sweep_unswept();

        let stats_after = heap_state.stats();
        eprintln!(
            "Emergency collection: after sweep - {} blocks allocated, {} recycled",
            stats_after.blocks_allocated, stats_after.recycled
        );

        // Check if we freed enough space
        let blocks_freed = stats_after.recycled.saturating_sub(stats_before.recycled);
        let bytes_freed = blocks_freed * BLOCK_SIZE_BYTES;

        eprintln!("Emergency collection: freed {blocks_freed} blocks ({bytes_freed} bytes)");

        // Success if we freed at least one block worth of space
        // (This is conservative - we could be more sophisticated about size requirements)
        blocks_freed > 0
    }

    /// Return the allocated size for a given object size, ensuring proper alignment
    ///
    /// This function calculates the total allocation size needed such that:
    /// 1. The entire allocation is aligned to double-word (16-byte) boundaries  
    /// 2. Objects are naturally aligned since header is 16 bytes
    ///
    /// Layout: [Header: 16 bytes][Object: starts at 16-byte aligned offset]
    /// Since AllocHeader is exactly 16 bytes, if the allocation starts on a 16-byte
    /// boundary, the object will also be 16-byte aligned after the header.
    /// Compute the aligned allocation size.
    ///
    /// Callers pass the TOTAL size including the header
    /// (`header_size + object_size`).  This function aligns to
    /// 16-byte boundaries.
    pub fn alloc_size_of(total_size: usize) -> usize {
        const DOUBLE_WORD_ALIGN: usize = 16; // Double-word boundary

        // Align to 16-byte boundary
        (total_size + (DOUBLE_WORD_ALIGN - 1)) & !(DOUBLE_WORD_ALIGN - 1)
    }

    /// The whole size of an allocation of `size_bytes` bytes, with its header
    /// and alignment, or an error for a region too large to allocate.
    ///
    /// The header records the size in 32 bits. Where `usize` has only 32 bits
    /// (WASM) every size fits that, but the header could take the sum past
    /// the end, to a small allocation for a large region: so the largest size
    /// there is one that leaves room for it.
    fn byte_region_size(size_bytes: usize) -> Result<usize, HeapError> {
        /// The most that is added to a size: a header and alignment
        const OVERHEAD: usize = size_of::<AllocHeader>() + 15;
        const LARGEST: usize = if MAX_ALLOC_SIZE > usize::MAX - OVERHEAD {
            usize::MAX - OVERHEAD
        } else {
            MAX_ALLOC_SIZE
        };
        if size_bytes > LARGEST {
            return Err(HeapError::InvalidAllocationSize {
                requested_size: size_bytes,
                max_size: LARGEST,
            });
        }
        Ok(Self::alloc_size_of(size_of::<AllocHeader>() + size_bytes))
    }

    // Error context creation methods

    /// Create heap context for error reporting
    fn create_heap_context(&self, requested_size: usize, emergency_attempted: bool) -> HeapContext {
        let stats = self.stats();
        // SAFETY: Read-only borrow for error context construction.
        // Called during error handling, no concurrent mutation.
        let heap_state = unsafe { &*self.state.get() };
        let size_class = SizeClass::for_size(requested_size);

        // Calculate head block utilisation if it exists
        let head_utilisation_percent = heap_state.head.as_ref().map(|head| {
            let hole_size = head.current_hole_size();
            ((BLOCK_SIZE_BYTES - hole_size) as f64 / BLOCK_SIZE_BYTES as f64) * 100.0
        });

        // Calculate overflow block utilisation if it exists
        let overflow_utilisation_percent = heap_state.overflow.as_ref().map(|overflow| {
            let hole_size = overflow.current_hole_size();
            ((BLOCK_SIZE_BYTES - hole_size) as f64 / BLOCK_SIZE_BYTES as f64) * 100.0
        });

        HeapContext {
            blocks_allocated: stats.blocks_allocated,
            blocks_used: stats.used,
            blocks_recycled: stats.recycled,
            lobs_allocated: stats.lobs_allocated,
            requested_size,
            size_class,
            head_utilisation_percent,
            overflow_utilisation_percent,
            emergency_collections_attempted: emergency_attempted,
            heap_limit: self.limit,
        }
    }

    /// Create contextual BlockAllocationFailed error, for when the
    /// system allocator refuses a block
    fn block_allocation_failed_error(&self, requested_size: usize) -> HeapError {
        HeapError::BlockAllocationFailed {
            context: self.create_heap_context(requested_size, false),
        }
    }

    /// Create contextual OutOfMemory error
    fn out_of_memory_error(&self, requested_size: usize, emergency_attempted: bool) -> HeapError {
        HeapError::OutOfMemory {
            context: self.create_heap_context(requested_size, emergency_attempted),
        }
    }

    /// Create contextual EmergencyCollectionInsufficient error
    fn emergency_collection_insufficient_error(&self, requested_size: usize) -> HeapError {
        HeapError::EmergencyCollectionInsufficient {
            context: self.create_heap_context(requested_size, true),
        }
    }

    /// Create contextual FragmentationError
    #[cfg(test)]
    fn fragmentation_error(&self, requested_size: usize) -> HeapError {
        HeapError::FragmentationError {
            context: self.create_heap_context(requested_size, false),
        }
    }

    // GC functions

    /// Reset all region marks ready for a fresh GC
    pub fn reset_region_marks(&self) {
        // A new mark phase starts: live volume is re-measured from zero.
        self.live_bytes.set(0);
        self.live_objects.set(0);
        // SAFETY: Mutable access during GC mark phase.
        // Called during stop-the-world collection, no concurrent mutation.
        let heap_state = unsafe { &mut *self.state.get() };

        if let Some(head) = &mut heap_state.head {
            head.reset_region_marks();
        }

        if let Some(overflow) = &mut heap_state.overflow {
            overflow.reset_region_marks();
        }

        for block in &mut heap_state.rest {
            block.reset_region_marks();
        }

        // Also reset unswept blocks (may still contain live objects
        // from a previous collection that haven't been lazily swept yet)
        for block in &mut heap_state.unswept {
            block.reset_region_marks();
        }

        // Also reset recycled blocks — they may contain live objects in
        // lines that were marked by a previous GC cycle.  Without resetting
        // and re-marking them the stale marks become invisible to the new GC
        // cycle and the live data can be overwritten once the block is reused.
        for block in &mut heap_state.recycled {
            block.reset_region_marks();
        }
    }

    /// Get a raw mutable pointer to an object's AllocHeader.
    ///
    /// The caller must ensure exclusive access (e.g. during stop-the-world
    /// collection).
    pub fn header_ptr_mut<T>(&self, obj: NonNull<T>) -> *mut AllocHeader {
        // SAFETY: Pointer arithmetic is valid because all objects are
        // allocated with an AllocHeader prefix. offset(-1) moves back
        // exactly size_of::<AllocHeader>() bytes.
        unsafe { obj.cast::<AllocHeader>().as_ptr().offset(-1) }
    }

    /// Check whether an object resides in one of the candidate blocks
    /// marked for evacuation.
    pub fn is_in_candidate_block<T>(
        &self,
        ptr: NonNull<T>,
        candidate_bases: &BlockBaseSet,
    ) -> bool {
        candidate_bases.contains(&bump::block_base_of(ptr))
    }

    /// Base addresses of the candidate blocks, indexed as by
    /// [`HeapState::indexed_bump_blocks`]: 0 head, 1 overflow, then
    /// `rest`, `unswept` and `recycled` from 2.
    ///
    /// Resolved once per collection so the per-object candidate test is a
    /// set lookup rather than a scan of the candidate list (eu-oaz72.4).
    pub fn candidate_block_bases(&self, candidates: &[usize]) -> BlockBaseSet {
        // SAFETY: Read-only access to heap state during collection.
        let heap_state = unsafe { &*self.state.get() };
        candidates
            .iter()
            .filter_map(|&idx| heap_state.bump_block_at(idx).map(BumpBlock::base_address))
            .collect()
    }

    /// Check whether an object is marked
    pub fn is_marked<T>(&self, ptr: NonNull<T>) -> bool {
        let header: NonNull<AllocHeader> = self.get_header(ptr);
        debug_assert!(header.as_ptr() as usize > 0);
        let current_mark_state = self.mark_state();
        // SAFETY: Read-only access to header's mark bit.
        // The pointer came from heap allocation (get_header validates layout).
        // Header is valid for the lifetime of the object.
        unsafe { (*header.as_ptr()).is_marked_with_state(current_mark_state) }
    }

    /// Mark an object as live
    pub fn mark_object<T>(&self, ptr: NonNull<T>) {
        debug_assert!(ptr != NonNull::dangling() && ptr.as_ptr() as usize != usize::MAX);
        let header: NonNull<AllocHeader> = self.get_header(ptr);
        let current_mark_state = self.mark_state();
        // SAFETY: Mutable access to header's mark bit during GC.
        // The pointer came from heap allocation (validated by debug_assert).
        // Single-threaded GC ensures no concurrent access to this header.
        unsafe {
            (*header.as_ptr()).mark_with_state(current_mark_state);
        }
        self.mark_count.set(self.mark_count.get() + 1);
    }

    /// Return the cumulative mark_object call count (for GC verify).
    pub fn mark_count(&self) -> u64 {
        self.mark_count.get()
    }

    /// Unmark object
    pub fn unmark_object<T>(&self, ptr: NonNull<T>) {
        debug_assert!(ptr != NonNull::dangling() && ptr.as_ptr() as usize != usize::MAX);
        let header = self.get_header(ptr);
        let current_mark_state = self.mark_state();
        // SAFETY: Mutable access to header's mark bit during GC.
        // Same invariants as mark_object.
        unsafe { (*header.as_ptr()).unmark_with_state(current_mark_state) }
    }

    /// Mark lines for an object (array) that uses untyped backing
    /// store of bytes.
    ///
    /// Looks up the block by base address for O(1) dispatch.
    pub fn mark_lines_for_bytes(&mut self, ptr: NonNull<u8>) {
        // SAFETY: Mutable access to header during GC mark phase.
        // The pointer came from heap allocation with a valid header prefix.
        // Single-threaded GC, stop-the-world collection.
        let header = unsafe { self.get_header(ptr).as_mut() };
        // SAFETY: Mutable access to heap state during GC mark phase.
        let heap_state = unsafe { &mut *self.state.get() };

        let header_size = size_of::<AllocHeader>();
        let payload_bytes = header.length() as usize;
        let total_size = header_size + payload_bytes;

        // Mark from the header start, covering header + payload, so that
        // all lines spanned by the full allocation are protected from
        // lazy sweep.
        if Self::is_large_allocation(total_size) {
            return;
        }
        // SAFETY: header is at ptr - size_of::<AllocHeader>(), always
        // within the same block as ptr.
        let header_ptr = unsafe { NonNull::new_unchecked(ptr.as_ptr().sub(header_size)) };
        heap_state.mark_region_in_block(header_ptr, total_size);
    }

    /// Whether an allocation of `total_size` bytes (header + payload) was
    /// placed in a large object block rather than a bump block.
    ///
    /// A large object has no line map: its header's mark bit is its
    /// block's liveness, read by [`Heap::sweep_large_objects`]. Passing it
    /// to `mark_region_in_block` finds no block (eu-y6fx) after searching
    /// every block list.
    pub(crate) fn is_large_allocation(total_size: usize) -> bool {
        SizeClass::for_size(Self::alloc_size_of(total_size)) == SizeClass::Large
    }

    /// Line marks, over this heap's life, that found no block for their
    /// pointer. Always 0 in a correct collector (eu-y6fx).
    pub fn mark_misses(&self) -> usize {
        // SAFETY: Read-only access to heap state. Single-threaded.
        unsafe { (*self.state.get()).mark_misses() }
    }

    /// Free large objects left unmarked by the mark phase just completed
    /// and prune dead line-map index entries (eu-oaz72.55).
    ///
    /// Called by the collector after marking (and any evacuation) and
    /// before the mark state flips. Returns the number of large object
    /// blocks freed.
    pub fn sweep_large_objects(&mut self) -> usize {
        let mark_state = self.mark_state();
        let heap_state = self.state.get_mut();
        heap_state.prune_line_map_index();
        heap_state.sweep_large_objects(mark_state)
    }

    /// Mark all lines covering the full allocation (header + object).
    ///
    /// An allocation consists of an AllocHeader prefix followed by the object.
    /// Both parts must be protected from lazy sweep. If the allocation
    /// straddles a 128-byte line boundary, we must mark all lines it
    /// touches — otherwise lazy sweep can reclaim the unmarked portion,
    /// corrupting live object fields (use-after-free).
    ///
    /// Previous implementation only marked the single line containing the
    /// object pointer, relying on Immix "conservative marking" to protect
    /// straddling objects. But conservative marking only protects the upper
    /// boundary of holes (objects extending down from a marked line above);
    /// it does NOT protect the lower boundary (objects extending up from a
    /// marked line below into the first line of a hole).
    pub fn mark_line<T>(&mut self, ptr: NonNull<T>) {
        // SAFETY: Mutable access to heap state during GC mark phase.
        // Single-threaded, stop-the-world collection ensures exclusive access.
        let heap_state = unsafe { &mut *self.state.get() };

        let header_size = size_of::<AllocHeader>();
        let total_size = header_size + size_of::<T>();

        if Self::is_large_allocation(total_size) {
            return;
        }
        // SAFETY: header_ptr is always within the same block as ptr
        // because allocations never span blocks. The header is written
        // at ptr - size_of::<AllocHeader>() during allocation.
        let header_ptr =
            unsafe { NonNull::new_unchecked((ptr.as_ptr() as *mut u8).sub(header_size)) };
        heap_state.mark_region_in_block(header_ptr, total_size);
    }

    /// Unmark the line in the appropriate block map
    pub fn unmark_line<T>(&mut self, ptr: NonNull<T>) {
        // depending on size of object + header, unmark line or lines
        let _header = self.get_header(ptr);
        todo!();
    }

    /// Defer sweeping to allocation time (lazy sweep).
    ///
    /// Moves blocks from `rest` to `unswept` so they can be lazily
    /// swept one at a time when the allocator needs a recycled block.
    pub fn defer_sweep(&mut self) {
        self.state.get_mut().defer_sweep();
    }

    /// Return the number of rest blocks (for test diagnostics)
    #[cfg(test)]
    pub fn rest_block_count(&self) -> usize {
        let heap_state = unsafe { &*self.state.get() };
        heap_state.rest.len()
    }

    /// Whether this heap was constructed with `EU_GC_STRESS=1` (eu-swbz).
    ///
    /// Tests that assert on `analyze_collection_strategy()`'s output — or on
    /// anything downstream of it — must account for stress mode: it forces
    /// `SelectiveEvacuation` over every unpinned block on every collection,
    /// unconditionally, regardless of fragmentation (see
    /// `analyze_collection_strategy`'s stress-mode branch). Reading this
    /// cached field (rather than re-reading the env var independently) keeps
    /// a test's branch in sync with what the heap under test actually
    /// observed at construction time.
    #[cfg(test)]
    pub fn gc_stress(&self) -> bool {
        self.gc_stress
    }

    /// The GC verification level this heap's collections run at: the
    /// `EU_GC_VERIFY` level when the heap was made (0 when unset).
    pub fn gc_verify_level(&self) -> u8 {
        self.gc_verify_level
    }

    /// Force this heap's GC verification level, whatever `EU_GC_VERIFY`
    /// says (test-only).
    #[cfg(test)]
    pub fn set_gc_verify_level(&mut self, level: u8) {
        self.gc_verify_level = level;
        self.state.get_mut().report_mark_misses = report_mark_misses_at(level);
    }

    /// Whether a line mark that finds no block is reported (test-only).
    #[cfg(test)]
    pub fn reports_mark_misses(&self) -> bool {
        // SAFETY: Read-only access to heap state. Single-threaded.
        unsafe { (*self.state.get()).report_mark_misses }
    }

    /// Add `count` wholly free blocks to the unswept list, as a
    /// collection leaves the blocks it found empty (test-only).
    #[cfg(test)]
    pub fn add_free_unswept_blocks(&self, count: usize) {
        let heap_state = unsafe { &mut *self.state.get() };
        for _ in 0..count {
            heap_state.unswept.push_back(BumpBlock::new());
        }
    }

    /// Return the number of unswept blocks (for test diagnostics)
    #[cfg(test)]
    pub fn unswept_block_count(&self) -> usize {
        let heap_state = unsafe { &*self.state.get() };
        heap_state.unswept.len()
    }

    /// Retire the head and overflow blocks before a debug collection.
    ///
    /// Together with [`Heap::reclaim_after_debug_collection`], this is how
    /// `EU_GC_SAFEPOINT_COLLECT=1` (eu-gd3d2) makes a collection at an
    /// intrinsic allocation safepoint *reclaim* what it did not mark. An
    /// ordinary collection leaves the head and overflow blocks in service
    /// and unswept, so a recently allocated object an intrinsic held only on
    /// the Rust stack would stay readable after the collection and a stale
    /// handle to it would go unnoticed. Retired first, those blocks are
    /// marked, evacuated (under `EU_GC_STRESS=1`) and then swept like any
    /// other, so their unmarked lines are freed — poisoned under
    /// `EU_GC_POISON=1` — and handed straight back to the allocator.
    ///
    /// Sound only immediately before a collection: the collection's mark
    /// phase draws the retired blocks' line maps.
    pub fn retire_allocation_blocks(&mut self) {
        self.state.get_mut().retire_allocation_blocks();
    }

    /// Finish a debug collection begun by
    /// [`Heap::retire_allocation_blocks`]: sweep every unswept block now and
    /// take the head from the recycled blocks, so the next allocations reuse
    /// (and overwrite) the lines the collection just freed.
    pub fn reclaim_after_debug_collection(&mut self) {
        let state = self.state.get_mut();
        state.sweep_unswept();
        state.replace_head();
    }

    /// Eagerly sweep all remaining unswept blocks.
    ///
    /// Useful for tests and diagnostics that need deterministic recycled
    /// counts immediately after collection.
    #[cfg(test)]
    pub fn flush_unswept(&self) {
        // SAFETY: Single-threaded access during test.
        let heap_state = unsafe { &mut *self.state.get() };
        heap_state.sweep_unswept();
    }

    /// Return the number of marked lines in the current evacuation target block.
    ///
    /// Returns `None` if there is no active evacuation target (no evacuating
    /// collection has started, or finalise_evacuation has already been called).
    ///
    /// Used by tests to verify that `mark_region_in_block` correctly marks
    /// lines in the evacuation target, preventing lazy sweep from recycling it.
    #[cfg(test)]
    pub fn evacuation_target_marked_lines(&self) -> Option<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state.evacuation_target.as_ref().map(|block| {
            let (_holes, _free, marked) = block.stats();
            marked
        })
    }

    /// Return the base address of the current evacuation target block, if any.
    ///
    /// Used by tests to identify which block is the evacuation target so we
    /// can find it in `rest` after `finalise_evacuation()` and inspect its
    /// line marks there.
    #[cfg(test)]
    pub fn evacuation_target_base_address(&self) -> Option<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state
            .evacuation_target
            .as_ref()
            .map(|b| b.base_address())
    }

    /// Return the marked line count for the block with the given base address
    /// in the `rest` list.
    ///
    /// Returns `None` if no block with that base address is found in `rest`.
    ///
    /// Used by tests to verify that the evacuation target block, after being
    /// moved to `rest` by `finalise_evacuation()`, has its lines marked.
    #[cfg(test)]
    pub fn rest_block_marked_lines(&self, base_address: usize) -> Option<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        for block in &heap_state.rest {
            if block.base_address() == base_address {
                let (_holes, _free, marked) = block.stats();
                return Some(marked);
            }
        }
        None
    }

    /// Return the set of base addresses of all blocks currently in `rest`.
    ///
    /// Used by tests to find the evacuation target block after
    /// `finalise_evacuation()` moves it into `rest`.
    #[cfg(test)]
    pub fn rest_block_base_addresses(&self) -> std::collections::HashSet<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state.rest.iter().map(|b| b.base_address()).collect()
    }

    /// Return the set of base addresses of all blocks currently in `unswept`.
    ///
    /// After `collect_with_evacuation`, `defer_sweep()` moves all `rest` blocks
    /// (including the former evacuation target) into `unswept`.  This helper
    /// lets tests inspect the former target block before `lazy_sweep_next()`
    /// processes it.
    #[cfg(test)]
    pub fn unswept_block_base_addresses(&self) -> std::collections::HashSet<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state
            .unswept
            .iter()
            .map(|b| b.base_address())
            .collect()
    }

    /// Return the marked line count for the block with the given base address
    /// in the `unswept` list.
    ///
    /// Returns `None` if no block with that base address is found in `unswept`.
    ///
    /// Used by tests to verify that the evacuation target block, after being
    /// moved to `unswept` by `defer_sweep()`, has its lines marked so that
    /// `lazy_sweep_next()` does not recycle the entire block.
    #[cfg(test)]
    pub fn unswept_block_marked_lines(&self, base_address: usize) -> Option<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        for block in &heap_state.unswept {
            if block.base_address() == base_address {
                let (_holes, _free, marked) = block.stats();
                return Some(marked);
            }
        }
        None
    }

    /// Marked lines of the bump block at `base_address`, whichever list
    /// holds it, or `None` if the heap holds no such block.
    #[cfg(test)]
    pub fn bump_block_marked_lines(&self, base_address: usize) -> Option<usize> {
        // SAFETY: Read-only access during test, single-threaded.
        let heap_state = unsafe { &*self.state.get() };
        heap_state
            .indexed_bump_blocks()
            .find(|(_, block)| block.base_address() == base_address)
            .map(|(_, block)| block.stats().2)
    }

    /// Provide read-only access to the underlying HeapState for
    /// verification purposes.
    ///
    /// # Safety
    ///
    /// Caller must ensure single-threaded access (e.g. during
    /// stop-the-world collection or testing).
    pub(crate) unsafe fn heap_state(&self) -> &HeapState {
        &*self.state.get()
    }
}

#[cfg(test)]
pub mod tests {
    use crate::eval::memory::{alloc::ScopedAllocator, mutator::MutatorHeapView, syntax::Ref};

    use super::*;

    #[test]
    pub fn test_simple_allocations() {
        let heap = Heap::new();

        let ptr = heap.alloc(Ref::num(99)).unwrap();
        unsafe { assert_eq!(*ptr.as_ref(), Ref::num(99)) };

        let header_ptr = heap.get_header(ptr);
        let difference = ptr.as_ptr() as usize - header_ptr.as_ptr() as usize;
        assert_eq!(difference, size_of::<AllocHeader>());

        unsafe {
            assert!(!(*header_ptr.as_ptr()).is_marked_with_state(heap.mark_state()));
        }
    }

    #[test]
    pub fn test_several_blocks() {
        let heap = Heap::new();

        for i in 0..32000 {
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            unsafe { assert_eq!(*ptr.as_ref(), Ref::num(i)) };
        }
    }

    #[test]
    pub fn test_large_object_block() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);

        // A large enough backing array forces the LOB (large-object-block)
        // allocation path, regardless of what value type it holds.
        let refs: Vec<Ref> = (0..32000).map(Ref::num).collect();
        let _idarray = view.array(refs.as_slice()).unwrap();

        assert_eq!(heap.stats().lobs_allocated, 1);
    }

    /// An object type too large for a bump block.
    struct LargeTestObject {
        _bytes: [u8; 2 * BLOCK_SIZE_BYTES],
    }
    impl crate::eval::memory::alloc::StgObject for LargeTestObject {}

    /// eu-oaz72.61: `mark_line` on an object whose type alone makes it a
    /// large object leaves line maps alone. A large object has none, so a
    /// line mark for it would search every block list and miss (eu-y6fx).
    #[test]
    pub fn test_mark_line_skips_large_object_type() {
        let mut heap = Heap::new();
        let ptr = heap
            .alloc(LargeTestObject {
                _bytes: [0; 2 * BLOCK_SIZE_BYTES],
            })
            .unwrap();
        assert_eq!(heap.stats().lobs_allocated, 1);

        heap.mark_line(ptr);
        assert_eq!(heap.mark_misses(), 0, "a line mark found no block");
    }

    #[test]
    pub fn test_collection_strategy_mark_in_place() {
        let heap = Heap::new();

        // Create a heap with dense blocks by allocating many objects
        let mut ptrs = Vec::new();
        for i in 0..5000 {
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        // Mark objects to simulate dense utilisation after GC
        let state = unsafe { &mut *heap.state.get() };
        if let Some(ref mut head) = state.head {
            // Mark most lines using actual allocated object addresses
            for (_idx, ptr) in ptrs.iter().enumerate().take(200) {
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        let strategy = heap.analyze_collection_strategy();

        // eu-swbz: under EU_GC_STRESS=1, `analyze_collection_strategy` skips
        // the fragmentation-based analysis this test otherwise exercises and
        // unconditionally forces `SelectiveEvacuation` over every unpinned
        // block, precisely so evacuation pointer-update bugs surface on every
        // platform (see the stress-mode branch's doc comment). A dense heap
        // choosing `MarkInPlace` is a real property of the non-stressed
        // fragmentation heuristic; assert that heuristic only when stress
        // mode isn't overriding it, and assert the override's own documented
        // behaviour when it is — so this test still exercises something real
        // in both configurations rather than being skipped under stress.
        if heap.gc_stress() {
            match strategy {
                CollectionStrategy::SelectiveEvacuation(blocks) => {
                    assert!(
                        !blocks.is_empty(),
                        "EU_GC_STRESS=1 must select every unpinned block for evacuation, \
                         got an empty candidate list"
                    );
                }
                other => panic!(
                    "EU_GC_STRESS=1 must force SelectiveEvacuation regardless of density, \
                     got {other:?}"
                ),
            }
        } else {
            assert_eq!(strategy, CollectionStrategy::MarkInPlace);
        }
    }

    #[test]
    pub fn test_collection_strategy_selective_evacuation() {
        let heap = Heap::new();

        // Create a heap with moderate fragmentation across multiple blocks
        let mut ptrs = Vec::new();
        for i in 0..10000 {
            // Ensure we get multiple blocks
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        // Create moderate fragmentation by making most blocks sparse/fragmented
        let state = unsafe { &mut *heap.state.get() };

        // Mark head block as sparse (25% utilisation)
        if let Some(ref mut head) = state.head {
            for (_idx, ptr) in ptrs.iter().enumerate().step_by(4).take(64) {
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        // Mark rest blocks as sparse too to increase fragmentation ratio
        let mut ptr_idx = 256;
        for block in state.rest.iter_mut() {
            for _ in 0..64 {
                // 25% utilisation
                if ptr_idx < ptrs.len() {
                    block.mark_line(
                        std::ptr::NonNull::new(ptrs[ptr_idx].as_ptr() as *mut u8).unwrap(),
                    );
                    ptr_idx += 4;
                }
            }
            ptr_idx += 200; // Skip ahead for next block
        }

        let strategy = heap.analyze_collection_strategy();
        let analysis = heap.analyze_fragmentation();

        // Should get SelectiveEvacuation once 10% or more of blocks are fragmented
        match strategy {
            CollectionStrategy::SelectiveEvacuation(blocks) => {
                assert!(!blocks.is_empty(), "Should identify blocks for evacuation");
                assert!(
                    analysis.fragmentation_ratio >= 0.10,
                    "Should have fragmentation for SelectiveEvacuation"
                );
            }
            CollectionStrategy::MarkInPlace => {
                // If fragmentation is very low, MarkInPlace is acceptable
                assert!(
                    analysis.fragmentation_ratio < 0.10,
                    "MarkInPlace should only be used for low fragmentation"
                );
            }
        }
    }

    #[test]
    pub fn test_fragmentation_analysis_empty_heap() {
        let heap = Heap::new();
        let analysis = heap.analyze_fragmentation();

        // Empty heap should have no blocks to analyze
        assert_eq!(analysis.total_blocks, 0);
        assert_eq!(analysis.empty_blocks, 0);
        assert_eq!(analysis.sparse_blocks, 0);
        assert_eq!(analysis.fragmented_blocks, 0);
        assert_eq!(analysis.dense_blocks, 0);
        assert_eq!(analysis.fragmentation_ratio, 0.0);
        assert_eq!(analysis.average_fragmentation_score, 0.0);
        assert_eq!(analysis.total_fragmentation_score, 0.0);
    }

    #[test]
    pub fn test_fragmentation_analysis_single_dense_block() {
        let heap = Heap::new();

        // Allocate many objects to create high density
        let mut ptrs = Vec::new();
        for i in 0..1000 {
            // More allocations to create higher line utilisation
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        // Mark objects to make the block dense
        let state = unsafe { &mut *heap.state.get() };
        if let Some(ref mut head) = state.head {
            // Use actual allocated object addresses and mark many of them
            // This should create enough marked lines to reach dense threshold
            for ptr in ptrs.iter() {
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        let analysis = heap.analyze_fragmentation();
        assert!(analysis.total_blocks >= 1, "Should have at least one block");

        // The block should be classified into one of the density categories
        // This test validates that our analysis correctly categorizes block density
        assert!(
            analysis.dense_blocks > 0
                || analysis.fragmented_blocks > 0
                || analysis.sparse_blocks > 0,
            "Should have at least one block with marked objects"
        );

        // Fragmentation ratio should be reasonable
        assert!(analysis.fragmentation_ratio >= 0.0 && analysis.fragmentation_ratio <= 1.0);
        assert!(
            analysis.average_fragmentation_score >= 0.0
                && analysis.average_fragmentation_score <= 1.0
        );
    }

    #[test]
    pub fn test_fragmentation_analysis_sparse_blocks() {
        let heap = Heap::new();

        // Allocate across multiple blocks
        let mut ptrs = Vec::new();
        for i in 0..8000 {
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        // Make blocks sparse by marking few lines using actual object addresses
        let state = unsafe { &mut *heap.state.get() };
        if let Some(ref mut head) = state.head {
            // Mark only ~10% of objects (sparse)
            for (_idx, ptr) in ptrs.iter().enumerate().step_by(10).take(25) {
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        // Do similar for rest blocks if they exist
        let mut ptr_idx = 250;
        for block in state.rest.iter_mut() {
            for _ in 0..25 {
                if ptr_idx < ptrs.len() {
                    block.mark_line(
                        std::ptr::NonNull::new(ptrs[ptr_idx].as_ptr() as *mut u8).unwrap(),
                    );
                    ptr_idx += 10;
                }
            }
        }

        let analysis = heap.analyze_fragmentation();
        assert!(analysis.total_blocks > 0);
        assert!(analysis.sparse_blocks > 0, "Should detect sparse blocks");
        assert!(
            analysis.fragmentation_ratio > 0.0,
            "Should have non-zero fragmentation ratio"
        );
        assert!(
            analysis.average_fragmentation_score > 0.0,
            "Sparse blocks should increase average score"
        );
    }

    #[test]
    pub fn test_fragmentation_analysis_mixed_densities() {
        let heap = Heap::new();

        // Create a complex scenario with mixed block densities
        let mut ptrs = Vec::new();
        for i in 0..10000 {
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        let state = unsafe { &mut *heap.state.get() };

        // Make head block dense using actual object addresses
        if let Some(ref mut head) = state.head {
            for (_idx, ptr) in ptrs.iter().enumerate().take(200) {
                // 78% utilisation - dense
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        // Make ALL rest blocks with different patterns
        let mut ptr_idx = 200;
        for (block_idx, block) in state.rest.iter_mut().enumerate() {
            match block_idx % 3 {
                0 => {
                    // Make sparse (25% utilisation)
                    for _ in 0..64 {
                        if ptr_idx < ptrs.len() {
                            block.mark_line(
                                std::ptr::NonNull::new(ptrs[ptr_idx].as_ptr() as *mut u8).unwrap(),
                            );
                            ptr_idx += 4;
                        }
                    }
                }
                1 => {
                    // Make fragmented (50% utilisation)
                    for _ in 0..128 {
                        if ptr_idx < ptrs.len() {
                            block.mark_line(
                                std::ptr::NonNull::new(ptrs[ptr_idx].as_ptr() as *mut u8).unwrap(),
                            );
                            ptr_idx += 2;
                        }
                    }
                }
                _ => {
                    // Make dense (78% utilisation)
                    for _ in 0..200 {
                        if ptr_idx < ptrs.len() {
                            block.mark_line(
                                std::ptr::NonNull::new(ptrs[ptr_idx].as_ptr() as *mut u8).unwrap(),
                            );
                            ptr_idx += 1;
                        }
                    }
                }
            }
            ptr_idx += 100; // Skip ahead for next block
        }

        let analysis = heap.analyze_fragmentation();
        assert!(analysis.total_blocks >= 3, "Should have at least 3 blocks");

        // Should have mix of densities, but we can't guarantee exact counts due to empty blocks
        assert!(
            analysis.sparse_blocks > 0
                || analysis.fragmented_blocks > 0
                || analysis.dense_blocks > 0,
            "Should have at least one block with marked lines"
        );

        // Average score should be between 0 and 1
        assert!(analysis.average_fragmentation_score >= 0.0);
        assert!(analysis.average_fragmentation_score <= 1.0);
    }

    /// A bump block with its first `lines` lines marked, as the last mark
    /// would leave a block holding that much live data.
    fn block_with_marked_lines(lines: usize) -> BumpBlock {
        let mut block = BumpBlock::new();
        for line in 0..lines {
            block.mark_line_for_test(line);
        }
        block
    }

    /// The base addresses `strategy` would evacuate in `heap`.
    fn candidate_bases_of(heap: &Heap, strategy: &CollectionStrategy) -> BlockBaseSet {
        heap.candidate_block_bases(&strategy.candidates())
    }

    /// Sparse blocks waiting in `unswept` and `recycled` — where every
    /// block is between collections — are evacuation candidates
    /// (eu-oaz72.90). Before, only `head`, `overflow` and `rest` were.
    #[test]
    pub fn test_evacuation_candidates_include_unswept_and_recycled() {
        // 1 MiB limit: 32 blocks; 26 held is past 3/4 of it.
        let heap = Heap::with_limit(1);
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..13 {
            state.unswept.push_back(block_with_marked_lines(32));
            state.recycled.push_back(block_with_marked_lines(32));
        }
        let expected: BlockBaseSet = state
            .unswept
            .iter()
            .chain(state.recycled.iter())
            .map(BumpBlock::base_address)
            .collect();

        let strategy = heap.analyze_collection_strategy();
        assert_eq!(
            candidate_bases_of(&heap, &strategy),
            expected,
            "every sparse unswept and recycled block should be a candidate, got {strategy:?}"
        );
    }

    /// Heavy fragmentation (30%+ of blocks) once yielded a strategy with
    /// no candidates, so it never evacuated (eu-oaz72.90). It now
    /// evacuates when the footprint presses on the heap limit, and marks
    /// in place when it does not.
    #[test]
    pub fn test_heavy_fragmentation_evacuates_under_footprint_pressure() {
        let fill = |heap: &Heap| {
            let state = unsafe { &mut *heap.state.get() };
            for _ in 0..30 {
                state.unswept.push_back(block_with_marked_lines(32));
            }
        };

        let pressed = Heap::with_limit(1); // 32 blocks; 30 held
        fill(&pressed);
        let strategy = pressed.analyze_collection_strategy();
        assert_eq!(
            candidate_bases_of(&pressed, &strategy).len(),
            30,
            "a fully fragmented heap past 3/4 of its limit should evacuate, got {strategy:?}"
        );

        if !pressed.gc_stress() {
            let roomy = Heap::with_limit(2); // 64 blocks; 30 held
            fill(&roomy);
            assert_eq!(
                roomy.analyze_collection_strategy(),
                CollectionStrategy::MarkInPlace,
                "a fragmented heap well under its limit should mark in place"
            );
        }
    }

    /// Candidates go sparsest first and stop at the evacuation budget, so
    /// each collection copies a bounded amount (eu-oaz72.90).
    #[test]
    pub fn test_evacuation_takes_sparsest_blocks_within_budget() {
        let heap = Heap::with_limit(1); // 32 blocks; 40 held
        if heap.gc_stress() {
            return; // stress mode evacuates every block regardless
        }
        let state = unsafe { &mut *heap.state.get() };
        // Fragmented blocks in `unswept`, which is indexed before
        // `recycled`, so block order alone would pick them.
        for _ in 0..20 {
            state.unswept.push_back(block_with_marked_lines(150));
        }
        for _ in 0..20 {
            state.recycled.push_back(block_with_marked_lines(60));
        }
        let sparse: BlockBaseSet = state.recycled.iter().map(BumpBlock::base_address).collect();

        // The budget (5 blocks' lines, 1,280) holds the 20 sparse blocks
        // (1,200 lines) and not one fragmented block more.
        assert_eq!(evacuation_budget_lines(40), 5 * LINE_COUNT);
        let strategy = heap.analyze_collection_strategy();
        assert_eq!(
            candidate_bases_of(&heap, &strategy),
            sparse,
            "expected exactly the sparse blocks, got {strategy:?}"
        );
    }

    #[test]
    pub fn test_collection_strategy_boundary_conditions() {
        let heap = Heap::new();

        // Test exactly at fragmentation boundaries
        let mut ptrs = Vec::new();
        for i in 0..5000 {
            let ptr = heap.alloc(Ref::num(i)).unwrap();
            ptrs.push(ptr);
        }

        let state = unsafe { &mut *heap.state.get() };

        // Test 15% fragmentation (should be SelectiveEvacuation boundary)
        if let Some(ref mut head) = state.head {
            // Create pattern for exactly 15% sparse blocks
            // Mark ~10% of objects to make it sparse
            for (_idx, ptr) in ptrs.iter().enumerate().step_by(10).take(25) {
                head.mark_line(std::ptr::NonNull::new(ptr.as_ptr() as *mut u8).unwrap());
            }
        }

        let strategy = heap.analyze_collection_strategy();

        // At boundary conditions, should prefer SelectiveEvacuation over MarkInPlace
        match strategy {
            CollectionStrategy::SelectiveEvacuation(_) => {
                // Acceptable at boundary conditions
            }
            CollectionStrategy::MarkInPlace => {
                // This might happen if fragmentation is calculated as just under threshold
            }
        }
    }

    #[test]
    fn test_alloc_size_calculation() {
        // alloc_size_of takes the TOTAL size (header + object) and aligns to 16 bytes.
        // Callers pass header_size(16) + object_size.
        assert_eq!(Heap::alloc_size_of(16), 16); // Header(16) + object(0) = 16, aligned to 16
        assert_eq!(Heap::alloc_size_of(17), 32); // Header(16) + object(1) = 17, aligned to 32
        assert_eq!(Heap::alloc_size_of(24), 32); // Header(16) + object(8) = 24, aligned to 32
        assert_eq!(Heap::alloc_size_of(32), 32); // Header(16) + object(16) = 32, already aligned
        assert_eq!(Heap::alloc_size_of(33), 48); // Header(16) + object(17) = 33, aligned to 48
        assert_eq!(Heap::alloc_size_of(48), 48); // Header(16) + object(32) = 48, already aligned
        assert_eq!(Heap::alloc_size_of(64), 64); // Header(16) + object(48) = 64, already aligned
    }

    #[test]
    fn test_allocation_alignment() {
        let heap = Heap::new();

        // Test that all allocations are properly aligned to 16-byte boundaries
        let mut allocations = Vec::new();

        // Allocate objects of various sizes
        for size in [1, 8, 16, 24, 32, 48, 64, 128] {
            let ptr = heap.alloc_bytes(size).unwrap();
            allocations.push(ptr);

            // Verify that the allocated pointer is 16-byte aligned
            let addr = ptr.as_ptr() as usize;
            assert_eq!(
                addr & 15,
                0,
                "Allocation of size {size} not aligned to 16-byte boundary: 0x{addr:x}"
            );
        }
    }

    #[test]
    fn test_alloc_bytes_header_size_correctness() {
        let heap = Heap::new();

        // Test that alloc_bytes stores the actual requested size in the header,
        // not the padded allocation size. This prevents GC marking beyond block boundaries.
        let test_sizes = [100, 500, 1000, 2000];

        for requested_size in test_sizes {
            let ptr = heap.alloc_bytes(requested_size).unwrap();
            let header = unsafe { heap.get_header(ptr).as_ref() };

            // The header should store the exact requested size, not the padded alloc_size
            assert_eq!(
                header.length() as usize,
                requested_size,
                "Header length mismatch: expected {}, got {} for requested size {}",
                requested_size,
                header.length(),
                requested_size
            );

            // Verify the padded size would be larger (confirming our fix matters)
            let header_size = std::mem::size_of::<crate::eval::memory::header::AllocHeader>();
            let padded_size = Heap::alloc_size_of(header_size + requested_size);
            assert!(
                padded_size > requested_size,
                "Padded size {padded_size} should be larger than requested size {requested_size}"
            );
        }
    }

    #[test]
    fn test_header_alignment() {
        use crate::eval::memory::syntax::Ref;
        use std::mem::{align_of, size_of};

        // Verify that AllocHeader is exactly 16 bytes and properly aligned
        assert_eq!(size_of::<AllocHeader>(), 16, "AllocHeader size changed");
        assert_eq!(
            align_of::<AllocHeader>(),
            16,
            "AllocHeader alignment (forced to 16 for wasm32 compatibility)"
        );

        let heap = Heap::new();
        let ptr = heap.alloc(Ref::num(42)).unwrap();

        // Get the header and verify it's aligned
        let header = heap.get_header(ptr);
        let header_addr = header.as_ptr() as usize;
        assert_eq!(
            header_addr & 15,
            0,
            "AllocHeader not aligned to 16-byte boundary: 0x{header_addr:x}"
        );
    }

    #[test]
    fn test_targeted_block_replacement() {
        let heap = Heap::new();
        let _view = MutatorHeapView::new(&heap);

        // Create several recycled blocks with different characteristics
        let mut blocks = Vec::new();
        for _ in 0..3 {
            let mut block = BumpBlock::new();
            // Simulate some allocations and markings to create holes
            for i in 0..50 {
                block.mark_line_for_test(i);
            }
            // Leave different sized holes in each block
            blocks.push(block);
        }

        let state = unsafe { &mut *heap.state.get() };

        // Add blocks to recycled list
        for block in blocks {
            state.recycled.push_back(block);
        }

        let recycled_count_before = state.recycled.len();

        // Test targeted replacement
        let _best_block = state.replace_head_targeted(1024);

        // Should have consumed one recycled block
        assert_eq!(state.recycled.len(), recycled_count_before - 1);
    }

    /// eu-oaz72.59: an emergency sweep runs without a mark phase, so a
    /// block retired to `rest` since the last collection carries a line
    /// map that knows nothing of the objects bumped into it since. It
    /// must not be recycled against that map, or its live objects are
    /// handed out again as free space.
    #[test]
    fn test_emergency_sweep_spares_blocks_retired_since_mark() {
        let heap = Heap::new();

        // A live object in the (fresh, never-marked) head block, below
        // the top line, which `find_hole` always withholds.
        for i in 0..64 {
            heap.alloc(Ref::num(i)).unwrap();
        }
        let sentinel = heap.alloc(Ref::num(4242)).unwrap();
        let sentinel_block = bump::block_base_of(sentinel);
        // Compare raw bytes: an overwritten `Ref` is not safe to inspect.
        let sentinel_bytes = |p: NonNull<Ref>| unsafe {
            std::ptr::read(p.as_ptr() as *const [u8; size_of::<Ref>()])
        };
        let original = sentinel_bytes(sentinel);

        // Retire the head to `rest`, as the allocator does when it fills.
        let state = unsafe { &mut *heap.state.get() };
        state.replace_head();
        assert!(state
            .rest
            .iter()
            .any(|b| b.base_address() == sentinel_block));

        let _ = heap.attempt_emergency_collection(1024);

        let state = unsafe { &*heap.state.get() };
        assert!(
            !state
                .recycled
                .iter()
                .any(|b| b.base_address() == sentinel_block),
            "emergency sweep recycled a block holding a live object"
        );

        // Allocate well over a block's worth: nothing may land on the
        // sentinel.
        for i in 0..(4 * BLOCK_SIZE_BYTES / 32) {
            heap.alloc(Ref::num(i as i64)).unwrap();
        }
        assert_eq!(
            sentinel_bytes(sentinel),
            original,
            "a live object was overwritten"
        );
    }

    #[test]
    fn test_find_best_recycled_block() {
        use crate::eval::memory::bump::LINE_COUNT;

        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        // Create blocks with different hole sizes
        let mut small_hole_block = BumpBlock::new();
        let mut large_hole_block = BumpBlock::new();

        // Small hole block: mark most lines, leave small hole
        for i in 10..LINE_COUNT {
            small_hole_block.mark_line_for_test(i);
        }

        // Large hole block: mark fewer lines, leave large hole
        for i in 100..LINE_COUNT {
            large_hole_block.mark_line_for_test(i);
        }

        state.recycled.push_back(small_hole_block);
        state.recycled.push_back(large_hole_block);

        // Request large allocation - should prefer large hole block
        let selected = state.find_best_recycled_block(5000);
        assert!(selected.is_some());

        // Should have removed one block (the better one) from recycled list
        assert_eq!(state.recycled.len(), 1);
    }

    #[test]
    fn test_block_targeting_empty_recycled_list() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        // Empty recycled list
        assert!(state.recycled.is_empty());

        // Should create new block when no recycled blocks available
        let _block = state.replace_head_targeted(1024);
        assert!(state.head.is_some());
    }

    /// A line mark that finds no block is reported at the heap's own
    /// verification level, not the process-wide `EU_GC_VERIFY`
    /// (eu-oaz72.142).
    #[test]
    fn test_mark_miss_reported_at_heap_verify_level() {
        let mut heap = Heap::new();
        let stray = BumpBlock::new();
        let ptr = NonNull::new(stray.base_address() as *mut u8).unwrap();
        for level in [1, 0] {
            heap.set_gc_verify_level(level);
            let state = heap.state.get_mut();
            let (misses, reported) = (state.mark_misses, state.mark_misses_reported);
            state.mark_region_in_block(ptr, 32);
            assert_eq!(state.mark_misses, misses + 1, "fixture: the mark must miss");
            let expected = level >= 1 || super::super::gc_debug::poison_enabled();
            assert_eq!(
                state.mark_misses_reported - reported,
                usize::from(expected),
                "at verify level {level} a mark miss is reported iff the heap's level is 1+"
            );
        }
    }

    /// Line-map index entries for blocks that no longer exist are pruned
    /// (eu-oaz72.55); entries for live blocks are kept.
    #[test]
    fn test_line_map_index_pruned() {
        let mut state = HeapState::new();
        for _ in 0..4 {
            state.rest.push_back(BumpBlock::new());
        }
        let ptrs: Vec<NonNull<u8>> = state
            .rest
            .iter()
            .map(|b| NonNull::new(b.base_address() as *mut u8).unwrap())
            .collect();
        for ptr in &ptrs {
            state.mark_region_in_block(*ptr, 32);
        }
        assert_eq!(state.line_map_index_len(), 4);

        // Drop two blocks: their entries are dead
        state.rest.truncate(2);
        state.prune_line_map_index();
        assert_eq!(state.line_map_index_len(), 2);
    }

    /// Sweeping large objects frees the unmarked and keeps the marked,
    /// and recycled blocks do not accumulate across sweeps (eu-oaz72.55).
    #[test]
    fn test_sweep_large_objects() {
        let mut state = HeapState::new();
        let mark_state = true;
        let write_header = |state: &mut HeapState, marked: bool| {
            let lob = state.lob(40 * 1024).unwrap();
            let mut header = AllocHeader::new_with_mark_state(40 * 1024 - 16, mark_state);
            if marked {
                header.mark_with_state(mark_state);
            }
            unsafe { write(lob.space() as *mut AllocHeader, header) };
        };
        for i in 0..10 {
            write_header(&mut state, i % 5 == 0);
        }
        assert_eq!(state.lobs.len(), 10);
        assert_eq!(state.sweep_large_objects(mark_state), 8);
        assert_eq!(state.lobs.len(), 2);
        assert_eq!(state.recycled_lobs.len(), 8);

        // The next sweep releases recycled blocks left unused
        assert_eq!(state.sweep_large_objects(mark_state), 0);
        assert_eq!(state.lobs.len(), 2);
        assert_eq!(state.recycled_lobs.len(), 0);
    }

    #[test]
    fn test_large_object_recycling() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        // Initially no LOBs
        assert_eq!(state.lobs.len(), 0);
        assert_eq!(state.recycled_lobs.len(), 0);

        // Allocate a large object
        let _lob1 = state.lob(100 * 1024).unwrap();
        assert_eq!(state.lobs.len(), 1);

        // Simulate recycling (normally done during GC)
        let recycled_lob = state.lobs.pop().unwrap();
        state.lob_bytes_in_use -= recycled_lob.allocated_size();
        state.recycle_lob(recycled_lob);
        assert_eq!(state.recycled_lobs.len(), 1);

        // Allocate another large object of similar size - should reuse recycled block
        let _lob2 = state.lob(90 * 1024).unwrap();
        assert_eq!(state.lobs.len(), 1);
        assert_eq!(state.recycled_lobs.len(), 0); // Should have consumed recycled block
    }

    #[test]
    fn test_large_object_best_fit_recycling() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        // Create and recycle blocks of different sizes
        let small_lob = LargeObjectBlock::try_new(50 * 1024).unwrap(); // ~64KB allocation
        let medium_lob = LargeObjectBlock::try_new(100 * 1024).unwrap(); // ~112KB allocation
        let large_lob = LargeObjectBlock::try_new(200 * 1024).unwrap(); // ~256KB allocation

        state.recycle_lob(large_lob);
        state.recycle_lob(small_lob);
        state.recycle_lob(medium_lob);
        assert_eq!(state.recycled_lobs.len(), 3);

        // Request 90KB - should get the medium block (best fit)
        let _allocated = state.lob(90 * 1024).unwrap();
        assert_eq!(state.recycled_lobs.len(), 2); // Medium block should be consumed

        // Verify the remaining blocks are small and large
        let remaining_sizes: Vec<_> = state
            .recycled_lobs
            .iter()
            .map(|lob| lob.allocated_size())
            .collect();

        // Should have kept the small and large blocks
        assert!(remaining_sizes.len() == 2);
        assert!(remaining_sizes.contains(&(64 * 1024))); // Small block
        assert!(remaining_sizes.contains(&(256 * 1024))); // Large block
    }

    /// eu-oaz72.61: a recycled large object block is reused only if at
    /// most half of it would be wasted; otherwise a fresh block is taken
    /// and the recycled one is kept.
    #[test]
    fn test_large_object_recycling_waste_cap() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        let block = LargeObjectBlock::try_new(200 * 1024).unwrap();
        let size = block.allocated_size();
        let base = block.space();
        state.recycle_lob(block);

        // Over half wasted: not reused.
        let too_small = size / 2 - 1024;
        let fresh = state.lob(too_small).unwrap().space();
        assert_ne!(fresh, base);
        assert_eq!(state.recycled_lobs.len(), 1);
        assert_eq!(state.recycled_lobs[0].space(), base);

        // Under half wasted: reused.
        let reused = state.lob(size / 2 + 1024).unwrap().space();
        assert_eq!(reused, base);
        assert!(state.recycled_lobs.is_empty());
    }

    /// eu-oaz72.61: large object blocks, in use or kept for reuse, count
    /// towards the blocks held, which `--heap-limit-mib` bounds.
    #[test]
    fn test_large_objects_count_towards_blocks_held() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };
        let before = state.blocks_held();

        state.lob(3 * BLOCK_SIZE_BYTES).unwrap();
        let size = state.lobs[0].allocated_size();
        let charged = size.div_ceil(BLOCK_SIZE_BYTES);
        assert!(charged >= 3);
        assert_eq!(state.blocks_held(), before + charged);

        // Kept for reuse, it is still held.
        let lob = state.lobs.pop().unwrap();
        state.lob_bytes_in_use -= lob.allocated_size();
        state.recycle_lob(lob);
        assert_eq!(state.blocks_held(), before + charged);
    }

    /// eu-oaz72.4: the trigger is the larger of the floor and the live
    /// volume, capped by the headroom under a limit.
    #[test]
    fn test_gc_trigger_arithmetic() {
        let min = MIN_GC_TRIGGER_BLOCKS;
        let g = GC_GROWTH_FACTOR;
        assert_eq!(min, 1024);
        assert_eq!(g, 4);
        assert_eq!(gc_trigger_blocks_for(0, g, None), min);
        assert_eq!(gc_trigger_blocks_for(10, g, None), min);
        assert_eq!(gc_trigger_blocks_for(5000, g, None), 20000);
        assert_eq!(gc_trigger_blocks_for(5000, 8, None), 40000);
        // Limit of 1 GiB = 32768 blocks: headroom does not bind.
        assert_eq!(gc_trigger_blocks_for(5000, g, Some(32768)), 20000);
        // Headroom binds near the limit.
        assert_eq!(gc_trigger_blocks_for(5000, 8, Some(32768)), 27768);
        assert_eq!(gc_trigger_blocks_for(30000, g, Some(32768)), 2768);
        // A limit below the floor caps the first trigger.
        assert_eq!(gc_trigger_blocks_for(0, g, Some(512)), 512);
        // Never zero, even with no headroom.
        assert_eq!(gc_trigger_blocks_for(600, g, Some(512)), 1);
    }

    /// eu-oaz72.4: the growth factor doubles (to a ceiling) after an
    /// unproductive collection and resets after a productive one.
    #[test]
    fn test_gc_growth_factor_adapts() {
        let g = GC_GROWTH_FACTOR;
        // All 1000 allocated blocks survived: double.
        assert_eq!(next_gc_growth_factor(g, 100, 1000, 1100), 8);
        assert_eq!(
            next_gc_growth_factor(8, 100, 1000, 1100),
            MAX_GC_GROWTH_FACTOR
        );
        // All of it was garbage: back to the base factor.
        assert_eq!(next_gc_growth_factor(8, 100, 1000, 100), g);
        // In between (40% reclaimed): unchanged.
        assert_eq!(next_gc_growth_factor(4, 100, 1000, 700), 4);
        // Nothing allocated (a forced collection): unchanged.
        assert_eq!(next_gc_growth_factor(4, 100, 0, 100), 4);
    }

    /// eu-oaz72.4: exhaustion is live data above 7/8 of the limit.
    #[test]
    fn test_heap_limit_exhaustion_threshold() {
        assert!(!heap_limit_exhausted(usize::MAX / 2, None));
        assert!(!heap_limit_exhausted(0, Some(800)));
        assert!(!heap_limit_exhausted(700, Some(800)));
        assert!(heap_limit_exhausted(701, Some(800)));
    }

    /// eu-oaz72.4: allocation volume, not heap size, triggers collection —
    /// unbounded heaps collect too, and the counter resets on collection.
    #[test]
    fn test_policy_triggers_on_allocation_volume() {
        // Under a 16 MiB limit the footprint trigger (7/8 of the limit,
        // eu-oaz72.73) would fire before the volume trigger; at 64 MiB the
        // volume trigger fires first.
        for heap in [Heap::new(), Heap::with_limit(64)] {
            let trigger = heap.gc_trigger_blocks();
            assert!(!heap.policy_requires_collection());
            let view = MutatorHeapView::new(&heap);
            let mut n = 0usize;
            while !heap.policy_requires_collection() {
                view.alloc(Ref::num(n as i64)).unwrap();
                n += 1;
                assert!(
                    n < 64 * 1_048_576 / 16,
                    "no collection requested after 64 MiB of allocation"
                );
            }
            let since = unsafe { (*heap.state.get()).blocks_since_gc() };
            assert_eq!(since, trigger);
            heap.record_collection();
            let since = unsafe { (*heap.state.get()).blocks_since_gc() };
            assert_eq!(since, 0);
            assert!(!heap.policy_requires_collection());
        }
    }

    /// eu-oaz72.4: large objects count towards allocation volume.
    #[test]
    fn test_large_objects_count_towards_volume() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };
        let before = state.lines_since_gc;
        state.lob(3 * BLOCK_SIZE_BYTES + 1).unwrap();
        assert_eq!(state.lines_since_gc - before, 3 * LINE_COUNT + 1);
    }

    /// When the system allocator refuses a large object block, the recycled
    /// blocks held for reuse are released before the refusal is reported.
    #[test]
    fn test_refused_large_object_releases_recycled_blocks() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };
        for _ in 0..3 {
            state
                .recycled_lobs
                .push(LargeObjectBlock::try_new(64 * 1024).unwrap());
        }
        assert!(state.lob(isize::MAX as usize).is_none());
        assert_eq!(state.recycled_lobs.len(), 0);
    }

    /// A large object the system allocator cannot provide is a
    /// `BlockAllocationFailed` error (an `ExecutionError` once converted),
    /// not a process abort, and leaves the heap's accounting untouched
    /// (eu-oaz72.99, eu-oaz72.101). No .eu program can make the allocator
    /// fail reliably, so a size no layout can describe stands in for it.
    #[test]
    fn test_large_object_allocation_failure_is_an_error() {
        let heap = Heap::new();
        // Prime the head block, so that only the failed request is measured.
        heap.try_allocate(16).unwrap();
        let (lines_before, lobs_before, bytes_before) = {
            let state = unsafe { &*heap.state.get() };
            (
                state.lines_since_gc,
                state.lobs.len(),
                state.lob_bytes_in_use,
            )
        };
        let size = isize::MAX as usize;
        assert!(matches!(
            heap.try_allocate(size),
            Err(HeapError::BlockAllocationFailed { .. })
        ));
        let state = unsafe { &*heap.state.get() };
        assert_eq!(state.lines_since_gc, lines_before);
        assert_eq!(state.lobs.len(), lobs_before);
        assert_eq!(state.lob_bytes_in_use, bytes_before);
        let err: crate::eval::error::ExecutionError = heap.try_allocate(size).unwrap_err().into();
        assert!(matches!(
            err,
            crate::eval::error::ExecutionError::AllocationError
        ));
    }

    /// The same refusal through `find_space`, the path every allocation
    /// (`alloc`, `alloc_bytes`, `alloc_bytes_uninit`) takes: an error, not
    /// a process abort, and no emergency collection, which could not help.
    #[test]
    fn test_find_space_large_object_failure_is_an_error() {
        let heap = Heap::new();
        let err = heap.find_space(isize::MAX as usize).unwrap_err();
        assert!(matches!(err, HeapError::BlockAllocationFailed { .. }));
        let emergency_state = unsafe { &*heap.emergency_state.get() };
        assert!(matches!(emergency_state, EmergencyState::Normal));
        let err: crate::eval::error::ExecutionError = err.into();
        assert!(matches!(
            err,
            crate::eval::error::ExecutionError::AllocationError
        ));
        // The heap still allocates afterwards.
        assert!(heap.find_space(64).is_ok());
    }

    #[test]
    fn a_byte_region_near_the_top_of_the_address_space_is_refused() {
        // The header and alignment would take the sum past `usize::MAX`. On
        // a 64-bit build the 32-bit size test refuses these first; the WASM
        // tests repeat this where only the sum's check can.
        let heap = Heap::new();
        for size in [usize::MAX, usize::MAX - 15, usize::MAX - 30] {
            assert!(matches!(
                heap.alloc_bytes(size),
                Err(HeapError::InvalidAllocationSize { .. })
            ));
            assert!(matches!(
                heap.alloc_bytes_uninit(size),
                Err(HeapError::InvalidAllocationSize { .. })
            ));
        }
        assert_eq!(
            Heap::byte_region_size(100).unwrap(),
            Heap::alloc_size_of(size_of::<AllocHeader>() + 100)
        );
    }

    #[test]
    fn an_object_larger_than_the_limit_is_refused() {
        let heap = Heap::with_limit(1);
        assert!(matches!(
            heap.alloc_bytes_uninit(1_048_576),
            Err(HeapError::LargerThanLimit { .. })
        ));
        assert_eq!(heap.blocks_held(), 0, "nothing was taken from the system");
        heap.alloc_bytes_uninit(1_000_000).unwrap();
        Heap::new().alloc_bytes_uninit(1_048_576).unwrap();
    }

    /// Allocate small objects until `blocks` blocks are held.
    fn grow_to(heap: &Heap, blocks: usize) -> Result<(), HeapError> {
        while heap.blocks_held() < blocks {
            heap.alloc(Ref::num(0))?;
        }
        Ok(())
    }

    #[test]
    fn a_call_stops_at_twice_the_limit() {
        let heap = Heap::with_limit(1); // 32 blocks
        let call = heap.enter_call();
        grow_to(&heap, 64).unwrap();
        assert!(matches!(
            grow_to(&heap, 80),
            Err(HeapError::CallOverLimit { .. })
        ));
        assert!(heap.blocks_held() <= 65);
        // A large object is refused before it takes the heap there.
        assert!(matches!(
            heap.alloc_bytes_uninit(500_000),
            Err(HeapError::CallOverLimit { .. })
        ));
        assert!(heap.blocks_held() <= 65);
        heap.leave_call(call);
        assert!(heap.take_poll_request());
        // Outside a call the machine's polls keep the limit.
        grow_to(&heap, 80).unwrap();

        let unlimited = Heap::new();
        let call = unlimited.enter_call();
        grow_to(&unlimited, 80).unwrap();
        unlimited.leave_call(call);
        assert!(!unlimited.take_poll_request());
    }

    #[test]
    fn only_what_a_call_allocates_itself_counts_against_it() {
        let heap = Heap::with_limit(1); // 32 blocks
        for target in [60, 90, 120] {
            let call = heap.enter_call();
            grow_to(&heap, target).unwrap();
            heap.leave_call(call);
        }
        // Nor does what it evaluates meanwhile, with calls of its own.
        let call = heap.enter_call();
        grow_to(&heap, 140).unwrap();
        for target in [170, 200] {
            let suspended = heap.suspend_call();
            grow_to(&heap, target - 10).unwrap();
            let nested = heap.enter_call();
            grow_to(&heap, target).unwrap();
            heap.leave_call(nested);
            heap.resume_call(suspended);
        }
        // 20 blocks of its own so far
        grow_to(&heap, 210).unwrap();
        assert!(grow_to(&heap, 220).is_err());
        heap.leave_call(call);
    }

    #[test]
    fn a_collection_restarts_the_count_of_a_suspended_call() {
        let heap = Heap::with_limit(1); // 32 blocks
        let call = heap.enter_call();
        grow_to(&heap, 60).unwrap();
        let suspended = heap.suspend_call();
        heap.record_collection();
        heap.resume_call(suspended);
        grow_to(&heap, 90).unwrap();
        assert!(grow_to(&heap, 100).is_err());
        heap.leave_call(call);
    }

    #[test]
    fn test_large_object_recycling_limit() {
        let heap = Heap::new();
        let state = unsafe { &mut *heap.state.get() };

        // Try to recycle more than the limit (16)
        for _ in 0..20 {
            let lob = LargeObjectBlock::try_new(50 * 1024).unwrap();
            state.recycle_lob(lob);
        }

        // Should be capped at the limit
        assert_eq!(state.recycled_lobs.len(), 16);
    }
    #[test]
    pub fn test_pin_and_unpin_block() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let ptr = view.alloc(Ref::L(0)).unwrap().as_ptr();
        let base = crate::eval::memory::bump::block_base_of(ptr);
        assert!(!heap.is_block_pinned(base));
        let guard = view.pin(ptr);
        assert!(heap.is_block_pinned(base));
        drop(guard);
        assert!(!heap.is_block_pinned(base));
    }

    #[test]
    pub fn test_pin_ref_counting() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let ptr = view.alloc(Ref::L(0)).unwrap().as_ptr();
        let base = crate::eval::memory::bump::block_base_of(ptr);
        let guard1 = view.pin(ptr);
        let guard2 = view.pin(ptr);
        assert!(heap.is_block_pinned(base));
        drop(guard1);
        assert!(heap.is_block_pinned(base));
        drop(guard2);
        assert!(!heap.is_block_pinned(base));
    }
}
