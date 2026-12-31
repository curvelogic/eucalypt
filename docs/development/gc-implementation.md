# Garbage Collection Implementation

This document describes Eucalypt's Immix-style garbage collector as it
stands in `src/eval/memory/`. Where a section names a function, the code
is the authority.

## Overview

Eucalypt uses a single-generation, stop-the-world, mark-region collector
modelled on Immix. Memory is carved into blocks and lines; marking records
live lines as well as live objects; sweeping is lazy, done block by block
as the allocator needs space; and each collection decides whether to mark
in place or to evacuate (copy out) the live objects of sparse and
fragmented blocks. There is no generational or concurrent collection.

## Architecture

### Memory Layout

The GC uses a block-based allocation strategy with the following hierarchy:

- **Blocks**: 32KB (2^15 bytes) memory regions
- **Lines**: 128-byte (2^7 bytes) units within blocks, each with a bit in
  the block's line map
- **Objects**: Variable-sized objects with 16-byte headers

```text
Block (32KB)
├── Line 0 (128B) ┐
├── Line 1 (128B) │ 256 lines per block
├── ...           │
└── Line 255      ┘
```

*Implementation*: `BLOCK_SIZE_BITS`, `LINE_SIZE_BITS` and `LINE_COUNT` in
`src/eval/memory/bump.rs`; `Block` in `src/eval/memory/block.rs`.

### Size Classes

Objects (header included, rounded up to 16 bytes) fall into three size
classes:

1. **Small** (under 128 bytes): fit within a single line
2. **Medium** (128 bytes to under 32KB): span lines within a block
3. **Large** (32KB and over): each gets a dedicated large object block
   (LOB)

*Implementation*: `SizeClass::for_size` in `src/eval/memory/heap.rs`.

### Object Headers

Every allocated object has a 16-byte header (`#[repr(C, align(16))]`, so
16 bytes on wasm32 too) containing:

- **Header bits** (2 bits): the mark bit and the forwarded bit
- **Length** (32 bits): the object's payload bytes, excluding header and
  padding; marking and evacuation use it to find the lines an object spans
- **Forwarding pointer**: set when evacuation copies the object, pointing
  at the new copy

*Implementation*: `AllocHeader` and `HeaderBits` in
`src/eval/memory/header.rs`.

## Allocation Strategy

### Bump Allocation

Each block uses downward bump allocation with:
- **Cursor**: Current allocation position, moving down
- **Lower limit**: Bottom of the current hole
- **Line map**: Bitmap of the lines the last mark found live

When the cursor reaches the lower limit, `bump` asks the line map for the
next hole below it.

*Implementation*: `BumpBlock::bump` and `LineMap::find_hole` in
`src/eval/memory/bump.rs`.

### Block Management

`HeapState` holds every block, in these lists:

- **`head`**: the block small objects (and medium ones that fit its
  current hole) are bumped into
- **`overflow`**: the block for medium objects that do not fit the head's
  hole
- **`rest`**: blocks retired from `head` or `overflow` and evacuation
  targets, since the last collection, and blocks a sweep found with no
  hole
- **`unswept`**: blocks awaiting lazy sweep; at the end of a collection
  every block in `rest` and `recycled` goes here (`head` and `overflow`
  stay in service)
- **`recycled`**: swept blocks with usable holes — partly used ones at the
  front, fully free ones at the back
- **`lobs`** and **`recycled_lobs`**: large object blocks in use and
  kept for reuse (at most 16, from the last collection only); both count
  towards the heap limit at their full size
- **`evacuation_target`** and **`filled_evacuation_blocks`**: fresh blocks
  receiving evacuated copies during a collection

*Implementation*: `HeapState` in `src/eval/memory/heap.rs`.

### Allocation Paths

**All allocations** flow through the `Allocator` implementation for `Heap`:

1. `Heap::alloc<T>()` - typed objects
2. `Heap::alloc_bytes()` - zeroed byte regions (array and vector backing
   stores)
3. `Heap::alloc_bytes_uninit()` - byte regions the caller fills before
   reading

Each one rounds header plus payload up to 16 bytes, finds space with
`find_space`, writes the header with the heap's current mark state set as
*unmarked*, and returns a pointer to the payload.

`find_space` checks the heap limit, then routes by size class:

- **Large**: a LOB, reusing a recycled one where it wastes at most half
  its space
- **Medium** larger than the head's current hole: the overflow block; when
  full, `replace_overflow` takes a fully free swept block (lazily sweeping
  `unswept` to find one), then a recycled block with a large enough hole,
  then a fresh block
- **Otherwise**: the head block; when full, `replace_head_targeted` lazily
  sweeps if `recycled` is empty, then takes the best-scoring of the first
  16 recycled blocks (the first recycled block if none scores above
  zero), or a fresh block only if `recycled` is still empty

The allocator itself never collects: a built-in may be collected just before
it allocates (see *Built-ins* below). An allocation fails with an error when the heap limit
refuses it, when the system allocator refuses a large object, or when the
size is too large for the 32-bit size in an object's header. A system
allocation failure for a fresh bump block aborts the process
(`BumpBlock::new`).

*Implementation*: `impl Allocator for Heap` and `Heap::find_space` in
`src/eval/memory/heap.rs`.

## Collection Algorithm

`collect` in `src/eval/memory/collect.rs` asks
`Heap::analyze_collection_strategy` for a strategy (see *Choosing blocks to
evacuate* below), then runs one of two paths. Both are stop-the-world and
single-threaded, and both trace precisely from the machine's roots: the
bytecode machine state implements `GcScannable`
(`src/eval/bytecode/machine.rs`).

### Mark Phase

Marking is a breadth-first traversal over a work queue:

1. **Reset** the line maps of every bump block (`CollectorHeapView::reset`)
2. **Scan the roots**, queueing each object they reach
3. **Scan queued objects** until the queue is empty; each `scan` marks the
   objects it reports and queues those newly marked

Marking an object sets its header's mark bit and marks every line its
header and payload span, finding the block's line map by its base address
(`HeapState::mark_region_in_block`, through the `line_map_index` for most
blocks). It also adds the object's bytes to the live
volume the next collection trigger is set from.

*Implementation*: `CollectorHeapView::mark`, `mark_raw_bytes` and
`mark_array`, and `collect_mark_in_place`, in `src/eval/memory/collect.rs`.

### Evacuation

When the strategy names candidate blocks, `collect_with_evacuation`
replaces the mark-in-place path:

1. **Mark and evacuate**: as above, but each heap object taken from the
   queue in a candidate block, unless the block is pinned, is copied
   (header and payload) into a fresh evacuation target block; the old
   header gets the forwarded bit and a forwarding pointer, and the new copy
   is marked. Every heap object visited is recorded for the next step.
2. **Update**: the roots, then every recorded object (its new copy where
   it moved), rewrite their pointers to forwarded objects
   (`GcScannable::scan_and_update`).
3. **Release**: `HeapState::release_evacuated_lines` redraws each candidate
   block's line map without the old copies, so their lines are free in this
   collection; `finalise_evacuation` moves the target blocks to `rest`.
4. **Sweep**: as for mark in place.

An object stays where it is if its block is pinned or no target space can
be had. Large objects are never evacuated.

*Implementation*: `collect_with_evacuation`, `try_evacuate` and
`CollectorHeapView::evacuate` in `src/eval/memory/collect.rs`.

### Pinning

`MutatorHeapView::pin` pins an object's block and returns a `PinGuard` that
unpins it on drop. Pins are counted per block, and pinned blocks are never
evacuation candidates. A pin only stops an object moving: it does not keep it
alive, since the collector does not treat it as a root. So it is no way to
hold a value in a built-in. New code uses a handle (see *Built-ins* below);
the pins in `src/eval/stg/support.rs` predate handles.

*Implementation*: `Heap::pin_block`, `Heap::unpin_block` and
`Heap::is_block_pinned` in `src/eval/memory/heap.rs`; `PinGuard` in
`src/eval/memory/mutator.rs`.

### Sweep Phase

Sweeping is lazy. At the end of a collection `defer_sweep` moves every
block in `rest` and `recycled` to `unswept`; large object blocks, which
have no line map, are swept there and then (`sweep_large_objects`). An
unswept block is swept only when the allocator wants a block
(`lazy_sweep_next`, `take_free_block`).
Sweeping a block (`BumpBlock::recycle`) finds its holes from its line
map: a hole needs two or more consecutive free lines, and the top line of
each hole is left out (Immix's conservative line marking). Blocks with a
hole go to `recycled`; the rest go to `rest`.

*Implementation*: `HeapState::defer_sweep`, `HeapState::lazy_sweep_next`
and `HeapState::sweep_large_objects` in `src/eval/memory/heap.rs`;
`BumpBlock::recycle` and `LineMap::find_hole` in `src/eval/memory/bump.rs`.

### Mark State Management

Marks are never cleared: each `Heap` holds a mark state that flips after
every collection, and an object is marked when its mark bit equals the
current state. New objects are allocated unmarked for the current state.

*Implementation*: `Heap::mark_state` and `Heap::flip_mark_state` in
`src/eval/memory/heap.rs`.

## Collection Triggering

### Policy-Based Collection (allocation volume, eu-oaz72.4)

Collection is triggered by **allocation volume since the last collection**,
not by heap size, with or without a heap limit:

1. The heap counts the lines it hands to the allocator: all of a fresh
   block's, only the free lines of a recycled one, and the size of each
   large object.
2. Each collection measures the live volume: the bytes of every object the
   mark phase marks for the first time (an evacuated copy is not counted
   again).
3. The next collection runs once `max(32 MiB, growth × live)` has been
   allocated. The growth factor starts at 4 and doubles, up to 8, after a
   collection that reclaims less than a quarter of what was allocated; it
   resets after one that reclaims more than half.
4. Under `--heap-limit-mib`, the trigger is capped at the headroom left
   below the limit; if more than 7/8 of the limit is live after a
   collection, evaluation stops with a "heap limit exceeded" error instead
   of collecting on every poll.
5. Memory held outside the heap's blocks counts against the limit as
   though live and held (eu-rskpd, `Heap::off_heap_blocks`): the
   continuation stacks, which `gc_poll` reports before each policy check;
   the next collection's expected working memory (the last collection's
   mark queue and scan buffer, plus 16 bytes per live object for the
   record an evacuating collection keeps, scaled by the growth of the
   blocks held since); and the blocks an evacuating collection may copy
   into (`evacuation_budget_lines`). The limit is a hard cap
   (`footprint_limit_tolerated` is the limit itself): fragmentation must
   fit inside it, where it once had half the limit again.
6. Under a limit, the blocks held are a second trigger, measured as the
   footprint (`Heap::footprint_blocks`: the blocks held plus the memory
   held off the heap, as in 5). A collection runs, whatever the volume
   allocated, once the footprint passes 7/8 of the limit; if a collection
   leaves more than that held, the next trigger is halfway from what is
   held to the limit, at least one block more (`footprint_trigger_blocks`).
7. After each collection, once the footprint passes 3/4 of the limit,
   fully free blocks are returned to the system until it is back under
   (`Heap::enforce_footprint_limit`, `HeapState::release_free_blocks`):
   large object blocks kept for reuse first, largest first, then free
   swept blocks, then unswept blocks the last mark left empty.
8. The limit is tolerated once: a single collection that leaves the
   footprint over the limit is let pass, since the blocks may yet be
   released; a second in a row stops evaluation with the same "heap limit
   exceeded" error.
9. The check runs every 500 execution steps (`gc_poll`), and once more when
   a drive loop stops (`collect_if_due`). Both make the same
   limit checks after collecting (`collect_within_limit`); an io-run
   program stops and re-enters the machine once per IO action.

The previous rule (collect only once allocated blocks reach the limit) never
collected under the 32 GiB default and thrashed under a small limit.

*Implementation*: `Heap::policy_requires_collection`,
`gc_trigger_blocks_for`, `next_gc_growth_factor` and
`Heap::record_collection`, `footprint_trigger_blocks` and
`Heap::enforce_footprint_limit` in `src/eval/memory/heap.rs`; `gc_poll`,
`collect_if_due` and `collect_within_limit` in
`src/eval/bytecode/machine.rs`.

Marking finds an object's line map through a base-address index
(`HeapState::line_map_index`) rather than by searching the block lists, and
evacuation resolves its candidate blocks to a set of base addresses once per
collection; both searches were O(blocks) per marked object, which the old
policy hid by rarely collecting.

### Choosing blocks to evacuate

Before each collection `Heap::analyze_collection_strategy` grades every bump
block (`head`, `overflow`, `rest`, `unswept` and `recycled`) by the lines the
last mark left marked: sparse up to 25%, fragmented up to 75%. Most blocks
sit in `unswept` or `recycled` by then, since every block but `head` and
`overflow` goes to `unswept` after a collection.

1. Under 10% of blocks sparse or fragmented: mark in place.
2. 30% or more: mark in place unless the footprint passes 3/4 of the heap
   limit (`footprint_under_pressure`). An evacuating collection updates every
   live object however few blocks it moves, so it is worth paying only when
   the blocks it empties can be given back to the system. They are freed in
   the same collection: the mark phase line-marks an object before
   evacuating it, so once the update phase has rewritten every pointer,
   `HeapState::release_evacuated_lines` redraws each candidate block's line
   map from the regions marked in it, leaving out those whose header is
   forwarded (eu-oaz72.108). Objects that stayed (in a pinned block, never
   reached as a heap object, or with no target space) keep their lines.
3. Otherwise evacuate the unpinned sparse and fragmented blocks, sparsest
   first, while their marked lines fit `evacuation_budget_lines` (an eighth
   of the heap's lines).

`EU_GC_STRESS=1` instead evacuates every unpinned block on every collection.

### Verifying forwarding (`EU_GC_VERIFY`, eu-oaz72.136)

Because evacuated lines are freed in the collection that evacuates them, a
pointer the update phase misses — one an object's `scan` reports but its
`scan_and_update` does not rewrite — is a use-after-free as soon as the
line is reused. `EU_GC_VERIFY` catches it at marking. Every scan site marks
a heap object before pushing it, and only pushed objects are evacuated, so
an object this collection forwards is always marked with the current mark
state; any other forwarded header is an old copy reached through a stale
pointer.

| Level | Where | Panics when marking meets |
|---|---|---|
| 1 | Mark phase and post-mark re-traversal of a non-evacuating collection | any forwarded header |
| 1 | Mark phase and post-mark re-traversal of an evacuating collection | a forwarded header not marked by this collection, or outside its candidate blocks (forwarded by an earlier one) |
| 2 | After the update phase, before `release_evacuated_lines` frees the old copies: a traversal from the roots with a private visited set (heap marks, line maps and live bytes untouched) | any forwarded header |

The panic names the pointer, its type and the forwarding target.

Level 2 is the real gate: its traversal catches the miss in the collection
that makes it, while the old copy is intact. The level-1 checks are a
cheaper backstop with known gaps. They catch a stale pointer in a later
collection only while its old copy's header survives (a freed line is soon
reused). Since the mark state alternates, an old copy forwarded two
collections earlier reads as marked, so an evacuating mark also requires a
forwarded header to lie in one of its own candidate blocks; it accepts such
an old copy only when that block is a candidate again.

Evacuation itself asserts that the object is marked by this collection,
which the checks above rely on. The assertion runs in debug builds and, at
level 1 or more, in release builds, so the GC-verified harness enforces it.

No check sees a pointer `scan` never reports, a pointer the mutator holds
outside the roots, or an update that writes a wrong but unforwarded address.

With `EU_GC_VERIFY` unset (and no `EU_GC_POISON`), the cost is nil beyond a
flag test: each `CollectorHeapView` computes once whether any debug check
is on, `mark` tests that flag where it used to test `EU_GC_POISON`, and the
check bodies are out of line. `mark_raw_bytes` and `scan_backing` (both
through `mark_backing`) test the same flag, which covers the backing poison
check as well as the forwarding check; no extra pass runs.

*Implementation*: `ForwardingCheck`, `CollectorHeapView::debug_mark` and
`verify_no_forwarded_references` in `src/eval/memory/collect.rs`.

### Collection Frequency

- **Check interval**: Every 500 VM execution steps (`gc_poll`)
- **Default behaviour**: Collection on allocation volume (see above)
- **Final collection**: When a drive loop stops, only if the policy asks (`policy_requires_collection`), with the same heap-limit checks as a polled collection (`collect_if_due`)

## Memory Management Integration

### Bytecode Machine Integration

The GC integrates with the bytecode machine through:

- **Root scanning**: the machine state implements `GcScannable`
- **Allocation scoping**: `MutatorHeapView` provides safe allocation
- **Collection timing**: `gc_poll` in the execution loop

### Object Tracing

Heap objects implement the `GcScannable` trait:

- **`scan`** marks the objects an object references and reports those
  newly marked for scanning
- **`scan_and_update`** rewrites those references to forwarded objects
  after an evacuation; a reference `scan` reports but `scan_and_update`
  misses is the use-after-free `EU_GC_VERIFY` exists to catch
- **Collector scope** ensures lifetime safety

Tracing fails closed, so that a pointer nobody decided how to trace is a
compile error and not a use-after-free:

- Neither method has a default. A type with nothing to rewrite says so with
  an empty `scan_and_update`.
- `StgObject`, which `alloc` requires, requires `GcScannable`: a type that
  cannot be traced cannot be allocated.
- Every tracer names each field of its type, with no `..`, and each kind of
  `Native`, `DictKey`, `Primitive`, `BcValue`, `Ref` and `BcContinuation`,
  with no wildcard arm (`clippy::wildcard_enum_match_arm` is denied there).
  Adding a field or a kind stops the build at each tracer until its tracing
  is decided. Keep it so: write `field: _` for a field that holds no heap
  pointer, with the reason where its type does not make that plain.

The compiler cannot tell a wrong decision from a right one, nor whether
`scan` and `scan_and_update` agree; `EU_GC_VERIFY=2` checks the second.

*Implementation*: `GcScannable` and `ScanPtr` in
`src/eval/memory/collect.rs`.

## Built-ins

A built-in is Rust code that holds values from the heap in local variables,
which the collector cannot see. The table in `src/eval/intrinsics.rs` marks
each with how it deals with that:

- **`Raw`** holds raw pointers. Nothing is collected while it allocates, so
  all the garbage it makes stays until it returns. It is collected only while
  it has something evaluated (`IntrinsicMachine::force`), and any pointer it
  holds across that is stale afterwards.
- **`Rooted`** holds handles, which name slots in the machine's root set. The
  collector traces and updates the slots, so a collection may run whenever the
  built-in allocates.

**Every new built-in is `Rooted`.** The `Raw` ones left are listed in
`src/eval/raw_intrinsics.txt`, which a test holds to: take a name out when you
convert it, and never add one.

A `Rooted` built-in implements `Rooted::run` and is given a context, `Cx`
(`src/eval/machine/cx.rs`, whose documentation has examples). The borrow
checker enforces the rules, because anything that may collect takes the
context mutably:

- `cx.peek(h)`, `cx.native(h)` and the like read a slot. What they return
  borrows the context, so it cannot be kept across an allocation or an
  evaluation; keep the handle and read it again.
- `cx.alloc(|nc| …)` may collect first, then runs the builder, which can read
  and allocate but not collect, and roots the result. A builder does a bounded
  amount of work: at most 1,024 allocations, for example the few dozen nodes a
  tree insertion makes.
- `cx.force(h)` evaluates a value. `cx.force_field(h, i)` evaluates a field
  and writes the result back, as ordinary evaluation does; use it, or the
  walks `cx.each`, `cx.elements` and `cx.nth`, to go along a list. Evaluating
  a field without writing it back reads a stream twice.
- `cx.scope` and `cx.frame` open a nested frame, which lets go of all it
  rooted when it ends. Use one for each step of a loop or a recursion, so that
  the root set stays small.

What the checker cannot see is a pointer taken out through `NoCollect::machine`
or `NoCollect::view`, the doors to helpers that `Raw` built-ins share. Convert
the helper rather than add a use of them.

`alloc` and the evaluating calls poll (`IntrinsicMachine::alloc_poll`). That
costs two comparisons unless the volume allocated has moved since the last
poll, about once in 32 KiB, and then it asks the ordinary collection policy
and heap limit.

A `par-map` worker is a forked process that shares the parent's memory until
it writes to it, and a collection writes to all of it. So a worker counts
towards its first collection only what it allocates itself (`Heap::forked`).

Test a `Rooted` built-in with `EU_GC_INTRINSIC_COLLECT=1`, which collects at
every such point (`docs/development/debugging.md`): give each module a fixture
run in that mode that also asserts how many collections there were, as
`test_pp_gc_collects_while_building_result` does.

*Implementation*: `Cx` in `src/eval/machine/cx.rs`; the root set is
`BcMachineState::roots`.

## Performance Characteristics

### Allocation Performance

- **Bump allocation**: O(1) for small and medium objects within a hole
- **Block replacement**: bounded scans of the recycled list (the first 16
  blocks for the head, 8 for the overflow block)
- **Size-based routing**: a strategy per size class

### Collection Performance

- **Mark phase**: proportional to the live heap
- **Evacuation**: bounded by `evacuation_budget_lines` (an eighth of the
  heap's bump blocks, but at least four blocks, in lines) of copying,
  except under `EU_GC_STRESS`, which has no budget; an evacuating
  collection also runs an update pass over every live object
- **Sweep**: lazy, one block at a time as the allocator needs one; large
  objects are swept at the end of each collection
- **Pause times**: single-threaded stop-the-world collection

### Memory Utilisation

- **Conservative line marking**: a hole loses its top line, and a line
  stays live while any object in it is
- **Block recycling**: holes in partly used blocks are reused before the
  heap grows
- **Fragmentation**: addressed by evacuation when 10% to under 30% of
  blocks are sparse or fragmented, or 30% or more under heap-limit
  pressure (see *Choosing blocks to evacuate*); under a limit, once the
  blocks held pass 3/4 of it, fully free blocks are returned to the
  system (`enforce_footprint_limit`)

## Testing and Validation

### Unit Tests

The `tests` modules of `src/eval/memory/collect.rs`,
`src/eval/memory/heap.rs` and `src/eval/memory/bump.rs` cover allocation,
mark-in-place and evacuating collection, pointer update through every
pointer shape, the forwarding checks, pinning, large object churn, the
collection strategy (`test_collection_strategy_*`) and the trigger
policy.

### GC-Verified Harness

The nightly run's `test-gc-verified` job
([The nightly run and releases](nightly-and-releases.md)) runs the whole harness with
`EU_GC_VERIFY=2`, `EU_GC_STRESS=1` (evacuate every unpinned block on every
collection), `EU_GC_POISON=1` and `EU_GC_INTRINSIC_COLLECT=7` (collect at every
7th point where a `Rooted` built-in may be collected). It takes over half an
hour. To reproduce it locally:

```sh
cargo build --release
EU_GC_VERIFY=2 EU_GC_STRESS=1 EU_GC_POISON=1 EU_GC_INTRINSIC_COLLECT=7 \
  timeout 7200 ./target/release/eu test --allow-io tests/harness
```

### Benchmarks

See `gc-benchmarking.md` for the benchmark programs and how to compare two
builds.

## Limitations

### Threading Model
- **Single-threaded**: No concurrent or parallel collection
- **Stop-the-world**: Full program pause during collection

### Configuration
- **Fixed parameters**: Collection thresholds are not user-configurable
- **Heap limit**: `--heap-limit-mib` bounds live data and the footprint,
  counting the continuation stacks and the collector's working memory
  (eu-rskpd). On Unix, blocks come from 1 MiB chunks mapped from the
  system (`block::pool`), with no allocator padding around them. A
  released block's pages are handed back with `MADV_DONTNEED`: on Linux
  they leave the resident set at once; on macOS and the BSDs that is only
  advice, and the kernel reclaims them when memory is short. One wholly
  free chunk is kept mapped so that a heap at a chunk boundary does not
  map and unmap every cycle. A continuation stack that falls to a quarter
  of a capacity over 1 MiB is shrunk at the next GC poll. A `Rooted`
  built-in polls as it allocates (see *Built-ins*), and so is held to the
  limit like the rest of the program. No poll comes while a `Raw` one
  runs, or inside a builder, so every allocation also goes through
  `Heap::check_limit`. It refuses one object larger than the limit, and
  stops an intrinsic call that has itself allocated more than the limit
  once the heap holds twice the limit. What earlier calls left, and what
  the call evaluates meanwhile, is not counted against it
  (`enter_call`, `suspend_call`); instead, a call or evaluation that
  leaves the footprint past the trigger asks for a poll at once. So a
  result that fits the limit is refused only if the call also makes
  garbage of its own, enough to take the two past twice the limit

### Algorithm Differences from Full Immix
- **No generations**: every collection traces the whole live heap
- **Evacuation is rarer**: Immix defragments opportunistically whenever
  the heap is fragmented; here a heap with 30% or more of its blocks sparse or
  fragmented is evacuated only under heap-limit pressure, because an
  evacuating collection pays for an update pass over every live object
- **Separate update pass**: Immix updates references as it traces; here
  the update runs after marking, over the recorded live objects
- **No reserved headroom**: evacuation copies into fresh blocks rather
  than a set of blocks reserved for it
- **Block-level pinning**: pinning holds a whole block in place rather
  than a single object
- **Large objects never move**

## Code Organisation

The GC implementation spans several modules:

```text
src/eval/memory/
├── mod.rs              # Module declarations
├── heap.rs             # Heap, block lists, allocation, trigger and strategy
├── collect.rs          # Mark, evacuation and update phases; GcScannable
├── bump.rs             # Bump blocks, line maps and hole finding
├── block.rs            # Raw block allocation
├── lob.rs              # Large object blocks
├── header.rs           # Object header
├── mutator.rs          # Mutator heap access and pinning
├── alloc.rs            # Allocation traits
├── array.rs            # Array/vector support
├── gc_debug.rs         # EU_GC_POISON / EU_GC_VERIFY switches
├── gc_verify.rs        # EU_GC_VERIFY=2 structural checks
└── ...                 # Heap object types (strings, dicts, sets, …)
```

## Usage and Behaviour

### Allocation Patterns
- Small objects (under 128 bytes) are allocated within single lines
- Medium objects (128 bytes to under 32KB) span multiple lines within blocks
- Large objects (32KB and over) receive dedicated allocation blocks

### Collection Triggering
- Collection occurs after an allocation volume set from the live volume,
  or under a heap limit once the blocks held pass a footprint threshold
- The machine polls for one as it runs, and so does a `Rooted` built-in just
  before it allocates or evaluates something
- The allocator itself never collects; an allocation that fails is reported as
  an error

### Memory Layout Optimisation
- Allocations are aligned to 16-byte boundaries
- Large object blocks are rounded up to 16KB up to 128KB, to 64KB up to
  1MB, and to 256KB above that (`LargeObjectBlock::efficient_size_for` in
  `src/eval/memory/lob.rs`)
- Head replacement prefers the recycled block whose holes best suit the
  allocation (`BumpBlock::allocation_suitability_score`)

## Command Line Interface

GC-related options:

- `--heap-limit-mib <SIZE>`: Set heap limit in MiB (default 32768; 0 for
  unbounded); live data beyond 7/8 of it is an error
- `-S, --statistics`: Print execution metrics including GC stats

GC-related environment variables (`EU_GC_POISON`, `EU_GC_VERIFY`,
`EU_GC_STRESS`) are described above, and `EU_GC_INTRINSIC_COLLECT`
(collect as a built-in allocates) in
`docs/development/debugging.md`; `CLAUDE.md` also covers
`EU_GC_POISON` and `EU_GC_VERIFY`.
