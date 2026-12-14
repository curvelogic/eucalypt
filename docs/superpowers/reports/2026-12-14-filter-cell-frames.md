# Where filter, concat and uniq cells are built (eu-fz2co)

Date: 2026-12-14. Bead: eu-fz2co.

## Question

After the loops in eu-fz2co (filter, concat, group-consecutive-by and uniq
skipping a run by a direct tail call) and the weak `Update` slot (eu-x4ygj,
#1405), some shapes still grew the heap with the length of a skipped run, and
one shape was worse than master in source-prelude mode. This report says what
held the walked input alive in each, and what fixed it.

## Mechanism

A data constructor's value is a closure over the frame it was built in:
`return_data` reads a cell's fields through that frame (`cons_env`). A held
cell therefore keeps the whole frame chain it was built in reachable. A loop
`go(l)` that builds `cons(h, go(l tail))` in its own frame builds a cell whose
chain holds `l`, the input cell at the kept element. A consumer that holds
that cell while it forces the cell's tail, as a strict tail-recursive walk
`walk(a, l): if(l nil?, a, walk(a, l tail))` or a second `filter` does, keeps
`l` alive while the tail walks the whole rejected run, so every walked input
cell stays reachable.

The fix in `filter` and `uniq` builds each cell in a frame of its own, `keep(x, rest)`,
whose chain reaches only the predicate's or key function's frame.

Tested and rejected as the retainer: the black-hole closure `push_update`
leaves in an entered slot, whose environment is the frame the thunk was
entered from. Replacing it with the globals frame changed no figure.

## Findings

Peak blocks at 400,000 elements, release build, measured-single, blob /
source prelude. Master is 114a532; "before" is b892902 (the branch before this
change); "after" is this change.

| shape | master | before | after |
|---|---|---|---|
| `cons(0, range) filter(= 0)` walked | 7,379 / 7,121 | 1,032 / 23,003 | 1,032 / 1,026 |
| the same, `filter(> 5) count` after | 7,379 / 7,121 | 1,032 / 23,009 | 1,032 / 1,026 |
| `cons(1, zeros) uniq` walked | 48,736 / 72,482 | 1,032 / 43,862 | 1,032 / 1,026 |
| `range map(f) concat` walked, `f` giving `[0]` once | 7,549 / 7,442 | 1,032 / 1,026 | 1,032 / 1,026 |
| `range map(f) concat filter(> 5) count` | 7,549 / 7,443 | 1,032 / 1,026 | 1,032 / 1,026 |

(Master's figures include its stack: master needed one stack frame per
skipped element, 400,000 or more.)

1. **filter and uniq, source mode.** The source-prelude pipeline runs the
   inline pass twice (`prepare.rs`). Round 1 replaces `cons` by the `CONS`
   intrinsic, which makes `keep`'s body closed, so round 2's
   `tag_combinators` tags `keep` inlinable and inlines it: the cell is built
   in `go`'s frame again. Blob generation tags each binding before it inlines
   the intrinsic aliases (`xtask` `inline_intrinsic_aliases`), so `keep`
   stays a call there. `keep`'s body is now `seq(go, cons(x, rest))`: it names
   the enclosing `go`, a lambda, so the `seq` changes nothing, and the body is
   never closed in either pipeline.
2. **concat walked.** The figures the bead recorded (36k / 34k blocks, master
   41k / 42k) came from the input `cons([0], range map(const([])))`, which
   builds the sublist `[0]` in the frame of `main` that also holds the whole
   input list. `append`'s frame, and the last cell it builds, hold that
   sublist, so the input stays reachable. With sublists built elsewhere
   (`range map(f)`, or `[0]` as a separate binding) every concat shape is
   flat in both modes. The literal case is the general property above, not
   concat's: on master a `filter` over list elements built that way grows the
   same way (46k blocks).
3. **group-consecutive walked** (42k / 44k, master 49k / 72k) is inherent: a
   held group's lazy remainder must reference its run. The old `uniq`
   (`group-consecutive map(head)`) inherits this and grows to 42k / 44k under
   a walk, where `__uniq-by` is flat; `uniq-walk` in
   `344_filter_constant_stack` tells the two apart. For the same reason
   `__group-consecutive-by` no longer needs `keep`: since the weak `Update`
   slot (#1405), no group shape (counted, filtered, mapped and walked) peaks
   differently with or without it, so it is removed.

## Cost

Ticks, release build, measured-single (deterministic): the extra `seq` costs
about 5 ticks per kept element. `range(0, 400000) filter(>= 0) count` takes
67.2M ticks (blob) against master's 64.0M (+5%); keeping half, 67.8M against
66.8M (+1.5%); uniq and group of 400,000 elements remain about 14% under
master. Canonical benches `015`..`022`: ticks identical to master except
`016_import_export_yaml` and `017_import_export_toml` (a filter that keeps
most records), +1.7%; peak blocks within 3 of master on every bench.

## Gates and fault injection

`test_344_filter_constant_stack` gates eleven small / large peak-heap pairs
in both prelude modes, including the new `filter-walk`, `filter-chain`,
`uniq-walk`, `concat-walk` and `concat-chain`, and runs the file's stack and
laziness targets in both modes. Every 344 target is at or under master's peak
heap and RSS in both modes.
