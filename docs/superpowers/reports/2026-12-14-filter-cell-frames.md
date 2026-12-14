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

The fix builds each result cell in a frame of its own: `filter` and `uniq`
in `__keep-cell(x, rest)`, `concat` in `__head-cell(xs, rest)`. Neither frame
reaches the walked input.

Tested and rejected as the retainer: the black-hole closure `push_update`
leaves in an entered slot, whose environment is the frame the thunk was
entered from. Replacing it with the globals frame changed no figure.

## Findings

Peak blocks at 400,000 elements, release build, measured-single, blob /
source prelude. "Master" is 9c7f110 and "after" is this change merged with
it, both measured on 2026-12-14 from clean target directories. "Before" is
b892902, the branch before the cell-frame fix, measured earlier the same day
against master 114a532 (#1405); it is kept to show the source-mode
regression the fix removed.

| shape | master | before | after |
|---|---|---|---|
| `cons(0, range) filter(= 0)` walked | 1,032 / 1,026 | 1,032 / 23,003 | 1,032 / 1,026 |
| the same, `filter(> 5) count` after | 1,032 / 1,026 | 1,032 / 23,009 | 1,032 / 1,026 |
| `cons(1, zeros) uniq` walked | 75,379 / 58,013 | 1,032 / 43,862 | 1,032 / 1,026 |
| `range map(f) concat` walked, `f` giving `[0]` once | 1,032 / 1,026 | 1,032 / 1,026 | 1,032 / 1,026 |
| `range map(f) concat filter(> 5) count` | 1,032 / 1,026 | 1,032 / 1,026 | 1,032 / 1,026 |

Peak blocks do not count the continuation stack, which master needs one
frame of per skipped element (400,000 or more, 2.4 million for `uniq`):
master's filter and concat rows peak at about 80 MB resident against about
63 MB after, and the `uniq` row at 2.7 GB against 63 MB.

1. **filter and uniq, source mode.** The source-prelude pipeline runs the
   inline pass twice (`prepare.rs`). Round 1 replaces `cons` by the `CONS`
   intrinsic, which makes a local `keep(x, rest): cons(x, rest)` closed, so
   round 2's `tag_combinators` tags it inlinable and inlines it: the cell is
   built in `go`'s frame again. Blob generation tags each binding before it
   inlines the intrinsic aliases (`xtask` `inline_intrinsic_aliases`), so a
   local `keep` stays a call there. The first fix kept the body unclosed with
   `seq(go, cons(x, rest))`, at about 5 ticks per kept element. The loops now
   take the cell builder as a parameter instead (`__filter-loop(p?, keep)`,
   `__uniq-loop(f, keep)`, `__concat-loop(cell)`): a call through a parameter
   is never inlined, in either pipeline, and costs nothing extra.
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
   `345_filter_constant_stack` tells the two apart. For the same reason
   `__group-consecutive-by` no longer needs `keep`: since the weak `Update`
   slot (#1405), no group shape (counted, filtered, mapped and walked) peaks
   differently with or without it, so it is removed.

## Cost

Ticks, release builds from clean target directories, measured-single (ticks
are deterministic), master 9c7f110 against the branch, 400,000 elements, blob
/ source prelude:

| shape | master | branch |
|---|---|---|
| `filter(>= 0) count` (keeps all) | 64.0M / 60.4M | 65.6M / 61.2M (+2.5% / +1.3%) |
| `filter(even?) count` (keeps half) | 66.8M / 63.4M | 67.0M / 63.2M (+0.3% / -0.3%) |
| `filter(< 0) count` (keeps none) | 50.4M / 47.2M | 49.2M / 46.0M (-2.4% / -2.5%) |
| `concat` of 100,000 four-element sublists | 39.1M / 36.7M | 38.4M / 36.5M (-1.8% / -0.5%) |
| `concat` of empty sublists | 60.0M / 55.6M | 57.6M / 54.8M (-4.0% / -1.4%) |
| `mapcat` keeping half | 92.6M / 86.2M | 90.0M / 86.2M (-2.8% / 0.0%) |
| `uniq`, one long run | 84.4M / 79.6M | 66.0M / 62.0M (-21.8% / -22.1%) |
| `uniq`, all distinct | 91.6M / 86.0M | 78.0M / 71.6M (-14.8% / -16.7%) |

`concat` tests each sublist for emptiness once (`__concat-loop`'s `copy`
does the work of `append`), where a separate test before `append` would test
it twice. The residual cost is in a `filter` that keeps nearly every element:
about 3 ticks per kept element, the call that builds the cell in its own
frame, which master's `foldr` step also made but in a cheaper shape. It
stays inside `test_340_count_tick_budgets`. Canonical benches `015`..`022`:
ticks identical to master except `016_import_export_yaml` and
`017_import_export_toml` (a filter that keeps most records), +0.7% blob and
+0.1% source; peak blocks within 3 of master on every bench.

## Gates and fault injection

`test_345_filter_constant_stack` gates eleven small / large peak-heap pairs
in both prelude modes, including `filter-walk`, `filter-chain`, `uniq-walk`,
`concat-walk` and `concat-chain`, and runs the file's stack and laziness
targets in both modes. Every 345 target is at or under master's peak heap and
RSS in both modes.

Fault injection, with a release-build mirror of the test (both modes): each
of these makes it FAIL, and the restored code PASSes. Old `foldr` `filter`;
`filter` building its cell in `go` (no `keep`); `filter` passing `l head`
rather than the bound element; `filter` calling `__keep-cell` directly (fails
in source mode, where it is inlined); old `foldr` `concat`; `concat` building
its cell in `copy`; `concat` calling `__head-cell` directly (source mode);
old `group-consecutive-by`; old `uniq` (`map(head) ∘ group-consecutive-by`);
`uniq` building its cell in `go`.
