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
source prelude. "Master" is 44959eb and "after" is this branch, which
contains it, both release builds measured on 2026-12-14 (re-measured for
round 2 of review, after `concat` became a single loop). "Before" is
b892902, the branch before the cell-frame fix, measured earlier the same day
against master 114a532 (#1405); it is kept to show the source-mode
regression the fix removed.

| shape | master | before | after |
|---|---|---|---|
| `cons(0, range) filter(= 0)` walked | 1,033 / 1,026 | 1,032 / 23,003 | 1,033 / 1,026 |
| the same, `filter(> 5) count` after | 1,033 / 1,026 | 1,032 / 23,009 | 1,033 / 1,026 |
| `cons(1, zeros) uniq` walked | 75,458 / 58,013 | 1,032 / 43,862 | 1,033 / 1,026 |
| `range map(f) concat` walked, `f` giving `[0]` once | 1,033 / 1,026 | 1,032 / 1,026 | 1,033 / 1,026 |
| `range map(f) concat filter(> 5) count` | 1,033 / 1,026 | 1,032 / 1,026 | 1,033 / 1,026 |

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
   is never inlined, in either pipeline.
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

Ticks, release builds, measured-single (ticks are deterministic), master
44959eb against the branch, 200,000 elements (50,000 four-element sublists),
blob / source prelude, re-measured for round 2 of review:

| shape | master | branch |
|---|---|---|
| `filter(>= 0) count` (keeps all) | 32.0M / 30.2M | 32.8M / 30.6M (+2.5% / +1.3%) |
| `filter(even?) count` (keeps half) | 33.4M / 31.7M | 33.5M / 31.6M (+0.3% / -0.3%) |
| `filter(< 0) count` (keeps none) | 25.2M / 23.6M | 24.6M / 23.0M (-2.4% / -2.5%) |
| `concat` of 50,000 four-element sublists | 19.55M / 18.35M | 19.0M / 18.05M (-2.8% / -1.6%) |
| `concat` of one-element sublists | 42.0M / 38.2M | 39.8M / 37.8M (-5.2% / -1.0%) |
| `concat` of empty sublists | 30.0M / 27.8M | 28.0M / 26.6M (-6.7% / -4.3%) |
| `mapcat` keeping half | 46.3M / 43.1M | 44.2M / 42.3M (-4.5% / -1.9%) |
| `uniq`, one long run | 42.2M / 39.8M | 33.0M / 31.0M (-21.8% / -22.1%) |
| `uniq`, all distinct | 45.8M / 43.0M | 41.0M / 35.8M (-10.5% / -16.7%) |

`concat` is one loop, `go(xs, ls)`, whose nested test moves to the next
sublist by a direct tail call when `xs` is empty. An earlier version split it
into `skip` and `copy`, calling each other in tail position. Review round 1
asked for `then` there. The pre-compiled prelude calls `then` as a function
(blob generation inlines only intrinsic aliases), so with `then` the mutual
call was no longer a tail call and an empty run grew the stack (64,018 on
test 345's `concat-run`); a variant with the inner test written with `then`
inside an argument kept the stack flat but cost 13% more ticks for
four-element sublists in blob mode. The single loop has no simple two-way
test, and costs fewer ticks than either.

The residual cost is in a `filter` that keeps nearly every element: about 4
ticks per kept element in blob mode and 2 in source mode, the call through
`keep` that builds the cell in its own frame. It stays inside
`test_340_count_tick_budgets`. Canonical benches `015`..`022` (master
44959eb, re-measured for round 2): ticks identical to master except
`016_import_export_yaml` and `017_import_export_toml` (a filter that keeps
most records), +0.7% blob and +0.1% source; peak blocks within 5 of master on
every bench but `022_hof_fold` in blob mode, 25,452 to 25,475 (+0.1%).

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
its cell in `go`; `concat` calling `__head-cell` directly (source mode);
old `group-consecutive-by`; old `uniq` (`map(head) ∘ group-consecutive-by`);
`uniq` building its cell in `go`.
