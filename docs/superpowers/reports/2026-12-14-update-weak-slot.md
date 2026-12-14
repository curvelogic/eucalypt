# Update continuation holds its slot weakly (eu-x4ygj)

Date: 2026-12-14. Bead: eu-x4ygj.

## Defect

When a thunk is entered, the bytecode engine black-holes its slot and pushes
an `Update` continuation that writes the thunk's value back when it reaches
weak head normal form. `Update` held the **frame** the thunk was entered from
(`environment: RefPtr<BcEnvFrame>`), and the collector marked that frame, its
parent chain and all its slots for as long as the thunk ran.

Shape (a filter that keeps an element and then rejects a long run of `N`):

```eu
keep-zeros: { go(l): (l nil?) then([], ((l head) = 0) then(cons(l head, go(l tail)), go(l tail))) }.go
walk: cons(0, range(1, 100000)) keep-zeros count
```

(`N` = 25,000 and 100,000 below.)

`count`'s step thunk (`l tail`) forces the previous cell `Cons(h, t)` and
returns its field `t`. The case-branch frame shares the cons frame's bindings
and links (`next`) to the step's frame, which holds the previous cell.
Entering `t` from that branch frame pushed `Update { environment: branch, 1 }`,
and `t` then walked the whole rejected run. Through the branch frame's parent
(the previous cell, so the cons frame and `go`'s frame holding `l`) and through
the sibling slot `h` (an unevaluated `l head` over the cons frame), the
`Update` reached the start of the run, so every walked cell was retained.

Confirmed by an experiment that stopped `Update` marking anything: peak heap
flat (1,026 / 1,026 blocks at N = 25k / 100k against 1,987 / 5,656).
Holding only the bindings array strongly is not enough (the sibling `h`
still reaches the run): it reproduced the master figures exactly.

## Fix

- `BcContinuation::Update` names the slot by the bindings `Array` holding it
  (a handle sharing the frame's backing) and the physical index, resolved
  once when it is pushed (`EnvironmentFrame::slot`, `push_update`).
- The collector holds it weakly: `scan` marks nothing for `Update`; a new
  `GcScannable::process_weak` hook, called by both collectors once marking
  is complete and before verification and the update phase, clears any
  `Update` whose backing was not marked (live and suspended stacks). A slot
  no live value reaches can never be read, so the dropped write is
  unobservable; a live `Update` has its backing forwarded in the update
  phase. A cleared `Update` writes nothing.
- The trace annotation's frame fallback (`stack_trace` read the frame's
  annotation when the force-site annotation was invalid) is resolved at
  push time, so traces are unchanged.

No change to engine defaults, the blob wire format, results or laziness.

## Evidence

Peak blocks, small (25k) / large (100k) twins, `341_append_retention`:

| shape | master source | fixed source | master blob | fixed blob |
|---|---|---|---|---|
| filter-kept | 1,150 / 1,848 | 1,026 / 1,026 | 1,142 / 1,929 | 1,032 / 1,032 |
| loop-kept | 1,458 / 6,303 | 1,026 / 1,026 | 1,863 / 6,870 | 1,032 / 1,032 |
| dedupe-kept | 2,735 / 9,984 | 1,026 / 1,026 | 2,416 / 11,763 | 1,032 / 1,032 |

On the eu-fz2co branch with its `keep()` frames removed and this fix
applied, every kept-then-run pair of `344_filter_constant_stack`
(filter, concat, filter-kept, group, uniq, uniq-distinct) peaks at
1,026 / 1,026 blocks (source) and 1,032 / 1,032 (blob).

Fault injection (each check FAILs, then PASSes restored), both prelude modes
for the harness gate: master engine; `Update` marking its bindings strongly;
`process_weak` clearing every `Update` (the reachable-slot unit test and the
`memo-*` targets fail, the latter with a black-hole error).

## Benchmarks (measured-single)

Canonical suite `tests/harness/bench/015..022`, blob mode, one blob shared by
both binaries, binaries at equal path length, interleaved A/B, N = 7, median
[min..max]. A = master 746e263, B = this branch. rustc 1.99.1, Linux, 4-core
cloud VM (load ~1 before the run).

| bench | ticks (A = B) | GCs | wall A | wall B | B/A |
|---|---|---|---|---|---|
| 015_block_merge | 1,883,764 | 1 | 0.209 [0.195..0.266] | 0.209 [0.199..0.287] | 1.001 |
| 016_import_export_yaml | 5,292,403 | 8 | 1.840 [1.312..2.136] | 1.773 [1.247..2.241] | 0.963 |
| 017_import_export_toml | 5,246,154 | 8 | 0.936 [0.800..1.322] | 0.885 [0.674..1.287] | 0.945 |
| 018_string_scale | 2,261,340 | 3 | 0.247 [0.231..0.326] | 0.256 [0.221..0.391] | 1.039 |
| 019_list_scale | 1,014,333 | 1 | 0.137 [0.124..0.204] | 0.133 [0.123..0.204] | 0.965 |
| 020_lookup_curve | 6,669,045 | 9 | 0.303 [0.290..0.386] | 0.298 [0.285..0.321] | 0.982 |
| 021_io_loop | 348,382 | 0 | 1.427 [1.297..1.708] | 1.509 [1.305..1.833] | 1.057 |
| 022_hof_fold | 46,000,308 | 8 | 3.936 [3.642..4.418] | 3.721 [3.429..4.489] | 0.945 |

Ticks, collection counts and peak blocks are identical on every bench; every
wall ratio is inside the run-to-run spread. 015, 018, 019 and 020 are under
~200 ms here and carry no ratio weight. No regression.
