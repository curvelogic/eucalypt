# Native merge fast path (eu-5ehp6), 2026-12-09

Owner decision 69 approved an internal intrinsic, MERGE_FAST, that MERGE's
wrapper tries before its interpreted walk. This report records what it
changes and the measurements behind the PR.

## Change

`merge_core` (in MERGE's wrapper, `src/eval/stg/block.rs`) now evaluates
`MERGE_FAST(lcons, rcons)` after its two `Block` switches. MERGE_FAST
reads both entry lists without forcing anything. It succeeds only when
every spine cell is an evaluated `ListCons` or `ListNil`, every entry an
evaluated `BlockPair` or `BlockKvList`, and every key a symbol readable in
place (a native symbol, an atom alias to one, or a `BoxedSymbol`). It then
dedups exactly as MERGE does (left entries then right, keyed by symbol, a
right entry replacing a left one in the left one's position) and returns
the list of the original entries, which is what the walk and MERGE
return. Otherwise it returns Unit and `merge_core` runs the old path
unchanged. Metadata handling (`demeta` around `merge_core`) is untouched.
MERGE_FAST has no prelude binding and no display name, so it never
appears in a trace.

Because the fast path succeeds only when the old path would force nothing
new, laziness, evaluation order, errors and source locations are those of
the old path.

## Programs

Each loop runs 200,000 steps on a four-field block and forces `st.a` every
step.

```eu
mk(p, q, r, s): { a: p b: q c: r d: s }
go(i, st): (i >= 200000) then(st.a, seq(st.a, go(i + 1, mk(i, 1, 2, 3))))
result: go(0, mk(0, 1, 2, 3))
```

```eu
block-of(x): { a: x }
go(i, st): (i >= 200000) then(st.a, seq(st.a, go(i + 1, st block-of(i))))
result: go(0, { a: 0 b: 1 c: 2 d: 3 })
```

## Method

Clean release builds (`cargo clean && cargo build --release`, then
`cargo xtask prelude-compile` and a rebuild) of master 9f3150c and of this
change, each with its own blob, in separate target directories. Both
loops run on one binary and one blob per configuration. Ticks are
deterministic. Wall is the median of 11 runs, interleaved (master
construction, master override, branch construction, branch override,
repeated), on a 4-core cloud container with load average 1.9 to 2.9.
That load makes the wall figures **measured-single**.

## Results

| | master ticks | branch ticks | master wall (median, min–max) | branch wall (median, min–max) |
|---|---|---|---|---|
| fresh construction | 9,600,210 | 9,600,210 | 537 ms (506–557) | 556 ms (528–726) |
| one-field override | 37,000,205 | 14,600,205 | 2,076 ms (1,804–2,266) | 1,136 ms (946–1,397) |
| ratio | 3.85x | **1.52x** | 3.87x | **2.04x** |

An earlier session of 7 interleaved runs gave a branch wall ratio of 1.93x
(613 and 1,184 ms) and a master one of 3.98x, also measured-single.

Peak Blocks is 1,032 for all four runs: the change does not affect
retention.

The acceptance (a one-field override within about 2x of fresh
construction) is met in ticks (1.52x) and in wall (1.93x and 2.04x in two
sessions). The wall ratio is above the tick ratio because the native merge
does more work per tick than the interpreted steps it replaces: it
allocates a new cell for every entry of the result. GC is not a factor
(mark time 2 to 4 ms in both loops).

## Fallback cost

When MERGE_FAST declines, the merge pays for that work on top of the
ordinary path. MERGE_FAST therefore declines as early as it can: it first
checks that both entry lists' first cells can be read in place (a lazy
list is almost always lazy from its first cell), then reads the right
list, usually the small override, then the left, and only then builds its
map.

The first review found that an earlier version hashed the whole left
block before reading the right one, so merging a large evaluated block
with a lazy one cost about 25% more wall time than master. Measured after
the fix (measured-single, release builds with their own blobs, master
9f3150c, 20k steps, interleaved, load about 1.0):

| loop | ticks master → branch | wall median master → branch |
|---|---|---|
| `merge(big, [[:k1, i]] block)`, `big` 500 evaluated keys, 7 runs | 194,097,754 → 194,157,754 | 19,714 → 19,638 ms |
| same, 5 runs, after the first-cell check | (as above) | 19,790 → 19,484 ms |
| `merge([[:k1, i]] block, big)`, 5 runs, without the first-cell check | 192,617,758 → 192,677,758 | 8,896 → 11,076 ms |
| same, with the first-cell check | (as above) | 9,248 → 9,221 ms |

A declined merge costs 3 ticks more (the call and the Unit it returns): on
a loop merging onto a freshly built kv-list block
(`merge([[:a, i], [:b, 1], [:c, 2], [:d, 3]] block, {a: i})`, 200k steps)
the branch takes 54,800,323 ticks against 54,200,323 on master (+1.1%). A list evaluated at its first
cell but lazy further on is still walked up to the lazy cell before
MERGE_FAST declines.

## Gates

- `tests/harness_test.rs` `test_harness_127_merge_fast_cost`: the
  `override-cost` and `override-kv-cost` targets of
  `tests/harness/127_merge_metadata.eu` must take at most twice the ticks
  of `construct-cost` (20,000 steps). Fault injection: with MERGE_FAST
  always declining, `override-cost` takes 3.35x and the test fails; with
  only its `BlockKvList` branch disabled, `override-kv-cost` takes 3.55x
  and the test fails. Restored, it passes.
- `merge-fast` target: override, extension, mixed and empty merges, kv-list
  blocks on either side, lazy (`kv-built`) and evaluated (`kv-merged`, a
  merge result), and an unforced value, each the same on either path. With
  the `BlockKvList` branch disabled the target costs 5,461 ticks rather
  than 5,195, so its kv-list checks do read entries through the fast path.
- The `tests/harness/errors/` corpus: stdout, stderr and exit code
  identical between master and this change for all 396 fixtures, in source
  and in blob prelude mode.
