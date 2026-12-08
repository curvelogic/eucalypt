# `update-value` and friends through a single-key merge (eu-1jfqn)

Date: 2026-12-08. Bead: eu-1jfqn. Owner decision D4 (recorded on the bead).
Related: eu-5ehp6 (merge cost; #1358, #1361, #1371 on master).

## Finding

`update-value(k, f, b)` and `alter-value` rebuilt the block through
`map-kv`, applying a lambda to every field; `update-value-or` and
`set-value` folded over `b elements` and rebuilt the block with `block`.
Each call cost a pass over the whole block to change one field.

## Change

For a symbol key `k`:

- `update-value(k, f, b)` looks up `old = b lookup-or(k, absent)`. If `old`
  is the sentinel, a second lookup with a different sentinel tells a stored
  value equal to the first sentinel from a missing key (exact; only on that
  path). Present: `merge(b, kv-block(k, f(old)))`. Missing: `b`.
- `alter-value(k, v, b)` is `update-value(k, const(v), b)`.
- `update-value-or(k, f, d, b)` is `merge(b, kv-block(k, x))`, where `x` is
  `f(old)` or `d` and stays unevaluated until used.
- `set-value(k, v, b)` is `merge(b, kv-block(k, v))`, with no lookup.

`merge` and `lookup-or` take symbol keys only, while `block` accepts any key
(`[1, 2, 3, 4] group-by(_ % 2)` has number keys). So a key that is not a
symbol keeps the old whole-block pass, with unchanged behaviour, and
`group-by`, whose keys can be anything and can be mixed, keeps it too. No
new intrinsic.

### Behaviour changes (D4 and consequences)

- Duplicate keys are deduplicated: one entry, at the first position; `f`
  receives the first value (what `lookup` returns). Accepted in D4.
- The left-hand block's metadata is kept (it was dropped). Accepted in D4.
- `update-value` and `alter-value` evaluate `b.k` to its outermost
  constructor to test for the key, when the result is used. This follows
  from testing presence with `lookup-or` and a sentinel, as D4 directs;
  `set-value` and `update-value-or` stay lazy in the old value.
- A symbol key into a block that already holds a non-symbol key is now an
  error (`lookup-or` / `merge`: expected symbol). It cannot be detected
  without a pass over the block.
- A non-block argument: same location, message now `type mismatch: expected
  block, found number` (was `elements called on non-block`); pinned by
  `tests/harness/errors/424_update_value_non_block.eu`.

## Measurement

Programs: a 4-field block `{ a: 0, b: 1, c: 2, d: 3 }` threaded through
`foldl` over `range(0, n)`, one call per step on field `c`
(`s update-value(:c, + i)`, `s set-value(:c, i)`, `s alter-value(:c, i)`,
`s update-value-or(:c, + i, 0)`), result `.c`. Before: release build of
master 3c1da8b; after: release build of the branch; each with its prelude
blob from `cargo xtask prelude-compile`. Incremental release builds; one
machine (4 vCPU cloud container, not otherwise quiet). Confidence:
measured-single.

Ticks (deterministic), n = 200,000; per step includes about 100 ticks of
loop (`foldl`, `range`) common to both:

| call | before | after | per step before | per step after |
|---|---|---|---|---|
| `update-value` | 109,200,805 | 94,400,812 | 546 | 472 |
| `set-value` | 151,800,823 | 61,000,826 | 759 | 305 |
| `alter-value` | 98,000,839 | 95,600,814 | 490 | 478 |
| `update-value-or` | 158,200,802 | 94,400,812 | 791 | 472 |

For reference, a literal merge step `s { c: i }` is 238 per step.

Wall, n = 50,000, 7 interleaved before/after pairs, median [min-max]:

| call | before (s) | after (s) | ratio |
|---|---|---|---|
| `update-value` | 4.34 [4.06-5.15] | 3.40 [2.71-4.00] | 0.78 |
| `set-value` | 5.07 [4.72-5.58] | 2.19 [1.96-2.36] | 0.43 |
| `alter-value` | 4.47 [3.90-5.19] | 3.16 [2.76-3.59] | 0.71 |
| `update-value-or` | 5.04 [4.61-5.64] | 3.48 [3.13-3.72] | 0.69 |

Where the remaining `update-value` ticks go (probes, per step above the
loop): literal merge 135; `merge` with `kv-block` 174 (`kv-block` builds a
list and calls `block`); presence test about 105, nearly all the dynamic
`lookup-or` (a static `s.c` lookup and compare costs about 29). The
`k symbol?` dispatch adds about 22. Further gains would need a cheaper
dynamic lookup or a single-key merge in the engine, both outside this bead
(no new intrinsic; the native merge fast path awaits an owner decision).
