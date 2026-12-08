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

RESULTS
