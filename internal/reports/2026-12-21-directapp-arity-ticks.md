# DirectApp from arity: tick parity on the canonical benches (eu-oaz72.80)

Date: 2026-12-21. Confidence: **measured-verified** (deterministic ticks,
reproduced exactly by two independent reviewers from their own clean
release builds).

## What was compared

- Base: `master` at 4733e14.
- Change: eu-oaz72.80, which chooses `DirectApp` from the callee's arity
  (read from its form) instead of from its demand signature.

Each side was a release build (`cargo build --release`) with its own fresh
blob (`cargo xtask prelude-compile`, then a rebuild). Figures are `eu -S`
ticks, a deterministic count, so one run per configuration suffices; no
wall-clock figure is claimed.

## Results: canonical benches 015-022

Ticks, identical on both sides (allocations and maximum stack identical
too):

| bench | blob prelude | `--source-prelude` |
|---|---|---|
| 015_block_merge | 1,914,465 | 1,867,371 |
| 016_import_export_yaml | 5,327,791 | 5,312,638 |
| 017_import_export_toml | 5,281,542 | 5,266,389 |
| 018_string_scale | 2,261,734 | 2,226,703 |
| 019_list_scale | 1,014,669 | 966,632 |
| 020_lookup_curve | 6,669,965 | 6,675,637 |
| 021_io_loop | 196 | 198 |
| 022_hof_fold | 46,000,644 | 43,600,615 |

The parity is expected: the derived prelude arities equal the demand
signature lengths on all 457 of 487 slots that have a signature, and every
let-bound lambda that demand analysis reaches has a signature of its
arity, so no call compiles differently while the analysis runs.

## With demand analysis suppressed

Under `eu run --suppress-demand-analysis` no binding has a signature, so
before the change no local call was a `DirectApp`; after it, exact-arity
calls to local lambdas still are. Blob prelude, ticks:

| bench | base | change |
|---|---|---|
| 015_block_merge | 1,914,461 | 1,914,458 |
| 019_list_scale | 1,014,670 | 1,014,670 |
| 022_hof_fold | 46,400,640 | 46,000,641 |

A 10,000-step self-recursive loop goes from 380,261 to 370,260 ticks: one
tick per call. The program, `loop.eu`:

```eu
count(n, acc): if(n = 0, acc, count(n - 1, acc + 1))
direct: { result: count(10000, 0) }
```

measured with `eu run --suppress-demand-analysis -S loop.eu` (the `Ticks`
line). The totals depend on the exact program text, so a different
rendering of the same loop gives different totals with the same saving.

## Conclusion

The acceptance criterion of eu-oaz72.80, no tick regression on benches
015-022, holds: there is no tick change at all.
