# Lazy error construction on bytecode ref resolution (eu-esr0r)

Date: 2026-12-03. Bead: eu-esr0r.

## Finding

`resolve_ref` in `src/eval/bytecode/machine.rs` resolved every local and
global reference with `.ok_or(ExecutionError::BadEnvironmentIndex(i))` /
`.ok_or(ExecutionError::BadGlobalIndex(i))`. `ok_or` evaluates its argument
eagerly, so each successful variable read built an `ExecutionError` and then
ran its drop glue. A macOS sample of an Advent of Code program showed
`drop_glue<ExecutionError>` at about 2.4 % of main-thread samples, called
from `resolve_ref`.

The same eager pattern appeared at 18 further sites in the bytecode machine:
the inlined ref-resolution copies in the dispatch loops, `enter_local`,
`enter_global`, `global_value` and the intrinsic-argument resolvers. No
other `ok_or(ExecutionError…)` site exists under `src/eval/bytecode/`.

## Change

All 20 sites now call `ok_or_else` with one of two `#[cold]` constructor
helpers, `bad_environment_index` and `bad_global_index`. (A closure that
builds the variant directly trips clippy's `unnecessary_lazy_evaluations`,
which judges a payload-only constructor cheap; the helpers also keep the
miss path out of line.) The error variants, payloads and the paths that
return them are unchanged.

The integer-overflow checks in `src/eval/stg/arith.rs` use the same eager
pattern (`NumericRangeError`), and a first version of this change covered
them too. Review found that most of those error paths have no gating test,
so they were left out of this change; they account for the small residue of
drop glue still visible on 025 below.

## Measurements

Both binaries from clean release builds (`cargo clean && cargo build
--release`): before is `master` at the branch point, after is the branch.
Neither build had a precompiled prelude blob, so both compile the prelude
from source on each run, identically. Machine: 4-core cloud container, not
quiet.

### Instruction counts (callgrind, `eu test <bench>`) — measured-single

Deterministic up to code layout and build, so this is the primary evidence.
The author's run and an independent reviewer's run, each from clean release
builds of the branch point (`38c990e`) and the branch:

| Bench | Run | Before (Ir) | After (Ir) | Change |
|---|---|---|---|---|
| 020_lookup_curve | author | 7,715,317,122 | 7,594,349,050 | −1.57 % |
| 020_lookup_curve | reviewer | 7,651,489,379 | 7,585,259,860 | −0.87 % |
| 020_lookup_curve | reviewer, repeat | 7,649,431,105 | 7,581,279,779 | −0.89 % |
| 025_array_grid_get | author | 8,542,784,353 | 8,430,599,575 | −1.31 % |
| 025_array_grid_get | reviewer | 8,476,918,913 | 8,413,275,914 | −0.75 % |

The author's "before" builds came out about 64 M Ir heavier than the
reviewer's, which accounts for most of the difference; build-to-build
variation of that size swamps a sub-1 % effect. The figure this report
stands behind is the one bounded by the removed work itself: about
**0.7–0.9 %** fewer instructions on these benches.

`drop_glue<ExecutionError>`, confirmed by both runs: on 020, 69.2 M Ir
(0.90 %) before, absent after; on 025, 67.6 M Ir (0.79 %) before, 1.1 M Ir
after (the residue is the arithmetic overflow checks, unchanged here).

These counts include compiling the prelude from source in each run (neither
build had a blob), so the share in evaluation itself is somewhat higher.

### Wall time — measured-single, within noise

Nine interleaved before/after pairs per bench (order alternating), `eu test
-S <bench>`, median with min–max spread. Machine-step `ticks` were identical
between the binaries on every bench.

| Bench | Before median (range) | After median (range) | Change |
|---|---|---|---|
| 006_block_lookup | 0.594 s (0.511–0.711) | 0.608 s (0.502–0.708) | +2.3 % |
| 020_lookup_curve | 0.856 s (0.820–1.003) | 0.877 s (0.838–0.977) | +2.5 % |
| 025_array_grid_get | 1.029 s (0.921–1.137) | 1.017 s (0.929–1.137) | −1.2 % |

Earlier runs of the same protocol on intermediate builds swung between
−11 % and +8 % per bench. The spread on this machine (10–30 %) is far wider
than the effect, so the wall-time figures neither show a regression nor
resolve the size of the gain; the instruction counts are the evidence.
