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

The same eager pattern appeared at 18 further sites in the bytecode machine
(the inlined ref-resolution copies in the dispatch loops, `enter_local`,
`enter_global`, `global_value`, the intrinsic-argument resolvers) and at the
14 overflow checks in the integer arithmetic intrinsics
(`src/eval/stg/arith.rs`, `NumericRangeError`), which run on every `+`, `-`,
`*`, floor-division and modulo.

## Change

Every one of those sites now builds its error only on the miss path. The 20
bytecode-machine sites call `ok_or_else` with two `#[cold]` constructor
helpers, `bad_environment_index` and `bad_global_index` (a closure that
built the variant directly trips clippy's `unnecessary_lazy_evaluations`,
which judges a payload-only constructor cheap; the helpers also keep the
miss path out of line). The 14 arithmetic sites use `ok_or_else(|| …)`
directly. The error variants, payloads and the paths that return them are
unchanged. `machine.annotation()` in the arithmetic errors is a plain field
read, so evaluating it later yields the same `Smid`.

## Measurements

Both binaries from clean release builds (`cargo clean && cargo build
--release`) of the same tree, before and after the change; neither build had
a precompiled prelude blob, so both compile the prelude from source on each
run, identically. Machine: 4-core cloud container, not quiet.

### Instruction counts (callgrind, `eu test <bench>`) — measured-single

Deterministic up to code layout, so this is the primary evidence.

| Bench | Before (Ir) | After (Ir) | Change | `drop_glue<ExecutionError>` before → after |
|---|---|---|---|---|
| 006_block_lookup | 4,236,730,819 | 4,237,693,167 | +0.02 % | not in profile → not in profile |
| 020_lookup_curve | 7,701,122,967 | 7,638,911,637 | −0.81 % | 69.2 M Ir (0.90 %) → gone |
| 025_array_grid_get | 8,529,141,251 | 8,458,757,628 | −0.82 % | 67.6 M Ir (0.79 %) → gone |

The +0.02 % on 006 is within code-layout noise; that bench is dominated by
prelude compilation and spends little time in ref resolution.

### Wall time — measured-single, within noise

Nine interleaved before/after pairs per bench (order alternating), `eu test
-S <bench>`, median with min–max spread. Machine-step `ticks` were identical
between the binaries on every bench.

| Bench | Before median (range) | After median (range) | Change |
|---|---|---|---|
| 001_naive_fib | 3.425 s (3.154–3.810) | 3.325 s (3.194–3.774) | −2.9 % |
| 006_block_lookup | 0.612 s (0.589–0.693) | 0.664 s (0.547–0.707) | +8.4 % |
| 020_lookup_curve | 0.928 s (0.842–1.078) | 0.898 s (0.838–1.169) | −3.2 % |
| 022_hof_fold | 4.890 s (4.104–5.608) | 4.326 s (3.938–5.328) | −11.5 % |
| 024_dict_counting | 4.599 s (3.924–5.038) | 4.294 s (3.993–5.167) | −6.6 % |
| 025_array_grid_get | 1.093 s (0.952–1.364) | 1.112 s (0.982–1.266) | +1.7 % |

An earlier run of the same protocol against an intermediate build (plain
closures, identical code generation for these paths) gave −0.3 % to −9.3 %.
The spread on this machine (10–30 %, and run-to-run swings of ±10 % in the
medians) is far wider than the effect, so the wall-time figures neither show
a regression nor resolve the size of the gain. The instruction counts are
the evidence: the drop glue the bead reported is eliminated, worth just
over 0.8 % of instructions on the lookup-heavy benches here (including
prelude compilation in each run, so the share in evaluation itself is
higher).
