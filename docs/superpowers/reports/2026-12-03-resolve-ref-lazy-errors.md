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

Every one of those sites now uses `ok_or_else(|| …)`. The error variants,
payloads and the paths that return them are unchanged; only the moment of
construction moves to the miss path. `machine.annotation()` in the
arithmetic errors is a plain field read, so evaluating it later yields the
same `Smid`.

## Measurements

Both binaries from clean release builds (`cargo clean && cargo build
--release`) of the same tree, before and after the change; neither build had
a precompiled prelude blob, so both compile the prelude from source on each
run, identically. Machine: 4-core cloud container, not quiet.

### Instruction counts (callgrind, `eu test <bench>`) — measured-single

| Bench | Before (Ir) | After (Ir) | Change | `drop_glue<ExecutionError>` before → after |
|---|---|---|---|---|
| 006_block_lookup | 4,236,730,819 | 4,237,811,702 | +0.03 % | not in profile → not in profile |
| 020_lookup_curve | 7,701,122,967 | 7,640,645,792 | −0.79 % | 69.2 M Ir (0.90 %) → gone |
| 025_array_grid_get | 8,529,141,251 | 8,461,853,796 | −0.79 % | 67.6 M Ir (0.79 %) → gone |

The +0.03 % on 006 is within code-layout noise; that bench is dominated by
prelude compilation and spends little time in ref resolution.

### Wall time — measured-single, within noise

Nine interleaved before/after pairs per bench (order alternating), `eu test
-S <bench>`, median with min–max spread. Machine-step `ticks` were identical
between the binaries on every bench.

| Bench | Before median (range) | After median (range) | Change |
|---|---|---|---|
| 001_naive_fib | 3.301 s (3.172–4.235) | 3.291 s (3.180–3.592) | −0.3 % |
| 006_block_lookup | 0.687 s (0.610–0.892) | 0.669 s (0.542–0.856) | −2.7 % |
| 020_lookup_curve | 0.952 s (0.832–1.056) | 0.909 s (0.808–1.008) | −4.5 % |
| 022_hof_fold | 4.422 s (4.006–5.351) | 4.368 s (4.009–5.538) | −1.2 % |
| 024_dict_counting | 4.117 s (3.809–5.117) | 4.101 s (3.764–4.663) | −0.4 % |
| 025_array_grid_get | 1.155 s (0.918–1.321) | 1.047 s (0.966–1.185) | −9.3 % |

The spread on this machine (10–30 %) is far wider than the effect, so the
wall-time figures show no regression but do not resolve the size of the
gain. The instruction counts are the evidence: the drop glue the bead
reported is eliminated, worth just under 1 % of instructions on lookup-heavy
benches here (including prelude compilation in each run, so the share in
the evaluation itself is higher).
