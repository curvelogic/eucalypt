# u16 intrinsic index: canonical benches before and after (eu-4verz)

**Date:** 2026-12-09 · **Confidence:** ticks measured-verified (deterministic);
wall measured-single (the machine was not quiet).

## Question

Widening the intrinsic index from `u8` to `u16` makes each `Bif` and
`FusedPrimop` operand in the bytecode stream one byte longer. It also moves the
pre-decoded `FusedPrimop` id from `flags` to `c`. Does either change alter the
work the engine does, or its wall time?

## Method

- **Binaries:** `before` is master at `22286e8`; `after` is the eu-4verz branch.
  Each is a release build in its own fresh target directory, with its own
  freshly generated, embedded `lib/prelude.blob` (`cargo xtask
  prelude-compile`). Neither build warned of a stale blob. Prelude config:
  `blob` for both.
- **Suite:** `tests/harness/bench/015`–`022`, each run with
  `--heap-limit-mib 12288` under `timeout`.
- **Ticks and allocs:** one `-S` run per binary per bench.
- **Wall:** N = 7 interleaved pairs per bench, alternating which binary goes
  first. The table gives the median and the min–max spread.
- **Environment:** rustc 1.99.1, Linux, 4 cores. Load average was 3.0 at the
  start and 1.3 at the end, so wall figures are measured-single, not
  measured-verified.

## Results

| Bench | Ticks (before = after) | Allocs (before = after) | Output | Wall before (median, spread) | Wall after (median, spread) | after/before |
|---|---|---|---|---|---|---|
| 015_block_merge | 1,880,465 | 281,559 | identical | 0.234 s [0.221–0.257] | 0.239 s [0.208–0.265] | 1.022 |
| 016_import_export_yaml | 5,293,131 | 1,246,742 | identical | 1.831 s [1.761–1.881] | 1.889 s [1.807–1.968] | 1.031 |
| 017_import_export_toml | 5,246,882 | 1,197,170 | identical | 0.864 s [0.747–0.903] | 0.857 s [0.790–0.892] | 0.992 |
| 018_string_scale | 2,261,734 | 392,143 | identical | 0.250 s [0.238–0.253] | 0.258 s [0.248–0.270] | 1.033 |
| 019_list_scale | 1,014,669 | 186,142 | identical | 0.133 s [0.122–0.143] | 0.133 s [0.128–0.142] | 0.999 |
| 020_lookup_curve | 6,669,965 | 44,112 | identical | 0.327 s [0.323–0.337] | 0.330 s [0.320–0.348] | 1.008 |
| 021_io_loop | 612 | 285 | identical | 0.083 s [0.079–0.088] | 0.083 s [0.081–0.092] | 1.007 |
| 022_hof_fold | 46,000,644 | 8,800,122 | identical | 4.797 s [4.676–5.345] | 4.724 s [4.574–4.850] | 0.985 |

## Conclusion

On every bench, ticks, allocations and output are identical, so the engine does
exactly the same work. The wall ratios run from 0.985 to 1.033 and sit inside
the run-to-run spread of the binary they are compared with. 015, 019 and 021
run under ~200 ms and are excluded from ratio analysis by the protocol. No wall
change is claimed in either direction.
