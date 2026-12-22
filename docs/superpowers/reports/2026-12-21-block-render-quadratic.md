# Rendering a large block: before and after the exporter fix (eu-oaz72.207)

**Date:** 2026-12-21 · **Confidence:** ticks and allocs measured-verified
(deterministic); wall measured-single (one machine, one session).

## Question

Rendering a target that holds a block of many keys took over a minute for
100k keys. Is the cost in evaluation or in the exporter, and does moving the
accumulated entries in `src/export/table.rs` (instead of copying them on
every key and value) make rendering linear?

## Method

- **Binaries:** `before` is master at `b1debe6`; `after` is the same tree with
  the `Expectation::fed` change. Both are release builds from one target
  directory with the same freshly generated, embedded `lib/prelude.blob`
  (`cargo xtask prelude-compile`). Prelude config: `blob` for both.
- **Program:** `block_N.eu`, for N = 5000, 10000 and 20000, run as
  `eu block_N.eu -t big -j` under `timeout`:

  ```eu
  spair(x): [x str.of sym, x]
  ` :target
  big: { b: range(0, N) map(spair) block }
  ```

- **Ticks and allocs:** one `-S` run per binary.
- **Wall:** N = 5 interleaved pairs per size (before, then after). The table
  gives the median and the min–max spread.
- **Output:** the JSON of each pair compared with `cmp`.
- **Environment:** rustc 1.99.1, Linux, 4 cores, load average about 1.

## Results

Ticks and allocs are identical before and after (N = 20000: 5,100,232 ticks,
760,068 allocs), and grow linearly with N. The output is byte-identical at
every size.

| keys  | before median (spread)   | after median (spread)  |
| ----- | ------------------------ | ---------------------- |
| 5000  | 1.14 s (1.13–1.36)       | 0.17 s (0.16–0.19)     |
| 10000 | 4.59 s (4.31–4.63)       | 0.29 s (0.28–0.32)     |
| 20000 | 25.58 s (23.76–26.75)    | 0.57 s (0.54–0.71)     |

Before, wall time roughly quadruples each time N doubles; after, it roughly
doubles. Stack samples of the `before` binary (gdb) all fell in
`TableAccumulator::feed`, copying the accumulated `(key, value)` vector.

## Conclusion

The cost was in the exporter, not in evaluation or in `dict`: every format
built on `TableAccumulator` (JSON, YAML, TOML, EDN and eucalypt output)
copied a block's entries so far, values included, twice per entry. Moving
them makes rendering linear; the output is unchanged.
