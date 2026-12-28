# GC Benchmarking Workflow

This document describes how to measure GC performance when changing the
garbage collector or memory management code.

## Tools

### Statistics from `eu`

`eu -S` prints the statistics of a run to stderr, and `--statistics-file
FILE` writes them as JSON. The ones that matter to the collector:

- `machine_ticks`: VM instruction count (deterministic)
- `machine_allocs`: heap allocation count (deterministic)
- `collections_count`: number of GC collections
- `total_mark_time_secs`, `total_sweep_time_secs`: wall-clock time in the
  mark and sweep phases
- `peak_heap_blocks`: most heap blocks in use at any point

The programs to run are the ones in `tests/harness/bench/`, which
`cargo test` also runs, or any program whose allocation pattern the change
affects. `eu test` prints ticks and allocations for a `bench-*` target.

### Criterion benchmarks

`cargo bench` runs the Criterion microbenchmarks in `benches/`. Those in
`benches/gc.rs` measure low-level GC operations:

- **Allocate then collect**: allocation and a full collection cycle
- **Collect with survivors**: collection with survival rates of 0% to 100%
- **Allocate into recycled**: allocation into previously collected blocks

## Procedure

1. On a clean tree, build a release binary (`cargo build --release`) and
   copy it aside. Debug builds are 10 to 50 times slower.
2. Record the baseline: run the same programs several times with the saved
   binary, and `cargo bench --bench benches -- gc --save-baseline before`.
3. Make the change, rebuild, and run the tests (`cargo test`).
4. Run the same programs with the new binary, alternating it with the
   saved one, and compare medians. Then
   `cargo bench --bench benches -- gc --baseline before`.
5. Put a summary in the pull request. A figure that compares execution
   configurations follows `docs/superpowers/engine-ab/PROTOCOL.md`.

## Interpreting results

- **Ticks and allocations** should not change unless the change affects the
  allocation path.
- **Mark and sweep times** vary by a few percent between runs, so compare
  medians of five runs or more.
- **`collections_count`** changes when the collector triggers at different
  points, which a change of threshold or heuristic is expected to do.
- **`peak_heap_blocks`** shows a change in peak memory use.
- `--heap-limit-mib` forces a smaller heap, and so more collections.
