# Speed before and after the removal of byte dispatch (eu-1hcw)

The change deletes the older dispatch path. The path that remains, the default
since 0.13.1, should cost the same as before. It does: the deterministic counts
are identical, and the times are within a few per cent.

## Method

`internal/engine-ab/PROTOCOL.md`, with the two builds in place of the two
engines. Before is master at 4cda8a5 and after is this change, each a release
build with its own prelude blob, by rustc 1.100.1. The machine is a shared
cloud one (Linux 6.18, 4 cores, 2.1 GHz Xeon), so it isn't quiet: the spread
shows it. Runs alternate between the two builds. The counts come from a
separate pass.

## Counts (measured-verified)

Over `tests/harness/bench/015` to `022`, every number that
`--statistics-file` reports other than a time (ticks, allocations, heap
blocks, collections and the rest) is identical before and after, as is the
output.

## Wall time (measured-single)

Median in seconds, with the range.

| Bench | Runs | Before | After | Ratio |
|---|---|---|---|---|
| 015 block merge | 9 | 0.243 (0.219–0.442) | 0.225 (0.219–0.249) | 0.93 |
| 016 YAML import | 13 | 1.559 (1.473–1.772) | 1.568 (1.511–1.698) | 1.01 |
| 017 TOML import | 9 | 0.902 (0.841–0.994) | 0.906 (0.872–0.966) | 1.00 |
| 018 string scale | 25 | 0.237 (0.226–0.342) | 0.244 (0.229–0.355) | 1.03 |
| 020 lookup curve | 9 | 0.325 (0.317–0.440) | 0.336 (0.321–0.341) | 1.03 |
| 021 IO loop | 5 | 1.362 (1.351–1.466) | 1.357 (1.309–1.449) | 1.00 |
| 022 fold | 5 | 4.117 (3.956–4.252) | 4.160 (3.906–4.225) | 1.01 |

019 runs in under 200 ms here, too short to compare. An earlier session of
nine runs gave 1.06 for both 016 and 018; the longer ones above replaced it.

## Lookups

The first build of this change was 7% slower on 020 (25 runs, 0.329 s to
0.351 s, measured-single). With the byte path gone, `env_from_data_args` had
one caller left, and the compiler inlined it into `return_data`. Under
callgrind with `--branch-sim`, mispredicted branches rose from 18.8 million to
21.0 million. Marked `#[inline(never)]`, it gives 20.0 million, 0.3% more
instructions than before, and the 3% in the table. What is left is how the
compiler lays out the code: the steps the engine takes are the same.
