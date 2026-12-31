# AoC 2025 performance

How the Advent of Code 2025 solutions perform on the present engine, and what
limits them. The figures are the 0.16 baseline of 18 November 2026; the
[report](../../docs/superpowers/reports/2026-11-18-aoc25-rebaseline.md) has the
method, the deviations and the raw data, and `stats/` the JSON of the median
sequential runs.

Every part finishes, the slowest in 5.6 s in sequence and 3.4 s in parallel.

## The 0.16 baseline

Each time is of the whole `eu` process: the median of seven runs, with the
range, from a clean release build that embeds the prelude. The machine was a
Linux container with 4 cores and some other load. All figures are from one
session (**measured-single**).

- **Before** is the solution as it stood before the 0.16 revisions, in sequence
  on the same machine and binary. Four of them had never finished within 600 s
  and were not run again.
- **Sequential** forces `par-*` to run in sequence, with
  `EU_PP_THRESHOLD=999999999`.
- **Parallel** is the default. A dash means that the solution has no `par-*`.
  Day 4 part 2 and day 11 part 1 never reach theirs, so their two times differ
  only by chance.
- Ticks, allocations and collections are of the median sequential run, and do
  not vary between runs.

| Part | Before | Sequential | Parallel | Speed-up | Ticks | Allocations | Collections |
|------|--------|------------|----------|----------|-------|-------------|-------------|
| day01-p1 | 0.165s | 0.173s (0.168–0.239) | — | — | 1,418,095 | 256,738 | 1 |
| day01-p2 | 0.194s | 0.185s (0.180–0.227) | — | — | 1,700,993 | 326,189 | 2 |
| day02-p1 | 0.076s | 0.076s (0.075–0.094) | — | — | 153,405 | 33,279 | 0 |
| day02-p2 | 0.098s | 0.093s (0.091–0.100) | — | — | 669,588 | 127,902 | 0 |
| day03-p1 | 0.271s | 0.247s (0.240–0.254) | — | — | 6,481,666 | 1,061,679 | 6 |
| day03-p2 | 0.423s | 0.252s (0.246–0.278) | — | — | 6,649,189 | 1,093,601 | 7 |
| day04-p1 | 1.150s | 1.094s (1.084–1.193) | 0.444s (0.395–0.504) | 2.47× | 19,427,518 | 3,463,993 | 7 |
| day04-p2 | >600s | 2.667s (2.462–2.954) | 2.720s (2.490–2.874) | 0.98× | 36,563,010 | 6,999,682 | 6 |
| day05-p1 | 0.505s | 0.110s (0.107–0.152) | — | — | 724,968 | 114,861 | 0 |
| day05-p2 | 0.127s | 0.098s (0.093–0.100) | — | — | 428,389 | 70,992 | 0 |
| day06-p1 | 0.140s | 0.138s (0.136–0.178) | — | — | 1,402,830 | 223,694 | 1 |
| day06-p2 | 0.705s | 0.258s (0.248–0.294) | — | — | 5,100,655 | 766,071 | 5 |
| day07-p1 | 0.671s | 0.188s (0.180–0.231) | — | — | 3,124,021 | 441,750 | 3 |
| day07-p2 | 0.717s | 0.188s (0.181–0.197) | — | — | 3,060,126 | 432,824 | 3 |
| day08-p1 | 5.068s | 3.144s (2.905–3.269) | 1.695s (1.640–1.733) | 1.86× | 56,789,283 | 10,005,933 | 3 |
| day08-p2 | >600s | 4.577s (4.391–4.755) | 2.202s (2.122–2.243) | 2.08× | 86,264,511 | 14,538,105 | 24 |
| day09-p1 | 1.973s | 1.037s (0.981–1.073) | 0.743s (0.686–0.772) | 1.39× | 34,994,019 | 5,173,548 | 32 |
| day09-p2 | >600s | 4.627s (4.562–4.746) | 3.439s (3.229–3.580) | 1.35× | 107,719,965 | 15,421,464 | 82 |
| day10-p1 | 6.787s | 1.250s (1.237–1.339) | 0.606s (0.589–0.667) | 2.06× | 25,968,458 | 5,582,301 | 24 |
| day10-p2 | >600s | 5.638s (5.288–5.884) | 2.876s (2.753–2.974) | 1.96× | 133,543,871 | 25,571,739 | 63 |
| day11-p1 | 0.256s | 0.082s (0.080–0.108) | 0.082s (0.080–0.110) | — | 202,506 | 31,219 | 0 |
| day11-p2 | 10.419s | 0.160s (0.157–0.179) | 0.125s (0.123–0.153) | — | 1,978,696 | 301,851 | 2 |
| day12-p1 | 0.185s | 0.156s (0.153–0.164) | — | — | 1,710,323 | 304,003 | 1 |

Times under 200 ms are mostly startup, which is about 60 ms here, so no ratio
is given for them.

To measure again, run `scripts/aoc25-bench.py`; the report gives the command.

## What limits each kind of solution

- **Startup** (days 1 to 3, 5 to 7, 11 and 12). These finish in a quarter of a
  second or less, much of it spent before the solution runs.
- **Pairs of points** (days 8 and 9). The work grows with the square of the
  number of points. The solutions bound the pairs they generate, and compress
  coordinates.
- **Search** (day 10). Each machine is a search of its own, so they share out
  well between processes.
- **Grids** (day 4). Part 1 sums a convolution of each row. Part 2 follows a
  worklist of cells that change, so the grid is not scanned again.

The revisions made far more difference than the engine did: four parts went
from more than 600 s to between 2.7 s and 5.6 s. What they changed (worklists,
bounded pairs, dicts, sets and `foldl-strict`) is described in each `dayNN.eu`
and in the guide's [Advent of Code](../../docs/guide/advent-of-code.md) page.

## Parallel evaluation

The parts that use `par-*`, and what each worker does:

| Part | Work shared out |
|------|-----------------|
| day04-p1 | `par-sum` over the rows of the grid |
| day08-p1, day08-p2 | `par-concat` over the pairs that start at each point |
| day09-p1, day09-p2 | `par-max` over the largest area from each point |
| day10-p1, day10-p2 | `par-sum` over the machines |
| day11-p2 | `par-map` over four counts of paths |

- **It pays when the elements are independent and each takes real work.** Four
  heavy elements are enough: earlier, slower solutions to day 11 part 2 gained
  3.8 times from four.
- **Sending large results back is affordable.** Day 8 returns about 150,000
  numbers.
- **It does nothing for a fold that carries state** (day 6 part 2, day 7), nor
  for a single pass over a graph (day 11 part 1).
- **It does not pay for small programs.** Under about 0.35 s in sequence, there
  is too little work to share.
