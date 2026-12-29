# Rooted heap access in built-ins: what the prototype showed (eu-xind0.15)

**Date:** 2026-12-29 · **Confidence:** times measured-single (one machine, one
session, shared host); collection and allocation counts exact for the build.
Evidence for `docs/superpowers/specs/2026-12-29-gc-rooting-design.md`.

## Question

Can the compiler enforce rooting in built-ins, what does it cost, and does a
collection at every allocation find a rooting mistake?

## Method

- **Prototype:** `2026-12-29-gc-rooting-prototype.patch`, beside this file. It
  applies to `f66dd28`. It is throwaway code, not a start on the real work. It
  converts `MERGE`, `MERGE_FAST`, `DICT.ASSOC` and `SET.UNION`.
- **Build:** `git apply` the patch, then `cargo build --release --bin eu`, with
  rustc 1.100.1 and the source prelude (no blob). One binary for every
  configuration, chosen by `EU_PROTO`:
  - `raw`: today's bodies;
  - `handles`: rooted bodies, with `EU_PROTO_LEAF=N` letting a union of trees
    holding N entries or fewer in all run without collecting;
  - `scope`: `DICT.ASSOC` as one collection check, then today's insert.
- **Machine:** four virtual cores, Intel Xeon at 2.10 GHz, Linux, load below 1
  at the start. Nothing else was running, but the host is shared and the
  spread shows it.
- **Time:** the *Mutator* line of `eu -S FILE -t main`, which leaves out
  collections. Configurations are interleaved within each round.

Programs, each with `` ` { target: :main } `` before `main`:

```text
# assoc.eu
step(d, i): d dict.assoc((i * 7919) % 100003, i)
main: range(0, 100000) foldl(step, dict.empty) dict.size

# union.eu
evens: range(0, 60000) map(* 2) set.of
threes: range(0, 60000) map(* 3) set.of
go(n): if(n = 0, 0, (threes set.union(evens) set.size) + go(n - 1))
main: go(20)

# merge.eu
pa(i): [sym("k{i}"), i]
base: block(range(0, 3000) map(pa))
go(n, b): if(n = 0, b, go(n - 1, (b merge({k1: 1}))))
main: go(400, base) values sum

# big.eu
a: range(0, 400000) map(* 2) set.of
b: range(0, 400000) map(* 3) set.of
main: (a set.size) + (b set.size) + (a set.union(b) set.size)
```

## Time

Seconds. Every configuration gave the same result for its program.

| Program | Configuration | Median | Runs |
|---|---|---|---|
| assoc | `raw` | 1.633 | 1.729 1.633 1.520 1.994 1.582 |
| assoc | `handles` | 1.698 | 1.797 1.646 1.698 1.684 1.755 |
| assoc | `scope` | 1.577 | 1.612 1.538 1.612 1.568 1.577 |
| union | `raw` | 1.073 | 1.090 1.073 1.068 1.074 1.073 |
| union | `handles`, leaf 0 | 1.335 | 1.354 1.335 1.335 1.335 1.324 |
| union | `handles`, leaf 64 | 1.150 | 1.163 1.107 1.284 1.150 1.121 |
| union | `handles`, leaf 256 | 1.133 | 1.111 1.102 1.133 1.634 1.276 |
| union | `handles`, leaf 1024 | 1.090 | 1.090 1.147 1.083 1.097 1.080 |
| merge | `raw` | 2.552 | 2.533 2.552 3.135 2.546 2.797 |
| merge | `handles` | 2.584 | 2.763 2.430 2.403 2.584 3.195 |

The leaf-256 runs were noisy, so that pair was run again, twelve rounds with
the order swapped in alternate rounds:

| Configuration | Median | Runs |
|---|---|---|
| `raw` | 1.106 | 1.076 1.067 1.193 1.511 1.071 1.057 1.189 1.176 1.110 1.541 1.103 1.092 |
| leaf 256 | 1.117 | 1.114 1.095 1.280 1.066 1.119 1.085 1.097 1.126 1.372 1.293 1.106 1.254 |

The assoc runs were too few and too noisy to tell the configurations apart, so
they were run again: 24 rounds, with the order rotated.

| Configuration | Median | Quartiles | Runs |
|---|---|---|---|
| `raw` | 1.571 | 1.552–1.613 | 1.642 1.567 1.572 1.609 2.161 1.647 1.601 1.528 1.536 1.568 1.529 1.521 1.559 1.674 1.531 1.614 2.259 1.576 1.550 1.559 1.589 1.570 1.567 1.597 |
| `handles` | 1.702 | 1.631–1.948 | 2.332 2.479 2.465 1.930 1.662 1.883 1.926 1.694 1.689 1.962 1.617 1.624 1.629 1.628 1.711 1.638 1.646 1.681 1.627 1.954 1.612 1.814 2.430 1.711 |
| `scope` | 1.569 | 1.543–1.727 | 1.570 2.094 1.548 1.751 1.529 1.582 2.310 1.648 1.536 2.244 1.549 1.559 1.534 1.524 1.799 1.654 1.543 1.869 1.569 1.546 1.538 1.569 1.626 1.548 |

What this supports:

- A union that roots every node is about 24% slower. The ranges do not overlap.
- With the opt-out at 256 entries, union differs from today by about 1%, less
  than the spread.
- `dict.assoc` with rooting at every node is about 8% slower: the medians
  differ by 8%, and the fastest runs by 6%. With one check for each insert
  there is no measurable cost.
- `merge` shows no measurable difference.

It does not show the cost of converting a whole module, or of any other
built-in.

## Allocation in one call

`EU_PROTO=raw EU_PROTO_CENSUS=1 eu big.eu -t main` prints the lines each call
took. The union took 788,480 lines of 128 bytes, 96 MiB. Building each
400,000-element set took about 300,000 lines, 37 MiB, and by that measure the
union's 666,667 elements need about 61 MiB. That second figure is a
calculation, not a measurement.

The same census over the harness (`cargo test --test harness_test`) gave
28 MiB for the largest call (`LETTERS`), then `PARSE_STRING` 10 MiB, `SET.OF`
9 MiB and `DICT.MERGE_WITH` 5.6 MiB. It also counted about 21,900 `DICT.ASSOC`
calls that took at least one fresh block, a lower bound on the calls made. The output
of that run is not kept.

## A collection at every allocation

`EU_PROTO=handles EU_PROTO_STRESS=1 EU_GC_STRESS=1 EU_GC_POISON=1
EU_GC_VERIFY=2`, with the programs above made smaller:

| Program | Collections | Time | Result |
|---|---|---|---|
| assoc, 40 inserts, keys modulo 307 | 272 | 0.5 s | right |
| union, 60-element sets, once | 152 | 0.4 s | right |
| union, 400-element sets, twice | 2,042 | 80 s | right |
| merge, 40 keys, 5 times | 205 | 1.9 s | right |
| union, 3,000-element sets, ten times | | stopped at 115 s | |
| merge, 500 keys, 60 times | | stopped at 115 s | |

Three of the four ran beside others, so the times are only a guide.

**Fault injection.** `EU_PROTO_FAULT=1` makes the union keep one raw pointer
over an allocation. The 400-element program then gives the right answer
(1332) and exits 0 in an ordinary run. Under the settings above it crashes
with SIGSEGV.

## Tests

The harness files that use dicts, sets and merges (074, 085, 127, 135, 221,
241, 343 and 250) pass in `handles` mode with a leaf of 256. The full test
suite was not run on the prototype in that mode. The prototype roots only
values, so a dict with list keys is not covered.
