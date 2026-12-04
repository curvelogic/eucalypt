# eu-j9mbo: lists built by `append` retained their consumed prefix

Status: fixed. Figures are labelled per `CLAUDE.md`'s measurement protocol.

## Symptom

A list built through `append` (so `concat`, `mapcat`, `cross`,
`combinations`), and also a plain `map`, kept everything already walked
reachable: peak heap grew with the list, `Blocks Recycled` stayed 0, and GC
mark time dominated (AoC 2026 day 3 part 2: 97 s of mark in a 119 s run).

## Diagnosis (measured-single, release build, throwaway heap-path tracer)

Not `foldr`-specific: a hand-written
`app(l1, l2): if(l1 nil?, l2, cons(l1 head, app(l1 tail, l2)))` leaked the
same way, and so did `map`. The tracer (a breadth-first walk from the
machine's roots at a chosen tick, printing the path to the deepest frame)
found three pins, all in how an application's arguments are built
(`make_arg_array` / `make_arg_array_pd`, `src/eval/bytecode/machine.rs`).
An argument that is not passed by value is an `OP_ATOM` alias closure over
the caller's *whole* frame, so the callee keeps every slot of that frame
alive for as long as it holds the argument.

1. **Unevaluated thunk arguments.** `append(xs, ys)` passes both lists as
   aliases over the caller frame `[xs-thunk, ys-thunk]`. `append` threads
   `l2` unforced through every step (it must stay lazy), and the caller's
   `xs` slot has meanwhile been updated to the head of `l1`, so all of `l1`
   stays reachable. `combinations` and `map` pin the same way.
2. **Global and constant arguments.** `foldr(append, [], ls)` passes `[]`
   (an intrinsic constant) as an alias over `concat`'s frame, which holds
   `ls`; the alias never reads the frame.
3. **Metadata-wrapped prelude functions.** Only lambdas and `OP_ATOM` nodes
   counted as *settled* (passed straight through, eu-wpswc). `append` is a
   prelude binding with documentation metadata, a `Meta` node, so it was
   re-aliased over each `foldr` frame it was passed through.

## Fix

1. An unevaluated update thunk in a slot is moved into a one-slot frame
   under a new `Atom(L0)` template, `arg_cell_template`; the cell is written
   back into the caller's slot and passed. Both sides name the same slot, so
   the thunk is still evaluated at most once (the dict value cell does the
   same, eu-oaz72.21). A distinct template lets the dict store walkers
   (`memo_cell`, `share_trimmed_thunk`) follow an argument cell as the alias
   it replaces, while a dict cell stays terminal; reusing `cell_template`
   regressed `250_dict`'s `assoc-chain-lazy` past its 64 MiB limit. Blob
   wire format v12.
2. `Global`/`Value` argument atoms close over the root env.
3. *Settled* is any non-updatable closure except a black hole: a slot only
   changes when the update thunk in it is entered (black hole, then
   `Update`) or boxed by (1), so every other closure in a slot is final.

No prelude change in this PR. Both dispatch paths. One side effect: a
`Global`/`Value` argument atom now closes over the root env, so the
profiler (`profile_location`) charges the single tick spent entering it to
the last valid annotation rather than to the caller's frame annotation.
Profiler attribution only; evaluation and error traces are unchanged. Ticks fall slightly (fewer alias
hops).

## Gate

`tests/harness/341_append_retention.eu` and
`test_341_append_does_not_retain_list`: for `append`, `map`, `concat`,
`mapcat`, `cross` and `combinations`, the peak heap of a list four times as
long must stay within 256 blocks of the short one (and under 2,048).
Fault-injected one mechanism at a time (release, source prelude, peak blocks
small/large):

| injection | append | map | concat | mapcat | cross | combinations |
|---|---|---|---|---|---|---|
| none (fix) | 1026/1026 | 1026/1026 | 1028/1028 | 1028/1028 | 1048/1102 | 1057/1186 |
| no boxing (1) | 1409/5125 FAIL | 2126/9995 FAIL | pass | pass | pass | 6193/24994 FAIL |
| globals over caller (2) | pass | pass | 1808/6513 FAIL | 1807/6513 FAIL | 1384/4722 FAIL | pass |
| old settled predicate (3) | pass | pass | 1817/6589 FAIL | 1818/6588 FAIL | 1384/4722 FAIL | pass |
| whole fix reverted | 1409/5125 FAIL | | 1929/7546 FAIL | 1929/7545 FAIL | 1300/4374 FAIL | 6193/24995 FAIL |

## Measurements

Measured-single. Release builds from a clean target directory, each with a
freshly compiled prelude blob: base `38c990e` (master), fix `3ab0fd8`. One
machine, five interleaved base/fix pairs per case (order alternating), wall
median and range. Each list is walked by a hand-written counter
`cnt2(acc, l): (l nil?) then(acc, cnt2(acc + 1, l tail))`.

| case (elements) | peak blocks | GC mark (median) | wall median (range) | ticks |
|---|---|---|---|---|
| `range(0,1000) tails mapcat(take(500))` (375,250) | 16,259 → 1,142 | 0.88 → 0.06 s | 3.35 (3.34–3.62) → 1.72 (1.66–1.85) s | 43.5M → 42.0M |
| `range(0,1000) map(inner) concat` (500,000) | 39,044 → 1,056 | 2.51 → 0.03 s | 6.61 (6.44–7.11) → 2.59 (2.56–2.69) s | 69.7M → 67.2M |
| `range(0,1000) combinations(2)` (499,500) | 107,945 → 1,289 | 11.74 → 0.54 s | 26.06 (25.37–26.85) → 8.38 (7.67–9.21) s | 191.8M → 183.8M |
| `cross(pair, xs, xs) filter(…)` (251,695 of 504,100) | 40,942 → 30,459 | 2.23 → 1.60 s | 6.51 (6.32–6.60) → 5.77 (5.69–6.00) s | 79.6M → 79.6M |

The `cross … filter` row is only partly fixed: `filter` itself pins its
input (its fold step reads `p?`, so it is built in `filter`'s frame, which
holds `l`). That needs a `lib/prelude.eu` change (build the fold in a helper
whose frame holds only `p?`), which is on branch `eu-j9mbo/filter-retention`
for a separate PR. With both changes, `range(0,1000) combinations(2)
filter(…) count` (the AoC 2026 day 3 shape) falls from 128,084 to 3,544 peak
blocks and its GC mark from 16.6 s to 2.6 s (measured-single, source
prelude); the engine change alone leaves it at 147,755.

Canonical benches 015–022 (same binaries, deterministic ticks and peak
blocks, single wall): ticks fall in every file (e.g. 016 5.63M → 5.25M,
022 49.2M → 47.2M); peak blocks are equal or lower (016 2,428 → 1,161,
017 2,018 → 1,110); wall times are single runs and within noise.

eu-oaz72.175: not changed by this work. On master in blob mode,
`range(0, 400000) count` is already constant (1,032 blocks); lazy
`foldl(+, 0)` stays at about 25,300 blocks with or without this change (the
lazy-accumulator retention split out of .175).

## `filter` (second PR)

`filter(p?, l): foldr({x: • xs: • }.(if(x p?, cons(x, xs), xs)), [], l)`
built its step lambda in `filter`'s frame, because the lambda reads `p?`;
that frame also holds `l`, so every cell of the filtered list kept its
input's head reachable. `filter` now delegates to
`__filter-by(p?): foldr(step, [])`, whose frame holds only the predicate.
`remove` (defined through `filter`) is fixed with it. Depends on the engine
change above: before it, the list argument itself pinned the caller's frame.

Scope: the fix removes retention through `filter`'s frame. A long unbroken
run of rejected elements still needs stack (one update frame per rejected
element, since the fold step returns the next fold thunk) and some heap in
proportion to the run: `range(0,n) filter(_ < 0) count` goes from 1,116 to
1,803 peak blocks and 25,013 to 100,013 max stack between n = 25k and 100k.
That is `foldr`'s, predates this change, and is tracked as eu-aocuu. A
predicate that keeps one element in a hundred is constant (1,032 blocks,
max stack 114, at both sizes; 2,097 → 8,525 blocks without the fix), and is
gated as `filter-sparse`.

Gate: `filter`, `filter-sparse` and `comb-filter` shapes added to
`tests/harness/341_append_retention.eu`. Fault injection (old `filter`
restored, blob recompiled): `filter` peaked at 1,880 blocks small / 8,824
large, FAIL; with the fix restored, PASS. Without the fix `comb-filter`
peaks at 4,843 / 19,058 blocks; with it 1,080 / 1,127.

Measured-single. Release builds from a clean target directory, each with a
freshly compiled prelude blob: base `9c4311d` (engine change only), fix
`906c8b1`. One machine, five interleaved base/fix pairs per case (order
alternating), wall median and range. Results identical in every run; the
fix adds 11 ticks per run (the extra call to `__filter-by`).

| case | peak blocks | GC mark (median) | wall median (range) |
|---|---|---|---|
| `range(0,1000) combinations(2) filter(lt?) count` (499,500) | 95,443 → 1,206 | 11.19 → 0.45 s | 26.69 (26.02–27.10) → 9.13 (8.79–9.23) s |
| `range(0,1000000) filter(even?) count` (500,000) | 78,705 → 1,032 | 7.86 → 0.03 s | 16.33 (16.18–17.72) → 5.55 (5.30–5.71) s |
| `cross(pair, xs, xs) filter(lt?)`, `xs: range(0,710)`, hand counter (251,695) | 30,467 → 1,148 | 1.21 → 0.06 s | 4.55 (4.25–4.62) → 2.26 (2.12–2.48) s |

Re-measured after merging the final #1349 head (which brings in the direct
`count` loop, eu-2oo6x): base `084cc42`, fix `ec19b3f`, clean release builds,
three interleaved pairs, same method.

| case | peak blocks | GC mark (median) | wall median (range) |
|---|---|---|---|
| `range(0,1000) combinations(2) filter(lt?) count` | 85,171 → 1,207 | 9.08 → 0.41 s | 26.37 (26.35–26.39) → 9.58 (9.56–10.08) s |
| `range(0,1000000) filter(even?) count` | 70,095 → 1,032 | 6.76 → 0.03 s | 16.60 (16.09–16.70) → 6.21 (6.14–6.33) s |
