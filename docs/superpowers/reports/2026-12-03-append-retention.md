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

No prelude change. Both dispatch paths. Ticks fall slightly (fewer alias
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

FIGURES_PLACEHOLDER
