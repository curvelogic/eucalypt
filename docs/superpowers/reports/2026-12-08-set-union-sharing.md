# `set.union` of a small set into a large one (eu-kco8y)

Date: 2026-12-08. Confidence: **measured-single** (one cloud container,
4 cores, release build; not re-run from a clean build by a second party).

## Finding

`Dict::union_with(a, b)` recursed over `b` and split `a` at each of `b`'s
keys. For `big set.union(small set.of)` (`a` big, `b` small) every call
rebuilt the paths through the big tree to every element of the small set,
even when all of them were already members, so the result was always a
freshly built big tree. `set.add` of a member allocates nothing (it looks
the element up first). `split` also rebuilt a tree's spine when the key lay
beyond either end of it, so the small set was rebuilt at each step.

Phase 1 hypotheses: split/link allocation — confirmed, as above; retention
of split intermediates — refuted (the result references only `a`'s
sub-trees and new nodes); `set.of` cost — refuted (a sort and a 9-node
bottom-up build; callgrind put `SET.OF` plus `SET.UNION` at 146M Ir against
89M Ir for the `SET.ADD` calls on the 40×40 BFS, small beside the GC cost).

## Change

- `union_with` recurses over `a` and splits `b` at `a`'s keys (as
  Haskell's `Data.Set`/`Data.Map` do). A sub-tree of `a` whose share of `b`
  is empty, or whose rebuilt children are its own and whose value is kept,
  is returned as it is. `combine` returns `Option<BcValue>`; `None` keeps
  `a`'s value and node (`SET.UNION`), `Some` replaces it (`DICT.MERGE_WITH`).
  Same O(m log(n/m + 1)) bound; recursion depth bounded by `a`'s height.
- `split` returns the tree itself, allocating nothing, when the key lies
  beyond either end of it.

## Measurements

Interleaved rounds (N = 7, every configuration once per round in rotating
order), master `d2a07e9` against this branch, one binary each, same
prelude. Wall: median [min–max]. Ticks, collections and peak blocks are
deterministic.

| workload | build | wall | mark | ticks | GCs | peak blocks |
|---|---|---|---|---|---|---|
| BFS, union | master | 1.10 s [1.02–1.14] | 0.160 s [0.124–0.181] | 15,273,973 | 24 | 1,601 |
| BFS, union | fixed | 0.87 s [0.86–1.03] | 0.091 s [0.083–0.099] | 15,273,973 | 20 | 1,341 |
| BFS, set.add fold | fixed | 0.99 s [0.94–1.18] | 0.110 s [0.099–0.183] | 17,567,717 | 22 | 1,338 |
| members, union | master | 2.59 s [2.35–3.47] | 0.341 s [0.286–0.514] | 36,440,177 | 59 | 3,425 |
| members, union | fixed | 1.67 s [1.60–2.13] | 0.099 s [0.091–0.143] | 36,440,177 | 48 | 3,425 |
| members, set.add fold | fixed | 2.00 s [1.66–2.53] | 0.132 s [0.089–0.193] | 41,860,177 | 53 | 3,436 |
| mixed, union | master | 2.67 s [2.42–2.81] | 0.455 s [0.357–0.496] | 33,600,177 | 57 | 3,426 |
| mixed, union | fixed | 1.85 s [1.57–2.14] | 0.122 s [0.102–0.156] | 33,600,177 | 46 | 3,556 |
| mixed, set.add fold | fixed | 1.89 s [1.74–2.16] | 0.130 s [0.107–0.146] | 39,020,177 | 50 | 3,570 |

The set.add folds are unchanged by the fix (master medians within the
spread of the fixed build's). With the fix, `big set.union(small set.of)`
costs no more wall or mark time than the equivalent `foldl` of `set.add`
on all three workloads.

Workloads:

- **BFS**: a 92×92 torus (8,464 `[x, y]` states, 9 successors each, about
  89% already seen); each level folds the frontier with either
  `seen set.union(succ(p) set.of)` or `succ(p) foldl(set.add flip, seen)`.
- **members / mixed**: 20,000 rounds into a 20,000-element set of
  integers, of nine elements all drawn from the set (members), or eight
  from it and one new (mixed). The harness targets in
  `tests/harness/074_sets.eu` are the same shape at 4,000 and 8,000.

## Gate

`test_harness_074_union_shares_large_set` runs the four `074_sets.eu`
targets under `--heap-limit-mib 8` and requires each union loop to collect
no more often than its `set.add` loop. Master: 129 (members) and 131
(mixed) against 107; fixed: 100 and 100. Unit tests
`union_with_shares_unchanged_parts` and
`split_beyond_either_end_returns_the_tree` pin the sharing directly.

BFS program used above (`-t union` / `-t add`):

```
w: 92

wrap(v): (v + w) % w
mv(p, d): [wrap((p first) + (d first)), wrap((p second) + (d second))]
dirs: [[-1, -1], [-1, 0], [-1, 1], [0, -1], [0, 0], [0, 1], [1, -1], [1, 0], [1, 1]]
succ(p): dirs map(mv(p))

step-union(s, p): s set.union(succ(p) set.of)
step-add(s, p): succ(p) foldl(set.add flip, s)

level(step, st): {
  seen: st.frontier foldl-strict(step, st.seen)
  frontier: seen set.diff(st.seen) set.to-list
}

search(step): {
  go(st): st.frontier nil? then(st.seen, go(level(step, st)))
  start: [[0, 0]]
}.(go({ seen: start set.of, frontier: start }))

` :target
union: search(step-union) set.size

` :target
add: search(step-add) set.size
```
