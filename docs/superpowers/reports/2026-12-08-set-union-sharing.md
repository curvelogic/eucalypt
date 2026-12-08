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

- `union_with` recurses over the larger operand and splits the smaller
  at its keys (as Haskell's `Data.Set`/`Data.Map` do). A sub-tree of the
  larger whose share of the smaller is empty, or whose rebuilt children are
  its own and whose entry is kept, is returned as it is. `combine` returns
  `Option<BcValue>`: `None` says the two values are interchangeable
  (`SET.UNION`'s units), `Some` gives the combined value
  (`DICT.MERGE_WITH`). On a collision the left operand's key is kept, as
  before: when the recursion follows the right operand, its node is reused
  only where the two keys are stored alike (`1` and `1.0` are equal keys
  stored differently), and otherwise a node with the left key is built.
  So the sharing holds in either argument order: `big set.union(small)`,
  `big ∪ small` and `set.union(big, small)`. Same O(m log(n/m + 1))
  bound; recursion depth bounded by the larger operand's height.
- `split` returns the tree itself, allocating nothing, when the key lies
  beyond either end of it.
- `dict.merge-with` gains the same sharing for the parts of the larger dict
  that the smaller does not touch; each shared key still gets a new node
  for its combined value.

## Measurements

Interleaved rounds (N = 7, every configuration once per round in rotating
order), master `d2a07e9` against this branch, one binary each, same
prelude. Wall and mark: median [min–max]. Ticks, collections and peak
blocks are deterministic. `pipe` is `big set.union(small)`, `∪` is
`big ∪ small` (the same as `set.union(big, small)`).

| workload | build | wall | mark | ticks | GCs | peak blocks |
|---|---|---|---|---|---|---|
| BFS, pipe | master | 1.06 s [1.03–1.17] | 0.151 s [0.130–0.181] | 15,273,973 | 24 | 1,601 |
| BFS, pipe | fixed | 0.96 s [0.88–1.11] | 0.096 s [0.088–0.140] | 15,273,973 | 20 | 1,340 |
| BFS, set.add fold | fixed | 0.98 s [0.91–1.07] | 0.094 s [0.087–0.129] | 17,567,717 | 22 | 1,338 |
| members, pipe | master | 2.47 s [2.38–2.86] | 0.281 s [0.269–0.365] | 36,440,177 | 59 | 3,425 |
| members, pipe | fixed | 1.72 s [1.60–1.76] | 0.094 s [0.080–0.101] | 36,440,177 | 48 | 3,425 |
| members, ∪ | master | 2.39 s [2.30–2.76] | 0.310 s [0.275–0.393] | 36,360,177 | 59 | 4,332 |
| members, ∪ | fixed | 1.73 s [1.57–1.85] | 0.099 s [0.087–0.108] | 36,360,177 | 48 | 3,436 |
| members, set.add fold | fixed | 1.85 s [1.81–2.01] | 0.111 s [0.097–0.131] | 41,860,177 | 53 | 3,436 |
| mixed, pipe | master | 2.57 s [2.41–3.62] | 0.391 s [0.330–0.638] | 33,600,177 | 57 | 3,426 |
| mixed, pipe | fixed | 1.68 s [1.60–2.18] | 0.111 s [0.104–0.133] | 33,600,177 | 46 | 3,556 |
| mixed, ∪ | master | 2.43 s [2.29–2.70] | 0.360 s [0.315–0.462] | 33,520,177 | 58 | 3,437 |
| mixed, ∪ | fixed | 1.76 s [1.56–1.81] | 0.110 s [0.107–0.111] | 33,520,177 | 45 | 3,564 |
| mixed, set.add fold | fixed | 1.69 s [1.62–2.10] | 0.109 s [0.103–0.166] | 39,020,177 | 50 | 3,570 |

The set.add folds are unchanged by the fix (master's medians, 0.98 s,
1.70 s and 1.69 s, are within the fixed build's spreads). With the fix,
every union form costs no more than the equivalent `foldl` of `set.add`:
lower or equal medians on BFS and members, and on mixed medians within
each other's spread (wall 1.68 s and 1.76 s against 1.69 s, mark 0.110 s
and 0.111 s against 0.109 s), with fewer collections in every case.

Workloads:

- **BFS**: a 92×92 torus (8,464 `[x, y]` states, 9 successors each, about
  89% already seen); each level folds the frontier with either
  `seen set.union(succ(p) set.of)` or `succ(p) foldl(set.add flip, seen)`.
- **members / mixed**: 20,000 rounds into a 20,000-element set of
  integers, of nine elements all drawn from the set (members), or eight
  from it and one new (mixed). The harness targets in
  `tests/harness/074_sets.eu` are the same shape at 4,000 and 8,000.

## Gate

`test_harness_074_union_shares_large_set` runs the eight `074_sets.eu`
targets under `--heap-limit-mib 8` and requires each union loop (pipe, `∪`
and direct call, for members and mixed) to collect no more often than its
`set.add` loop. Master: 124 to 131 against 106 and 107; fixed: 97 to 100. Unit tests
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
