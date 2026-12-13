# set.pop-min against set.to-list head as a worklist step (eu-s5vm2)

**Date:** 2026-12-09. **Label:** measured-single (one session, one machine).

## Set-up

- One release binary built from branch `eu-s5vm2/set-element-access`,
  source prelude, for both programs. Cloud container, 4 vCPUs, load
  average about 1.7 during the run.
- Two programs, identical except for how the next element leaves the
  frontier: a breadth-first walk of a 90×90 grid from `[0, 0]` (8,100
  states, comparable to the ~8.4k-state search in the bead), with the
  frontier and the seen set both held as sets of `[x, y]` points.
  - `pop.eu`: `pick(pending): pending set.pop-min`
  - `tolist.eu`: `pick(pending): { h: pending set.to-list head }.[h, pending set.remove(h)]`
- One warm-up run each, then nine interleaved pairs; wall time per run;
  ticks from `-S`.

```eu
` "BFS over the n×n grid from [0, 0], keeping the frontier as a set and taking its least element each step (eu-s5vm2 worklist idiom)."
n: 90
in-grid?([x, y]): x >= 0 ∧ y >= 0 ∧ x < n ∧ y < n
nbrs([x, y]): [[x + 1, y], [x, y + 1], [x - 1, y], [x, y - 1]] filter(in-grid?)
pick(pending): pending set.pop-min
step(st): {
  pair: pick(st.pending)
  p: pair first
  new: nbrs(p) remove(_ ∈ st.seen)
  pending: new foldl(set.add flip, pair second)
  seen: new foldl(set.add flip, st.seen)
  visited: st.visited + 1
}
go(st): (st.pending set.empty?) then(st.visited, go(step(st)))
result: go({ pending: [[0, 0]] set.of  seen: [[0, 0]] set.of  visited: 0 })
```

## Results

| Program | Ticks | Wall median | Wall range (9 runs) |
|---|---|---|---|
| `set.pop-min` | 11,304,052 | 1.021 s | 1.014–1.085 s |
| `set.to-list head` + `set.remove` | 11,895,352 | 1.581 s | 1.546–1.647 s |

`set.pop-min` takes 0.56 s (35%) off the whole walk, and 590k ticks
(5%): the ticks fall a little because one intrinsic call replaces
`to-list`, `head` and `remove`; most of the saving is native time,
since `set.to-list` walks and boxes the whole frontier on each of the
8,100 steps while `set.pop-min` walks one path of the tree. Both programs
return 8,100.

The rest of the run (neighbour generation, membership tests and the
`seen` set) is common to both, so the ratio understates the difference
in the step itself. A larger frontier widens the gap: `to-list` is O(n)
per step and `pop-min` O(log n).
