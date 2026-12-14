# linalg.rref performance against the user-land reference (eu-zgpj0)

Date: 2026-12-09. Confidence: **measured-single** (one machine, one session;
not independently re-verified from a clean build).

## Question

Bead eu-zgpj0 asks that the prelude `linalg.rref` reduce a system like the
bead's 834 x 943 puzzle system at least as fast as the user-land Gauss
function quoted in the bead (about 18 s on the owner's machine). Puzzle
inputs are never committed, so both versions were run on generated systems
of the same size and redundancy.

## Systems

Two 834 x 943 systems, each 790 independent rows plus 44 rows that are sums
of two or three of them (rank 790, checked with numpy), shuffled:

- **sparse**: 0/1 rows with six ones each — closest to a puzzle system;
- **dense**: about 30% non-zero entries drawn from -3..3.

Generators (seed 20261209), run as `python3 gen.py system.json` and
`python3 gen-sparse.py sparse.json 834 943 790`:

```python
import json, random, sys
# Generated stand-in for the bead's 834 x 943 system: 790 independent sparse
# small-integer rows plus 44 rows that are sums of two or three others.
rows, cols, indep = 834, 943, 790
rng = random.Random(20261209)
def rand_row():
    return [rng.choice([-3, -2, -1, 1, 2, 3]) if rng.random() < 0.3 else 0 for _ in range(cols)]
m = [rand_row() for _ in range(indep)]
for _ in range(rows - indep):
    picks = rng.sample(range(indep), rng.choice([2, 3]))
    m.append([sum(m[p][j] for p in picks) for j in range(cols)])
rng.shuffle(m)
json.dump({"m": m}, open(sys.argv[1], "w"))
```

```python
import json, random, sys
# Sparse 0/1 stand-in: 790 independent rows with about six ones each, plus
# 44 rows that are sums of two or three others (redundant equations).
rows, cols, indep = int(sys.argv[2]), int(sys.argv[3]), int(sys.argv[4])
rng = random.Random(20261209)
def rand_row():
    r = [0] * cols
    for j in rng.sample(range(cols), 6): r[j] = 1
    return r
m = [rand_row() for _ in range(indep)]
for _ in range(rows - indep):
    picks = rng.sample(range(indep), rng.choice([2, 3]))
    m.append([sum(m[p][j] for p in picks) for j in range(cols)])
rng.shuffle(m)
json.dump({"m": m}, open(sys.argv[1], "w"))
```

## Programs

All three load the matrix the same way (`arr.of` of a JSON import), so a
load-only program measures that shared cost.

`base` (load only):

```eu,notest
{ import: "sys=sparse.json" }
m: arr.of(sys.m)
out: { a: m arr.abs arr.sum(1) arr.sum(0) }
```

`lin` (this PR):

```eu,notest
{ import: "sys=sparse.json" }
m: arr.of(sys.m)
r: linalg.rref-tol(0.000000001, m)
out: { shape: r.rref arr.shape  rank: r.rank  total: r.rref arr.abs arr.sum(1) arr.sum(0) }
```

`ref` (the bead's user-land function, unchanged but for the input):

```eu,notest
{ import: "sys=sparse.json" }
gauss(M): {
  row-count: M arr.shape head
  col-count: M arr.shape tail head
  eps: 0.000000001
  negligible?(x): abs(x) < eps
  unbox(x): x + 0
  row(i): M arr.slice(0, i)
  clear(c, p, r): { k: r arr.get([c]) unbox }.(negligible?(k) then(r, arr.sub(r, arr.mul(p, k))))
  step([done, rest], c): {
    mag(r): r arr.get([c]) abs
    chosen: zip(range(0, rest count), rest) max-of-by(second ; mag)
    bi: chosen first
    best: chosen second
    pivot: arr.div(best, best arr.get([c]) unbox)
    others: (rest take(bi)) ++ (rest drop(bi + 1))
  }.(((rest nil?) ∨ negligible?(best mag))
      then([done, rest],
           [(done map(clear(c, pivot))) ++ [pivot], others map(clear(c, pivot))]))
  reduced: range(0, col-count) foldl-strict(step, [[], range(0, row-count) map(row)]) concat
}.(reduced mapcat(arr.to-list) arr.from-flat([row-count, col-count]))
m: arr.of(sys.m)
r: gauss(m)
out: { shape: r arr.shape  total: r arr.abs arr.sum(1) arr.sum(0) }
```

The dense runs use the same programs with `system.json`.

## Method

One release binary (local merge of master with the arr construction and arr
maths branches, built with rustc 1.99.1), 4 cores, nothing else running.
Five rounds, each running base, lin and ref on the sparse system and base
and lin on the dense one in that order, so the configurations interleave.
Wall-clock seconds from process start to exit, including parse, compile and
load; median of five, with the range.

## Results

| system | program | median (s) | range (s) |
|--------|---------|-----------:|----------:|
| sparse | base (load only) | 9.52 | 8.35 – 9.94 |
| sparse | lin | 17.71 | 16.35 – 18.70 |
| sparse | ref | 66.25 | 65.59 – 66.37 |
| dense | base (load only) | 9.75 | 9.35 – 9.94 |
| dense | lin | 17.65 | 16.26 – 18.28 |
| dense | ref | killed for lack of memory after about 100 s, over 12 GB resident (two attempts) | — |

Less the load, the reduction itself takes about 8.2 s (lin) against about
56.7 s (ref) on the sparse system, about 6.9 times faster, and about 7.9 s
(lin) on the dense one, where the reference does not finish in 15 GB.
Both give rank 790 and the same sum of absolute values of the reduced
matrix on the sparse system (233848.884137886 against 233848.884137937).

## Why lin is faster

Each pivot is one rank-1 update of the whole matrix by native array
operations (`arr.matmul` of a column by a row, then `arr.sub`), where the
reference rebuilds lists of row arrays and keeps the older ones reachable.
A first version also wrote the normalised pivot row back with `arr.put`
each step; `arr.put` costs about three times `arr.matmul` per element, so
pivot rows are now normalised once at the end and the exact unit pivot
columns imposed with one mask, which brought the reduction from about
13 s to about 8 s on the dense system (single runs).

## Caveats

- The owner's 18 s figure was on another machine and the puzzle input; the
  comparison that counts here is lin against ref on the same input and
  binary.
- Loading the matrix (JSON import and `arr.of`) is more than half of lin's
  total and is not part of this change.
