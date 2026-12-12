# beta_reduce occurrence under a lambda (eu-w2oi8): measurement

Date: 2026-12-12. Bead: eu-w2oi8 (defect established by eu-6xgtk).

## What was measured

Ticks per extra list element (the N-slope) for a self-recursive higher-order
combinator whose parameter `k` occurs once, inside the anaphoric lambda
`_ + k` passed to `map`, and is not passed on by the recursive call:

```eu
heavy(n): range(0, n) foldl(+, 0)
walk(f, k, xs): (xs nil?) then(walk(f, 0, [f(0)]), xs map(_ + k))
kk: heavy(200)
treatment: walk(inc, heavy(200), range(0, 30)) foldl(+, 0)
control: walk(inc, kk, range(0, 30)) foldl(+, 0)
```

Shown at K = 20 (`heavy(K*10)`) and N = 30. Each arm was run as its own file
with only one of `treatment` (the heavy argument written in place) or
`control` (the same value passed through a shared name) bound as `result`.

No binding carries metadata, so the result cannot be confounded by eu-bc34x.
Each cell is `(ticks(N=30) - ticks(N=10)) / 20`, evaluated with
`eu run -S -e result`. Ticks are a deterministic count, so one run per cell
is exact; the labels below are therefore **measured-single**.

Binaries: `master` at bca9bae (this PR's base) and this branch, each built `--release` in its
own target directory. Blob mode: each with its own `cargo xtask
prelude-compile` blob embedded.

## Results (ticks per element)

| K | master treat | master ctrl | fix treat | fix ctrl |
|---|---|---|---|---|
| source prelude | | | | |
| 1 | 1,293 | 151 | 151 | 151 |
| 5 | 5,653 | 151 | 151 | 151 |
| 20 | 22,003 | 151 | 151 | 151 |
| 80 | 87,403 | 151 | 151 | 151 |
| blob prelude | | | | |
| 1 | 1,363 | 156 | 156 | 156 |
| 5 | 5,963 | 156 | 156 | 156 |
| 20 | 23,213 | 156 | 156 | 156 |
| 80 | 92,213 | 156 | 156 | 156 |

On master the treatment slope grows linearly in K: the argument is recomputed
once per application of the lambda. With the fix it is flat and equal to the
control in both prelude modes (acceptance criterion 3).

## Prelude blob and golden snapshots

`cargo xtask diag-snapshot --bless` on this branch produced no diff in
`tests/diagnostics/snapshots/` or `tests/diagnostics/DIVERGENCE.md`. The
prelude blob built from this branch differs from master's only in its first
32 bytes (`source_hash`, which covers the front-end sources this branch
edits, so it must change); the remaining 933,541 bytes are identical. No
prelude binding has the shape this fix changes, so no baked global Smid
moves, and the release-window hazard recorded on the bead does not arise
(acceptance criterion 4).
