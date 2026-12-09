# Block merge retention (eu-5ehp6), 2026-12-04

All figures were measured once (measured-single) on clean release builds
(`cargo clean && cargo build --release`) of master b3a49ca and of this
change. Tick counts are deterministic. The loops are synthetic. Each loop
threads a 4-field block `st` through `go(st, i)` for `n` steps and forces
each new version with `seq`. "Live heap" is an upper bound on the live
set: the smallest `--heap-limit-mib` with which the run completed during
a bisection between 8 and 2048 MiB that stopped once the bracket was
8 MiB wide. That is why the values are odd, such as 15 or 565: they are
the limits the bisection tried. The true minimum lies within 8 MiB
below each one.

## Cause

In the bytecode engine, a constructed value is a closure over the frame
it was built in. The wrappers of MERGE and DEEPMERGE built their result
(`data(Block, …)` and `with_meta(…)`) inside frames that still held both
operands. Every merged block therefore kept the previous version alive,
and a block threaded through a loop of merges retained its whole history.
MERGEWITH, which DEEPMERGE calls for block pairs, had the same shape.

The fix builds each result through a closed, let-bound builder lambda
(`closed_block` and `closed_with_meta` in `src/eval/stg/block.rs`). A
closed binding does not capture the enclosing frames (eu-oaz72.175).
Its arguments, the forced entry list or the metadata and body, are passed
by value.

## Live heap

| loop body | n | master | this change |
|---|---|---|---|
| `st { a: 1 }` | 100k | 565 MiB | 15 MiB |
| `st { a: 1 }` | 200k | 1139 MiB | 15 MiB |
| `st { a: 1 b: 1 c: 2 d: 3 }` | 100k | 820 MiB | 15 MiB |
| `st { a: 1 }`, `st` carries metadata | 100k | 645 MiB | 15 MiB |
| constructor `mk(1, 1, 2, 3)` (reference) | 100k | 15 MiB | 15 MiB |

Ticks: `st { a: i }` costs 170 ticks per step on master and 173 with
this change, because of the extra application.

## Not fixed here

- **A field that captures `i`.** `st upd(i)` with `upd(x): { a: x }`
  still pins the caller's frame through the alias for the Native slot
  `i`, at 183 MiB for 100k steps. This is eu-mjbfu. With Native slots
  settled as well, the prototype measured 23 MiB, flat. *Update
  2026-12-08: fixed by settling Native slots (eu-mjbfu, PR #1371); the
  same loop now stays flat at about 1,030 peak blocks.*
- **Inline fields and thunk fields.** `st { a: i }` written inline, and
  any unforced field thunk, capture their whole frame, at about 1.7 KB
  per step. This is eu-ic89d.
- **Overlapping keys under `<<` or MERGEWITH.** Merging a key both sides
  hold combines the two values lazily. A field never forced therefore
  builds a chain of combined values, which is laziness rather than a
  leak. Forcing that field every step costs quadratic ticks (eu-282w4,
  pre-existing on master).
- **Per-merge work (H2).** A merge costs about 95 fixed ticks plus about
  19 per entry. Keying the native merge on symbol ids is the next PR.
