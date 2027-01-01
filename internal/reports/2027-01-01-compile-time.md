# Compile time of large files: before and after (eu-92f0m.9)

**Date:** 2027-01-01 · **Confidence:** wall measured-single (one machine, one
session).

## Method

- **Binaries:** `before` is master at `822f6fa`; `after` is the same tree with
  the change. Both are release builds, each with its own `lib/prelude.blob`;
  the two blobs are identical after the header.
- **Wall:** interleaved runs (before, then after), nothing else running. The
  table gives the median and the min–max spread. The output of the two was
  compared on every run.
- **Programs**, generated, run with the `-e` shown:
  - *chain*: `a0: 1`, then `aN: a(N-1) + 1`, one a line (`-e` the last).
  - *functions*: `fN(x): if(x = 0, f(N-1)(0), fN(x - 1))` (`-e` a call of the
    last).
  - *chain in a block*: the chain in a block, from which the last is looked up.
  - *half unused*: the same, with an unused declaration beside each.
  - *nested blocks*: `{ a: { a: … 1 } }`.

## Results

| Program | Size | Runs | Before (s) | After (s) |
|---|---|---|---|---|
| chain | 500 | 5 | 1.64 (1.57–1.69) | 0.08 (0.08–0.10) |
| chain | 1,000 | 3 | 12.25 (12.24–12.26) | 0.12 (0.12–0.12) |
| chain | 8,000 | 5 | over 45 | 0.70 (0.68–0.78) |
| chain | 20,000 | 5 | over 45 | 1.95 (1.83–2.34) |
| functions | 500 | 5 | 1.89 (1.88–2.25) | 0.19 (0.18–0.19) |
| chain in a block | 4,000 | 5 | 0.86 (0.85–0.97) | 0.39 (0.38–0.50) |
| half unused | 4,000 | 5 | 1.05 (1.01–1.81) | 0.57 (0.50–0.68) |
| nested blocks | 1,000 | 5 | 0.40 (0.38–0.58) | 0.31 (0.29–0.41) |
| nested blocks | 2,000 | 5 | 1.43 (1.42–1.51) | 1.07 (1.01–1.20) |

"Over 45" runs were stopped at 45 s, once each.

## What is compiled is the same

`eu dump stg`, `eu dump demands` (less the addresses it prints) and `eu check`
give the same output before and after on all 1,350 `.eu` files in `tests/`,
`examples/`, `docs/` and `lib/`. So does `eu dump stg` with
`EU_SOURCE_PRELUDE=1` on every sixth of them.

## What still grows with the square of depth

One run each, after the change. No realistic program is near these sizes.

- Type checking: 2.9 s for 4,000 nested blocks. `f(1)(1)…` took 5.3 s with
  4,900 arguments, before the change, and was stopped at 45 s with 9,900; the
  change does not touch this.
- Inlining: 2.7 s for a sum of 9,900 terms, and 6.1 s for 9,900 nested calls
  (before the change, which does not touch this).
- STG compilation: 1.3 s for 4,000 nested blocks.
- Desugaring: 0.4 s for 4,000 nested blocks, closing each scope in turn.
