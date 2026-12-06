# Linear `nub-by` for scalar keys (eu-oaz72.197)

Date: 2026-12-04. Bead: eu-oaz72.197. Sibling of eu-oaz72.192 (#1296,
`split-on`).

## Finding

`nub-by(key, xs)` folded over `xs` with `foldl`, keeping a list of seen keys
and a result list. Each new element appended to both (`seen ++ [k]`,
`result ++ [x]`) and each element scanned the seen keys with `any(= k)`, so
the cost was quadratic in the length of `xs`: the tick count quadruples each
time the list doubles (table below).

## Change

- Number, string and symbol keys go in a set (`∅`, `set.add`,
  `set.contains?`). Set membership uses `ExactNum` for numbers, the same
  equality `=` uses (`src/eval/stg/eq.rs` `num_eq`, `src/eval/memory/set.rs`),
  so `1` and `1.0` are one key under both; strings compare by content and
  symbols by identity under both, and a string never equals a symbol.
- The result is consed onto a reversed accumulator and reversed once at the
  end, as in #1296.
- Other keys (lists, blocks, booleans, `null`, datetimes) keep the ordered
  `any(= k)` scan, oldest key first, against only the earlier non-scalar keys.
  A scalar never `=` a non-scalar (the tags differ, and `=` forces nothing
  beyond both values' outermost constructor to find that out), so skipping
  those comparisons changes no result and forces nothing less or more. Lists
  are deliberately not put in the set: inserting a list key forces every
  element, whereas `=` stops at the first difference, so a list key whose
  later elements are never compared (or would fail) would become stricter.
  Those keys therefore stay quadratic in comparisons, but no longer in
  appends to the result.
- Evaluation order is kept: the spine is forced first (`xs count`), as the
  lazy `foldl` did, then the keys in list order; a list of fewer than two
  elements is returned without evaluating any key, as before.

Sixteen edge cases (empty, singleton with a failing key, `1`/`1.0`, string vs
symbol, mixed scalar/list/block/bool/null keys, unforced failing list tails,
failing keys, a failing spine, nested lists, 20,000 elements) give
byte-identical output, including error messages and locations, under the old
and new prelude.

## Measurement

Synthetic input: `range(0, n) nub-by(_ % (n / 2)) count` (n/2 distinct keys).
Release builds from clean target directories of `master` (a5c0946) and of
the branch, each with its prelude blob compiled by `cargo xtask
prelude-compile` (blob mode, as released). Confidence: measured-single.

Ticks (deterministic):

| n | before | after | after per element |
|---|---|---|---|
| 1,000 | 30,709,190 | 311,245 | 311 |
| 2,000 | 122,418,190 | 622,245 | 311 |
| 4,000 | 488,836,190 | 1,244,245 | 311 |
| 50,000 | — | 15,550,245 | 311 |
| 200,000 | — | 62,200,245 | 311 |

List keys (`[i % 500, 1]`, n = 1,000), which keep the scan: 34,771,826
before, 31,619,894 after.

Wall time, whole `eu` process, 4-core Linux container, load average below
1 throughout; five interleaved before/after pairs, then five after-only runs:

| case | median | range |
|---|---|---|
| before, n = 4,000 | 43.07 s | 38.52–43.43 s |
| after, n = 4,000 | 0.154 s | 0.146–0.180 s |
| after, n = 200,000 | 7.75 s | 6.92–7.80 s |
| `eu -e 1` (process baseline) | 0.059 s | 0.057–0.060 s |

The after run at n = 4,000 is under the protocol's ~200 ms floor, so no wall
ratio is drawn from it; the tick counts are the comparison.
