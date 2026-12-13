# Block anaphor (`•`) inside a monadic block (eu-ajg3q)

**Date:** 2026-12-11 · **Kind:** investigation only — no language or compiler
change is proposed in this PR. The owner decides from the options below.

## Summary

A `•` inside a monadic block is not unbound: it **escapes the monadic block
and is captured by the nearest enclosing plain block**. At file level that
block is the whole file, which becomes a one-argument function; rendering it
supplies `null`, hence the confusing errors. Nested in a plain block, the
*enclosing* block silently becomes the function instead (example 3 below).

**Recommendation: option A** — scope `•` to the monadic block that contains it,
so the desugared block becomes a function of its anaphora exactly as a plain
block does. It makes the documented rule ("block anaphora are scoped by the
block that contains them", `docs/guide/anaphora.md`) true for every block
form, is well defined for every monad, and a throwaway prototype of it is two
lines in the desugarer. Option B (a desugar-time error) is the fallback if the
owner does not want pseudo-lambdas extended to monadic blocks.

**Decision for the owner:** A (make it work, matching plain blocks) or B
(reject it with an error at the `•`). Either is a deliberate change to what a
construct means, so the implementing PR is owner-merged under `REVIEW.md`.

## Mechanism (evidence from `eu dump`)

Block anaphora are not abstracted at desugar time. Desugar emits
`Expr::BlockAnaphor`; **cook** replaces each with a fresh free variable
(`cook_block_anaphor`) and, on leaving the outermost `Let` that collected any,
wraps that `Let` in a lambda (`cook_let` → `process_block_anaphora`,
`src/core/cook/mod.rs`). A plain block desugars to a `Let`, so it is that
boundary:

```text
# f: { x: • }.(x * 2)
desugared:  f = let x = •_a in (x * 2)
cooked:     f = λ(x). *(x, 2)
```

A monadic block desugars straight to a bind chain with **no `Let`**
(`desugar_monadic_block` / `desugar_monadic_block_implicit`,
`src/core/desugar/rowan_ast.rs`), so cook carries the anaphor outward to the
next `Let` it meets:

```text
# f: { :for x: • }.(x * 2)
desugared:  f = for.bind(`{ __type_hint: "[a]" } •_a, λ(x). for.return((x * 2)))
cooked:     λ(_b_a). let f = for.bind(… _b_a, λ(x). for.return(*(x, 2)));
                         a = f([1, 2, 3])
                     in { f: f, a: a }
```

The whole file body is now `λ(_b_a). …`. The driver renders that arity-1
function, and rendering an arity-1 function value calls it with `null` (the
same happens to any one-argument function given to `-e`: `g(x): [x]` with
`eu -e g` prints `[~]`). So `f` is `for.bind(null, …)`, and:

- `eu -e f` → `head requires a list, found null`, labelled at the `*`;
- `eu -e a` → `tried to call a list as a function` (`f` is a list, not a
  function);
- `eu check` and `eu check --strict` → silent, exit 0 (to the checker the
  file is an ordinary lambda over a list).

Examples (all on master at `cd95c3b`, release build):

1. `{ :for x: • }.(x * 2)` — as above.
2. `{ :let x: • y: x + 1 }.(y * 2)` called with `3` → `type mismatch: expected
   number, found null`.
3. `outer: { g: { :for x: • }.(x * 2) h: 1 }` — cook makes **`outer`** the
   function: `outer([1, 2, 3])` renders `{ g: [2, 4, 6], h: 1 }`, while
   `eu -e outer` fails with `head requires a list, found null` and `outer.g`
   is a lookup on a function. The anaphor was written in `g`.
4. Monadic block in generalised-lookup position, `{ y: 1 }.{ :let z: y + • }`:
   the monadic block is rebodied into the left-hand block's `Let`, which
   captures the `•`, so `f(3)` gives `{ z: 4 }` — it works, but because the
   *left-hand* block became the function.

No `.eu` file in the repository (prelude, `lib/`, tests, docs examples) puts a
`•` inside a monadic block, so nothing in the corpus depends on examples 3 or 4.

## Questions on the bead

### 1. Should `•` make the whole desugared block a function, matching plain blocks?

Yes (option A). The abstraction is purely syntactic and sits *outside* the
bind chain: `{ :M x: • … }.(e)` becomes `λ(a). M.bind(a, λ(x). … M.return(e))`.
Nothing about the monad is consulted, so it is well defined for every monad:

| Form | Result under A | Checked with the prototype |
|---|---|---|
| `{ :for x: • }.(x * 2)` | `[1, 2, 3]` → `[2, 4, 6]` | yes |
| `{ :let x: • y: x + 1 }.(y * 2)` | `3` → `8` | yes |
| `{ :random x: • }.(x + 1)` | action → action (`random.eval(f(random.int(6)), s)` equals the anaphor-free block's result) | yes |
| `{ :do x: • }.(x + 1)` | do-action → do-action (`do.pure(41)` → `42`) | yes |
| `{ { :monad bind: b return: r } x: • }.(x * 2)` (explicit form 4) | `3` → `6` with an identity monad | yes |
| bracket pair `⟦ x: • ⟧.(x * 2)` | `3` → `6` | yes |
| implicit return `{ :for x: • }` | `[1, 2]` → `[{ x: 1 }, { x: 2 }]` | yes |
| `•` only in the return expression, `{ :for x: [1, 2] }.(x + •)` | `10` → `[11, 12]` | yes |
| numbered `{ :for x: •0 y: •1 }.[x, y]` | `([1, 2], [:a])` → `[[1, :a], [2, :a]]` | yes |

**Bracket pairs.** A bracket-pair monadic block goes through the same two
desugar functions as a tagged block (`rowan_ast.rs`, the bracket path calls
`desugar_monadic_block_implicit` or `desugar_monadic_block`), so A covers it
with no extra work; the bracket restriction on block metadata is unaffected.

**What changes for existing shapes.** Example 3: `g` becomes the function and
`outer` a plain block (`outer.g([1, 2])` → `[2, 4]`, `outer.h` → `1`); today
`outer` is the function. Example 4: the result of `f(3)` is unchanged; the
function is the monadic block rather than the left-hand block, which only
shows if something looks up into the result before applying it. Nested
anaphoric blocks keep the plain-block rule: a `•` in an inner block joins the
outer block's parameters once the outer block has an anaphor
(`{ :for x: • }.({ :for y: • }.[x, y])` cooks to `λ(a, b). …`, exactly as
`{ a: • b: { c: • } }` does today). The guide's "cannot be nested" warning
covers both.

**Implementation sketch (not part of this PR).** Give the bind chain the
boundary cook already understands: return `core::let_(smid, vec![], chain)`
from both monadic desugar functions. A throwaway prototype of exactly that
(two changed lines, reverted) produced every result in the table above, left
`eu check --strict` silent on them, and left the existing harness suite
passing (see *Verification*). `process_block_anaphora`'s let-collapsing only
fires for a single alias binding, so the empty `Let` takes its general path.
The implementing PR should also update `docs/guide/anaphora.md`, the monadic
block section of `docs/guide/monads.md` and `docs/reference/syntax.md`, and
add the tests below.

### 2. If not supported, where should the error be raised, and should `eu check` report it?

Option B: raise a `CoreError` **at desugar time**, in the two monadic desugar
functions, after the step values and return expression are desugared. Walk
them for `Expr::BlockAnaphor`, stopping at a nested `Let` (a nested plain
block owns its own anaphora). Primary label on the `•` token (its `Smid` is on
the `BlockAnaphor`), secondary label on the monadic block. Suggested text,
stated as fact: "a block anaphor (`•`) cannot be used in a monadic block:
monadic blocks are not turned into functions".

`eu check` reports it with no extra work: a desugar `CoreError` already fails
`eu check` with exit 1 whether or not `--strict` is given (checked with
`{ :for }.(1)`, which reports `could not check: monadic block must contain at
least one declaration`). Note that `eu check` prints such errors **without a
source label** today, while evaluation shows the label; that applies to every
desugar error, not only this one.

B would turn examples 3 and 4, which run today, into errors, and leaves the
anaphora guide's scoping rule with an exception that must be documented.

### 3. Interaction with expression anaphora (`_`) and the anaphor-scope diagnostics?

**`_` is independent of this bug and of both options.** Expression anaphora
are scoped by soups and parentheses in cook (`cook_soup`), not by `Let`, so
they already behave inside monadic blocks as they do elsewhere:

- `{ :for x: [1, 2], g: [_ + x] }.(g(10))` → `[11, 12]` (the `_` lambda is the
  step's value);
- `{ :for x: [1, 2] }.(_ + x)` → a list of functions; cooked
  `for.return(λ(_e_a). +(_e_a, x))`, the same as `{ x: 1 }.(_ + x)` is a
  function.

Under A, mixing the two is as for plain blocks (`031_block_anaphora.eu`,
`with-expr-anaphora`): `{ :for x: • }.(_ + x)` would be a function of the list
returning a list of functions.

**eu-oaz72.29 / eu-oaz72.132** (closed) cover catenation precedence and a
*lone expression anaphor* argument (`nth(_)`), noted at a runtime error that
reports a function where a value was wanted. They never look at block
anaphora, so neither option interacts with them. Under A no new diagnostic is
needed, because the construct works. Under B the new error is a desugar-time
error at the `•`, which supersedes any runtime note.

## Options compared

| | A: scope `•` to the monadic block | B: desugar-time error | C: leave as is, document |
|---|---|---|---|
| Bead's idiom (`{ :for x: • y: … }.(…)`) | works | clear error at the `•` | confusing runtime error far from the cause |
| Consistency with plain blocks | full | documented exception | silent leak to the enclosing block |
| Every monad, bracket pairs, implicit return | yes, one code path | yes, one code path | — |
| Programs that run today (examples 3, 4) | 3 changes which block is the function; 4 same result | both become errors | unchanged |
| `eu check` | nothing to report | reports it (exit 1) | silent |
| Size | ~2 lines plus docs and tests | a walk, a `CoreError` variant, docs and tests | docs only |

C is listed for completeness and not recommended: it keeps a silent wrong
abstraction.

## Candidate harness tests (not added to `tests/`)

**For A** — a new section in `tests/harness/031_block_anaphora.eu`, added to
that file's `RESULT` list. It passes with the prototype and **fails on
master** before any check runs: the escaped anaphora of several monadic blocks
(unnumbered `•` and numbered `•0`/`•1`) all reach the file-level `Let`, and
cook rejects the mixture with `mixed anaphora: cannot use '_', '_0'/'_N', and
section expressions in the same expression`, labelled at the first `•`. That
message names expression anaphora although every anaphor involved is a block
anaphor — one more way the escape surfaces far from its cause; under A it
cannot arise from monadic blocks.

```eu,notest
id-bind(m, k): k(m)
id-return(v): v

for-double: { :for x: • }.(x * 2)
let-chain: { :let x: • y: x + 1 }.(y * 2)
for-pairs: { :for x: •0 y: •1 }.[x, y]
for-implicit: { :for x: • }
for-plus: { :for x: [1, 2] }.(x + •)
rnd-inc: { :random x: • }.(x + 1)
explicit-id: { { :monad bind: id-bind return: id-return } x: • }.(x * 2)
outer: { g: { :for x: • }.(x * 2) h: 1 }

monadic: {
  α: for-double[1, 2, 3] //= [2, 4, 6]
  β: let-chain(3) //= 8
  γ: for-pairs([1, 2], [:a]) //= [[1, :a], [2, :a]]
  δ: for-implicit[1, 2] //= [{ x: 1 }, { x: 2 }]
  ε: for-plus(10) //= [11, 12]
  ζ: random.eval(rnd-inc(random.int(6)), random.stream(42))
       //= random.eval({ :random x: random.int(6) }.(x + 1), random.stream(42))
  η: explicit-id(3) //= 6
  θ: outer.g[1, 2] //= [2, 4]
  ι: outer.h //= 1
}
```

A bracket-pair case belongs in `tests/harness/149_bracket_inline_monad.eu`,
which already defines bracket monads (a `⟦ x: • ⟧.(x * 2)` check against that
file's identity-style pair), and the implementing PR must fault-inject: remove
the empty-`Let` wrapper and confirm these checks fail.

**For B** — an error fixture `tests/harness/errors/<next number>_monadic_block_anaphor.eu`
with its `harness_test.rs` entry:

```eu,notest
f: { :for x: • }.(x * 2)
```

and sidecar:

```text
exit: 1
stderr: "a block anaphor (•) cannot be used in a monadic block"
location: 1:14
```

plus an `eu check` case asserting exit 1 for the same file, and a negative
case showing a nested plain block inside a monadic block still works
(`{ :for x: [1, 2] }.({ k: • })` is a list of functions of one argument).

## Verification

- Every example and table row above was run with `timeout 20
  target/release/eu …` on master at `cd95c3b`, and with the uncommitted
  prototype applied for the A column. Mechanism read from `eu dump desugared`,
  `eu dump cooked`, `eu dump inlined` and `eu dump stg`.
- Prototype (A), not committed: `Ok(core::let_(smid, vec![], result))` at the
  end of `desugar_monadic_block` and `desugar_monadic_block_implicit`. With it,
  `cargo test --release --test harness_test` passed in full (866 passed, 0
  failed: no existing harness test depends on today's behaviour), the candidate
  A test PASSed, and `{ :do x: • }.(x + 1)` applied to `do.pure(41)` and run
  with `do.eval` gave `42`.
  On master the same candidate errors. The prototype was then reverted; this
  PR changes only this report.
