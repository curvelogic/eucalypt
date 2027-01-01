# The hole in `f(␣)`, `f[␣]` and `f([␣])`: addendum to round 2

Date: 2026-12-13. Status: **study only, nothing here is a language change.**
This addendum to [round 2](2026-12-11-hole-placeholder-round-2.md) answers one
request: consider what `f(␣)`, `f[␣]` and `f([␣])` mean, together.

> **2026-12-14:** its conclusions are now folded into round 2 (R3 in §3, the
> call forms in §3.1, decisions 2 and 2a in §9), which states the current
> position on its own. This addendum remains the supporting evidence.

**Labels**, as in round 2. **[ran]**: run on a release build of `master` at
`326592a`, under `timeout`. **[spike]**: run on the round-2 spike, extended
for this addendum (Appendix A). **[proposed]**: not runnable. This addendum
writes the hole as `␣`, the glyph round 2 recommends. The spike accepts `␣`,
`◇`, `‗` and `__` alike. Desugared meanings come from `eu dump cooked`.
`ns` is `[3, -1, 4]`, and `neg(x): 0 - x`. Every case is in
`2026-12-11-hole-round-2/cases/forms.txt`, and its results under every rule
are in [`forms-results.md`](2026-12-11-hole-round-2/forms-results.md).

## 1. Summary

- **Today, `f[x]` is exactly `f([x])`.** The parser builds the same tree for
  both, except for the kind of the opening token. The desugarer never reads
  that token, so the core is identical. Only the formatter and the parse
  validator read it (§2).
- **Under every rule round 2 considered, the spike gives `f[␣]` and `f([␣])`
  the same meaning: the list binds the hole.** So `ns map(max-of[␣, 0])` passes
  `λh. [h, 0]` to `max-of` and fails. Meanwhile `f(␣)` lets its hole out,
  so `ns map(neg(␣))` is `map(λh. neg(h))`. The two spellings look parallel,
  but one works and the other cannot work. **A hole inside a juxtaposed call's
  list is never useful under R3 as written, so this is a defect.**
- **Recommendation: a juxtaposed call's brackets are call syntax, not a list
  literal (option B).** A hole in `f[…]` binds where it would if the list's
  contents were written in place, at the nearest container round the call:
  `ns map(max-of[␣, 0])` is `map(λh. max-of([h, 0]))`. `f([…])` keeps R3's
  meaning, so `f[␣]` and `f([␣])` differ, deliberately. Bracket pairs (`⌈ ␣ ⌉`)
  are calls with a list argument, and get the same treatment. Blocks do not:
  a field is a declaration, and a hole never crosses one.
- **All four options (A, B, C and D, §4) are now [spike]** (switches in Appendix A). The full
  harness suite passes with option B switched on.
- **Knock-on.** Of round 2's examples, one changes: `ns map(cond[␣ > 0 => :pos, :neg])`
  goes from wrong under every rule to `["pos","neg","pos"]`. The 32 worked
  examples do not use these forms, so the 28-of-32 count stands.
- **Owner decisions.** Decision 2 (R3) gains one clause. A new decision 2a
  asks whether `f[…]` may stop being exact sugar for `f([…])` where holes are
  concerned (§6).

## 2. What each form means today

### 2.1 The parse and the desugaring

`f[…]` and `f{…}` are juxtaposed calls: the lexer reads `[` or `{` straight
after a callable token, with no space, as `OPEN_SQUARE_APPLY` or
`OPEN_BRACE_APPLY` (`src/syntax/rowan/lex.rs`, `square` and `brace`). The
parser then builds an `ARG_TUPLE` holding one `SOUP` holding one `LIST` or
`BLOCK` (`parse_list_apply_tuple`, `parse_block_apply_tuple` in
`src/syntax/rowan/parse.rs`). `f([…])` builds `ARG_TUPLE` › `SOUP` › `LIST`
too. The only differences are tokens: the kind of the opening bracket, and the
parentheses.

The desugarer (`Element::ApplyTuple` in `src/core/desugar/rowan_ast.rs`)
desugars each soup of the tuple the same way, and never calls
`ApplyTuple::is_list_apply` or `is_block_apply`. Those are read only by:

- the parse validator (`src/syntax/rowan/validate.rs`), which does not ask a
  juxtaposed call for a closing parenthesis;
- the formatter (`src/syntax/export/format.rs`), which keeps `f[…]` and
  `f{…}` exactly as written. It never rewrites `f([…])` as `f[…]`, or the
  reverse.

So the juxtaposed form is a distinct *syntactic* identity only. It has no
semantic identity today. **[ran]**: `eu dump desugared` and `eu dump cooked
--debug-format`, with the numbers stripped, are byte-identical for `f[_ + 1]`
against `f([_ + 1])`, and likewise for `f[_, 1]`, `f[h : t]`, `f[]`,
`f{x: 1 y: 2}` and `f{}` against their parenthesised forms.

In a declaration *head*, `f[a, b]: …` and `f{x y}: …` destructure a list or
block parameter, and `_` there means "ignore this element"
(`removable?[_, n]: n < 4`, `examples/aoc25/day04.eu`). Heads are not
expressions, so holes do not arise there. A hole in a head should be a parse
error [proposed].

### 2.2 With `_`

`_` today **[ran]**:

| Expression | Cooked | Result |
|---|---|---|
| `ns map(neg(_))` | `map(neg(λa. a))` | error: lone `_` is the identity, with the existing note |
| `ns map(count[_])` | `map(count([λa. a]))` | error |
| `ns map(count([_]))` | the same | the same |
| `ns map(max-of[_, 0])` | `map(max-of([λa. a, 0]))` | error |
| `ns map(max-of[_ + 1, 0])` | `map(max-of([λa. a + 1, 0]))` | error |
| `ns map(f{x: _})`, `ns map(f({x: _}))` | `{x: _}` with `_` unbound | error: "anonymous function parameter ('_') is out of scope" |
| `[1.5, 2.2] map(⌈ _ ⌉)` | `map(⌈⌉(λa. [a]))` | error |

A list item is its own `_` scope, and a lone `_` is the identity, so `_` is
of no use in any of these forms. This is the owner's constraint from round 1.
Nothing in `lib/`, `tests/harness/`, `examples/` or the guides puts `_` inside
a juxtaposed list or block call, so this addendum's proposals do not touch
existing code.

## 3. What each form means with a hole

### 3.1 Under the rules round 2 considered

R1 (round 1: parentheses, call arguments, list items and declaration bodies
bound a hole), R2 (parentheses only group) and R3 (round 2's recommendation:
call arguments, list literals and declaration bodies bound a hole) all give
`f[␣]` and `f([␣])` the same meaning, since the spike works on the core.
**[spike]**:

| # | Expression | R1 = R2 | R3 |
|---|---|---|---|
| p1 | `ns map(neg(␣))` | `map(λh. neg(h))` ✓ `[-3,1,-4]` | the same |
| q1 | `ns map(count[␣])` | `map(count(λh. [h]))` ✗ | the same |
| q2 | `ns map(count([␣]))` | `map(count(λh. [h]))` ✗ | the same |
| q3 | `ns map([␣])` | `map(λh. [h])` ✓ `[[3],[-1],[4]]` | the same |
| s1 | `ns map(max-of[␣, 0])` | `map(max-of(λh. [h, 0]))` ✗ | the same |
| s2 | `ns map(max-of([␣, 0]))` | the same ✗ | the same |
| s3 | `[null, 2] map(coalesce[␣, 0])` | `map(coalesce(λh. [h, 0]))` ✗ | the same |
| s5 | `ns map(max-of[␣ + 1, 0])` | `map(max-of([λh. h + 1, 0]))` ✗ | `map(max-of(λh. [h + 1, 0]))` ✗ |
| s7 | `ns map(cond[␣ > 0 => :pos, :neg])` | `cond([λh. h > 0 => :pos, :neg])` ✗ | `cond(λh. [h > 0 => :pos, :neg])` ✗ |
| w5 | `ks map([␣0, lookup(␣0, cfg)])` | `map(λh. [h, λg. lookup(g, cfg)])` ✗ | `map(λh. [h, lookup(h, cfg)])` ✓ |
| k1 | `[1.5, 2.2] map(⌈ ␣ ⌉)` | `map(⌈⌉(λh. [h]))` ✗ | the same |

Why: in the core, the argument of `f[␣, 0]` is the list `[␣, 0]`. Under R1 the
item `␣` is only a hole, so it escapes to the next container out, which is the
call argument, and that holds the list. Under R3 the list literal is the
container. Either way the list binds. The hole only escapes past `f` when it
is the whole argument, as in `f(␣)`.

So every rule so far splits the three forms the same way:

- `f(␣)`: the hole escapes the call: `λh. f(h)`.
- `f[␣]` and `f([␣])`: the hole stops at the list: `f(λh. [h])`.

### 3.2 Is the split between `f(␣)` and `f[␣]` acceptable?

No. Three reasons:

- **`f[…]` reads as a call.** The style guide asks for `f[x, y]` over
  `f([x, y])` (`docs/eucalypt-style.md`). A reader of `max-of[␣, 0]` sees
  `max-of` called with a hole in it, as in `max(␣, 0)`. That reading fails.
- **The meaning it gets is never useful.** A juxtaposed call is written for a
  function that takes a list. Passing a function instead fails every time:
  even `count[␣]` fails, since `count` of a function is an error. Where a
  list-building function really is wanted, `f([…])` says so.
- **The checker catches it only when `f` declares a type.** `ns map(sum[␣, 1])`
  warns ("expected a → b, found number"). `max-of[␣, 0]` does not warn, because
  `max-of` has no declared type, and fails at run time.

## 4. The coherent options

Each option is a switch on the spike (Appendix A), on top of R3. Results are
**[spike]**.

### Option A: the list literal is a boundary in both forms (R3 as written)

`f[␣]` = `f([␣])` = `f(λh. [h])`, and `f(␣)` = `λh. f(h)`.

- For: `f[x]` stays exact sugar for `f([x])`. No new rule.
- Against: §3.2. The juxtaposed form is useless with a hole, and the most
  natural bind-last spelling for a list-taking function fails.

### Option B: a juxtaposed call's brackets are call syntax (recommended)

The list in `f[…]` is the call's argument list, written by its brackets, and
is not a list literal for hole scoping. Neither the list nor its items bound a
hole, so a hole carries on to the nearest container round the call, as if the
list's contents were written in place. A bracket pair (`⌈ … ⌉`, `⟦ … ⟧`)
collects its items into a list for a call in the same way, and gets the same
treatment. `f([…])` is unchanged: the list literal binds.

| # | Expression | R3 + B | Result |
|---|---|---|---|
| q1 | `ns map(count[␣])` | `map(λh. count([h]))` | `[1,1,1]` ✓ |
| q2 | `ns map(count([␣]))` | `map(count(λh. [h]))` | ✗, as R3 |
| q3 | `ns map([␣])` | `map(λh. [h])` | `[[3],[-1],[4]]` ✓ |
| s1 | `ns map(max-of[␣, 0])` | `map(λh. max-of([h, 0]))` | `[3,0,4]` ✓ |
| s2 | `ns map(max-of([␣, 0]))` | `map(max-of(λh. [h, 0]))` | ✗, as R3 |
| s3 | `[null, 2] map(coalesce[␣, 0])` | `map(λh. coalesce([h, 0]))` | `[0,2]` ✓ |
| s5 | `ns map(max-of[␣ + 1, 0])` | `map(λh. max-of([h + 1, 0]))` | `[4,0,5]` ✓ |
| s6 | `ns map(max-of[␣0, neg(␣0)])` | `map(λh. max-of([h, neg(h)]))` | `[3,1,4]` ✓ (abs) |
| s7 | `ns map(cond[␣ > 0 => :pos, :neg])` | `map(λh. cond([h > 0 => :pos, :neg]))` | `["pos","neg","pos"]` ✓ |
| s9 | `ns map(cond[␣0 > 0 => :pos, ␣0 < 0 => :neg, :zero])` | one parameter, used twice | `["pos","neg","pos"]` ✓ |
| x3 | `ns map(sum[␣, 1] neg)` | `map(λh. neg(sum([h, 1])))` | `[-4,0,-5]` ✓ |
| x5 | `ns map(count[␣] + 0)` | `map(λh. count([h]) + 0)` | `[1,1,1]` ✓ |
| x6 | `ns map(max-of[␣, 0] * 10)` | `map(λh. max-of([h, 0]) * 10)` | `[30,0,40]` ✓ |
| w5 | `ks map([␣0, lookup(␣0, cfg)])` | unchanged | ✓ |
| k1 | `[1.5, 2.2] map(⌈ ␣ ⌉)` | `map(λh. ⌈⌉([h]))` | `[2.0,3.0]` ✓ |
| k2 | `[1.5, 2.2] map(⌈ (␣ + 1) ⌉)` | `map(λh. ⌈⌉([h + 1]))` | `[3.0,4.0]` ✓ |

As declarations **[spike]**, a juxtaposed call gives point-free definitions:

```eu,notest
clamp: max-of[␣, 0]                            # λh. max-of([h, 0])
sign: cond[␣0 > 0 => :pos, ␣0 < 0 => :neg, :zero]
pair: [␣0, ␣0 * 2]                             # a list literal: λh. [h, h * 2]
r: [3, 0, -2] map(sign)                        # ["pos", "zero", "neg"]
```

The usual limits still hold, unchanged in kind **[spike]**:

- *Two calls deep.* `ns map(neg(sum[␣, 1]))` binds at `neg`'s argument, giving
  `neg(λh. sum([h, 1]))`. That is the same limit as `neg(lookup(␣, cfg))`.
  The pipeline spelling `sum[␣, 1] neg` works (x3).
- *Two bare holes.* `max-of[␣, neg(␣)]` is a two-parameter function, as is
  `max(␣, neg(␣))`. Use `␣0` (s6).
- *An inner list literal still binds.* `foldr(block[[␣, ␣]], {}, ks)` is
  `block([λ(a, b). [a, b]])`, so round 2's loss w06 stays a loss.
- *The pipeline spelling of the same call differs.* `ns map([␣, 0] max-of)` is
  `max-of(λh. [h, 0])` (x9), because `[␣, 0]` there is a list literal. This is
  round 2's known R3 cost (`[␣, 1] ++ ␣`), not a new one.

The divergence between `f[␣]` and `f([␣])` is deliberate. It makes each
spelling say one thing: `f[…]` is a call with a list, and `f([…])` with a
hole in the list passes a list-building function, as in `map([␣0, f(␣0)])`. The juxtaposed form is house
style for the first, and the second only makes sense for a function-taking
`f`. The costs:

- "`f[x]` is sugar for `f([x])`" (agent reference, the parser comments, the
  tree-sitter grammar) gains an exception: "except that a hole inside binds
  outside the call".
- Rewriting one spelling as the other changes meaning when a hole is inside.
  The formatter never does it. Any future style fixer that rewrites `f([…])`
  as `f[…]` must skip lists with holes. Where `f` declares a type, the checker
  catches the slip: `ns map(sum([␣, 1]))` warns "expected a → b, found number",
  and `ns map(sum[␣, 1])` is clean **[spike]**.
- The core must carry the distinction. Today it does not (§2.1). The spike
  records the smids of juxtaposed lists in a side table. An implementation
  would mark the `ArgTuple` or the list in desugar instead.

### Option C: a list holding only a hole is not a scope

As a lone call argument lets its hole out, so would `[␣]`, in either
spelling. `f[␣]` = `f([␣])` = `λh. f([h])`.

| # | Expression | R3 + C |
|---|---|---|
| q1, q2 | `count[␣]`, `count([␣])` | `λh. count([h])` ✓ both |
| q3 | `ns map([␣])` | `λh. map([h], ns)` ✗: wrapping each element now needs a helper |
| x8 | `ns map([␣] ++ [0])` | `map(λh. [h] ++ [0])` ✓ (✗ under R3) |
| s1 | `ns map(max-of[␣, 0])` | `max-of(λh. [h, 0])` ✗, as R3 |

- For: the three forms read alike for the single-element case, and `f[x]`
  stays exact sugar.
- Against: it fixes only `[␣]`, which is rare. Any list with more in it, which
  is the useful case (`max-of[␣, 0]`, `cond[…]`), still binds. It also adds a
  special case that changes `map([␣])`.

### Option D: a list that is a whole call argument is call syntax

Option B for both spellings: wherever a list literal is the whole of a call
argument, it does not bind. `f[␣, 0]` = `f([␣, 0])` = `λh. f([h, 0])`.

- For: the three forms agree, and `f[x]` stays exact sugar.
- Against: `map([␣0, lookup(␣0, cfg)])` (w05, w29) loses its scope. The list
  is `map`'s whole argument, so the hole escapes `map` and the result is
  `λh. map([h, lookup(h, cfg)], ks)`. Those two examples were R3's reason for
  making the list literal a container (round 2 §3). Option D loses them, as
  R1 and R2 do, though by a different route. **[spike]**: `ns map(max-of([␣, 0]))` gives `[3,0,4]`, but
  w5 fails with "tried to call a list as a function", and so does
  `ns map([␣])`, which becomes `λh. map([h], ns)`.

### Comparison

| | `f(␣)` | `f[␣, x]` | `f([␣, x])` | `map([␣0, g(␣0)])` | `f[x]` ≡ `f([x])` |
|---|---|---|---|---|---|
| A (R3 as written) | `λh. f(h)` | `f(λh. [h, x])` ✗ | `f(λh. [h, x])` | ✓ | yes |
| **B (recommended)** | `λh. f(h)` | `λh. f([h, x])` ✓ | `f(λh. [h, x])` | ✓ | no, with holes |
| C | `λh. f(h)` | `f(λh. [h, x])` ✗ | `f(λh. [h, x])` | ✓ | yes |
| D | `λh. f(h)` | `λh. f([h, x])` ✓ | `λh. f([h, x])` | ✗ | yes |

## 5. Blocks: `f{␣}` and `f({␣})`

A block field is a declaration, and under every rule a declaration body bounds
its holes. A lone hole as a field body is an error. **[spike]**, the same under
A, B, C and D:

| Expression | Result |
|---|---|
| `ns map(f{x: ␣})`, `ns map(f({x: ␣}))` | error: "a hole must be part of a larger expression" (today with `_`: "anonymous function parameter ('_') is out of scope" [ran]) |
| `ns map(ap{x: ␣ + 1})`, `ns map(ap({x: ␣ + 1}))` | `ap({x: λh. h + 1})`: the field is the function |

So option B is not extended to `f{…}`: `f{…}` stays exact sugar for `f({…})`.
The asymmetry with `f[…]` comes from the declaration boundary, not from the
brackets. A list item is an expression, so a hole in it can bind outside. A
field is a declaration, and a hole never crosses one. Building a record from
each element stays block-anaphor territory (`{ k: • }.(…)`), as round 2 §5.3
found.

## 6. Recommendation and the amended rule

**Adopt option B.** R3's wording gains one clause:

> **R3 (amended).** A hole binds to the nearest enclosing call argument, list
> literal or declaration body that holds more than the hole. Parentheses only
> group. **The brackets of a juxtaposed call `f[…]`, and of a bracket pair,
> are call syntax, not a list literal: a hole inside them binds round the
> call.**

The three forms then read:

- `f(␣)` is `λh. f(h)`, bound round the call.
- `f[␣]` is `λh. f([h])`, bound round the call.
- `f([␣])` is `f(λh. [h])`: the list literal binds.

`f{␣}` is an error, and `f{x: ␣ + 1}` is `f({x: λh. h + 1})`, unchanged.

**Changes to round 2's owner decisions (§9):**

- **Decision 2 (scope rule):** [R3, amended as above]. Previously [R3].
- **New decision 2a: may `f[…]` stop being exact sugar for `f([…])` where a
  hole is inside?** [yes, option B]. The alternatives are A (keep exact sugar
  and accept that `f[␣ …]` never works), C or D (§4).

Decisions 1 and 3 to 9 are unchanged. The round-2 summary count is unchanged
(28 of 32 under R3). One round-2 interaction changes: `cond[␣ > 0 => …]` in
§5.6 now works.

## Appendix A: the spike, extended

`2026-12-11-hole-round-2/spike.patch` now applies to `master` `326592a`. It
adds the following to round 2's spike. With the new switches off, it behaves
exactly as round 2's.

- `EU_HOLE_RULE=jux-call` (option B). The desugarer records the smid of each
  list written as `f[…]` (`mark_juxtaposed_list`). The cooker cooks that list's
  items as R3 list items, without binding, so their holes stay pending for the
  container round the call. A bracket pair's soup is likewise cooked without
  binding.
- `EU_HOLE_RULE=singleton-list` (option C). A list holding only a hole lets
  it escape. So does an argument that is such a list.
- `EU_HOLE_RULE=whole-arg-list` (option D). A list literal that is the whole
  of a call argument is cooked as for `jux-call`, in either spelling. It does
  not cover bracket pairs.

Each switch goes on top of `parens-transparent,list-container` (R3).
With `parens-transparent,list-container,jux-call`, the full harness suite
passes on the spike: `cargo test --release --test harness_test` gave 947
passed, 0 failed. Nothing in existing code is read differently, since no
existing code puts a hole in these forms. The new switches are read only in
the cooker. The one change that is not behind a switch is the desugarer's
smid side table, which nothing reads unless `jux-call` is on.

To reproduce, from the repository root on a scratch branch:

```sh
D=docs/superpowers/reports/2026-12-11-hole-round-2
git apply $D/spike.patch && cargo build --release
R3=parens-transparent,list-container
for V in "" ,jux-call ,singleton-list ,whole-arg-list; do
  EU_HOLE_RULE=$R3$V COOK=1 python3 $D/runcases.py $D/cases/forms.txt target/release/eu
done
# today, with `_` in place of the hole, on master:
python3 $D/runcases.py $D/cases/forms-underscore.txt target/release/eu
```
