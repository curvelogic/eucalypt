# The hole placeholder in depth: design study, round 2

> **Superseded:** [round 3](2026-12-14-hole-round-3.md) (2026-12-14) replaces this report's recommendation and decisions.

Date: 2026-12-11. Status: **study only, nothing here is a language change.**
The direction is pencilled in for **0.17.0**. This continues
[round 1](2026-12-09-bind-final-parameter.md), which compared the options for
binding a function's final parameter and recommended a new placeholder, the
*hole*. This round answers three requests: more examples, how the hole
interacts with sections and the other anaphora, and other glyphs, especially
underscore-like ones.

> **Updated 2026-12-14** to state the current position on its own. It now
> includes the conclusions of the
> [addendum on `f(␣)`, `f[␣]` and `f([␣])`](2026-12-13-hole-three-forms.md):
> the brackets of a juxtaposed call `f[…]`, and of a bracket pair, are call
> syntax (option B). That adds one clause to R3 (§3), a section on the call
> forms (§3.1), a corrected `cond[…]` example (§5.6) and decision 2a (§9).
> The addendum keeps the evidence: the parse and desugaring of each form, the
> four options considered, and the full case results. The examples are now
> written with `␣`, the recommended glyph.

**Labels.** **[ran]**: run on a release build of `master` at `6c6b52d`, which
includes #1387 (sections are always closed), under `timeout`. **[pre]**: run
on `master` just before #1387 (`7c9b74e`). **[spike]**: run on the round-2
prototype (Appendix A). Every **[spike]** result was re-run on 2026-12-14 on
the spike applied to `master` `114a532`, with R3 including the `f[…]` clause.
Only the `cond[…]` results changed (§5.6); the 32 worked examples, the
interaction cases and the checker output are identical with and without the
clause. **[proposed]**: not runnable. The examples are written
with `␣`, the glyph §8 recommends (round 1 used `◇`; the spike accepts both,
so results do not depend on the glyph). Desugared meanings use `λ` and come from
`eu dump cooked` unless marked otherwise.

## Contents

1. Summary
2. Round 1 re-checked against today's `master`
3. The rule, restated, and three variants
4. Worked examples from real code (32)
5. Interactions
6. The type checker
7. Error messages
8. Glyph survey
9. Revised decisions for the owner
- Appendix A: the round-2 spike
- Appendix B: reproducing

## 1. Summary

- Of 32 worked examples from the prelude, `lib/`, the harness, the Advent of
  Code material and the guides, the hole gives the same result as today's
  idiom in 24 under round 1's rule, and in 28 under the rule recommended here
  (§3, variant R3). In 19 of those 28 it removes a helper, a flip or a
  pseudo-lambda. In the other 9 it is no better than what exists: `_`
  already works, or a section or flipped variant reads better.
- **Four examples cannot be written with a hole under any rule.** In each,
  the parameter must cross two argument boundaries: `if(␣ > 0, …)` inside a
  `map`, `->␣` inside `update-nth` inside a `map`, `ys map(f(␣))` inside a
  `mapcat`, and a hole in a nested list. These stay as named helpers or
  pseudo-lambdas. Round 1's "two calls deep" limit is the general form, not a
  corner case.
- **Sections.** After #1387 a section is always a closed function. The hole
  works with it: a section inside a hole's scope is just a value
  (`map(␣ filter(> 1) count)`). The one clash is a hole and a section gap
  bound by the same expression (`(␣ +)`, `(+ ␣)`, `-> ␣` is *not* one, see
  §5.1). The spike makes that an error.
- **`_`.** The two mechanisms are independent. The spike rejects a hole and an
  `_` bound by the same expression (`_ + lookup(␣, cfg)`), and allows them in
  different scopes (`map(␣ map(_ * 10))`).
- **The not-null trick is no longer needed for scope.** `filter(count(␣) >= 4)`
  works on its own, and `␣0✓ && count(␣0) >= 4` keeps a null guard where one is
  wanted.
- **Recommended rule change (R3).** A hole binds to the nearest enclosing call
  argument, **list literal** or declaration body that holds more than the
  hole. **Parentheses only group**, and **the brackets of a juxtaposed call
  `f[…]` or a bracket pair are call syntax, not a list literal.** This fixes
  four of round 1's misses, `(␣ ∈ keys) not` and `[␣0, f(␣0)]` among them.
  Its only loss is `(␣ = :x) ∘ f`, which the section `(= :x) ∘ f` already
  covers.
- **The three call forms (§3.1).** `f(␣)` is `λh. f(h)`, and `f[␣]` is
  `λh. f([h])`: in both the hole binds round the call. `f([␣])` is
  `f(λh. [h])`: the list literal binds. So `ns map(max-of[␣, 0])` and
  `ns map(cond[␣ > 0 => :pos, :neg])` work. `f[…]` stops being exact sugar
  for `f([…])` when a hole is inside, which is decision 2a. `f{…}` is
  unchanged: a field is a declaration, and a hole never crosses one.
- **Glyph.** Recommended: `␣` (U+2423 OPEN BOX, the "visible blank"). It is
  underscore-shaped but cannot be mistaken for `_`, `␣0` reads well, and the
  spike lexes it. Runner-up: `◇`. Rejected: `‗`, `＿` and `_̲` (confusable or
  broken), `__` (already a legal identifier, and `__0` is one stroke from
  `_0`), and `?` (an identifier character, as in `nil?`).

## 2. Round 1 re-checked against today's `master`

Every round-1 **[ran]** example was run again on `6c6b52d`. All results and
error texts are unchanged: the today idioms in round 1 §3 (16 targets), the
user-land `⊸` prototype (§4.1, including the `lookup-or ⊸ counts ⊸ 0`
failure and the precedence error with `⊸⊸`), the `bind-last3` warnings
(§4.2), the `lookup(_, cfg)` error with its note (§1), and the two
subsumption examples in §2. The round-1 hole examples (§4.4) give the same
results on the round-2 spike.

What #1387 did change is round 1's *description* of the mechanism. Two
sentences in round 1 §2 no longer hold, and round 1 now carries a note at
each:

- "If the flag is off and the soup has a naked anaphor, this soup becomes the
  lambda." It now takes a naked **explicit** anaphor (`_`, `_0`). A soup with
  only section gaps becomes a closed lambda over those gaps, and is cooked as
  if at top level (`cook_section_soup`).
- "Section gaps count as naked anaphora, so `(+)` inside an expression can
  also change what is subsumed." No longer true. A section neither subsumes
  nor is subsumed.

Four programs that #1387 changed, before and after:

| Program | [pre] | [ran] (after #1387) |
|---|---|---|
| `[ys, ys] map(_ map(+ 1))` | mixed-anaphora error | `[[2,3,4],[2,3,4]]`: `map(λa. map(λb. b + 1, a))` |
| `[ys] map(filter(_ > 1, ys) ++)` | mixed-anaphora error | `[[2,3,1,2,3]]`: `map(λr. filter(λa. a > 1, ys) ++ r)` |
| `ns map(_ + count(filter(> 1, ys)))` | mixed-anaphora error | `[5,1,6]` |
| `[[1], [2]] map([0, (+ 1)] ‖) map(count)` | runtime error: the inner section's gap joined the outer lambda | `[2,2]`: `λr. [0, λa. a + 1] ‖ r` |

(`ys` is `[1, 2, 3]` and `ns` is `[3, -1, 4]` throughout.) So #1387 already
removed sections from subsumption. Subsumption now concerns only explicit
`_`, which makes round 1's step 3 (retire subsumption) smaller.

## 3. The rule, restated, and three variants

Round 1's rule:

> **R1.** A hole belongs to the smallest enclosing *container* that holds more
> than the hole. Containers: a parenthesised group, a call argument, a list
> item, a declaration body.

Round 2 tried two changes to the set of containers. The spike has both behind
a switch (Appendix A).

> **R2 (parentheses only group).** As R1, but a parenthesised group is not a
> container.
>
> **R3 (recommended).** As R2, and a **list literal** is the container rather
> than each item. Containers: a call argument, a list literal, a declaration
> body. A hole never crosses a declaration, and never needs parentheses
> around it to be scoped. **The brackets of a juxtaposed call `f[…]`, and of
> a bracket pair (`⌈ … ⌉`), are call syntax, not a list literal: a hole
> inside them binds round the call.**
>
> In one sentence: a hole binds to the nearest enclosing call argument, list
> literal or declaration body that holds more than the hole; parentheses only
> group, and `f[…]` is a call, not a list.

The last clause (option B) comes from the
[addendum](2026-12-13-hole-three-forms.md#4-the-coherent-options). Without it,
a hole in `f[…]` would always bind at the list, which is never useful (§3.1).
R1 and R2 have the same defect: under every rule without the clause,
`f[␣]` and `f([␣])` mean the same.

Effect on the examples in this report **[spike]**:

| Example | R1 | R2 | R3 |
|---|---|---|---|
| `ks filter((␣ ∈ keys) not)` (§4, w10) | ✗ binds inside `( )` | ✓ | ✓ |
| `filter(via(␣0) < (dist dict.get-or(␣0, 100)))` (w22) | ✗ | ✓ | ✓ |
| `zip-with((␣ + ␣) / 2, xs, ys)` | ✗ `(λab. a+b) / 2` | ✓ `λab. (a+b)/2` | ✓ |
| `ns map((␣ * 2) + 1)` | ✗ | ✓ `[7,-1,9]` | ✓ |
| `ks map([␣0, lookup(␣0, cfg)])` (w05) | ✗ | ✗ | ✓ `[["host","h"],["port",80]]` |
| `[1, 2] map([␣0, beams dict.get-or(␣0, 0)])` (w29) | ✗ | ✗ | ✓ |
| `tags filter((␣ = :quux) ∘ lookup(:tag))` | ✓ | ✗ `λh. (h = :quux) ∘ …` | ✗ |
| `ns map([␣ + 1, ␣ * 2])` (list of two functions) | ✓ | ✓ | ✗ one 2-parameter function |
| `ns map(max-of[␣, 0])` (§3.1) | ✗ `max-of(λh. [h, 0])` | ✗ | ✓ `[3,0,4]` |
| `ns map(cond[␣ > 0 => :pos, :neg])` (§5.6) | ✗ | ✗ | ✓ `["pos","neg","pos"]` |

Why R3:

- **The delimiters are the punctuation people already read as delimiters:**
  the comma and parentheses of a call, the brackets of a list, the colon of a
  declaration. Grouping parentheses never change a hole's meaning, so adding
  them for clarity is always safe. Under R1, `(␣ ∈ keys) not` and
  `␣ ∈ keys not` differ.
- **It separates the hole from `_` cleanly.** For `_` and sections,
  parentheses delimit. For holes, they do not. Under R1 the two rules overlap
  enough to be confused.
- **Building a pair or a row from each element is common.** The prelude does
  it twice with pseudo-lambdas (`map({k: •}.[k, f(k)])`), and Advent of Code
  day 7 with a helper. R3 is the only rule that covers it.
- **Its losses are covered.** `(␣ = :x) ∘ f` is `(= :x) ∘ f`, or `_` as today.
  A list of functions is `[+ 1, * 2]` with sections, which stay closed.

R3's cost: `[␣, 1] ++ ␣` binds its first hole at the list (`(λa. [a, 1]) ++ b`)
**[spike]**. That is the same "smallest container" surprise as round 1's,
moved from parentheses to brackets. The same cost shows in the pipeline
spelling of a list call: `ns map([␣, 0] max-of)` is `map(max-of(λh. [h, 0]))`,
because `[␣, 0]` there is a list literal, while `ns map(max-of[␣, 0])` works.

Under every rule:

- **A lone hole is never a function by itself.** `f(␣, x)` binds one level
  out, to `λa. f(a, x)`. That is the bind-last case, at any arity and any
  position.
- **A lone hole as a whole declaration body is an error** (`a: ␣`,
  `f(x): ␣`, `{ x: ␣ }`) **[spike]**: "a hole must be part of a larger
  expression".
- **Holes do not subsume.** Whether a hole binds somewhere depends only on
  the syntax around that hole.

### 3.1 Calls with a hole: `f(␣)`, `f[␣]`, `f([␣])` and `f{␣}`

Today `f[x]` is exact sugar for `f([x])`: the parser builds the same tree for
both, apart from the kind of the opening token, and the desugarer never reads
that token ([addendum §2](2026-12-13-hole-three-forms.md#2-what-each-form-means-today)).
`f{x}` is likewise `f({x})`. Under R3 the four forms read as follows
**[spike]**, with `ns` as `[3, -1, 4]` and `neg(x): 0 - x`:

| Form | Desugars to | Example | Result |
|---|---|---|---|
| `f(␣)`: the hole is the whole argument | `λh. f(h)` | `ns map(neg(␣))` | `[-3,1,-4]` |
| `f[␣]`, `f[␣, x]`: call syntax | `λh. f([h])`, `λh. f([h, x])` | `ns map(max-of[␣, 0])` | `[3,0,4]` |
| `f([␣])`, `f([␣, x])`: a list literal | `f(λh. [h])`, `f(λh. [h, x])` | `ks map([␣0, lookup(␣0, cfg)])` | `[["host","h"],["port",80]]` |
| `f{x: ␣}`, `f({x: ␣})` | error: "a hole must be part of a larger expression" | | |
| `f{x: ␣ + 1}`, `f({x: ␣ + 1})` | `f({x: λh. h + 1})`: the field is the function | | |

- **`f(␣)` and `f[␣]` both bind round the call.** In `f[…]` the brackets
  write the call's argument list, so neither the list nor its items bind:
  a hole binds where it would if the list's contents were written in place.
  `ns map(count[␣])` is `map(λh. count([h]))`, giving `[1,1,1]`, and
  `ns map(max-of[␣ + 1, 0])` is `map(λh. max-of([h + 1, 0]))`, giving
  `[4,0,5]`.
- **`f([␣])` passes a function.** The list literal binds, as everywhere else
  under R3, so `f([␣, x])` gives `f` the function `λh. [h, x]`. That is
  what `map([␣0, f(␣0)])` wants. For a list-taking `f` it is a mistake:
  `ns map(max-of([␣, 0]))` fails. Where `f` declares a type, the checker
  catches it: `ns map(sum([␣, 1]))` warns "expected a → b, found number".
- **Bracket pairs are calls with a list argument**, and are treated as
  `f[…]`: `[1.5, 2.2] map(⌈ ␣ ⌉)` is `map(λh. ⌈⌉([h]))`, giving `[2.0,3.0]`.
- **Blocks are not changed.** A field is a declaration, and a hole never
  crosses one, so the brackets make no difference: `f{…}` stays exact sugar
  for `f({…})`. Building a record from each element stays with `•` (§5.3).
- **As declarations,** a juxtaposed call gives point-free definitions:
  `clamp: max-of[␣, 0]` is `λh. max-of([h, 0])`, and
  `sign: cond[␣0 > 0 => :pos, ␣0 < 0 => :neg, :zero]` maps `[3, 0, -2]` to
  `["pos","zero","neg"]`.

The usual limits are unchanged in kind. Two calls deep still binds too low:
`ns map(neg(sum[␣, 1]))` is `map(neg(λh. sum([h, 1])))`, while the pipeline
`ns map(sum[␣, 1] neg)` works. Two bare holes are two parameters
(`max-of[␣, neg(␣)]`), so reuse needs `␣0`. A list literal inside the call
still binds (`block[[␣, ␣]]`, w06).

The cost is that `f[x]` is no longer exact sugar for `f([x])` when a hole is
inside, so rewriting one spelling as the other changes meaning. The
formatter never does that. The agent reference, the parser comments and the
tree-sitter grammar, which describe `f[x]` as sugar, gain one exception. The
core must also carry the distinction, which it does not today: the spike
records juxtaposed lists in a side table, and an implementation would mark
the list in desugar. The addendum
([§4](2026-12-13-hole-three-forms.md#4-the-coherent-options)) compares this
with the alternatives: keep exact sugar and accept that `f[␣ …]` never works
(A), let only a list holding nothing but a hole through (C), or make any list
that is a whole argument call syntax in both spellings (D), which loses
`map([␣0, f(␣0)])`.

## 4. Worked examples from real code

Each row has three parts: the site, today's code (miniaturised but keeping
its shape) and the hole version. Results are **[ran]** for today and
**[spike]** for the hole, with identical data. The files are in
`2026-12-11-hole-round-2/worked/`. ✓ means the same result under R1 and R3.
R3 means it works only under R3. ✗ means no rule works. "=" means the hole is
no better than today.

### 4.1 Wins: a helper, flip or pseudo-lambda goes away

| # | Site | Today | Hole | Desugars to |
|---|---|---|---|---|
| w01 | `lib/prelude.eu:2744` (`matches-v`) | `{ m(p): line str.matches?(p) }.(pats filter(m))` | `pats filter(line str.matches?(␣))` | `filter(λh. str.matches?(h, line))` ✓ |
| w02 | `lib/prelude.eu:2808-2813` (`has-key`) | `{ has-key(k, [ek, ev]): ek = k }.(defs filter(has-key(key)))` | `defs filter(first(␣) = key)` | `filter(λh. first(h) = key)` ✓ |
| w07 | `lib/prelude.eu:2424` (`dict.get-in`) | `ks map(dict.get-in-or(d, "?"))` | `ks map(d dict.get-or(␣, "?"))` | `map(λh. dict.get-or(h, "?", d))` ✓ |
| w08 | `lib/prelude.eu:449` (`lookup-or-in`) | `map(lookup-or-in(counts) flip @ 0)` | `map(counts lookup-or(␣, 0))` | `map(λh. lookup-or(h, 0, counts))` ✓ |
| w09 | `lib/prelude.eu:460` (`lookup-across`) | `{ f(b, acc): lookup-or(:b, acc, b) }.(foldr(f, 0, bs))` | `foldr(lookup-or(:b, ␣1, ␣0), 0, bs)` | `foldr(λ(h0, h1). lookup-or(:b, h1, h0), …)` ✓ (`_1`, `_0` there are two identity-like lambdas today) |
| w11 | `lib/contract.eu:164` (`branch-ok?`) | `{ branch-ok?(b): (b lookup-or(:x, null)) = null }.(ts any(branch-ok?))` | `ts any(lookup-or(:x, null, ␣) = null)` | `any(λh. lookup-or(:x, null, h) = null)` ✓ |
| w12 | `lib/markup.eu:20,27` (`is-id?`) | `frags filter(complement(is-id?))` + helper | `frags filter(head(␣) != "#")` | ✓ |
| w13 | `lib/lens.eu:8` | `map({ nv: • }.(cfg alter-value(:port, nv)))` | `map(cfg alter-value(:port, ␣))` | `map(λh. alter-value(:port, h, cfg))` ✓ |
| w16 | `examples/aoc25/day06.eu:65,68` (`op-column?`) | `range(0, 3) filter(op-column?)` + helper | `range(0, 3) filter(vec.nth(␣, op-row) != space)` | ✓ (`vec.nth(_, op-row)` is the identity today) |
| w17 | `examples/aoc25/day08.eu:98,107` (`near?`) | `pts take-while(near?(1, h))` + 3-arg helper | `pts take-while(first(␣) - first(h) <= 1)` | ✓ |
| w20 | `docs/guide/advent-of-code.md:495-500` (`begins?`) | `patterns filter(begins?(design))` + helper | `patterns filter(design str.starts-with?(␣))` | `filter(λh. str.starts-with?(h, design))` ✓ |
| w21 | `docs/guide/advent-of-code.md:428-431` (`add`) | `foldl(add(10), dict.empty)` + 3-arg helper | `foldl(␣ dict.update-strict(␣, + 10, 0), dict.empty)` | `foldl(λ(acc, y). dict.update-strict(y, λa. a + 10, 0, acc), …)` ✓; the section stays closed |
| w23 | `tests/harness/099_expression_anaphora.eu:57` | `[1, 5] map(_0 + max(_0, 3))` | `map(␣0 + max(␣0, 3))` | ✓; also `map(max(␣, 3))`, where `max(_, 3)` is error fixture 384 |
| w27 | `docs/guide/functions-and-combinators.md:505` | `with-tags: flip(merge)({ tags: [:a] })` | `with-tags: merge(␣, { tags: [:a] })` | the declaration body is the scope: `λh. merge(h, {…})` ✓ |
| w33 | round 1 / `lookup-in` docs | `map(lookup-in(cfg) ; str.to-upper)` | `map(lookup(␣, cfg) str.to-upper)` | ✓ |
| w05 | `lib/prelude.eu:2095` (`map-as-block`) | `map({k: •}.[k, lookup(k, cfg)]) block` | `map([␣0, lookup(␣0, cfg)]) block` | R3 only: `map(λh. [h, lookup(h, cfg)])` |
| w29 | `examples/aoc25/day07.eu:38` (`entering`) | `map(entering(beams))` + helper | `map([␣0, beams dict.get-or(␣0, 0)])` | R3 only |
| w10 | `lib/contract.eu:156` (`surplus?`) | `filter(∉ spec-keys)` (helper in the source) | `filter((␣ ∈ spec-keys) not)` | R2/R3 only, and the section is better anyway |
| w22 | `docs/guide/dicts.md:171` (`better?`) | `filter(better?(dist))` + helper | `filter(via(␣0) < (dist dict.get-or(␣0, 100)))` | R2/R3 only; under R1 the inner `( )` binds |

The pipeline spelling `cfg lookup(␣)` (that is, `λk. lookup(k, cfg)`) turns
out to be the most readable bind-last form (w07, w08, w20). The lone hole
escapes its argument, and the catenation supplies the subject.

### 4.2 Neutral: `_`, a section or a flipped variant is as good or better

| # | Site | Today | Hole |
|---|---|---|---|
| w15 | `examples/aoc25/day02.eu:50,53` | `filter(dvsr % _ = 0)` (`_` already works; the source has a helper) | `filter(dvsr % ␣ = 0)` |
| w19 | `examples/aoc25/day10.eu:42` | `map(_ ∈ hit then(1, 0))` | `map(␣ ∈ hit then(1, 0))` |
| w24 | `tests/harness/047_xml_import.eu:12` | `filter(lookup(:tag) ; (= :quux))` | `filter(lookup(:tag, ␣) = :quux)` |
| w25 | `tests/harness/074_sets.eu:193` | `foldl(_0 set.add(_1), ∅, xs)` | `foldl(␣0 set.add(␣1), ∅, xs)` |
| w26 | `tests/harness/010_prelude.eu:251` | `update-nth(1, _ * 100)` | `update-nth(1, ␣ * 100)`: the argument holds more than the hole, so it binds there and is not ambiguous |
| w28 | `tests/harness/097_idiot_brackets.eu:12` | `lookups map(cfg _)` | `lookups map(␣(cfg))` |
| w30 | `lib/prelude.eu:1934` | `over-sliding-pairs(_1 - _0)` | `over-sliding-pairs(␣1 - ␣0)` |
| w31 | `lib/prelude.eu:1136` (`str.split-on`) | `map(str.split-on(","))` | `map(str.split(␣, ","))`: the flipped variant reads better |
| w18 | `examples/aoc25/day08.eu:130` | `map((vertices !! _) ; first)` | `map(vertices !! ␣ first)`; `map(first(vertices !! ␣))` binds too low |

### 4.3 Losses: no hole spelling works

All four fail under R1, R2 and R3 **[spike]**. Each needs its parameter to
cross two argument boundaries.

| # | Site | Today (works) | Hole attempt | What the hole does |
|---|---|---|---|---|
| w04 | `lib/prelude.eu:1741` (`cross`) | `xs mapcat({x: •}.(ys map(f(x))))` | `xs mapcat(ys map(f(␣)))` | binds at `map`'s argument: `ys map(λh. f(h))`, so `mapcat` gets a list, not a function |
| w06 | `lib/prelude.eu:2203` (`tongue`) | `foldr({k: • e: •}.([[k, e]] block), v, ks)` | `foldr([[␣, ␣]] block, v, ks)` | the inner list (R3) or outer item (R1) binds: `[λab. [a, b]] block` |
| w14 | `lib/lens.eu:62` | `map({ nv: • }.(data update-nth(0, -> nv)))` | `map(data update-nth(0, -> ␣))` | `->` is a prefix operator, so `-> ␣` binds at its argument: `update-nth(0, λh. ->h)` |
| w32 | constructed | `map(_ > 0 then(:pos, :neg))` | `map(if(␣ > 0, :pos, :neg))` | `if(λh. h > 0, …)`; the checker warns (§6). Spell it with `then`, as house style says anyway |

Pseudo-lambdas (`{x: •}.(…)`) therefore remain the general fallback. A
lambda bracket (round 1 §4.5) would cover all four, at the cost of one more
construct. It is a possible later extension, and is not recommended for
0.17.0.

### 4.4 Summary count

| | R1 | R3 |
|---|---|---|
| Same result as today | 24 / 32 | 28 / 32 |
| Wins (helper, flip or pseudo-lambda removed) | 15 | 19 |
| Neutral | 9 | 9 |
| No hole spelling | 8 (incl. w05, w10, w22, w29) | 4 |

(w10 is counted as a win under R3, although the section `∉ spec-keys` reads
better still.)

## 5. Interactions

Each subsection gives a rule, then examples. Holes cook to ordinary `Lam`s
before anything downstream sees them, so verification, inlining, STG and the
engine are unaffected.

### 5.1 Operator sections

**Rule.** A hole is an operand. It fills the place it occupies, so
`(␣ + 1)` has no gap and is not a section. A section is a closed function, as
#1387 made it. Inside a hole's scope it is just a value. **One expression may
not bind both a hole and a section gap**: that is an error.

| Expression | Result | Meaning |
|---|---|---|
| `ns map(␣ + 1)` | `[4,0,5]` [spike] | `map(λh. h + 1)`, the same as `map(+ 1)` |
| `ns map((␣ + 1))` | `[4,0,5]` [spike] | the same under every rule |
| `ns map((␣ +))` | error [spike] | a hole and a section gap in one expression |
| `ns map((+ ␣))` | error [spike] | the same |
| `ns map(+ lookup(␣, counts))` | error [spike] | the hole escapes `lookup`'s argument into the section's soup |
| `[ys] map(␣ filter(> 1) count)` | `[2]` [spike] | `map(λh. count(filter(λa. a > 1, h)))`: section inside hole scope |
| `[1, 2] map(take(␣, ys) map(* 10))` | `[[10],[10,20]]` [spike] | the same pattern |
| `ks map(lookup(␣, cfg) (str.of ; str.to-upper))` | `["H","80"]` [spike] | a composition in parentheses is a value |
| `ns map(+ (␣ * 2))` | type error (R1) [spike] | the section over `λh. h * 2`. Under R3 the hole reaches the section's soup: the mixing error |

Without the error, `(␣ +)` would be `λh. λg. h + g` and `(+ ␣)` would be
`λh. λg. g + h`. Both are well-defined, but the parameter order of the second
surprises, and `(+)` and `␣ + ␣` already say both. The error message should
suggest `␣ + ␣`.

**Before #1387.** The hole never took part in subsumption, in round 1's spike
either. What #1387 changed is the `_` and section machinery *around* a hole:
`_ map(+ 1)` used to be a mixed-anaphora error, and now compiles (§2). So the
hole rule needs no change for #1387. One thing became clearer: before #1387,
"a section beside a hole" could also mean a section gap subsumed into an
enclosing `_` scope. Now a section is always bounded at its own soup, so the
mixing rule above is the only interaction.

### 5.2 `_`, `_0`/`_1` with holes

**Rule.** Independent mechanisms. **An expression that would bind both a hole
and an explicit anaphor is an error.** They may appear in different scopes.
Bare and numbered holes do not mix within one scope, like `_` and `_0`.

| Expression | Result [spike] |
|---|---|
| `ns map(␣ + _)` | error: a hole and an expression anaphor in the same expression |
| `ns map(_ + lookup(␣, counts))` | error (the hole escapes into the `_` soup) |
| `xs filter(_0✓ && count(␣) >= 4)` | error |
| `ns map(_ + (␣ * 2))` | R1: `λa. a + (λh. h * 2)`, type error. R3: error (mixing) |
| `[ys] map(␣ map(_ * 10))` | `[[10,20,30]]`: `map(λh. map(λa. a * 10, h))` |
| `[:a, :b] map(lookup(␣, counts) + count(filter(_ > 1, ys)))` | `[5,3]`: different scopes |
| `ns map(max(␣, 3) + max(_, 0))` | runtime error: the lone `_` is the identity, with today's note |
| `ns map(␣0 + max(␣, 3))` | error: bare and numbered holes mixed |
| `[1, 5] map(max(␣0, 3) + ␣0)` | `[4,10]` |

A hole and an `_` in different scopes are allowed but rarely read well. The
style guide should say "use one or the other in an expression".

### 5.3 Block anaphora `•` and string anaphora

**Rule.** No interaction. `•` belongs to its block, and a string with `{}`
is a function value. A block field is a declaration, so a hole in a field
binds at that field. **A hole inside interpolation braces should be an
error** [proposed]: `"{}"` already does that job.

| Expression | Result [spike] |
|---|---|
| `ks map(lookup(␣, cfg) "<{}>")` | `["<h>","<80>"]`: `λh. "<{}>"(lookup(h, cfg))` |
| `ks map({ k: •, v: lookup(␣, cfg) })` | `{k: "host"}` and so on: `v` is a function (`v: λh. …`) and is not rendered |
| `ks map({ k: • }.(lookup(k, cfg)))` | `["h",80]`: the pseudo-lambda, today |
| `names map("{␣}!")` | warning and error: the spike binds the hole inside the string (`JOIN([λh. STR(h), "!"])`) |

So a hole cannot build a record from each element (`{ k: ␣0 v: f(␣0) }`
makes `v` a function). That is `•` territory, and R3 covers the list form
(`[␣0, f(␣0)]`).

### 5.4 Catenation, pipelines and `.`

**Rule.** A hole is an atom to the shunting yard. Catenation and precedence
are unchanged, and so are their traps.

| Expression | Result [spike] | Meaning |
|---|---|---|
| `ks map(cfg lookup(␣))` | `["h",80]` | `λk. lookup(k, cfg)`: the pipeline form of bind-last |
| `ks map(␣ lookup-in(cfg) str.of)` | `["h","80"]` | a hole at the pipeline head is `_` in that position |
| `ns map(␣ max(0) min(3))` | `[3,0,3]` | |
| `get: ␣ str.of str.to-upper` | point-free definition | `λh. str.to-upper(str.of(h))` |
| `ks map(␣)` | error: calls `null` | `λf. map(f, ks)`, by the rule. **A documented trap** (`map(_)` is `map(identity)`) |
| `[cfg] map(␣.host)` | `["h"]` | `λh. h.host` |
| `ks map(cfg.␣)` | error: unresolved `.␣` | a lookup key is a name, not an expression. Use `cfg lookup(␣)` |
| `map(␣ lookup-in(counts) + 1)` | type error | `+` takes `lookup-in(counts)`, the usual catenation-precedence trap |

### 5.5 The not-null trick and other scope-extending idioms

**Rule.** None needed. A hole's scope never depends on another anaphor, so
nothing has to be placed at the top of an expression just to widen it.

| Today [ran] | Why it is there | Hole [spike] |
|---|---|---|
| `xs filter(_0✓ && count(_0) >= 4)` | the `✓` makes the expression anaphoric at top | `xs filter(count(␣) >= 4)` |
| same, null guard really wanted | | `mixed filter(␣0✓ && count(␣0) >= 4)`: `[[1,2,3,4]]` |
| `ns map(_0 * 0 + min(3, _0))` (harness 099) | `_0 * 0` exists only to widen scope | `ns map(min(3, ␣))` |
| `(_0 + _1) / 2` cannot be written (gotchas) | parentheses bound `_` | R1: still cannot. R2/R3: `zip-with((␣ + ␣) / 2, …)`, giving `[3,6]` |

### 5.6 Metadata, conditionals, lists, blocks and declarations

**Declarations and metadata.** A declaration body is a scope, so holes give
point-free definitions, and backtick metadata attaches as usual **[spike]**:

```eu,notest
` "Look a key up in `cfg`."
get: lookup(␣, cfg)              # get = `{doc: …} λh. lookup(h, cfg)
shout: ␣ str.of str.to-upper     # λh. str.to-upper(str.of(h))
r: [:host, :port] map(get ; shout)   # ["H", "80"]
```

A lone hole as a body, or as a block field, is an error, so a hole never
escapes a declaration. Metadata blocks are blocks, so the same applies
inside them.

**`then`, `if`, `when`, `cond`** **[spike]**:

| Expression | Result |
|---|---|
| `ns map(␣ > 0 then(:pos, :neg))` | `["pos","neg","pos"]` |
| `ns map(␣0 > 0 then(␣0, 0))` | `[3,0,4]` |
| `ns map(if(␣ > 0, :pos, :neg))` | ✗ `if(λh. h > 0, …)`, warned (§6) |
| `ns map(when(␣ > 0, * 10))` | `[30,-1,40]`: the predicate *is* the argument's lambda, which is what `when` wants |
| `ns map(␣ when(> 0, * 10))` | `[30,-1,40]` |
| `ns map(cond[␣ > 0 => :pos, :neg])` | `["pos","neg","pos"]`: `map(λh. cond([h > 0 => :pos, :neg]))`, since `cond[…]` is call syntax (§3.1). ✗ under R1 and R2, where the list binds |
| `ns map(cond[␣0 > 0 => :pos, ␣0 < 0 => :neg, :zero])` | `["pos","neg","pos"]`: one parameter, used twice |
| `ns map(cond([␣ > 0 => :pos, :neg]))` | ✗ `cond(λh. [h > 0 => …])`: a list literal binds |

So for a predicate argument (`when`, `filter`, `take-while`) the argument
scope is exactly right. For a condition inside `if` it is one level too low,
and the house style (`then` over `if`) avoids it. `cond[…]`, written as house
style asks, works, because its brackets are call syntax.

**Lists.** See §3. Under R3, `[␣0, f(␣0)]` builds a row, and `[␣ + 1, ␣ * 2]`
is one two-parameter function. Under R1 it is the reverse. A juxtaposed call
`f[…]` is not a list literal (§3.1).

## 6. The type checker

Holes cook to the same `Lam` nodes as `_`, so the checker treats them exactly
as it treats `_` lambdas. It infers the same types, and has the same blind
spots. `eu check` on the spike, `cases/tc.eu` **[spike]**:

```
warning: type mismatch calling 'map'
11 │ deep: [:host] map(str.to-upper(lookup(␣, cfg)))
   │                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ expected a → b, found string

warning: type mismatch calling 'map'
12 │ iff: [1, -1] map(if(␣ > 0, :pos, :neg))
   │                  ^^^^^^^^^^^^^^^^^^^^^ expected a → b, found :pos | :neg

warning: type mismatch calling 'filter'          (R1: the hole bound inside the parentheses)
13 │ notp: [:a] filter((␣ = :a) not)
   │                            ^^^ expected a → bool, found bool
```

What it catches: a hole bound **too low**, wherever the outer call has a
function type (`map`, `filter`, `foldl`, `any`, `when`). The usual symptom is
"expected a → b, found <the body's result type>".

What it does not catch [spike]:

- `[:a] map([␣0, lookup(␣0, counts)])` under R1, and `[1, 2] map(␣ * ␣)`
  (two holes, so a two-parameter function): no warning, runtime error.
- `avg2: (␣0 + ␣1) / 2` under R1: no warning. Dividing a function goes
  unflagged.
- A declared `type:` that disagrees with a hole definition (`get: lookup(␣, cfg)`
  declared `number → string`): no warning. The same is true today of
  `bad(k): lookup(k, cfg)` and `map(_ + 1)` [ran], so this is a checker
  limit, not a hole one.

A hole-aware note would turn the commonest warning into an explanation
[proposed]:

```
warning: type mismatch calling 'map': expected a → b, found string
  = note: the hole in 'lookup(␣, cfg)' made 'lookup(␣, cfg)' the function,
          not 'str.to-upper(…)': a hole binds to the nearest enclosing
          argument, list or declaration holding more than the hole
```

## 7. Error messages

From the spike, with the wording to refine:

| Situation | Message [spike] | Proposed note |
|---|---|---|
| `a: ␣`, `f(x): ␣`, `{ x: ␣ }` | `a hole must be part of a larger expression` | "a lone hole binds to the expression around it; a declaration body has nothing around it. For the identity use `identity`; for a block-valued function use `•`" |
| `(␣ +)`, `_ + f(␣)` | `a hole and an expression anaphor or section gap in the same expression` | "write both operands with holes (`␣ + ␣`), or use `_` throughout" |
| `␣0 + max(␣, 3)` | today's `mixed anaphora` text (the spike reuses it) | its own text: "numbered and unnumbered holes cannot be mixed" |
| a hole bound one level too low | the checker warning in §6 | the note in §6 |
| `"{␣}"` | none yet | [proposed] "a hole cannot appear in string interpolation: use `{}`" |

## 8. Glyph survey

### 8.1 Criteria and method

- **Lexing.** Eucalypt identifiers start with a letter, `_`, `$`, `?` or `•`,
  and continue with letters, digits, `_ $ ? ! - *` (`is_normal_start` and
  `is_normal_continuation` in `src/syntax/rowan/lex.rs`). Any other character
  in a Unicode symbol or punctuation category starts an **operator** name. So
  every non-ASCII candidate below is a legal operator name today, and
  reserving it is technically breaking. None appears in `lib/`, `tests/`,
  `docs/`, `examples/` or `editors/`. Numbering (`◇0`) needs the glyph to be
  a normal identifier start: as an operator, `◇0` lexes as `◇` then `0`.
- **Rendering.** Measured with `fc-list :charset=…` on the monospace fonts
  in this container (JetBrains Mono, DejaVu Sans Mono, Liberation Mono,
  FreeMono), and by rendering sample lines at 22px. **Not measured:** SF Mono,
  Menlo, Consolas, Fira Code, Cascadia. GitHub's code font stack is
  `ui-monospace, SFMono-Regular, SF Mono, Menlo, Consolas, Liberation Mono`.
  Menlo derives from DejaVu Sans Mono, so it probably covers what DejaVu does
  (inferred). A browser falls back to another font for a missing glyph, so
  the glyph shows but at a different width or weight.
- **Typing.** The Emacs mode has a Quail input method (`\**` → `•`,
  `\!!` → `✓`, in `editors/emacs/eucalypt-mode.el`). The VS Code extension
  has a symbol picker with the same chords (`editors/vscode/src/extension.ts`).
  Any glyph needs one new entry in each. A chord starting with a backslash
  avoids clashing with ordinary code.
- **Confusability** with `_`, and with each other at small sizes.

### 8.2 Candidates

| Glyph | Code point, category | Lexes today as | Covered (of JB / DejaVu / Liberation) | Confusable with `_` | Numbered | Verdict |
|---|---|---|---|---|---|---|
| `␣` | U+2423 OPEN BOX, So | operator | JB ✓, DejaVu ✓, Liberation ✗ | **no**: the upturned ends show at every size tried | `␣0` reads well | **recommended** |
| `◇` | U+25C7 WHITE DIAMOND, So | operator | JB ✓, DejaVu ✓, Liberation ✗ | no | `◇0` fine | **runner-up** |
| `‗` | U+2017 DOUBLE LOW LINE, Po | operator | JB ✗, DejaVu ✓, Liberation ✓ | **yes**: at normal size it reads as `_` | `‗0` reads as `_0` | reject |
| `＿` | U+FF3F FULLWIDTH LOW LINE, Pc | operator | none of the four | yes: as wide as `__` | | reject |
| `⎽` / `⎯` | U+23BD So / U+23AF Sm | operator | FreeMono only | `⎽` yes | | reject (coverage) |
| `_̲` | `_` + U+0332 COMBINING LOW LINE | `_` then a lexer error | combining | the mark lands on the *next* character (`_̲0` underlines the `0`) | broken | reject |
| `⌴` | U+2334 COUNTERBORE, So | operator | none of the four | no | | reject (coverage) |
| `⬚` | U+2B1A DOTTED SQUARE, So | operator | DejaVu, FreeMono | no | `⬚0` cramped | reject (coverage) |
| `□` | U+25A1 WHITE SQUARE, So | operator | all four | no, but reads as missing-glyph "tofu" | `□0` | possible, weak |
| `__` | ASCII | **a legal identifier today**, and `__0` too | all | **yes**: `__0 + max(__0, 3)` beside `_0 + max(_0, 3)` | | reject |
| `?` | ASCII | **identifier character** (`?` alone, `?0`, `p?`) | all | no | `?0` is a legal name today | reject |

Notes:

- **`␣` is the underscore family done right.** It is the conventional symbol
  for "a blank goes here", it is drawn as a low line with ends turned up, and
  those ends are what tell it apart from `_`. It answers the owner's
  suggestion that a type of underscore could convey the hole, without the
  confusability of `‗` and `__`. Its one risk: in some contexts `␣` means a
  literal space character. That is unlikely to confuse in code, since spaces
  in eucalypt strings are written as spaces.
- **`◇`** is the most visible and has no rival meaning in the language. It
  carries no underscore association, and is a little heavy in dense code.
- **`__`** is tempting because it is ASCII. But it is a legal identifier today
  (a user can write `__: 1`). `__ADD`-style names are the intrinsic
  convention. And one stroke separates `__0` from `_0`, a different mechanism
  with different scoping.
- **`?`** was round 1's ASCII alternative. It is an identifier character, so
  `?` and `?0` are legal names today, and `lookup(?, cfg)` sits awkwardly
  beside `nil?`. It would need a lexer special case for exactly `?`.
- The spike accepts `◇`, `‗`, `␣` and `__` side by side **[spike]**:
  `ks map(lookup(␣, cfg))` gives `["h",80]`, `[1, 5] map(␣0 + max(␣0, 3))`
  gives `[4,10]`, and `xs filter(count(␣) >= 4)` works. On `master` each is
  an unresolved name **[ran]**.

### 8.3 Recommendation

**`␣` (U+2423), numbered `␣0`, `␣1`, typed as `\__` in the Emacs input method
and the VS Code picker.** Runner-up `◇`. Either needs the same lexer change
(one character class in `is_normal_start`), a tree-sitter identifier-regex
and `scanner.c` change, and highlighting entries.

## 9. Revised decisions for the owner

Target: **0.17.0** (pencilled in, 2026-12-11). These replace round 1 §7.
Recommended answers are in brackets. 1, 2, 2a, 3 and 4 only the owner can
settle. The rest are recommendations that a plan would adopt unless the
owner says otherwise.

1. **Adopt the hole for 0.17.0?** [yes]. 28 of 32 real examples work under
   R3, 19 of them remove a helper, flip or pseudo-lambda, and the four misses
   stay as they are today.
2. **Scope rule: R1 (round 1, parentheses bound), R2 (parentheses only group)
   or R3 (R2, the list literal is the container, and `f[…]` and bracket pairs
   are call syntax)?** [R3]. One sentence: "a hole binds to the nearest
   enclosing call argument, list literal or declaration body holding more
   than the hole; parentheses only group, and `f[…]` is a call, not a list".
   Section 3 has the trade-off table. (Amended 2026-12-13 to add the `f[…]`
   clause.)
   - **2a. May `f[…]` stop being exact sugar for `f([…])` where a hole is
     inside?** [yes, option B]. Then `f[␣, x]` is `λh. f([h, x])` and
     `f([␣, x])` is `f(λh. [h, x])`. Otherwise a hole in a juxtaposed call
     never works. The alternatives (options A, C and D) are in §3.1 and the
     [addendum](2026-12-13-hole-three-forms.md#4-the-coherent-options).
3. **Glyph: `␣`, `◇`, or another?** [`␣`, runner-up `◇`]. See §8.
4. **Mixing: a hole and an `_` or a section gap bound by the same expression
   is an error?** [yes]. The alternative is defining a parameter order for
   `(␣ +)` and `_ + f(␣)`.
5. **Numbered holes** (`␣0`, `␣1`) [yes, not mixable with bare holes].
6. **A lone hole as a declaration body, or a hole in interpolation braces, is
   an error** [yes].
7. **Retire `_` subsumption** after a warning period, as a separate change
   after the hole ships [yes]. #1387 has already taken sections out of
   subsumption, so only explicit `_` remains.
8. **Flipped variants:** fix the suffix as `-in` before adding any more [yes].
   The hole covers the key-lookup cases (w07, w08, w33), so no new `-in`
   variants are needed for 0.17.0.
9. **Not in 0.17.0:** a lambda bracket for the two-boundaries cases (§4.3),
   and a hole-aware checker note (§6). Both are later, optional work.

Tracking: bead `eu-r94dv` (labels `hole-placeholder`, `pencilled-0.17`; not
scheduled).

Implementation, once 1 to 3 are settled: about one PR for the language
(lexer, a hole variant in desugar rather than the spike's free-variable test,
cook, the three errors, the checker note, harness and error fixtures, the
anaphora guide, gotchas, agent reference and cheat sheet), and one for tooling
(tree-sitter, Emacs, VS Code, LSP semantic tokens). Medium size. The spike's
cook change is about 180 lines.

## Appendix A: the round-2 spike

The spike is `2026-12-11-hole-round-2/spike.patch`. It was written against
`master` `6c6b52d`, refreshed by the addendum, and applies cleanly to
`master` `114a532`. It is a throwaway, kept only here: no branch, no PR. It
changes these files:

- `src/syntax/rowan/lex.rs`: `◇`, `‗` and `␣` start a normal identifier.
- `src/core/cook/mod.rs`:
  - a hole is a free variable named `◇`, `‗`, `␣` or `__`, optionally
    followed by digits;
  - each soup, call argument and list item is a container. A soup that is
    only a hole lets it escape;
  - a declaration body (each `Let` child) is a boundary, and a hole escaping
    it is an error;
  - a soup that binds both a hole and an `_` lambda or a section is an error;
  - `EU_HOLE_RULE` switches between the rules: `parens-transparent` is R2,
    and **`parens-transparent,list-container,jux-call` is R3**. Without
    `jux-call` it is R3 as first written, with the list in `f[…]` a list
    literal (the addendum's option A). `singleton-list` and `whole-arg-list`
    are the addendum's options C and D.
- `src/core/desugar/`: records each list written as `f[…]` in a side table,
  which only `jux-call` reads.
- `src/core/error.rs`: the two new errors.

The full harness suite passes on the spike with R3 switched on:
`EU_HOLE_RULE=parens-transparent,list-container,jux-call cargo test --release --test harness_test`
gave 972 passed, 0 failed, on `master` `114a532`. The spike build has no prelude blob, so it cooks
the whole prelude through the changed cooker on every run. Nothing in
existing code is read as a hole. The spike reuses the `_` mixed-anaphora
message for mixed bare and numbered holes. It does not yet reject a hole in
interpolation braces.

## Appendix B: reproducing

From the repository root, on a scratch branch:

```sh
D=docs/superpowers/reports/2026-12-11-hole-round-2
git apply $D/spike.patch && cargo build --release
# interaction cases: each line is "id | expr", with shared data above "---"
export EU_HOLE_RULE=parens-transparent,list-container,jux-call   # R3
COOK=1 python3 $D/runcases.py $D/cases/sections.txt target/release/eu
python3 $D/runcases.py $D/cases/parens.txt target/release/eu
# the call forms of §3.1, under R3
COOK=1 python3 $D/runcases.py $D/cases/forms.txt target/release/eu
# worked examples: today.eu runs on master, hole.eu on the spike
(cd $D/worked && timeout 60 ../../../../../target/release/eu hole.eu -e r -j)
```

`runcases.py` takes a comma-separated list of binaries, so the same case file
can be run on `master` and the spike side by side. It writes one small `.eu`
file per case into a temporary directory beside the case file.
