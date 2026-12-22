# Binding a function's final parameter: a design study

Date: 2026-12-09. Status: **study only — nothing here is a language change.**
Every example marked **[ran]** was run on a release build of `master`
(`2c33d3a`) under `timeout`; **[spike]** examples ran on the throwaway branch
`claude/spike-hole-placeholder` (60 lines in `src/core/cook/mod.rs`, one in
the lexer); **[hypothetical]** examples have not been run.

> **Round 2 (2026-12-11):** [the hole placeholder in depth](2026-12-11-hole-placeholder-round-2.md)
> adds 32 worked examples, the interactions with sections and other anaphora,
> a glyph survey and revised decisions (its §9 replaces §7 below). Every
> **[ran]** result here was re-run on `master` `6c6b52d`, after #1387, and
> still holds. Two sentences in §2 describe the cooker as it was before #1387
> and are marked below.

## 1. The problem

Prelude functions put the "subject" last so that pipelines read well:
`cfg lookup(:host)`, `cells vec.nth(2)`, `line str.matches?("^a")`. Partial
application then binds from the *left*, which is the right side for
pipelines and the wrong side for higher-order calls, where we usually want
to fix the subject and leave an earlier parameter free:

```eu,notest
ks map(λk. lookup(k, cfg))               # what we mean
[0, 2] map(λi. vec.nth(i, cells))
pats filter(λp. str.matches?(p, line))
[:a, :z] map(λk. lookup-or(k, 0, counts)) # three arguments, free one first
```

The natural spelling, `ks map(lookup(_, cfg))`, does not work **[ran]**:

```
error: type mismatch: received a function where symbol was expected
5 │ r: ks map(lookup(_, cfg))
  = note: in 'lookup(_, cfg)', '_' is the whole of argument 1, so that
    argument is the identity function: an expression anaphor's scope ends
    at the commas and parentheses round it
```

## 2. How expression-anaphor scope is decided today

The whole mechanism is `Cooker::cook_soup` in `src/core/cook/mod.rs`, plus
`fill_gaps` in `src/core/cook/fill.rs`. A *soup* is an unresolved
operator/operand sequence: every declaration body, every parenthesised
group, every argument of a call and every list item is its own soup.

The cooker walks the tree **top down** carrying one flag,
`in_expr_anaphor_scope`, and does this at each soup:

1. `fill_gaps` inserts implicit anaphora for operator sections (`(+ 1)` →
   `(_ + 1)`) and reports the soup's **naked** anaphora: those that are
   *direct* elements of this soup, not inside a nested soup.
2. If the flag is off **and** the soup has a naked anaphor, this soup
   becomes the lambda. The flag is switched on while its contents are
   cooked. *(Since #1387: a naked **explicit** anaphor, `_` or `_0`. A soup
   with only section gaps is a closed lambda over those gaps, cooked as if
   at top level.)*
3. Any anaphor met while the flag is on — however deeply nested — is
   recorded against that one lambda.

So the scope of an anaphor is **the outermost enclosing soup (inside the
nearest non-anaphoric boundary) that has a naked anaphor of its own** —
not the innermost soup that contains it. Stated as user-facing rules
(`syntax-gotchas.md`): parens and arguments are opaque, *unless subsumed*
by an outer soup that has a naked anaphor.

That is why it is baffling. Whether an `_` deep in an argument binds
locally or to a distant enclosing expression depends on something
**elsewhere**: whether the enclosing expression happens to have an anaphor
at its own top level. Adding or removing an outer `_` silently re-scopes
every inner one:

```eu,notest
# [ran] outer `_` is naked, so it subsumes the predicate's `_`:
[10, 20] map(_ + count(filter(_ > 1, ys)))
#   cooks to map(λ(a, b). a + count(filter(b > 1, ys)))   → runtime error

# [ran] no naked anaphor at the outer level, so `_` is local to max's argument:
[1, 5] map(max(_, 3) + 0)
#   cooks to map(max(λa. a, 3) + 0)                        → identity passed to max
```

**The not-null trick.** The only way to make an expression "anaphoric at
the top" without changing its value is to put a naked anaphor there. `✓` is
a postfix operator, so `_0✓` is a naked `_0` that also does
useful work (a null guard):

```eu,notest
# [ran] cooks to filter(λa. ✓(a) && count(a) >= 4)
xs filter(_0✓ && count(_0) >= 4)
```

Without `_0✓`, `count(_0)` is a lambda of its own and `>=` compares a
function. The `✓` is there for its *scoping side effect*, which is why it
reads as a trick. Two further wrinkles: `_` and `_0` cannot be mixed in one
scope (`MixedAnaphora`), and section gaps count as naked anaphora, so
`(+)` inside an expression can also change what is subsumed. *(No longer
true since #1387: a section neither subsumes nor is subsumed. See round 2
§2.)*

## 3. Today's idioms (all [ran])

```eu,notest
get(k): lookup(k, cfg)             ks map(get)                        # named helper
ks map(lookup-in(cfg))             ks map(cfg lookup-in)              # flipped variant
ks map(flip(lookup, cfg))          ks map(lookup flip @ cfg)          # flip (2-arg only)
ks map({k: •}.(lookup(k, cfg)))                                       # pseudo-lambda
ks map(cfg ~)                      [0, 2] map([5, 6, 7] !!)           # operator sections
[:a, :z] map(lookup-or-in(counts) flip @ 0)                           # 3-arg: flip a flip
pats filter(flip(str.matches?, line))
```

All type-check clean. The best of them are the flipped variant (when it
exists) and `flip(f, x)` (two-argument functions only). Three-argument
functions with the free parameter first need a named helper, a pseudo-lambda
or a double flip.

## 4. The options

### 4.1 A bind-last operator (`f ⊸ x`)

**Semantics.** `f ⊸ x` = `λa. f(a, x)`. Left-associative chaining would
bind from the right: `f ⊸ z ⊸ y` = `λa. f(a, y, z)`.

**The arity problem.** In a curried language "last" is only defined
relative to an arity. A user-land `(f ⊸ x): flip(f, x)` works for exactly
two arguments **[ran]**:

```eu,notest
ks map(lookup ⊸ cfg)                           # ["h", 80]
[0, 2] map(vec.nth ⊸ cells)                    # [10, 30]
pats filter(str.matches? ⊸ line)               # ["^a", "b$"]
ks map(lookup ⊸ cfg ; str.of ; str.to-upper)   # ["H", "80"] — needs precedence 89
[:a, :z] map(lookup-or ⊸ counts ⊸ 0)           # error: expected block, found number
```

The last line fails because `lookup-or ⊸ counts` binds the *second* of
three. A true bind-last needs the function's arity at run time — a new
`__ARITY` intrinsic over closures and partial applications (the closure
header has one; nothing exposes it) — and arity is not always what the
author means (a function returning a function, or a block that is also
callable).

**Precedence.** It must bind tighter than `∘`/`;` (88) to compose as
above; at the default 50, `lookup ⊸⊸ cfg ; str.of` groups as
`lookup ⊸⊸ (cfg ; str.of)` **[ran: error]**. 89 sits between `✓` and `∘`,
a crowded band.

**Typing.** The two-argument form types as `(a → b → c) → b → a → c`. The
generic form cannot be typed: the checker has no arity-polymorphism, so it
would be `any`. In the prototype the checker flagged `flip(lookup, 3)` and
`bind-last2(lookup, 3)` but **not** `lookup ⊸ 3` — operator call sites did
not pick up the declared type, which would need checking before relying on
it.

**Anaphora, catenation, tooling.** No interaction with anaphora. A new
glyph needs typing support (VS Code snippet, Emacs input) and a highlight
entry. **Size:** small for the two-argument form (prelude only); medium for
the generic one (intrinsic, STG, wire format, `any` type).

**Weaknesses.** Reads backwards when chained; only covers "free parameter is
everything but the last"; the generic form is untyped and adds an intrinsic.

### 4.2 A combinator (`bind-last`, or an arity family)

**Generic `bind-last(f, x)`**: same arity intrinsic, same `any` typing as
4.1; no advantage over the operator except needing no glyph.

**Fixed-arity family**, `bind-last2 = flip`, `bind-last3(f, z, x, y): f(x, y, z)`:
fully typeable, no intrinsic, user-land today **[ran]**:

```eu,notest
ks map(bind-last2(lookup, cfg))                     # ["h", 80]
[:a, :z] map(bind-last3(lookup-or, counts) flip @ 0) # [3, 0]
ks map(bind-last3(lookup, cfg))                     # warns: expected a → b → c → d,
                                                    #   found symbol → block(a) → (a?)
```

The checker catches an arity slip, which is good. But the caller must know
the arity, a function-first combinator does not catenate (`lookup-or
bind-last3(counts)` puts `lookup-or` in the wrong slot — the checker warned),
and binding *two* trailing arguments composes awkwardly.

### 4.3 More flipped variants

**Semantics.** Per function: `lookup-in(b, s)`, `vec.nth-in(v, i)`, …

The prelude has about 228 definitions of two or more parameters (63 of
three or more); about seven have flipped forms, under three suffixes:
`lookup-in`, `lookup-or-in`, `dict.get-in`, `dict.get-in-or` (`-in`),
`str.split-on`, `str.join-on` (`-on`, but list `split-on(pred, xs)` is
*not* a flip), and `str.matches-with` (`-with`). For three-argument
functions there is no single "flip": `lookup-or-in(b, s, d)` moves the
subject first but leaves the default after the key, so `map` over keys
still needs a second flip.

Perfectly typed, zero language risk, and reads well in pipelines
(`ks map(cfg lookup-in)`). But it doubles API surface for each function
covered, needs a naming convention the prelude does not yet have, and every
new variant is an owner-reviewed prelude API. **Worth doing for a handful of
high-traffic functions; not a general answer.**

### 4.4 A new placeholder: the hole `◇` (recommended)

> **Current position (2026-12-14):** see
> [round 2](2026-12-11-hole-placeholder-round-2.md), which supersedes this
> section's scope rule and glyph. The hole is now written `␣`. Parentheses
> only group, a list literal (not each item) is a container, and the brackets
> of a juxtaposed call `f[…]` are call syntax: `f(␣)` is `λh. f(h)`, `f[␣]`
> is `λh. f([h])`, and `f([␣])` is `f(λh. [h])` (round 2 §3 and §3.1). The
> decisions are in round 2 §9.

**Semantics.** `◇` is a *hole*: an explicit, positional parameter.

> **Scope rule.** A hole belongs to the smallest enclosing expression —
> a parenthesised group, call argument, list item or declaration body —
> that contains **more than the hole itself**.

That is the entire rule. Each `◇` is a new parameter, left to right;
`◇0`, `◇1`, … name parameters for reuse within one scope (not mixable with
bare `◇`). There is no subsumption: whether a hole binds here depends only
on the syntax around *it*. Consequences:

- `f(◇, x)` — the argument is only the hole, so the hole binds one level
  out, to the expression containing the call: `λa. f(a, x)`. This is the
  bind-last case, at any arity and in any position.
- `f(◇ + 1)` — the argument holds more than the hole: `f(λa. a + 1)`.
- Holes nest naturally, each binding to its own scope.
- There is no "lone hole = identity" trap: a lone hole never forms a
  lambda by itself.

**Examples, spike-run against today's best idiom** (all **[spike]**
output; "today" column **[ran]**):

| Placeholder | Result | Today |
|---|---|---|
| `ks map(lookup(◇, cfg))` | `["h", 80]` | `ks map(lookup-in(cfg))` |
| `[:a, :z] map(lookup-or(◇, 0, counts))` | `[3, 0]` | `map(lookup-or-in(counts) flip @ 0)` |
| `ks map(dict.get-or(◇, "?", d))` | `["dh", "?"]` | `map(dict.get-in-or(d, "?"))` |
| `[0, 2] map(vec.nth(◇, cells))` | `[10, 30]` | `map(vec.nth flip @ cells)` |
| `pats filter(str.matches?(◇, line))` | `["^a", "b$"]` | `filter(flip(str.matches?, line))` |
| `xs filter(count(◇) >= 4)` | `[[1,2,3,4], …]` | `filter(_0✓ && count(_0) >= 4)` |
| `ks map(lookup(◇, cfg) str.of str.to-upper)` | `["H", "80"]` | `map(lookup-in(cfg) ; str.of ; str.to-upper)` |
| `[1, 5] map(◇0 + max(◇0, 3))` | `[4, 10]` | `map(_0 + max(_0, 3))` |
| `[10, 20] map(◇ + count(filter(◇ > 1, ys)))` | `[12, 22]` | *(named helper; `_` version errors)* |
| `[[:host, :user]] map(map(lookup(◇, cfg), ◇))` | `[["h", "u"]]` | *(named helper)* |
| `xs map(take(2, ◇))` | `[[1,2], [1], [5,6]]` | `xs map(take(2))` |
| `[inc, dec] map(◇(10))` | `[11, 9]` | *(named helper; no prelude combinator)* |
| `zip-with(◇ + 2 * ◇, …)`, `foldl(◇ + ◇, 0)` | `[3,6,9]`, `6` | same with `_` |

Cooked output confirms the scopes, e.g.
`filter(λ(h). >=(count(h), 4))` and
`map(λ(h1). +(h1, count(filter(λ(h2). >(h2, 1), ys))))`.

**Where it stops.** A hole binds exactly one level out of a bare argument,
so a hole two calls deep binds too low **[spike]**:

```eu,notest
ks map(str.to-upper(lookup(◇, cfg)))
# warning: type mismatch calling 'map' … expected a → b, found string
# error: received a function where string was expected
```

The pipeline spelling — `ks map(lookup(◇, cfg) str.to-upper)` — works, and
is the house style anyway. The checker catches the nested form statically.

**Interactions.**

- *Existing anaphora.* Independent mechanism. Proposed rule: `_`/`_n` and
  `◇` in the same scope is a `MixedAnaphora` error; sections next to a hole
  (`(◇ +)`) likewise. `•` (block) and string anaphora are untouched. A lone
  `◇` as a whole declaration body is an error ("a hole must be part of a
  larger expression"), so holes never cross a declaration (the spike does
  not yet enforce this).
- *Catenation.* None: holes are values to the shunting yard. `xs map(◇)` is
  `λf. map(f, xs)` — consistent with the rule, but *not* `map(_)`; the docs
  must say so.
- *Fixity table.* Unchanged. The hole is lexed as an identifier, not an
  operator.
- *Type checker.* Holes cook to ordinary `Lam`s, so the existing
  bidirectional checker handles them exactly as it handles `_` lambdas;
  `eu check` of all the spike examples is clean, and the mis-scoped example
  above warns.
- *Errors and locations.* The lambda takes the container's `Smid`; the
  commonest mistake (bound one level too low) wants a note in the style of
  today's lone-anaphor note: "`◇` in `lookup(◇, cfg)` made that call a
  function: a hole binds to the smallest expression holding more than the
  hole".
- *Tooling.* Tree-sitter (`grammar.js` identifier regex, `scanner.c`,
  `highlights.scm`, corpus), the Emacs mode, the VS Code extension and the
  shared highlighting fixtures, the LSP semantic tokens, and an input
  method or snippet for the glyph.

**Glyph.** `◇` (U+25C7) is currently a *legal operator name* (Unicode
symbol class); reserving it is technically breaking, though nothing in
`lib/`, `tests/` or `docs/` uses it. ASCII `?` reads well (`lookup(?, cfg)`)
and already lexes as an identifier, but sits awkwardly beside predicate
names like `nil?` and `p?`. `•` is taken by block anaphora.

**Implementation sketch.** Lexer (one character class), desugar (a hole
anaphor variant rather than the spike's free-variable hack), cook (a
pending-hole set saved and restored per soup; ~80 lines), the mixing and
declaration-boundary errors, an error note, harness and error fixtures,
docs (anaphora guide, gotchas, agent reference, cheat sheet), tooling as
above. **Medium: roughly one focused PR for the language, one for tooling.**

**Migration: how it simplifies rather than adds.** The hole covers every
use of `_` that subsumption exists for, without subsumption:

1. Ship `◇` alongside `_`; document it as the way to leave a parameter free
   in a call, and `_`/sections for simple operator lambdas.
2. Add a warning whenever *subsumption* changes a scope (an inner paren or
   argument group's anaphors captured by an outer naked one), suggesting the
   `◇` spelling. The `✓` trick is the main case.
3. Remove subsumption. `_` is then just "scope is the innermost paren group
   or argument", lone `_` stays the identity — the owner's requirement —
   and `◇` differs from `_` in one clause only (a lone hole binds one level
   out). Two short rules replace today's three-rule model.

**Weaknesses.** A new glyph to type and teach; a hole two calls deep binds
too low (caught by the checker, but still a surprise); `xs map(◇)` vs
`xs map(_)` differ; and until step 3 there really are two expression
mechanisms.

### 4.5 Other ideas considered

- **Operator sections for named functions** (Haskell's `` (`elem` xs) ``):
  covers two-argument functions only, and `~`, `!!`, `∈` already give
  sections for the commonest lookups (`ks map(cfg ~)` **[ran]**). Adding
  more operator aliases is a per-function API decision, like 4.3.
- **Changing argument order** (subject first): breaks every pipeline;
  rejected.
- **Named-argument partial application** (`lookup(b: cfg)`): no call-site
  named arguments exist; a large feature for this one need.
- **A lambda bracket** (`⟦ ◇ * 2 ⟧`) as an explicit scope: idiot brackets
  could carry it, but parentheses already delimit and the hole rule needs
  no extra delimiter in the common cases. A possible later extension.
- **Pseudo-lambdas** (`{k: •}.(…)`): general and working today, but the
  anaphora guide already calls them an anti-pattern.

## 5. Comparison

| | Readability | Learnability | Typing | Impl. risk | Tooling | Pipeline fit |
|---|---|---|---|---|---|---|
| 4.1 `⊸`, 2-arg | good | new glyph, new precedence | typed (operator site needs checking) | low | glyph | good |
| 4.1 `⊸`, generic | good | arity is implicit | `any` | medium (intrinsic) | glyph | good |
| 4.2 arity family | fair | must count arity | typed | none | none | poor (function first) |
| 4.3 flipped variants | best where present | one name per function | typed | none | none | best |
| 4.4 hole `◇` | good, positional | one local rule | typed (ordinary λ) | medium (cook) | glyph + grammar | good |
| today: helper / `flip` | fair | known | typed | none | none | fair |

## 6. Recommendation

A staged combination:

1. **Now, docs only:** a "Leaving a parameter free" section in the anaphora
   or functions guide listing today's idioms — flipped variants, `flip(f, x)`,
   operator sections (`cfg ~`, `xs !!`, `∈ s`) — and naming the
   `lookup(_, cfg)` trap.
2. **The language change: the hole `◇`** with the one-line scope rule in
   4.4, behind the usual owner review, with mixing and declaration-boundary
   errors and a mis-scope note.
3. **Then retire subsumption** via a warning period, leaving `_` as a
   simple innermost-scope anaphor (lone `_` still the identity).
4. **Not** a generic `bind-last` operator or combinator: the arity intrinsic
   and `any` typing cost more than they buy once holes exist. Add flipped
   variants only where a function is used that way often enough to deserve
   a name.

## 7. Decisions for the owner

> Superseded by [round 2 §9](2026-12-11-hole-placeholder-round-2.md#9-revised-decisions-for-the-owner),
> which revises these with the target pencilled in as 0.17.0. Kept as
> written for the record.

1. **Adopt the hole as the direction?** Recommended: yes.
2. **Scope rule:** "smallest enclosing expression holding more than the
   hole" (recommended), or the stricter SRFI-26 `cut` rule (holes only as
   whole call arguments, always binding the call)? The stricter rule loses
   `filter(count(◇) >= 4)` and `map(◇ * 10 + 1)`.
3. **Glyph:** `◇` (recommended), `?`, or another.
4. **Numbered holes `◇0`, `◇1`?** Recommended: yes, mirroring `_0`.
5. **Retire `_` subsumption** after a warning period? Recommended: yes,
   as a separate, later change.
6. **Flipped variants:** fix a suffix convention (`-in` recommended) before
   adding any more.

## Appendix: reproducing

The example files are on the spike branch under `spike-examples/`:
`today.eu`, `today2.eu` and `proto.eu` run on `master`; `hole.eu`, `deep.eu`
and `s2.eu` need the spike build. For example:

```sh
timeout 60 target/release/eu spike-examples/hole.eu -e r -j
timeout 60 target/release/eu dump cooked spike-examples/s2.eu
```

