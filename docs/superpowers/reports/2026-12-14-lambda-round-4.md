# Explicit lambdas, `λx. e`: design study, round 4

Date: 2026-12-14, revised 2026-12-20. Status: **study only, nothing here is
a language change.**

> **Revision, 2026-12-20: the owner's answers to §9.** Decisions 1–7 and
> 9–13 are accepted as recommended. **Decision 8 is reversed:** an
> expression anaphor directly in a lambda body is legal, and the
> hidden-lambda error is dropped (§10.1). **Commas between lambda
> parameters become optional**, as between block entries (§10.2). §10
> works out both, on the spike with a two-change revision
> ([`rev1/`](2026-12-14-lambda-round-4/rev1/)), and the sections they
> touch (§1, §3.1, §3.2, §5.1, §5.8, §5.9, §7.1, §8.2, §9) are updated to
> match. On 2026-12-21 the owner confirmed §10's recommendations for both,
> so all 14 decisions are settled.

This continues [round 3](2026-12-14-hole-round-3.md), which recommended
explicit lambdas over the hole. Since then the owner has decided:

- **The hole is shelved.**
- **Lambdas are for 0.18 at the earliest.** Block destructuring is the main
  0.17 feature.
- **The marker is an explicit `λ`, and the separator is a dot:** `λx. e`.
  Not `\`, and not `->` (already the const operator) or `↦`.
- **Parameters are names separated by commas, with optional parentheses**,
  by analogy with function heads: `λx. e`, `λx, y. e`, `λ(x, y). e`. (The
  owner has since made the commas optional, as in blocks: `λx y. e`,
  §10.2.)
- **Destructuring patterns work as they do in declaration heads.**
- **The body runs to the end of the expression it is in** (round 3 §8.2).
- **Lambdas stay discouraged in style.** The guidance must say when one is
  the right tool.
- Narrowing `_` (round 3 decision 4) is parked to go with lambdas. It is not
  decided.

This round develops that design in detail on a new spike, with a real
lexer token, parser node and AST rather than round 3's scan of operator
soup.

**Labels.** **[ran]**: run on a release build of `master` at `114a532`,
under `timeout`. **[spike]**: run on this round's prototype (Appendix A),
which is `master` `114a532` plus [`lambda4.patch`](2026-12-14-lambda-round-4/lambda4.patch).
**[proposed]**: not built. Unless a case file says otherwise, `ns` is
`[3, -1, 4]`, `ys` is `[1, 2, 3]`, `ks` is `[:host, :port]`, `cfg` is
`{ host: "h", port: 80, user: "u" }`, `xs` is `[[1, 2, 3, 4], [1], [5, 6,
7, 8, 9]]` and `ps` is `[{x: 1, y: 2}, {x: 3, y: 4}]`. Every case and its
output is in [`2026-12-14-lambda-round-4/`](2026-12-14-lambda-round-4/),
under `cases/` and `out/`.

## Contents

1. Summary
2. Reserving `λ`
3. Grammar
4. Destructuring, and what to share with 0.17
5. Interactions
6. The worked examples
7. Style guidance
8. Implementation plan for 0.18
9. Decisions for the owner
10. Revision: anaphora in a body, and optional commas
- Appendix A: the spike
- Appendix B: reproducing
- Appendix C: two existing bugs found on the way

## 1. Summary

- **The design works as specified.** On the spike, `λx. e`, `λa, b. e`,
  `λ(a, b). e` and every declaration-head pattern (`λ[a, b]. e`,
  `λ[h : t]. e`, `λ{x y}. e`, `λ{x: px}. e`, `λ(acc, [k, v]). e`) give the
  same results as the equivalent named function, including on arity and
  pattern mismatches (§3, §4). All 32 of round 3's worked examples give
  today's results, and `eu check` is clean on them (§6).
- **The full harness passes on the spike** once five tests rename their
  `λ:` declaration to `'λ':`: 972 passed, 0 failed (Appendix A).
- **Reserving `λ` breaks little.** Outside comments and strings, the only
  uses of `λ` as a name in the repository are those five harness tests.
  Rule: `λ` no longer *starts* a name, but still continues one (`fooλ`),
  and `:λ` stays a symbol. A quoted `'λ'` is still a name. A warning release
  first (0.17) is cheap, and recommended (§2).
- **The comma is unambiguous** to the parser: from `λ` to the first `.`
  outside brackets, every comma separates parameters, and after the dot the
  next comma outside brackets ends the body. `zip-with(λa, b. a + b, xs,
  ys)` works. It reads less clearly than `zip-with(λ(a, b). a + b, xs,
  ys)` or, with the revision's optional commas, `zip-with(λa b. a + b, xs,
  ys)`, so style asks for one of those when a lambda with several
  parameters is one of several arguments (§3.2, §10.2).
- **The dot needs one lexer rule:** inside a lambda head, a `.` outside
  brackets is lexed alone as the separator, so `λx.-x` is `λx. -x` and
  `λp.p.x` is `λp. p.x` (§3.3).
- **A real AST node fits the existing parser** by parsing only the head
  `λ … .` as an element and gathering the rest of the soup into a `LAMBDA`
  node once the parse is done. Block declaration-splitting needs no change:
  `{ f: λx. x + 1  g: f(2) }` ends the body at `g` (§3.5).
- **Destructuring is already shared.** The spike reuses the
  declaration-head pattern code unchanged, through a closure for the body.
  0.17's block destructuring should move that code into its own module
  (`src/core/desugar/pattern.rs`) with two entry points: one for parameters,
  one for declarations. 0.18's lambdas then add a caller, not a copy (§4).
- **No new interaction error** (revised): a bare `_` directly in a lambda
  body adds parameters after the named ones, `λx. x + _` being `λx, a. x +
  a`, just as a section or `•` as the body does. Round 4 proposed rejecting
  it; the owner chose to keep it legal, and the revision proposes a
  diagnostic note instead (§5.1, §10.1).
- **House style would still prefer `_`, a section, composition or a flipped
  prelude function in 11 of the 32 examples**, and a named declaration in
  one. A lambda is the better spelling in the other 20 (§6).
- **Plan for 0.18:** four PRs (syntax; desugaring and errors; docs; editor
  tooling), after two small 0.17 prerequisites (the shared pattern module,
  and a `λ` deprecation warning). About 500 lines of spike code, most of it
  in the parser (§8). Thirteen decisions for the owner are in §9.
- **Found on the way:** `x: : 1` panics the parser on `master` (Appendix
  C). It is not tracked; it needs a P1 bead and a fix outside this study.

## 2. Reserving `λ`

### 2.1 Where `λ` is used today

`λ` is a letter (`char::is_alphabetic`), so it can start a name, and `λx`
lexes as one identifier. A search of the repository on `master` **[ran]**
(`grep -rn λ`, leaving out `target/`) finds it in four roles:

| Role | Where | Affected by reserving `λ`? |
|---|---|---|
| **Declaration name** | `tests/harness/029_gen_lookup_static.eu:14`, `034_letters.eu:19`, `036_takes_and_drops.eu:12`, `043_gen_lookup_dynamic.eu:26`, `044_time.eu:16`, each `λ: …` as a test target | **yes**: the only breakage |
| Output of those tests | `tests/oracle-corpus/golden/{029,036,043,044}_*.stdout`, the key `λ: true` | no: `'λ':` renders as the same key `λ` |
| Inside a string | `lib/reflect.eu:105` (`"λ{r0}. {s1}"`, rendering a lambda) | no |
| Comment or pseudo-code | `tests/harness/099_expression_anaphora.eu` (two comments), `docs/appendices/syntax-gotchas.md` (14 lines), `docs/reference/agent-reference.md` (4), `docs/guide/monads.md` (3), `docs/architecture.md` (1), `docs/llms-full.txt` (22, copies of the docs), Rust doc comments and `eu dump` output | no, though the pseudo-code becomes real syntax (§7.2) |

None in `lib/` code, `examples/`, the editor modes or the tree-sitter
grammar. `tests/lsp_test.rs:579` has `λx.` in a comment. The type checker
prints type-level lambdas as `λx. body` (`src/core/typecheck/types.rs:724`);
that is display text, not eucalypt source.

### 2.2 The lexer rule

**[spike]**, `src/syntax/rowan/lex.rs`:

1. `λ` is not a name-start character (`is_normal_start` returns `false`
   for it). It is still a name-continuation character, so **`fooλ` and
   `x-λ` stay names**.
2. At the start of a token, `λ` is its own token, `LAMBDA_MARK`, and puts
   the lexer in *lambda-head mode* (§3.3).
3. **`:λ` stays a symbol**: `colon()` accepts `λ` after `:` as well as
   name-start characters. `x:λy. e` without a space already fails today,
   in the same way as `x:y` (which lexes as `x` and the symbol `:y`), so
   this adds no new trap.
4. **A quoted name is unaffected**: `'λ'`, `'λx'`. The renderer that
   decides whether a name needs quotes (`src/core/transform/dynamise.rs`)
   uses `is_normal_start`, so it quotes names starting with `λ` without a
   change.

**[spike]** (`cases/reserve.txt`, `out/reserve.txt`, `master` alongside):

| Case | `master` [ran] | Spike |
|---|---|---|
| `{ λ: 1 }.λ` | `1` | error: "'λ' is the lambda marker and cannot start a name: quote the name instead ('λ': … or 'λx': …)" |
| `{ λx: 2 }.λx` | `2` | the same error |
| `{ 'λ': 1 }.'λ'` | `1` | `1` |
| `{ fooλ: 1 }.fooλ` | `1` | `1` |
| `{ x: :λ }.x` | `"λ"` | `"λ"` |
| `{ 'λ': 1 } keys` | `["λ"]` | `["λ"]` |
| `"λ is fine in strings"` | unchanged | unchanged |

The error is recognised in the parser: a lambda head that meets a `:`
before its dot.

### 2.3 Migration and deprecation

The breakage is a name that starts with `λ` and is written without quotes.
In the repository that is five harness lines, each fixed by quoting
(`'λ':`). A user's own code could have more, so the recommended path is:

1. **0.17: warn [proposed].** The lexer still accepts `λ` at the start of a
   name, but the desugarer warns once per name: "names starting with 'λ'
   will be reserved for lambdas in 0.18: quote the name ('λ')". Cost: a
   flag on the token and one warning, about 30 lines. The five harness
   tests are quoted in the same PR.
2. **0.18: reserve.** The lexer rule in §2.2 and the error above.

Skipping step 1 is defensible: no user-facing example, doc or library uses
`λ` as a name, and the error in step 2 says exactly what to do. Step 1 is
recommended because it costs little and 0.17 is out first anyway (§9,
decision 1).

## 3. Grammar

### 3.1 Parameters

> **Lambda head.** `λ` *params* `.`, where *params* is one or more
> parameters separated by commas or whitespace (revised, §10.2),
> optionally wrapped in one pair of parentheses. A parameter is a name, a list pattern (`[a, b]`,
> `[h : t]`, `[a, b : t]`) or a block pattern (`{x y}`, `{x, y}`,
> `{x: px}`), nested as in a declaration head.

**[spike]** (`cases/basic.txt`, `out/basic.txt`):

| Case | Result |
|---|---|
| `ns map(λx. x + 1)` | `[4,0,5]` |
| `ns map(λ x. x + 1)` | `[4,0,5]`: space after `λ` allowed |
| `ns map(λ(x). x + 1)` | `[4,0,5]` |
| `zip-with(λa, b. a + b, ys, ns)` | `[4,1,7]` |
| `zip-with(λ(a, b). a + b, ys, ns)` | `[4,1,7]` |
| `zip-with(λa,b. a + b, ys, ns)` | `[4,1,7]` |
| `(λa, b, c. [c, b, a])(1, 2, 3)` | `[3,2,1]` |
| `(λa, b. a - b)(10)(3)` | `7`: curried like a named function |
| `zip-with(λa b. a + b, ys, ns)` | `[4,1,7]`: commas optional (revision, `rev1/out.txt`) |

Each parameter is parsed as one *element*, in its own `SOUP` (so the
desugarer can reuse `parse_soup_as_pattern` unchanged). Anything else in a
parameter position is an error (§5.8).

### 3.2 The comma inside argument lists

`zip-with(λa, b. a + b, xs, ys)` holds commas of two kinds: parameter
commas before the dot, and argument commas after it.

**It is unambiguous.** The lexer is in lambda-head mode from `λ` to the
first `.` outside brackets (§3.3), and the parser reads every comma in that
span as a parameter separator. After the dot the body is an ordinary soup,
and it ends where any soup ends: at the first comma or closing bracket
outside brackets. So **[spike]** (`cases/grammar.txt`):

| Case | Result |
|---|---|
| `zip-with(λa, b. a + b, ys, ys)` | `[2,4,6]` |
| `zip-with(λa, b. [a, b], ys, ys)` | `[[1,1],[2,2],[3,3]]`: the list's commas are inside brackets |
| `foldl(λacc, x. acc ++ [x], [], ys)` | `[1,2,3]` |
| `[λx. x + 1, λx. x * 2] map(λf. f(10))` | `[11,20]`: a list item's comma ends the body |
| `zip-with(λa, b. (a, b), ys, ys)` | parse error "expected CLOSE_PAREN, found COMMA": eucalypt has no tuples, as today |

**How it reads.** A reader scans left to right and meets `λa, b` before the
dot that says `a` and `b` are parameters. In a call with other arguments,
`foldl(λacc, x. acc + x, 0, ys)` has four commas at a glance and only the
dot tells which are which. With parentheses, `foldl(λ(acc, x). acc + x, 0,
ys)`, the parameter list is closed before the body starts and the
remaining commas are all the call's.

**Recommendation (accepted, decision 4):** parentheses stay **optional in
the grammar** (they are the owner's analogy with function heads, where
`f(x, y)` has them and a one-parameter lambda reads best without), and
**recommended in style when a lambda with two or more parameters is one of
several call arguments** (§7.1). With the revision's optional commas there
is a second fix for the same problem: `foldl(λacc x. acc + x, 0, ys)`
leaves only the call's commas. Style then asks for either (§10.2). `eu fmt --reformat` keeps whichever was written (§5.9); a lint is
not needed. Requiring them would make `λa, b. …` an error only in some
positions, which is harder to explain than a style rule.

### 3.3 The dot

`.` is an operator character, so today `x.-y` lexes `.-` as one operator
and `p.x` is lookup. The separator needs one lexer rule **[spike]**:

> **Lambda-head mode.** After `LAMBDA_MARK`, the lexer counts bracket depth.
> A `.` at depth zero is lexed **alone** as `LAMBDA_DOT`, whatever follows,
> and ends the mode. A `:` or any other operator character at depth zero,
> or a closing bracket that takes the depth below zero, also ends the mode
> (the parser then reports the missing dot).

So **[spike]** (`cases/grammar.txt`, `cases/dot-extra.txt`):

| Case | Lexed as | Result |
|---|---|---|
| `[true, false] map(λp.!p)` | `λ p . !p` | `[false,true]` |
| `ns map(λx.x)` | `λ x . x` | `[3,-1,4]` |
| `ps map(λp.p.x)` | `λ p . p.x`: one separator, one lookup | `[1,3]` |
| `ps map(λp. p.x)` | the same | `[1,3]` |
| `ps map(λp. p .x)` | the same: lookup allows the space | `[1,3]` |
| `ns map(λx.0.5 * x)` | `λ x . 0.5 * x` | `[1.5,-0.5,2.0]` |
| `ps map(λp. p.(x + y))` | `.(` is generalised lookup in the body | `[3,7]` |
| `ps map(λp. p.[x, y])` | `.[` likewise | `[[1,2],[3,4]]` |
| `ps map(λ{x}. x)` | the brace is depth 1 | `[1,3]` |
| `ns map(λx.-x)` | `λ x . - x` | each element becomes a function (below) |
| `ns map(λx..5)` | `λ x . .5` | each element becomes a function (below) |

Two of these are existing eucalypt meanings, not lambda rules:

- **`-x` alone is a section.** `neg1(x): -x` makes `neg1(3)` the function
  `λa. a - 3` on `master` **[ran]**: `[3, -1, 4] map(neg1) map(_(10))` is
  `[7,11,6]`. So `λx. -x` is curried, exactly as that declaration is.
  Write `λx. ∸x` or `λx. negate(x)` (`[-3,1,-4]` **[spike]**). The gotchas
  appendix already covers `-x`; the lambda section should point to it.
- **`.5` is not a number.** On `master`, `[1] map(.5)` is `[5]`: `.5` is a
  lookup section **[ran]**. So `λx..5` is `λx. (λa. a.5)`. Eucalypt
  numbers start with a digit; write `0.5`.

A dot inside the head's brackets is not the separator, and no pattern can
contain one today, so nothing is lost.

### 3.4 Nesting and positions

**[spike]** (`cases/grammar.txt`):

| Position | Case | Result |
|---|---|---|
| nested | `[1, 2] mapcat(λx. ys map(λy. [x, y]))` | `[[1,1],[1,2],[1,3],[2,1],[2,2],[2,3]]` |
| nested, curried | `(λx. λy. x - y)(10)(3)` and `(…)(10, 3)` | `7` and `7` |
| declaration body | `f: λx. λy. x - y` | `f = λ(x). λ(y). -(x, y)` (cooked) |
| block field | `{ f: λx. x + 1  g: f(2) }.g` | `3`: the next declaration ends the body |
| block field, comma | `{ f: λx. x + 1, g: f(2) }.g` | `3` |
| list items | `[λx. x, λx. x * 2] map(λf. f(3))` | `[3,6]` |
| piped into | `ns λl. l count` | `3` |
| mid-pipeline | `ns map(inc) λl. l count inc` | `4`: the body takes `count inc` |
| mid-pipeline, closed | `ns map(inc) (λl. l count) inc` | `4` |
| composed | `((λx. x + 1) ∘ (λx. x * 2))(5)` and `… ; …` | `11` and `12` |
| free variable | `{ k: 3 }.(ns map(λx. x + k))` | `[6,2,7]` |

A lambda in the middle of a pipeline needs parentheses, because its body
runs to the end of the expression. That is the decided rule, and the usual
place for a lambda, a call argument, ends at its comma or bracket anyway.

### 3.5 The AST node

The parser parses only the head, `λ params .`, as an element
(`LAMBDA_HEAD`). The body is not parsed by the lambda: it is the rest of
the enclosing soup, which the soup loop parses as usual. When the whole
parse is done, one pass over the event stream (`wrap_lambdas` in
`src/syntax/rowan/parse.rs`) wraps each head and the rest of its soup in a
`LAMBDA` node, with the rest as an inner `SOUP`. Nested heads nest.

This is what keeps block declaration-splitting unchanged. A block's parser
finds declarations by their colons and takes the element before each colon
as the next head. If the lambda swallowed its body greedily, it would
swallow `g` in `{ f: λx. x + 1  g: f(2) }` and the block would lose `g`'s
head. Parsing the head alone leaves `g` where the block parser expects it,
and the wrap afterwards sees `f`'s body as `λx. x + 1` only.

`eu dump ast` on `r: zip-with(λa, [b, c]. a + b, xs, ys)` **[spike]**
(`out/dump-ast.txt`, abridged to the lambda):

```
ARG_TUPLE 11..39
  OPEN_PAREN_APPLY 11..12 "("
  SOUP 12..30
    LAMBDA 12..30
      LAMBDA_HEAD 12..24
        LAMBDA_MARK 12..14 "λ"
        SOUP 14..15
          NAME 14..15
            UNQUOTED_IDENTIFIER 14..15 "a"
        COMMA 15..16 ","
        WHITESPACE 16..17 " "
        SOUP 17..23
          LIST 17..23
            OPEN_SQUARE 17..18 "["
            SOUP 18..19 … "b"
            COMMA 19..20 ","
            WHITESPACE 20..21 " "
            SOUP 21..22 … "c"
            CLOSE_SQUARE 22..23 "]"
        LAMBDA_DOT 23..24 "."
      SOUP 24..30
        WHITESPACE 24..25 " "
        NAME … "a"   NAME … "+"   NAME … "b"
  COMMA 30..31 ","
  …
```

With parentheses, `λ(acc, {k v}). acc + v`, the head also holds
`OPEN_PAREN` and `CLOSE_PAREN` tokens (see `ast3` in the same file, where
the lambda is a block field and its body ends at the next declaration).

The node kinds are four: tokens `LAMBDA_MARK` and `LAMBDA_DOT`, nodes
`LAMBDA_HEAD` and `LAMBDA`. The AST layer gains `Lambda { head(), body() }`,
`LambdaHead { params(), mark(), dot() }` and `Element::Lambda`.

### 3.6 Desugaring

A `LAMBDA` desugars to a core `Lam`, as a declaration `f(params): body`
would. All-simple parameters bind directly; any pattern goes through the
declaration-head pattern code, which adds synthetic parameters and `let`
bindings round the body **[spike]**:

```
r: zip-with(λa, [b, c]. a + b, xs, ys)
  desugared: zip-with ^infixl(90)^ (λ(a, __p'0).
               let b = HEAD(__p'0); c = HEAD(TAIL(__p'0)) in (a + b), xs, ys)
  cooked:    zip-with(λ(a, __p'0).
               let b = HEAD(__p'0); c = HEAD(TAIL(__p'0)) in +(a, b), xs, ys)

f: λx. λy. x - y
  cooked:    λ(x). λ(y). -(x, y)

g: { h: λ(acc, {k v}). acc + v  n: 1 }
  cooked:    let h = λ(acc, __p'0). let k = __p'0.k; v = __p'0.v in +(acc, v); n = 1
```

The cooker treats a source lambda's body as a fresh scope for `_` (§5.1).
Because the result is an ordinary `Lam`, everything after cooking
(inlining, demand analysis, STG, error traces) sees nothing new.

## 4. Destructuring, and what to share with 0.17

### 4.1 What the spike reuses

The declaration-head pattern code in `src/core/desugar/rowan_ast.rs` is:

- `ParamPattern` (simple, block, list with optional tail; nestable) and
  its parsers `parse_soup_as_pattern`, `parse_block_pattern`,
  `parse_list_pattern` and friends (about 300 lines);
- `desugar_declaration_body_with_patterns`, which turns patterns into
  synthetic parameters and the `let` bindings that take them apart (about
  250 lines).

The spike changes one thing: `desugar_declaration_body_with_patterns` takes
the body as a closure (`body_fn`) instead of a `Declaration`, so a lambda
can pass its body soup. Declarations pass a closure over their body
(`decl_body_fn`). Nothing else was copied or changed, and every pattern
case in §3.1 and §4.2 behaves as the named equivalent.

### 4.2 Arity and pattern mismatches behave as parameters do

Each case **[spike]** (`cases/basic.txt`) against the same function
declared with a head, on `master` **[ran]** (`cases/arity-named.txt`):

| Case | Lambda [spike] | Named function [ran] |
|---|---|---|
| `[[1, 2]]` into `[a, b, c]`, use `a` | `[1]` | `[1]` |
| `[[1, 2, 3]]` into `[a, b]`, use `a` | `[1]` | `[1]` |
| `xs` into `[a, b : t]`, use `t` | "tail of empty list" (on `[1]`) | the same |
| `[[]]` into `[h : t]`, use `h` | "head of empty list" | the same |
| `[{x: 1}]` into `{x y}`, use `y` | "key 'y' not found in block" | the same |
| `(λa, b. a + b)(1)`, rendered | "expected number, found null" | `f2(1)`: the same |
| `(λa, b. a + b)(1, 2, 3)` | "tried to call the number 3 as a function" | the same |
| `(λa. a)(1, 2)` | "tried to call the number 1 as a function" | the same |

So list patterns are lenient about length until an element is used, and
too few arguments make a partial application, in a lambda exactly as in a
declaration. Tightening either (round 3's tuple-typing bead
`eu-oaz72.195` is related) would apply to both at once if the code is
shared, which is the argument for sharing it.

### 4.3 The 0.17 block destructuring

The owner's 0.17 headline is block destructuring: `[k, v]: e` and `{x y}:
e` as declarations in a block (bead `eu-jnam` is the open investigation;
no plan exists yet). Those need the same two pieces as lambdas:

| Piece | Function heads (today) | 0.17 destructuring declarations | 0.18 lambdas |
|---|---|---|---|
| Parse a pattern from an element | `parse_soup_as_pattern` | the same, on the declaration head | the same, on each lambda parameter |
| Take a value apart | synthetic parameter + `let` round the body | a synthetic **binding** for the value, then one block binding per name (`__d = e; k = HEAD(__d); v = HEAD(TAIL(__d))`) | synthetic parameter + `let` round the body |
| Parser | the head is an `ARG_TUPLE` | `split_off_head` must accept a `LIST` or `BLOCK` element as a head (today it refuses any node but a name, parenthesised operator or bracket) | `LAMBDA_HEAD` (§3.5) |

**Recommendation [proposed]:** 0.17 moves the pattern code into
`src/core/desugar/pattern.rs`, with:

- `parse_pattern(&Soup) -> Option<ParamPattern>` (today's parsers);
- `bind_params(patterns, body_fn) -> (params, body)`: today's
  `desugar_declaration_body_with_patterns` with the spike's closure
  signature, used by function heads (and, in 0.18, lambdas);
- `bind_value(pattern, value_var) -> Vec<(name, accessor)>`: the
  accessor expressions on their own, used by destructuring declarations,
  and by `bind_params` to build its `let`s.

`bind_params` is then built on `bind_value`, so there is one place that
knows how `[a, b : t]` or `{x: [a, b]}` is taken apart. 0.18 lambdas call
`parse_pattern` and `bind_params` and add nothing to the module. If 0.17
does not make this split, 0.18 makes the closure change itself (as the
spike does), which is small; the cost of not sharing is a second copy for
destructuring declarations, not for lambdas.

## 5. Interactions

### 5.1 `_` and `_0` in a lambda body

> **Revised (decision 8 reversed):** a bare `_` directly in a body is
> legal. The error described below is not proposed any more; §10.1 has the
> revised rule, its evidence and the note that replaces the error. The
> table's error rows now give the curried function.

The body is a fresh `_` scope: an `_` there neither joins nor subsumes an
enclosing `_` lambda (round 3 §10.2). **[spike]** (`cases/interact.txt`):

| Case | Result |
|---|---|
| `[ys] map(λl. l map(_ * 10))` | `[[10,20,30]]`: `_` inside an argument is its own lambda |
| `[ys] map(λl. l map(_0 * _0))` | `[[1,4,9]]` |
| `ys map(_ + (λy. y * 10)(1))` | `[11,12,13]`: a lambda inside an `_` lambda is a value |
| `ns map(λx. x) map(_ * 2)` | `[6,-2,8]` |
| `ns map(λx. x + _)` | **error** (below) |
| `ns map(λx. _ + x)` | **error** |
| `ns map(λx. _0 + x)` | **error** |
| `ns map(λx. (_ + x))` | **error** |

**The hidden-lambda error.** A bare `_` or `_0` directly in the body, with
or without grouping parentheses, makes the whole body a second function:
`λx. x + _` is `λx. λa. x + a`. Round 3 recommended rejecting it; the
spike does, in the cooker, when a source lambda's cooked body is itself an
expression-anaphor lambda:

```
error: an expression anaphor ('_') directly in a lambda body makes a second, hidden function
  help: name another parameter instead (λx, y. …), or put the '_' inside an argument (λl. l map(_ + 1))
```

This is the first piece of narrowing `_`. It touches only code that uses
the new syntax, so it can ship with 0.18 whatever is decided about
subsumption (§9, decision 10).

Block anaphora and string anaphora directly in a body are **not**
rejected (§5.3, §5.4): making a block-valued or string-valued function is
what `•` and `"{}"` are for.

### 5.2 Sections

A section in a body is a closed function, as anywhere. A section *as* the
whole body makes a curried function **[spike]**:

| Case | Result |
|---|---|
| `ns map(λx. x) map(+ 1)` | `[4,0,5]` |
| `[ys] map(λl. l map(+ 1))` | `[[2,3,4]]` |
| `ns map(λx. + x) map(λf. f(1))` | `[4,0,5]`: each element became `λa. a + x` |
| `ns map(λx. (+ x)) map(λf. f(1))` | the same |

Legal, rarely meant, and the same as `neg1(x): -x` (§3.3). Recommended: no
error, a line in the gotchas. Sections stay the right spelling for one
operator: `map(+ 1)`, never `map(λx. x + 1)` (§7.1).

### 5.3 `•` and blocks

**[spike]**:

| Case | Result |
|---|---|
| `ns map(λn. { v: n }.(v * 2))` | `[6,-2,8]` |
| `ns map(λn. { m: n })` | `[{"m":3},{"m":-1},{"m":4}]` |
| `ns map(λn. { a: • b: n }) map(λf. f(0))` | `[{"a":0,"b":3},…]`: `•` makes a block function inside the lambda |
| `ns map(λx. { x: x })` | error: "binding 'x' refers to itself" |
| `ns map({ v: • }.(v * 2))` | `[6,-2,8]`: the pseudo-lambda, cooked to the same `λ(v). *(v, 2)` |

`{ x: x }` is the existing field-shadowing gotcha, and applies to lambda
parameters as to any outer name. The pseudo-lambda cooks to the same core
as the lambda that replaces it, so moving `lib/`'s 13 pseudo-lambdas to
lambdas changes no compiled code.

### 5.4 String anaphora

**[spike]**:

| Case | Result |
|---|---|
| `ns map(λn. "n={n}")` | `["n=3","n=-1","n=4"]`: a parameter interpolates like any name |
| `ns map(λn. ns map("{}:{n}"))` | `[["3:3","-1:3","4:3"],…]`: `{}` is the string's own parameter |
| `ns map(λn. "{}") map(λf. f(1))` | `["1","1","1"]`: a string function as the body |
| `ns map(λn. "{}" ++ "{n}")` | error "head requires a list, found <function>": `"{}"` is a function, as today |

No change: a string with `{}` is a function wherever it is.

### 5.5 Catenation precedence

The body is an ordinary soup, so its precedence traps are today's, with
today's notes **[spike]**:

| Case | Result |
|---|---|
| `xs map(λl. l head = 1)` | error, note: "'l head = 1' was read as 'l (head = 1)'; parenthesise the pipeline: '(l head) = 1'" |
| `xs map(λl. (l head) = 1)` | `[true,true,false]` |
| `ns map(λx. x abs + 1)` | error, note: "parenthesise the pipeline: '(x abs) + 1'" |
| `ns map(λx. x > 0 then(:pos, :neg))` | `["pos","neg","pos"]` |

A lambda introduces no new precedence. Its own extent is "to the end of
the expression", which is below every operator: `λx. x + 1` is never
`(λx. x) + 1`.

### 5.6 Metadata and backtick on a lambda-valued declaration

Metadata attaches to the declaration, whatever its body is **[spike]**
(`cases/tc.eu`, `out/tc.txt`): `` ` "Swap a pair." `` on `swap: λ[a, b].
[b, a]` documents it and `swap([1, 2])` is `[2,1]`; `` ` :target `` on
`t: [1, 2] map(λx. x * 10)` lists `t` as a target and `-t t` gives
`[10,20]`.

There is no metadata on a lambda itself. Backtick metadata attaches to
the next declaration, and a lambda is an expression. If one is ever
needed, `` λx. ` { … } e `` would be a new rule [proposed, not
recommended].

House style should still write `swap([a, b]): [b, a]` rather than `swap:
λ[a, b]. [b, a]` (§7.1). The two compile to the same thing.

### 5.7 The type checker

**[spike]** (`cases/tc.eu`, `eu check`):

| Case | `eu check` |
|---|---|
| `` ` { type: "number -> number" } `` `inc1: λx. x + 1`, then `inc1("a")` | warns "type mismatch calling 'inc1': expected number" |
| `` ` { type: "number -> string" } `` `inc2: λx. x + 1` | silent: a declared type is not checked against the body |
| the same on `inc3(x): x + 1` | silent |
| `[1, 2] map(λx. x str.to-upper)` | silent |
| `[1, 2] map(_ str.to-upper)` | silent |
| `[1, 2] map(str.to-upper)` | warns "expected [string], found [number]" |

A lambda-valued declaration is checked exactly as a function declaration
is: its declared type is used at call sites, and not checked against the
body (the same gap for both). A lambda passed to `map` is as silent as an
`_` lambda: the checker does not push the list's element type into the
parameter, where it does for a named function. Closing that gap would help
`_` and lambdas at once.

**Annotations: deferred.** There is no syntax for a typed parameter, and
0.18 does not need one: a lambda that needs a type is a function that
should be named, with `type:` metadata. A typed form such as `λ(x:
number). …` would collide with block-pattern syntax inside the
parentheses (`{x: px}` is a rename), so it needs its own study if ever
wanted [proposed, not recommended].

### 5.8 Error messages

The new errors, as the spike prints them (`cases/errors.txt`,
`out/errors.txt`) **[spike]**:

| Input | Message |
|---|---|
| `λx x + 1`, `λx y. x` | lambda parameters are separated by commas: write λa, b. … (or λ(a, b). …) |
| `λ. 1` | a lambda needs at least one parameter: λx. … |
| `λx. )` | a lambda needs a body after the dot: λx. x + 1 |
| `λx)` | a lambda's parameters end with a dot: λx. … |
| `λ3. x`, `λ"x". 1`, `λ(x + 1). x`, `λf(x). x` | a lambda parameter must be a name or a destructuring pattern ([a, b], [h : t] or {x y}) |
| `λx, x. x` | lambda parameter 'x' is named twice |
| `λ: 1`, `λx: 2` (old names) | 'λ' is the lambda marker and cannot start a name: quote the name instead ('λ': … or 'λx': …) |
| ~~`λx. _ + x`~~ | ~~an expression anaphor ('_') directly in a lambda body makes a second, hidden function~~: dropped by the revision (§10.1) |

The revision removes the first row's comma message as well: `λx y. x` is
now legal, and `λx x + 1` is reported as a missing dot (§10.2). The rest
are parse errors with a source range, so the LSP shows them as
diagnostics too. Proposed for the implementation:

- **The 0.13 note for `x -> …` changes** from "eucalypt has no arrow
  functions; '->' is the const operator, not lambda syntax" to "'->' is the
  const operator; write a function as λx. …" [proposed]. Fixtures 036 and
  268 change their expected text; fixture 061 (`lambda x: x * 2`) gains the
  same hint.
- **`λx, x`** is rejected, but a declaration `f(x, x): x` is accepted on
  `master` and silently uses one of them **[ran]** (`f(1, 2)` is `1`). The
  two should agree; rejecting both is the fix (Appendix C).
- Each new error needs a fixture with an `.expect` sidecar and a pinned
  location, per the harness rules.

### 5.9 Formatter, LSP, tree-sitter, Emacs and VS Code

- **Formatter [spike].** `eu fmt --reformat` normalises spacing and keeps
  parentheses as written (`out/fmt.txt`): `λ x .x+1` → `λx. x + 1`;
  `λa,b.  a + b` → `λa, b. a + b`; `λ( a , b ). a` → `λ(a, b). a`;
  `λ[h : t].h` → `λ[h : t]. h`. Conservative `eu fmt` leaves the text
  alone, as it does for all expressions. The spike's formatter is
  `reformat_lambda` in `src/syntax/export/format.rs` (25 lines).
- **LSP [proposed].** Parse errors already reach diagnostics (the spike
  adds `InvalidLambda` to `diagnostics.rs`). Semantic tokens, hover,
  go-to-definition, references and rename need each name in a
  `LAMBDA_HEAD` (and each name in its patterns) treated as a binding site
  scoped to the lambda's body, as function-head parameters are today
  (`semantic.rs` already has a test for block-destructuring parameters).
  The pipeline already records inferred `lambda_params` types by position,
  which hover can use for lambda parameters as it does for `_`.
- **Tree-sitter [proposed].** `λ` is in `IDENTIFIER_RE`'s Greek range
  (`Ͱ-Ͽ`), so today `λx` highlights as one identifier. The grammar
  needs `λ` removed from the identifier *start* class (kept in the
  continuation class), a `lambda` rule (`'λ'`, optional parentheses,
  `_bracket_param`s each optionally followed by a comma (§10.2), `'.'`, then the rest of the
  expression with lowest precedence), and the queries need the marker as a
  keyword and the parameters as `@variable.parameter`.
- **Emacs [proposed].** The quail input method (`eucalypt-mode.el`) uses
  backslash chords for characters whose ASCII spelling is ordinary code.
  Add `\lambda → λ`, and the short `\la → λ`. A bare `\l` is not
  recommended: it would shadow any future `\l…` chord. Font-lock and
  imenu follow tree-sitter.
- **VS Code [proposed].** Add `λ` to the Unicode picker in
  `src/extension.ts` ("Lambda (\lambda)"), a `lambda` scope in
  `eucalypt.tmLanguage.json`, and optionally a snippet `lam` →
  `λ${1:x}. ${0}`.

## 6. The worked examples

### 6.1 All 32, with the house-style choice

All 32 of round 3's worked examples give today's results with the new
syntax **[spike]** (`worked/lambda.eu`, `out/worked.lambda.txt`, compared
with `out/worked.today.txt` from `master`), and `eu check` is clean on the
file. The table gives today's spelling **[ran]**, the lambda **[spike]**,
and which one house style would use, given the guidance in §7.1.

| # | Today [ran] | Lambda [spike] | House style |
|---|---|---|---|
| w01 | `{ m(p): line str.matches?(p) }.(pats filter(m))` | `pats filter(λp. line str.matches?(p))` | **λ** |
| w02 | `{ has-key(k, [ek, ev]): ek = k }.(defs filter(has-key(key)))` | `defs filter(λ[k, _]. k = key)` | **λ**: destructures |
| w04 | `xs mapcat({x: •}.(ys map(f(x))))` | `xs mapcat(λx. ys map(λy. f(x, y)))` | **λ**: nested |
| w05 | `map({k: •}.[k, lookup(k, cfg)]) block` | `map(λk. [k, lookup(k, cfg)]) block` | **λ** |
| w06 | `foldr({k: • e: •}.([[k, e]] block), v, ks)` | `foldr(λ(k, e). [[k, e]] block, v, ks)` | **λ** |
| w07 | `map(dict.get-in-or(d, "?"))` | `map(λk. d dict.get-or(k, "?"))` | flipped variant |
| w08 | `map(lookup-or-in(counts) flip @ 0)` | `map(λk. counts lookup-or(k, 0))` | **λ** |
| w09 | `{ f(b, acc): lookup-or(:b, acc, b) }.(foldr(f, 0, bs))` | `foldr(λ(b, acc). lookup-or(:b, acc, b), 0, bs)` | **λ**: reordered |
| w10 | `filter(∉ spec-keys)` | `filter(λk. (k ∈ spec-keys) not)` | section |
| w11 | `{ branch-ok?(b): (b lookup-or(:x, null)) = null }.(ts any(branch-ok?))` | `ts any(λb. lookup-or(:x, null, b) = null)` | **λ** (or keep the name if it documents) |
| w12 | `{ is-id?(f): head(f) = "#" }.(frags filter(complement(is-id?)))` | `frags filter(λf. head(f) != "#")` | **λ** |
| w13 | `map({ nv: • }.(cfg alter-value(:port, nv)))` | `map(λnv. cfg alter-value(:port, nv))` | **λ** |
| w14 | `map({ nv: • }.([10, 20] update-nth(0, -> nv)))` | `map(λnv. [10, 20] update-nth(0, -> nv))` | **λ**; `->` stays const |
| w15 | `filter(dvsr % _ = 0)` | `filter(λx. dvsr % x = 0)` | `_` |
| w16 | `{ op-column?(j): vec.nth(j, op-row) != space }.(… filter(op-column?))` | `filter(λj. vec.nth(j, op-row) != space)` | **λ** (or keep the name) |
| w17 | `{ near?(d, p, q): first(q) - first(p) <= d }.(pts take-while(near?(1, h)))` | `pts take-while(λq. first(q) - first(h) <= 1)` | **λ** |
| w18 | `map((vertices !! _) ; first)` | `map(λi. vertices !! i first)` | `_` and composition |
| w19 | `map(_ ∈ hit then(1, 0))` | `map(λx. x ∈ hit then(1, 0))` | `_` |
| w20 | `{ begins?(design, p): … }.(patterns filter(begins?(design)))` | `patterns filter(λp. design str.starts-with?(p))` | **λ** |
| w21 | `{ add(k, d, y): d dict.update-strict(y, + k, 0) }.(… foldl(add(10), dict.empty))` | `foldl(λ(d, y). d dict.update-strict(y, + 10, 0), dict.empty)` | **λ** |
| w22 | two-line helper `better?(dist, c)` | `filter(λc. via(c) < (dist dict.get-or(c, 100)))` | **λ** (or keep the name) |
| w23 | `map(_0 + max(_0, 3))` | `map(λx. x + max(x, 3))` | **λ**: reused parameter |
| w24 | `filter(lookup(:tag) ; (= :quux))` | `filter(λb. lookup(:tag, b) = :quux)` | composition |
| w25 | `foldl(_0 set.add(_1), ∅, [3, 1])` | `foldl(λ(s, x). s set.add(x), ∅, [3, 1])` | **λ**: no numbered placeholders |
| w26 | `update-nth(1, _ * 100)` | `update-nth(1, λx. x * 100)` | section, `* 100` |
| w27 | `{ with-tags: flip(merge)({ tags: [:a] }) }` | `{ with-tags: λb. merge(b, { tags: [:a] }) }` | **named declaration**, `with-tags(b): b merge({ tags: [:a] })` |
| w28 | `map(cfg _)` | `map(λf. f(cfg))` | `_` |
| w29 | helper `entering(beams, col)` | `map(λc. [c, beams dict.get-or(c, 0)])` | **λ** |
| w30 | `over-sliding-pairs(_1 - _0)` | `over-sliding-pairs(λ(a, b). b - a)` | **λ**: reordered |
| w31 | `map(str.split-on(","))` | `map(λs. str.split(s, ","))` | flipped variant |
| w32 | `map(_ > 0 then(:pos, :neg))` | `map(λx. if(x > 0, :pos, :neg))` | `_` with `then` |
| w33 | `map(lookup-in(cfg) ; str.to-upper)` | `map(λk. lookup(k, cfg) str.to-upper)` | composition |

The lambda column writes multi-parameter lambdas in call arguments with
parentheses, as §7.1 recommends; `worked/lambda.eu` has both spellings
across the file (w06, w09, w21, w25 and w30 without parentheses there),
and both run.

Count: **λ in 20** (w01, w02, w04, w05, w06, w08, w09, w11, w12, w13, w14,
w16, w17, w20, w21, w22, w23, w25, w29, w30); **today's `_`, section,
composition or flipped variant in 11** (w07, w10, w15, w18, w19, w24, w26,
w28, w31, w32, w33); **a named declaration in 1** (w27). w11, w16 and w22
are judgement calls: a named helper whose name says something
(`op-column?`, `better?`) is still good style.

### 6.2 The four losses

The four that no hole rule could write (round 3 §9.1) **[spike]**:

| # | Lambda | Note |
|---|---|---|
| w04 | `xs mapcat(λx. ys map(λy. f(x, y)))` | nested lambdas; the pseudo-lambda cannot nest |
| w06 | `foldr(λ(k, e). [[k, e]] block, v, ks)` | two parameters, in a call with other arguments: parentheses recommended |
| w14 | `[5] map(λnv. [10, 20] update-nth(0, -> nv))` | `->` in the body is still const |
| w32 | `[1, -1] map(λx. if(x > 0, :pos, :neg))` | works, but house style keeps `map(_ > 0 then(:pos, :neg))` |

## 7. Style guidance

### 7.1 Draft paragraph for `docs/eucalypt-style.md` [proposed]

To go under "Sections and anaphora", renamed "Sections, anaphora and
lambdas":

> **Lambdas.** `λx. e` makes an anonymous function. Use one only when all
> of these hold:
>
> - the function is used once, as an argument (to `map`, `filter`, a fold
>   and so on);
> - no section, partial application, composition, flipped prelude variant
>   (`lookup-in`, `str.split-on`) or one-level `_` says it as clearly;
> - it is short: one expression that fits on the line.
>
> That usually means a parameter is used twice or not first
> (`map(λk. [k, lookup(k, cfg)])`), a callback takes its parameters in an
> order no prelude function matches (`foldl(λ(acc, x). acc set.add(x), ∅)`),
> an element is taken apart (`filter(λ[k, _]. k = key)`), or one function
> is nested in another (`mapcat(λx. ys map(λy. [x, y]))`). Prefer `map(+
> 1)` to `map(λx. x + 1)`, and `filter(_ > 0)` to `filter(λx. x > 0)`.
>
> - Never declare a function as a lambda: write `inc(x): x + 1`, not `inc:
>   λx. x + 1`.
> - Anything longer than a line, or worth a name, gets a named declaration.
> - When a lambda with two or more parameters is one of several call
>   arguments, leave out the commas between its parameters, or put them
>   in parentheses: `foldl(λacc x. acc + x, 0, xs)` or
>   `foldl(λ(acc, x). acc + x, 0, xs)`.
> - Write a space after the dot.
> - Prefer a named parameter to `_` directly in a lambda body:
>   `λx. x + _` adds a hidden second parameter, so write `λx y. x + y`.
>   `_` inside an argument is fine: `λl. l map(_ + 1)`.
> - The pseudo-lambda `{x: •}.(…)` is superseded: use `λx. …`.

### 7.2 Where the docs state the "no lambdas" stance

Round 3 §7.1 found seven places (counting `monads.md` and `io.md` as
one). On `master` they hold eleven passages, and three more files touch
the subject. Each rewrite [proposed]:

| Place | Today | Rewrite |
|---|---|---|
| `docs/guide/anaphora.md`, opening | "Eucalypt doesn't have a lambda syntax in itself and prefers to encourage other approaches in most cases where you would use a lambda." then "through the combination of … block anaphora and generalised lookup, you can express arbitrary lambdas" | "Eucalypt has an explicit lambda, `λx. e` (see [Functions](functions-and-combinators.md)), but for most small functions it prefers other approaches: named functions; function values from composites, combinators and partials; and anaphoric expressions, blocks or strings. This chapter covers the anaphora." Drop the "express arbitrary lambdas" paragraph. |
| `anaphora.md`, the `_` caveat | "Anaphoric expressions are not, and not intended to be, a fully general lambda syntax. Unlike explicit lambda constructions, you cannot nest anaphoric expressions." | Keep the first sentence; replace the second with "When the scope of `_` is not obvious, or you need to nest, write a lambda: `λl. l map(_ + 1)`." |
| `anaphora.md`, "Pseudo-lambdas" | "…cannot (at least for now) be nested. It is to be regarded as a stylistic anti-pattern, use alternatives where available." | Retitle "Pseudo-lambdas (superseded)": "`{ x: • y: • }.(x + y)` is the same function as `λx, y. x + y`, and was the way to write one before lambdas. Use a lambda instead." |
| `anaphora.md`, "Summary" | "…the clearest is just defining them with names … The only things you should be tempted to define on the spot are things that are simple enough that the various species of anaphora can handle them neatly." | "…the clearest is still a named function declaration, and for anything even slightly complicated it should be the default. On the spot, use a section or anaphor for a one-level expression, and a short lambda where a parameter must be named (see the style guide)." |
| `docs/faq.md`, "Why is there no lambda syntax?" | "Eucalypt deliberately omits lambda expressions. Instead, use: …" | Retitle "Does eucalypt have lambdas?": "Yes, `λx. e` (0.18), but they are the last resort, not the first. Prefer, in order: named functions for anything non-trivial; sections (`+ 1`); partial application; anaphora (`_`, `{}`); and a lambda when a parameter must be named because it is used twice, out of order or destructured." Add `result4: [1, 2, 3] map(λx. x + 1) //=> [2, 3, 4]`, marked as the spelling to avoid when a section works. |
| `docs/welcome/index.md`, note | "Anaphora … are generally preferable to the full generality of lambdas. If the idea is too complex to be expressed with anaphora, it should generally be explicitly named." | "Anaphora … are generally preferable to lambdas (`λx. e`). If the idea is too complex for an anaphor, name it, or for a one-off, write a short lambda." |
| `docs/guide/functions-and-combinators.md`, "Building Functions without Lambdas" | "Eucalypt does not have a lambda syntax. Instead, you build functions from: …" | Retitle "Building functions": the same five-item list, then a sixth, "**Lambdas** — `λx. e`, `λ(acc, x). e`, `λ[k, v]. e`, for a one-off function whose parameter needs a name", and a new subsection "Lambdas" giving the syntax (§3), the body-extent rule and destructuring, linking to the style guide. The chapter's "What you'll learn" line, "without lambdas", becomes "with and without lambdas". |
| `docs/reference/syntax.md`, note | "There are no explicit lambda expressions in Eucalypt right now." | Replace with a "Lambdas" section: the grammar of §3.1, the separator rule of §3.3, the body extent, `λ` reserved at the start of a name. |
| `docs/appendices/syntax-gotchas.md`, "Lambda Syntax Does Not Exist" | lists `\x -> x + 1`, `\|x\| x + 1`, `fn(x) => x + 1` as invalid; `->` is const | Retitle "Lambda syntax: `λx. e`, not `\x -> e`": keep the three invalid forms and `x -> x + 1` (const), add the right form, and new gotchas: the body runs to the end of the expression (parenthesise mid-pipeline); `λx. -x` and `λx. + x` are sections (curried); `_` directly in a body is an error; `λ` cannot start a name (quote it). |
| `docs/guide/monads.md` | "This desugars to (pseudocode — `λ` is not real eucalypt syntax; eucalypt has no lambda expressions)" | "This desugars to:" — the pseudo-code is now real syntax (`λr. io.bind(…)`), and can become a runnable example. |
| `docs/guide/io.md` | "(Eucalypt has no anonymous-lambda syntax — `_(r): expr` is declaration syntax, not a function value; the continuation must be a named function or a partially-applied one.)" | "(`_(r): expr` is declaration syntax, not a function value; the continuation can be a named function, a partial application or a lambda, `λr. io.return(r.stdout)`.)" |
| `docs/reference/agent-reference.md`, `docs/appendices/cheat-sheet.md`, `docs/llms.txt` | "Pseudo-lambda via block anaphora" example; anaphor sections; the llms.txt line "absence of lambda syntax" | Add the lambda row to the operator/syntax tables and pitfalls, mark the pseudo-lambda superseded, and change the llms.txt line to "lambda syntax (`λx. e`)". `docs/llms-full.txt` is regenerated. |

`docs/understanding/philosophy.md` speaks of "allowing lambdas to live in
and amongst" data, in the sense of functions as values; it needs no
change.

## 8. Implementation plan for 0.18

### 8.1 Prerequisites in 0.17

| PR | Content | Size | Merge |
|---|---|---|---|
| **0.17-a: shared pattern module** | Move `ParamPattern`, its parsers and `desugar_declaration_body_with_patterns` into `src/core/desugar/pattern.rs`, with `parse_pattern`, `bind_params` (closure body) and `bind_value` (§4.3). Part of, or just before, the block-destructuring work | about 600 lines moved, 50 changed | refactor: `rig-review` |
| **0.17-b: `λ` deprecation warning** | Warn on names starting with `λ` (§2.3); quote the five harness names | about 30 lines, five test lines | owner (it announces a language change) |

### 8.2 0.18

| # | PR | Content | Size (from the spike) | Depends on |
|---|---|---|---|---|
| 1 | **Syntax** | Lexer (`LAMBDA_MARK`, lambda-head mode, `:λ` symbols), the four syntax kinds, `parse_lambda_head` and `wrap_lambdas`, AST types, `Element::Lambda` in the validator, `InvalidLambda` parse errors through diagnostics, WASM and `syntax/error.rs`, `eu fmt --reformat`. Parser unit tests (`verify_expr` cases for each §3 form, including blocks and nested lambdas), and an `ast` dump fixture | about 300 lines of code, 200 of tests | 0.17-b |
| 2 | **Desugar and errors** | `desugar_lambda` through `bind_params`; cook's fresh `_` scope, and the note for a function-valued body reaching a value position (§10.1); the `->` note rewritten; harness tests for §3–§5 (each gating, fault-injection verified); error fixtures for §5.8 with `.expect` sidecars; fixtures 036, 061, 268 updated; duplicate parameter names rejected in declarations too (Appendix C) | about 150 lines of code, 400 of tests | 1, 0.17-a |
| 3 | **Docs** | §7.1 and §7.2; syntax reference; gotchas; cheat sheet; agent reference; `llms*.txt` | docs only | 2 |
| 4 | **Tooling** | Tree-sitter grammar and queries (regenerated parser and WASM), Emacs quail and font-lock, VS Code grammar, picker and snippet, LSP binding sites for lambda parameters (semantic tokens, hover, definition, references, rename) | medium; the LSP part is the largest | 1 |
| 5 | *optional:* **`lib/` pseudo-lambdas** | The 13 `{x: •}.(…)` sites in `lib/prelude.eu` and `lib/lens.eu` become lambdas. Same compiled core (§5.3), so no performance risk; the prelude blob is regenerated | small | 2 |

PRs 1 and 2 could be one PR; two keeps the parser change reviewable on its
own. Both are a new language feature, so **the owner merges them**
(`REVIEW.md`); 3 and 4 follow the usual review. Total: medium, about two
weeks of agent work, most of it tests, docs and tooling. The spike's own
code is about 500 lines (`lambda4.patch`).

**What waits on 0.17.** Only 0.17-a is a real dependency, and only to avoid
a second copy of the pattern code: without it, PR 2 makes the spike's
closure change itself. Nothing in the lambda work blocks 0.17 or needs
0.17's destructuring to ship first.

**Narrowing `_`.** The revision drops the hidden-lambda error (§10.1), so
lambdas narrow nothing: a lambda body is a fresh `_` scope, and otherwise
`_` behaves in it as anywhere. Retiring subsumption (round 3 decision 4) remains a
separate decision (§9, decision 10). If taken, it is one more PR in 0.18:
a warning in cook, with errors one release later.

## 9. Decisions for the owner

Recommended answers in brackets. **Owner's answers, 2026-12-20:** every
recommendation accepted except decision 8, reversed (§10.1); and a new
decision 14, optional commas (§10.2). On 2026-12-21 the owner confirmed §10's
recommendations for both. Each item below carries the answer.

1. **Owner: accepted.** **Reserve `λ` with a warning release first?** [yes: warn in 0.17 on
   names starting with `λ`, reserve in 0.18]. The only breakage in the
   repository is five harness tests; the warning costs about 30 lines.
2. **Owner: accepted.** **Keep `λ` usable inside names (`fooλ`) and as a symbol (`:λ`)?**
   [yes, both]. Only the start of a name is reserved; `'λ'` stays a name.
3. **Owner: accepted.** **The separator: a `.` outside brackets, lexed alone inside the head,
   so `λx.-x` is `λx. -x`?** [yes]. Style asks for a space after the dot;
   the grammar does not.
4. **Owner: accepted; the style rule now also allows leaving out the
   commas (§10.2).** **Parentheses round parameters: optional, recommended in style when a
   multi-parameter lambda is one of several call arguments?** [yes]. The
   parse is unambiguous either way (§3.2); requiring them in some
   positions only would be harder to explain.
5. **Owner: accepted.** **Destructuring and arity exactly as in declaration heads**, sharing
   the code (§4)? [yes]. Including today's leniency: short list patterns
   fail only when an element is used, and too few arguments make a partial
   application.
6. **Owner: accepted.** **Move the pattern code into `src/core/desugar/pattern.rs` as part of
   0.17's block destructuring**, so 0.18 lambdas reuse it (§4.3)? [yes].
7. **Owner: accepted.** **Reject duplicate parameter names in lambdas, and in declarations
   too?** [yes]. Declarations accept `f(x, x)` today (Appendix C).
8. **Owner: reversed; a bare `_` is legal (confirmed 2026-12-21).** ~~Reject a bare `_` or `_0`
   directly in a lambda body, with the text in §5.1? [yes].~~ Revised
   answer (§10.1): legal, meaning extra parameters after the named ones
   (`λx. x + _` is `λx, a. x + a`), like a section, `•` or `"{}"` as the
   body; a diagnostic note when such a function reaches a value position;
   a style rule preferring a named parameter.
9. **Owner: accepted.** **A section as a whole body (`λx. + x`, `λx. -x`): legal, with a
   gotcha?** [yes, no error].
10. **Owner: accepted: parked.** **Narrowing `_` beyond decision 8 (retiring subsumption):** [keep it
    parked; decide when 0.18's scope is set, with a warning release first
    if taken]. Decision 8 does not depend on it.
11. **Owner: accepted.** **No typed-parameter syntax in 0.18** (a lambda that needs a type
    should be a named function with `type:` metadata)? [yes, deferred].
12. **Owner: accepted, with §7.1 as revised in §10.** **The style rules in §7.1**, including "never `f: λx. …`" and "the
    pseudo-lambda is superseded"? [yes]. A lint for `f: λx. …` is not
    needed now.
13. **Owner: accepted.** **Editor input: `\lambda` and `\la` in the Emacs input method, `λ` in
    the VS Code picker**? [yes]; not a bare `\l`.
14. **Owner: proposed by the owner; accepted as recommended in §10.2
    (2026-12-21).** Commas between
    lambda parameters optional, as between block entries (`λa b. e`,
    `λa, b. e` and `λa b, c. e` all legal), in the lambda's own parameter
    list only: not inside a list pattern (`λ[a, b]` keeps its comma) and
    not in declaration heads (`f(x, y)` keeps its comma). [yes].

## 10. Revision: anaphora in a body, and optional commas

The owner's answers to §9 accept every recommendation except decision 8,
and add optional commas between parameters. This section works out both.
**[rev1]** marks a run on the spike with two changes on top of
`lambda4.patch`: the hidden-lambda check removed from the cooker, and the
"separated by commas" error removed from the parser
([`rev1/rev1.patch`](2026-12-14-lambda-round-4/rev1/rev1.patch), 26 lines
removed, 2 added). Cases and outputs: `rev1/cases.txt`, `rev1/out.txt`,
`rev1/commas-today.txt`, `rev1/commas-today.out.txt`.

### 10.1 Decision 8: expression anaphora inside a lambda

**What round 4 already allowed.** Decision 8 rejected only one position:
an `_` or `_0` in the body's *own* expression, so that the whole body
became an `_` lambda (`λx. x + _`, `λx. (_ + x)`). An `_` inside an
argument, list item or block within the body was legal and is unchanged:
`λl. l map(_ + 1)`, `λk. ks filter(_ != k)`, `λl. l ++ filter(_ > 1, l)`
(`[[1,2,3,2,3]]`, **[rev1]** b1). That covers most uses of `_` inside a
lambda.

**The revised rule.** An expression anaphor directly in a lambda body
is legal. It makes the body a function of further parameters, which come
after the named ones. Because eucalypt curries, `λx. x + _` (that is,
`λx. λa. x + a`) is the same function as `λx, a. x + a` **[rev1]**:

| Case | Result |
|---|---|
| `ns map(λx. x + _) map(λf. f(10))` | `[13,9,14]` |
| `ns map(λx. _ + x) map(λf. f(1))` | `[4,0,5]` |
| `ns map(λx. _0 * x + _0) map(λf. f(2))` | `[8,0,10]` |
| `(λx. x + _)(1, 2)` | `3`: two arguments at once |
| `zip-with(λx. x * 10 + _, ys, ys)` | `[11,22,33]`: usable as a two-parameter function |
| `(λx. _0 + _1 + x)(1, 2, 3)` | `6` |
| `ns map(λx. + x) map(λf. f(1))` | `[4,0,5]`: the section body, the same function as `λx. _ + x` |
| `ys map(_ + (λy. y * _)(1)(10))` | `[11,12,13]`: the inner `_` belongs to the lambda's body, not to the outer `_` lambda |

**Why legal is consistent.** Decision 9 already makes a section as the
body legal, and `λx. + x` is the same function as `λx. _ + x`. Round 4
also left `•` and `"{}"` directly in a body legal. With the revision, all
three kinds of anaphora and sections follow one rule: *a body that is
itself a function makes a curried lambda*. The error would have been the
only exception, and it was triggered by spelling (`_ + x`) rather than by
meaning (`+ x`).

**What stays.** The body is still a fresh `_` scope: an `_` in it never
joins an enclosing `_` lambda, and an enclosing `_` never reaches into it
(the last row above). That part of round 4, not the error, is what keeps
the subsumption traps T3 and T7b (round 3 §11) away from code that uses
lambdas to avoid them. The alternative reading, where `_` in a body joins
an enclosing `_` lambda, would bring them back and is not proposed.

**What it costs.**

- **The mistaken `_`.** Someone who writes `ns map(λx. _ * 2)`, meaning
  `_` to be `x`, gets a list of functions, and an error only when a value
  is needed **[rev1]** (a9):

  ```
  error[EU-EVAL-TYPE]: type mismatch: expected a primitive value, found a function
    │ r: ns map(λx. _ * 2)
    │               ^
    = a function value cannot be used directly here; it must first be called with all of its remaining arguments
  ```

  The location is right; the reason is missing. **Proposed:** a note in
  the family the diagnostics already print for `max(_, x)` (b4, "'_' is
  the whole of argument 1, so that argument is the identity function"):
  "'_' directly in a lambda body adds a parameter: 'λx. _ * 2' is 'λx, a.
  a * 2'; to use 'x', write its name" [proposed], and the same for a
  section body. It needs the cooker to mark a source lambda whose body
  became a function, which the spike's check already detects.
- **Subsumption inside such a body.** Where the body's own expression has
  an `_`, an `_` inside its arguments is pulled into it, exactly as at
  top level today: `[ys] map(λl. _ ++ filter(_ > 1, l))` cooks to
  `λ(l). λ(a, b). ++(a, filter(>(b, 1), l))` **[rev1]** (b2, `eu dump
  cooked`), as `[ys] map(_ ++ filter(_ >
  1, ys))` does on `master` (b3). Round 4's error would have kept every
  lambda body free of subsumption; now that holds only for bodies without
  a top-level `_`, which the style rule below asks for. Retiring
  subsumption (decision 10, parked) would remove the trap everywhere;
  this revision neither needs nor blocks it.
- **Nothing else changes.** The identity trap `λx. max(_, x)` (b4) is
  about `_` inside an argument, legal in round 4 too, and keeps its
  existing note.

**Recommendation: legal** (decision 8 reversed), with the note above, a
gotcha line (beside the one for section bodies, §5.2), and the §7.1 style
rule "prefer a named parameter to `_` directly in a lambda body". PR 2
loses the hidden-lambda error and gains the note, which is less code.

### 10.2 Optional commas in the parameter list

**Where commas are optional today.** Only between block entries and in
block patterns. Everywhere else in an expression a space means
catenation, so commas are what separate items **[rev1]**
(`commas-today.out.txt`; the patch does not touch these):

| Case | Result |
|---|---|
| `{ a: 1 b: 2 }` | `{"a":1,"b":2}`: optional |
| `{ f({a b}): a + b }.f({a: 1 b: 2})` | `3`: optional in a block pattern |
| `[1 2 3]` | error: "tried to call the number 3 as a function", with the catenation note |
| `f(1 2)` | the same error: an argument list needs its commas |
| `f(x y): x + y` | error: "invalid formal parameter in function definition" |
| `f([a b]): a + b` | error: "unresolved variable 'a'" (a list pattern needs its commas) |

Block entries can drop commas because each is self-delimiting (it starts
with `name:`), and a block pattern holds only names.

**A lambda's parameter list is like a block pattern, not an argument
list.** From `λ` to the dot the parser reads only parameters, each a
single element (a name, `[…]` or `{…}`), never an expression, so there is
no catenation to confuse with. A space separates parameters as clearly as
a comma does, and the two can be mixed **[rev1]**:

| Case | Result |
|---|---|
| `zip-with(λa b. a + b, ys, ns)` | `[4,1,7]` |
| `foldl(λacc x. acc ++ [x], [], ys)` | `[1,2,3]`: the only commas are the call's |
| `(λa b c. [c, b, a])(1, 2, 3)` | `[3,2,1]` |
| `zip-with(λ(a b). a + b, ys, ys)` | `[2,4,6]` |
| `(λa b, c. [a, b, c])(1, 2, 3)` | `[1,2,3]`: mixed, as blocks allow |
| `foldl(λacc [k, v]. acc + v, 0, [[:a, 1], [:b, 2]])` | `3` |
| `zip-with(λ{x} {y}. x + y, ps, ps)` | `[3,7]` |
| `zip-with(λp q.p.x + q.y, ps, ps)` | `[3,7]`: the dot rule (§3.3) is unchanged |
| `{ f: λa b. a + b  g: f(1, 2) }.g` | `3`: block splitting is unchanged |
| `(λa. λb c. [a, b, c])(1)(2, 3)` | `[1,2,3]` |
| `(λ a  b . a - b)(10, 3)` | `7` |

**No parsing ambiguity.** The head ends at the first `.` outside
brackets, or at `:`, another operator or an unbalanced closing bracket
(§3.3), so the parameters are exactly the elements before it. The
parser change is one deleted error (`rev1.patch`): the spike already
recovered from a missing comma by treating it as present.

**Where commas stay required.**

- **Inside a list pattern.** `λ[a b]. a` is an error **[rev1]** (c12),
  as `f([a b])` is in a declaration head: a list pattern's items are
  list items. Only the lambda's own parameter list changes.
- **In declaration heads.** `f(x y): …` stays an error. A declaration
  head mirrors its call, `f(1, 2)`, where a space means catenation;
  letting the head drop commas while the call cannot would break the
  analogy. Not recommended.

**What it costs.**

- **A missing dot is reported less well.** `(λa b a + b)(1, 2)` now
  reads `a b a` as three parameters, and the spike reports four labels:
  a bad parameter at `+`, `a` and `b` "named twice", the missing dot and
  the missing body **[rev1]** (c11). With commas required, the first
  error was "separated by commas" at the second name. **Proposed:** when
  a token that cannot start a parameter arrives before the dot, report
  only "a lambda's parameters end with a dot: λx. …" at that token, and
  suppress the duplicate-name check for that head [proposed].
- **Two spellings.** As for blocks: the formatter keeps what is written
  (`eu fmt --reformat` normalises spacing, so `λa  b .` becomes
  `λa b.`); no lint.
- **Typed parameters later (decision 11, deferred).** A future
  annotation could not be `λx: number y. …`, but `:` already ends the
  head, so that form was never available; any annotation syntax needs
  its own brackets with or without this change.
- **Tooling.** The tree-sitter rule takes an optional comma after each
  parameter; nothing else in §5.9 changes.

**Effect on §3.2.** Leaving the commas out removes the problem decision
4's style rule addresses: in `foldl(λacc x. acc + x, 0, ys)` every comma
belongs to the call. The grammar part of decision 4 (parentheses
optional) stands; the style rule becomes "omit the commas, or
parenthesise" (§7.1).

**Recommendation: yes.** Commas optional and mixable in a lambda's own
parameter list, as between block entries; required, as today, inside
list patterns and in declaration heads; the missing-dot error improved as
above. Decision 14 in §9.

## Appendix A: the spike

A throwaway build, kept only as
[`lambda4.patch`](2026-12-14-lambda-round-4/lambda4.patch) (no branch, no
PR). It applies to `master` `114a532`. It starts from round 3's lambda
patch, keeping its desugar and cook changes, and replaces round 3's scan of
operator soup with a real token and node:

- `src/syntax/rowan/lex.rs`: `λ` is not a name start; `LAMBDA_MARK`;
  lambda-head mode and `LAMBDA_DOT` (§3.3); `:λ` stays a symbol.
- `src/syntax/rowan/kind.rs`: `LAMBDA_MARK`, `LAMBDA_DOT`, `LAMBDA_HEAD`,
  `LAMBDA`.
- `src/syntax/rowan/parse.rs`: `parse_lambda_head` (an element) and
  `wrap_lambdas` (the post-parse pass, §3.5).
- `src/syntax/rowan/ast.rs`: `Lambda`, `LambdaHead`, `Element::Lambda`.
- `src/syntax/rowan/validate.rs`, `error.rs`, `src/syntax/error.rs`,
  `src/driver/lsp/diagnostics.rs`, `src/wasm_pipeline.rs`: the
  `InvalidLambda` parse error, duplicate names and empty bodies.
- `src/core/desugar/rowan_ast.rs`: `desugar_lambda` on the node, through
  the shared pattern code with a closure body (round 3's refactor).
- `src/core/cook/mod.rs`: a source lambda's body is a fresh `_` scope
  (round 3), and the hidden-lambda error (§5.1).
- `src/core/error.rs`: `CoreError::Lambda`.
- `src/syntax/export/format.rs`: `reformat_lambda`.
- `tests/harness/{029,034,036,043,044}_*.eu`: `λ:` → `'λ':`.

Its diff is 501 lines added and 28 removed across 18 files. It has
spike-quality code (round 3's now-unused `trailing` parameter is left in
place, and the hidden-lambda check matches the cooker's generated names),
and is not a basis for the implementation beyond its structure.

**The revision's spike [rev1]** is `lambda4.patch` plus
[`rev1/rev1.patch`](2026-12-14-lambda-round-4/rev1/rev1.patch): the
hidden-lambda check in `src/core/cook/mod.rs` and the "separated by
commas" error in `src/syntax/rowan/parse.rs` removed (§10). On it the
full harness gives **972 passed, 0 failed**, and `cargo test --release
--lib syntax` **197 passed, 0 failed**: no existing test depended on
either check.

Full harness on the spike **[spike]**:

```sh
cargo test --release --test harness_test
```

Result: **972 passed, 0 failed** (282.7 s). The syntax unit tests,
`cargo test --release --lib syntax`, also pass on the spike: **197 passed,
0 failed**.

## Appendix B: reproducing

From the repository root, on a scratch branch of `master` `114a532`:

```sh
R=docs/superpowers/reports/2026-12-14-lambda-round-4
cargo build --release && cp target/release/eu /tmp/eu-master   # today
git apply $R/lambda4.patch && cargo build --release
L=target/release/eu
for f in basic grammar interact errors; do
  COOK=1 python3 $R/runcases.py $R/cases/$f.txt $L
done
python3 $R/runcases.py $R/cases/reserve.txt $L,/tmp/eu-master
python3 $R/runcases.py $R/cases/dot-extra.txt $L,/tmp/eu-master
python3 $R/runcases.py $R/cases/arity-named.txt /tmp/eu-master
$R/runworked.sh $R/worked/lambda.eu $L
$R/runworked.sh $R/worked/today.eu /tmp/eu-master
(cd $R/worked && ../../../../../$L check lambda.eu)
(cd $R/cases && ../../../../../$L check tc.eu)
$R/dump.sh $L $R/cases/dump/ast1.eu $R/cases/dump/ast2.eu $R/cases/dump/ast3.eu
$L fmt --reformat $R/cases/fmt.eu
cargo test --release --test harness_test
```

For the revision (§10), on top of the spike:

```sh
git apply $R/rev1/rev1.patch && cargo build --release
python3 $R/runcases.py $R/rev1/cases.txt target/release/eu
python3 $R/runcases.py $R/rev1/commas-today.txt target/release/eu
cargo test --release --lib syntax
cargo test --release --test harness_test
```

`runcases.py` and `runworked.sh` are round 3's; `runcases.py` takes a
comma-separated list of binaries, so a case file can run on `master` and
the spike side by side.

## Appendix C: two existing bugs found on the way

Neither is caused by lambdas; both are on `master` **[ran]**. This study
changes no beads, so neither is filed; both should be.

1. **The parser panics on a spaced double colon.** `x: : 1` (and `x: :`,
   `x: : -`) panic with a token-accounting assertion in
   `src/syntax/rowan/parse.rs` ("assertion `left == right` failed",
   expected tokens `[UNQUOTED_IDENTIFIER, COLON, WHITESPACE, COLON, …]`).
   The block parser's guard for `::` (`InvalidDoubleColon`) only catches
   two adjacent colons; with whitespace between, the second colon splits
   off an empty head and overwrites the pending declaration's head,
   dropping its events. Under the project's panic rule this needs a P1
   bead and a fix, with a regression test. The spike hit it first through
   `x: :λ`, before `:λ` was kept as a symbol.
2. **Duplicate parameter names are accepted in declaration heads.**
   `f(x, x): x` then `f(1, 2)` gives `1`, with no warning. Lambdas reject
   the same (§5.8); declarations should too.
