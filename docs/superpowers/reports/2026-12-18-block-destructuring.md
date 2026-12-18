# Destructuring declarations, `{x y}: e` and `[a, b]: e`: design study

Date: 2026-12-18. Bead: `eu-jnam`, planned for 0.17. Status: **design agreed
(§11); nothing here is yet a language change.** The implementing PRs are
owner-merged under `REVIEW.md` (a new language feature).

**Labels.** **[ran]**: run on a release build of `master` at `70815a05`,
under `timeout`. **[spike]**: run on a throwaway prototype, `master`
`70815a05` plus the patch in the
[evidence file](2026-12-18-block-destructuring-evidence.md), Appendix B.
**[proposed]**: not built. Every case, with its output on both builds, is in
that file's Appendix A, named as below.

## Contents

1. Summary
2. What is already settled
3. Clashes with block literal syntax
4. Clashes with parameter patterns
5. Semantics
6. Type checking
7. Monadic blocks
8. Tooling and documentation
9. Spellings rejected
10. Recommendation and plan
11. Decisions for the owner

## 1. Summary

- **Spelling.** A list or block parameter pattern becomes a declaration head:
  `{name age email}: get-record(id)`, `[k, v]: pair`, `[h : t]: xs`. Each
  name becomes an ordinary key of the enclosing block or unit. Both forms are
  a parse error today ("malformed declaration head" [ran]: `today-top`,
  `today-inner`, `today-list`), so no existing program changes meaning.
- **The parser change is small.** `split_off_head` takes the last element
  before a top-level colon as the head; it needs to accept a `LIST` and a
  `BLOCK` node there. Block metadata, unit metadata and backtick metadata
  stay unambiguous, because only the element directly before the colon is
  the head (§3).
- **Type checking needs no new rules.** The desugaring is ordinary bindings
  plus the lookups and `HEAD`/`TAIL` that parameter patterns already use, and
  the checker already types those precisely. On the spike, a destructured
  field gets its record field type, a tuple element its element type, and a
  misspelt field against a closed record is flagged at the pattern (§6).
- **Monadic blocks work on the same machinery.** The spike destructures in
  `:for`, `:let` and `:io` bind steps through the one generic monadic
  desugaring, and the bound names are typed (§7). This looks much less
  difficult than feared.
- **The real cost is tooling.** 46 calls to `classify_declaration()` in 13
  files assume one declaration binds one name: the LSP, doc extraction,
  formatter and desugarer. Tree-sitter and the editor modes need the new
  heads too (§8).
- **Recommendation:** adopt it for 0.17, in plain blocks, units and monadic
  blocks, with full parity with parameter patterns, in six PRs (§10). The
  owner accepted the four recommendations in §11.

## 2. What is already settled

The owner settled these on 2026-12-14, and this study takes them as given:

1. The spelling is the explicit `[k, v]: …` and `{x y}: …`. The literal
   `{ k, v: f(…) }` is not wanted: it is already valid (block metadata `k`
   followed by `v: f(…)`).
2. It should work in any block where possible.
3. Metadata on a destructuring declaration applies equally to every name it
   binds.
4. An arity or shape mismatch behaves exactly as it does for parameters.
5. Duplicate names are an error.
6. No punning: `{ k }` does not mean `k: k` from an outer scope. It clashes
   with block metadata and with the self-reference rule.

On 2026-12-18 the owner placed this in 0.17, ahead of explicit lambdas
(0.18). Round 4 of the lambda study (draft PR #1385, §4.3) proposes that the
pattern code move into a shared module in 0.17 for lambdas to reuse; §10
keeps that.

## 3. Clashes with block literal syntax

A block's content is collected by `BlockEventSink`
(`src/syntax/rowan/parse.rs`). On a top-level colon, `split_off_head` takes
the last element as the head; anything before it is the previous
declaration's body or, before the first declaration, block metadata. Today it
accepts `NAME`, `PAREN_EXPR`, `BRACKET_EXPR` and a name with an `ARG_TUPLE`,
and refuses anything else.

| Context | Source | Today [ran] | Proposed |
|---|---|---|---|
| Block, first item | `{ {x y}: r }` | malformed head | head `{x y}`; no metadata |
| Block metadata then pattern | `{ {doc: "m"} {name}: r }` | malformed head | metadata `{doc: "m"}`, head `{name}` [spike: `s-clashes`] |
| Unit metadata then pattern | `{ import: "a.eu" }` then `{x y}: r` | malformed head | the same, at unit level |
| Backtick metadata | `` ` :suppress `` then `{x y}: r` | malformed head | metadata `:suppress`, head `{x y}` |
| After a body | `a: 1  [k, v]: xs` | malformed head | `a: 1`, head `[k, v]` [spike: `s-clashes`] |
| Juxtaposed definition | `f{x y}: x + y` | function `f` (`juxtaposed-def`) | unchanged |
| Generalised lookup | `x: r.{name age}: 1` | malformed head | still an error (spike: "dotted names are not allowed as block keys", `s-genlookup-head`) |

**Why `f{x y}:` is safe.** A juxtaposed brace or bracket lexes as
`OPEN_BRACE_APPLY` / `OPEN_SQUARE_APPLY` and parses inside an `ARG_TUPLE`
after the name (`eu dump ast`), so it never reaches the new arm. A plain
`OPEN_BRACE` / `OPEN_SQUARE` does.

**The one-space hazard.** Juxtaposition decides the meaning:
`a: 1 f[k, v]: k + v` defines a function `f` beside `a: 1` [spike:
`s-juxt`], while `a: 1 f [k, v]: e` makes `a: 1 f` (catenation) and
destructures `e`. This is the existing rule that already separates `f(x):`
from `f (x):`, and the head-is-the-last-element rule that makes `a: f x: 1`
mean `a: f` and `x: 1`. The new form adds no new rule, but makes the case
easier to hit. **Proposed:** document it in `syntax-gotchas.md`; no
diagnostic.

**Backtick with nothing else.** `` ` {x y}: r `` would be read as metadata
with no head. `extract_last_expression_from_metadata` must accept `LIST` and
`BLOCK` too, and take the last element as the head only when something
precedes it, as it already does for names (`` ` "doc" `` then `x: 1` works,
`meta-head`).

**Bead options that clash.** `expr .{name age}` already means "evaluate the
block literal `{name age}` in `expr`'s scope" (`genlookup-block` [ran]: an
error today only because `name age` calls `"Ann"` with `30`). `data | {…}`
clashes with the prelude's bitwise-or `|` (`lib/prelude.eu`). `let` and
`with` would be the language's first keywords. §9 lists the rest.

## 4. Clashes with parameter patterns

None in the grammar: a declaration head and a parameter use the same pattern
parsers (`parse_soup_as_pattern`, `parse_block_pattern`, `parse_list_pattern`
in `src/core/desugar/rowan_ast.rs`), so `{x y}`, `{x: a}`, `[a, b]`,
`[h : t]` and nesting mean the same in both places. Two existing parameter
behaviours carry over and should be settled in the shared code first:

- **Silent fallback** (`eu-ioz21.16`, open). A block-pattern field whose body
  is not a name, list or block binds the field's own name. A missing comma,
  `{y: height x}`, binds `y` and drops `height` and `x`, with no error at the
  pattern (`rename-trap` [ran]: "unresolved variable 'x'" at the use).
  **Proposed:** make it an error in the shared module before exposing the
  pattern in a new position.
- **Leniency.** Extra list elements are ignored and a short list fails on use
  ("head of empty list"); a missing field fails on use ("key 'y' not found in
  block"). Settled point 4 keeps this.

**Exhaustive or permissive: permissive.** The bead asks whether a pattern
should warn about fields it leaves out. It should not: blocks are open,
picking a few fields from a large record is the main use, and parameters
never warn. Settled point 4 already implies this; this study makes it
explicit. A field the pattern names but the value lacks is caught by the
checker when the record type is closed (§6), and at run time on use.

## 5. Semantics

**Desugaring [proposed; spike does flat patterns].** `P: e` in a block
becomes a hidden binding for the value, then one binding per name, built from
the same accessors parameters use:

```
{name age}: e     ⇒  __d'0 = e;  name = __d'0.name;  age = __d'0.age
[a, b : t]: e     ⇒  __d'0 = e;  a = HEAD(__d'0);  b = HEAD(TAIL(__d'0));
                                   t = TAIL(TAIL(__d'0))
```

The `'` keeps the hidden name out of reach of source identifiers, as for
`__p'N` (`synthetic_param_name`). `__d'N` is never rendered or exported.

- **Laziness.** `e` is evaluated at most once and shared; a name not used is
  never extracted. A field missing from `e` fails only where its name is used.
- **Keys and rendering.** The names are ordinary keys: they render, are
  visible to importers and to sibling declarations, and can be looked up
  (`{ [k, v]: xs }.k` gives `1`) [spike: `s-basic`, `s-clashes`]. This is
  what the hand-written `name: r.name` gives today.
- **Metadata** applies to every name (settled point 3): `` ` :suppress ``
  hides them all, `` ` :internal `` makes them all unit-private, a `doc:`
  documents each. The spike ignores metadata (`s-suppress`). `target:`,
  `precedence:`, `associates:` and `monad:` cannot apply to several values
  and should be errors. `type:` is decision 1 (§11).
- **Recursion.** The block is a recursive scope, so `{x y}: f(x)` refers to
  its own `x` and diverges, exactly as `x: f(x)` does. Siblings may use the
  names freely.
- **Duplicates** are errors (settled point 5): `[k, k]: e`, and a pattern
  name that clashes with a sibling key (`{k}: r  k: 1`). Plain duplicates
  (`a: 1  a: 2`) silently keep the first today (`dup` [ran]); that is
  `eu-oaz72.201`, also in 0.17. The two should share one check.
- **Nesting and `_`** as in parameters: `{x: [a, b]}: e` [proposed; the
  spike does not nest, `s-nested`], and `[_, n]: e` binds only `n` [spike:
  `s-clashes`].

## 6. Type checking

The checker needs no new rules, because it already types every piece of the
desugaring:

| Case | Result |
|---|---|
| Hand-written desugaring: `d: get-record(:ann)`, `age: d.age`, `str.to-upper(age)` | warns "expected string, found number" [ran: `tc-handdesugar`] |
| Annotated parameter pattern `f({name age}): str.to-upper(age)` | warns [ran: `tc-param`] |
| Annotated tuple into `f([a, b])` | warns [ran: `tc-list`] |
| `{name age}: get-record(:ann)`, then `str.to-upper(age)` | warns "expected string, found number" [spike: `s-types`] |
| `{naem}: get-record(:ann)` (closed record) | warns "field 'naem' not found in closed record type", at the pattern [spike] |
| `[n, s]: t` with `t : (number, string)`, then `str.to-upper(n)` | warns [spike] |

So a destructured name is as well typed as the value it came from: precise
for an annotated or inferred record or tuple, `any` (and silent) for an
unannotated function's result. A typo in a block pattern is caught when the
value's record type is closed, and is silent when it is open, matching
`lookup` with a literal key.

**Annotations.** A value annotation is checked against its body today
(`` ` { type: "number" } `` on `x: "a"` warns, `tc-annot-value` [ran]). The
natural reading of `type:` on a destructuring declaration is therefore an
annotation of **the value**, `e`, checked as any value annotation is, with
the field types then reaching each name through the pattern:

```eu,notest
` { type: "{{name: string, age: number, ..}}" }
{name age}: fetch(id)              # name : string, age : number  [proposed]
```

A per-name annotation inside the pattern (`{name: string}`) is not possible:
it is the rename syntax. That matches round 4 §5.7's finding for lambda
parameters.

## 7. Monadic blocks

The settled scope is "any block where possible", with a concern that generic
monadic support would be very difficult. On the spike it was not: the bind
lambda takes the hidden value and wraps its body in the same bindings,

```
{ :for [l, r]: pairs }.(l * r)
  ⇒ for.bind(pairs, λ(__d'0). let l = HEAD(__d'0); r = HEAD(TAIL(__d'0))
                                in for.return(l * r))
```

and because `desugar_monadic_block` and its implicit-return twin serve every
namespace monad, one change covered them all [spike: `s-monadic`, `s-io`]:

| Case [spike] | Result |
|---|---|
| `{ :for [l, r]: [[1, 2], [3, 4]] }.(l * r)` | `[2, 12]` |
| `{ :let [k, v]: [1, 2] }.(k + v)` | `3` |
| `{ :for {n w}: [{n: 1 w: 2}, {n: 3 w: 4}] }.(n * w)` | `[2, 12]` |
| `{ :io {stdout}: io.shell("echo hi") }.(stdout)`, with `-I` | `"hi\n"` |
| `:for` over `[(number, string)]`, `str.to-upper(n)` | warns "expected string, found number" (`s-monadic-types`) |
| `:for` over `[{n: number, w: string}]`, `{n w}`, `str.to-upper(n)` | warns the same |

The checker's monadic rule (unwrap the monad, give the bound name the
element type) applies to the hidden value, and the pattern does the rest.
Today the same bind is a parse error (`monadic-today` [ran]).

Not tried on the spike: `:random` and `:state` (state monads whose bind
passes a pair), and user monads built with `monad()`. They share the
desugaring, so they should work, but the implementing PR must test each.

## 8. Tooling and documentation

- **AST.** A new `DeclarationKind::Destructure(pattern)` variant, rather than
  the spike's side door (which leaves the heads `MalformedHead` to tools).
  Each of the 46 `classify_declaration()` call sites must then say what
  several names mean.
- **LSP.** Symbols, hover, go-to-definition, references, inlay hints and
  completion need one symbol per bound name, located at its field in the
  pattern.
- **Formatter.** `reformat_decl_head` needs an arm; conservative `eu fmt` is
  lossless already.
- **Tree-sitter.** `declaration_head` must admit the existing `list_pattern`
  and `block_pattern` rules, with a conflict entry against `list` / `block`.
  Emacs and VS Code highlighting follow (the `eucalypt-tooling` skill).
- **`eu doc`.** A destructuring declaration with `doc:` documents each name.
- **Docs.** `blocks-and-declarations.md` (new section),
  `functions-and-combinators.md` (cross-reference), `reference/syntax.md`,
  `agent-reference.md`, `syntax-gotchas.md` (§3's hazard and the recursion
  trap), the cheat sheet, the monads guide, and `llms*.txt`.

## 9. Spellings rejected

| Spelling | Why not |
|---|---|
| `{ k, v: e }` | Already valid: metadata `k`, then `v: e` (settled point 1) |
| `(k, v): e` | A paren head is an operator declaration; eucalypt has no tuple values |
| `expr .{name age}` | Already generalised lookup of a block literal (§3) |
| `data \| {name age}` | `\|` is the prelude's bitwise-or |
| `let {…} = e`, `with data {…}` | New keywords, for no gain over the free bare form |
| `[k, v] := e` | `:=` lexes as `:` then the section `(= e)` today |

**Prior art.** The proposal sits closest to JavaScript's
`const { name, age } = r` and `const [a, b] = xs`: a pattern on the left of
an ordinary binding, missing fields left to fail later, extra fields
ignored. Clojure's `let [{:keys [name age]} r]` and `[a b] xs` are the same
idea in a `let`, equally permissive (a missing key gives `nil`). Elixir's
`%{name: n} = r` is a match that fails at once on a missing key, which
eucalypt's laziness and settled point 4 rule out. None of the three needs a
new keyword in eucalypt: a block already is the binding form, so the
pattern goes where the name would.

## 10. Recommendation and plan

Adopt `{…}: e` and `[…]: e` as declaration heads for 0.17, in plain blocks,
units and monadic blocks, with full parameter parity. Six PRs, each
owner-merged as part of a new language feature, except the first, which
changes no behaviour except to turn `eu-ioz21.16` into an error:

1. **Shared patterns.** Move the pattern code to
   `src/core/desugar/pattern.rs` (`parse_pattern`, `bind_value`,
   `bind_params`, as in round 4 §4.3), and make `eu-ioz21.16` an error.
2. **Parser and AST.** `LIST` and `BLOCK` heads in `split_off_head` and
   `extract_last_expression_from_metadata`;
   `DeclarationKind::Destructure`; head validation.
3. **Blocks and units.** The desugaring in §5, metadata distribution, the
   duplicate check (with `eu-oaz72.201`), `type:` per decision 1.
4. **Monadic blocks.** Bind steps and implicit return, tested on every
   built-in monad and on `monad()`.
5. **Tooling.** LSP, formatter, `eu doc`, tree-sitter, Emacs, VS Code.
6. **Docs.**

PRs 2 and 3 can be one PR if the reviewer prefers; PR 4 can slip to 0.18
without blocking the rest.

## 11. Decisions for the owner

**Decided 2026-12-18: the owner accepted all four recommendations.** The
design is agreed; implementation follows §10.

1. **`type:` on a destructuring declaration** annotates the value `e`, is
   checked against it, and reaches each name through the pattern (§6).
   Alternative: an error. **Recommend: annotate the value.**
2. **Monadic blocks in 0.17**, as PR 4, given the spike (§7). Alternative:
   plain blocks and units only in 0.17, monadic in 0.18 with lambdas.
   **Recommend: 0.17, as a separate PR that may slip.**
3. **`eu-ioz21.16` becomes an error** in the shared pattern code, for
   parameters as well as declarations (§4). It turns a silently wrong binding
   into a diagnostic. **Recommend: yes.**
4. **The one-space hazard** (§3) is documented, not diagnosed.
   **Recommend: yes.**
