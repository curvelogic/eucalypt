# Agent Reference

Dense, example-heavy reference for AI coding agents working with
Eucalypt. All content verified against source. See the
[guide chapters](../guide/blocks-and-declarations.md) for narrative
explanations.

---

## 1. Syntax Reference

### 1.1 Primitives

| Type | Syntax | Examples |
|------|--------|----------|
| Integer | digits | `42`, `-7`, `0` |
| Float | digits with `.` | `3.14`, `-0.5` |
| String | `"..."` | `"hello"` |
| Raw string | `r"..."` | `r"C:\path"`, `r"^\d+"` |
| C-string | `c"..."` | `c"line\nbreak"`, `c"tab\there"` |
| T-string (ZDT) | `t"..."` | `t"2024-03-15"`, `t"2024-03-15T14:30:00Z"` |
| S-string (type) | `s"..."` | `s"number → string"`, `s"{x: number, ..}"` |
| Symbol | `:name` | `:key`, `:active` |
| Boolean | literals | `true`, `false` |
| Null | literal | `null` |

**String escape sequences (c-strings only):** `\n` newline, `\t` tab,
`\r` carriage return, `\\` backslash, `\"` quote, `\{` `\}` literal
braces, `\xHH` hex byte, `\uHHHH` unicode, `\UHHHHHHHH` extended
unicode.

**String interpolation** (plain, `r` and `c` strings; not `t` or `s`): embed
a name or a dotted lookup with `{name}` or `{data.name}`; bind anything
more to a name first. Format specifiers: `{value:%.2f}`, `{n:%06d}`.
Literal braces are `{{` and `}}`, except in a c-string, where they are
`\{` and `\}`.

A plain `"..."` string and an `r"..."` string are the same: backslashes are
literal, `{}` interpolates, and there is no way to include a `"`. Use a
c-string for that.

### 1.2 Collections

```eu,notest
# List (commas required)
[1, 2, 3]
[]
[1, "two", :three, true]

# Block (commas optional)
{ a: 1 b: 2 c: 3 }
{ a: 1, b: 2, c: 3 }
```

### 1.3 Declarations

| Form | Syntax | Notes |
|------|--------|-------|
| Property | `name: expr` | Defines a named value, rendered in output |
| Function | `f(x, y): expr` | Not rendered in output |
| List destructure | `f([a, b]): expr` | Single param, list destructured |
| Block destructure | `f({x y}): expr` | Single param, block destructured |
| Cons destructure | `f([h : t]): expr` | Single param, head/tail split |
| Juxtaposed list | `f[a, b]: expr` | Sugar for `f([a, b]): expr` |
| Juxtaposed block | `f{x y}: expr` | Sugar for `f({x y}): expr` |
| Binary operator | `(l op r): expr` | Symbolic name required |
| Prefix operator | `(op x): expr` | Unary prefix |
| Postfix operator | `(x op): expr` | Unary postfix |

**Top-level unit**: the file itself is an implicit block without braces.

### 1.3.1 Idiot Brackets

Idiot brackets are user-definable Unicode bracket pairs. Inside the
brackets, whitespace-separated items are collected into a list and
passed as the single argument to the function named by the bracket
pair's declaration.

```eu,notest
# Declare a bracket pair function (xs receives the item list)
⟦ xs ⟧: xs map(_ * 2)

# Usage — items are collected as a list
⟦ 3 4 5 ⟧   # => [6, 8, 10]
```

Any matching Unicode bracket pair can be declared. The prelude defines
two bracket pairs for rounding:

```eu,notest
⌈[x]⌉: x ceiling   # prelude: ceiling bracket
⌊[x]⌋: x floor     # prelude: floor bracket

⌈3.2⌉    # => 4
⌊3.8⌋    # => 3
⌈-1.5⌉   # => -1
⌊-1.5⌋   # => -2
```

The result is an integer, as from `ceiling`, `floor`, `round` and `trunc`.

**Bracket parameter pattern**: the declaration's parameter is always
the *list* of collected items. Use destructuring when the bracket
expects a fixed structure:

```eu,notest
# Idiom bracket: first item is a function, rest are argument lists
⌈ [f: lists] ⌉: foldl(zapp, repeat(f), lists)
```

**Juxtaposed call syntax after a bracket expression**: a bracket
expression can be followed immediately by `[args]` or `{block}` to
juxtapose-call the result. This is valid syntax (a parser fix ensures
it works):

```eu,notest
# ⌈expr⌉[args]  — evaluate the bracket, then call with list argument
⌈ g ⌉[xs]

# ⌈expr⌉{block}  — evaluate the bracket, then call with block argument
⌈ h ⌉{x: 1}
```

**Monadic brackets**: when a bracket pair is declared with `:monad`
metadata, it acts as monadic do-notation. Items inside the brackets
are bind steps (`name: action`); the return expression follows the
closing bracket as `.name` or `.(expr)`:

```eu,notest
# List monad declared with ⌈⌉
⌈{}⌉: { :monad bind(m, f): m mapcat(f)  return(v): [v] }

# Usage: cartesian product
⌈ x: [1, 2]  y: [10, 20] ⌉.(x + y)   # => [11, 21, 12, 22]
```

Monadic brackets **cannot be empty** — at least one bind step is
required (an empty monadic block is a desugaring error).

**Path bracket shorthand** (`‹›`): `lib/lens.eu` defines `‹›` as a
bracket that converts a sequence of symbols and numbers into a
composed lens path:

```eu,notest
{ import: "lens.eu" }
‹:server :db :host›   # same as at(:server) ∘ at(:db) ∘ at(:host)
‹:items 0 :title›     # at(:items) ∘ ix(0) ∘ at(:title)
```

### 1.4 Comments

```eu,notest
# Line comment (to end of line)
x: 42  # inline comment
```

### 1.5 Metadata Annotations

Placed between a leading backtick and the declaration:

```eu,notest
# Documentation shorthand (string = doc metadata)
` "Adds two numbers"
add(x, y): x + y

# Structured metadata
` { doc: "Deep merge operator"
    associates: :left
    precedence: :append }
(l << r): deep-merge(l, r)

# Suppress from output
` :suppress
helper(x): x + 1

# Export target (any bare symbol is a target shortcut)
` :my-output
output: { result: 42 }

# Target using the declaration's own name
` :target
report: { total: 42 }

# Mark as main (default) target
` :main
main: { result: 42 }

# Mark as unit-internal (invisible to importers and output)
` :internal
helper(x): x + 1

# Structured form of internal visibility
` { export: :internal }
another-helper(x): x * 2
```

**Declaration visibility (`export:`)**: controls whether a declaration
appears in rendered output and is visible to importers:

| Value | Rendered | Visible to importers | Shorthand |
|-------|----------|---------------------|-----------|
| `:normal` (default) | yes | yes | — |
| `:suppress` | **no** | yes | `` ` :suppress `` |
| `:internal` | **no** | **no** | `` ` :internal `` |

`:internal` makes a binding completely private to its unit — it stays
accessible to sibling declarations within the same file but is invisible
to any importing unit and absent from rendered output. Two units with
same-named internal helpers do not conflict.

**Unit-level metadata**: if the first item in a file is an expression
(not a declaration), it becomes metadata for the entire unit:

```eu,notest
{ import: "helpers.eu" }
result: helper(42)
```

Unit metadata keys:

| Key | Value | Effect |
|-----|-------|--------|
| `import` | string or list | Import files/resources |
| `requires` | semver string | Fail at load time if version doesn't match |
| `prelude` | string path | Use an alternative prelude |
| `doc` | string | Unit documentation |

```eu,notest
# Version pinning — checked at load time, before evaluation
{ requires: ">=0.8"
  import: "helpers.eu" }
result: helper(42)

# Alternative prelude
{ prelude: "my-prelude.eu" }
x: custom-fn(1)
```

A `prelude:` path is resolved against the library path, then the working
directory (not relative to the file naming it); a path that is not found is an
error.

Only one block counts, and it must be the whole of what comes before the
first declaration. `count = 3`, `[1, 2] map(inc)` or two blocks side by side
are legal there, but `eu` reads nothing from them and warns. The same goes
for the start of any block.

#### Keys that `eu` reads

| Where | Keys |
|-------|------|
| Declaration | `doc`, `export`, `target`, `format`, `verify`, `import`, `associates`, `precedence`, `type`, `type-def`, `result-def`, `deprecated`, `replaced-by`, `trace`, `monad`, `tag`, `embedding`, `blame`, `requires-io`, `example`, `see-also` |
| Block or unit | `doc`, `import`, `parse-embed`, `types`, `tag` |
| Block | `monad`: the namespace of a monadic block |
| Unit | `prelude`, `requires`, `title`, `test-formats`, `test-shell`, `requires-io` |

Any other key is yours, and `eu` leaves it alone. It warns about:

- a wrong value for one of its own keys, such as `precedence: :summ`. The key
  then has no effect, except that `deprecated:` with text to calculate still
  deprecates, without its message.
- a key or symbol one slip away from one of its own, such as `precedance:` or
  `` ` :supress `` (which would make a target called `supress`). Write
  `` ` { target: :supress } `` if that is what you mean.

`associates`, `precedence`, `target`, `format`, `verify`, `import`,
`embedding`, `trace`, `deprecated`, `replaced-by`, `blame`, `parse-embed`,
`prelude` and `requires` are read before anything is evaluated. Their values
must be written out, not calculated, and `meta` does not show them.

**Trace metadata**: annotate declarations to trace entry arguments
and/or exit values to stderr during evaluation:

```eu,notest
# Lazy entry trace — shows <thunk> for unevaluated args
` :trace
f(x, y): some-pipeline x y
# stderr: → f(x: <thunk>, y: <thunk>)

# Strict entry trace — forces args to WHNF before printing
` { trace: :strict }
f(x, y): some-pipeline x y
# stderr: → f(x: 42, y: [1, 2, 3])

# Entry + exit trace (lazy)
` { trace: :exit }
f(x, y): some-pipeline x y
# stderr: → f(x: <thunk>, y: <thunk>)
# stderr: ← f: <thunk>

# Entry + exit trace (strict) — forces both args and result
` { trace: :strict-exit }
f(x, y): some-pipeline x y
# stderr: → f(x: 42, y: [1, 2, 3])
# stderr: ← f: 3
```

Trace output goes to stderr and does not affect the program's result.
Lazy mode (`:trace`, `:exit`) never forces evaluation — it peeks at
values that have already been evaluated. Strict mode (`:strict`,
`:strict-exit`) forces arguments/results to WHNF, which changes
evaluation order.

**Deprecation metadata**: mark declarations as deprecated to generate
compile-time warnings:

```eu,notest
# Bare deprecation
` :deprecated
old-fn(x): x + 1

# With message
` { deprecated: "use new-fn instead" }
old-fn(x): x + 1

# With replacement pointer (drop-in successor only; enables LSP quick-fix)
` { deprecated: "use new-fn instead"
    replaced-by: "new-fn" }
old-fn(x): x + 1
```

`{ deprecated: false }` means not deprecated.

Referencing a deprecated declaration emits a warning on stderr.
Under `eu check --strict`, deprecation warnings become errors.
Deprecated declarations still work — deprecation is advisory.

`replaced-by:` must name a drop-in successor: same arguments in the same order,
because the LSP quick-fix only renames the call. If the successor reorders or
changes arguments (`str.fmt(x, spec)` → `str.format(spec, x)`), give the advice
in `deprecated:` and omit `replaced-by:`.

A top-level declaration is matched by its bare name; a declaration nested in a
namespace block is matched by the dotted path a caller writes (`state.exec`),
so both `io.exec` and an unrelated top-level `exec` stay silent. A reference
counts only when it resolves to the declaration, so a lambda parameter called
`state` and a local `{ state: … }.( … )` block are both silent, as is a nested
declaration referenced by its bare name from inside its own block. The residual
case that still matches by name alone is a top-level block of your own sharing a
deprecated library namespace's name.

**Type annotations** (optional, advisory): add `type:` alongside `doc:`
to annotate declarations for the type checker (`eu check`):

```eu,notest
` { doc: "`double(x)` - double a number."
    type: s"number -> number" }
double(x): x * 2

` { doc: "`map(f, xs)` - apply f to each element."
    type: s"(a -> b) -> [a] -> [b]" }
map: __MAP
```

**Type aliases**: define reusable type names in unit metadata or via
`type-def:` / `result-def:` on a declaration:

```eu,notest
# Named aliases in unit metadata
{ types: { Point: s"{x: number, y: number}"
           Person: s"{name: string, age: number, email: string | null, ..}" } }

# Alias using binding name (shorthand — `:type-def` or `type-def: true`)
` :type-def
origin: { x: 0, y: 0 }
# Registers alias `origin` = the binding's type

# Alias with an explicit name
` { type-def: "Point" }
origin: { x: 0, y: 0 }
# Registers alias `Point` = the binding's type

# Return-type alias for a constructor function
` { result-def: "Count"
    type: s"string → number" }
char-count(s): str.len(s)
# Registers alias `Count` = the function's return type (number)
# Equivalent shorthand: `:result-def` uses the binding name as alias name
```

`type-def: true` (or the bare `` ` :type-def `` shorthand) uses the binding's
own name as the alias name; `type-def: "Name"` uses an explicit name.
`result-def` is identical in shape but registers an alias for the function's
*return type* rather than the full function type. Without a `type:`
annotation, the alias is the type inferred for the function's body (its
parameters are taken as `any`), so `` ` { result-def: "State" } `` on
`state(a, b): { x: a  y: b }` registers `State` as `{x: any, y: any, ..}`.
A body that is itself a function is captured as that function type. The
body is type-checked to infer it (so a mismatch inside it warns), but the
function's own type, as its callers see it, is unchanged. `result-def`
with nothing to capture (a non-function value, or a body inferred as
`any`) emits a warning and registers nothing: give the binding a `type:`.
To type the parameters but still infer the alias, write `_` as the return
type: `→ _` means "infer it from the body". The body is then inferred with
each parameter at its annotated type, so

```eu
` { result-def: "State"
    type: s"vec → dict → number → bool → _" }
state(v, d, n, o): { modulus: n  env: d  barcode: v  ok: o  label: n str.of }
```

registers `State` as `{barcode: vec, env: dict(any, any), label: string,
modulus: number, ok: bool, ..}`, and callers see the function returning
that type (`vec → dict → number → bool → State`), so a caller misusing the
result warns, wherever it is in the block. With no `type:`, callers still
see `any`. A concrete annotated return still wins; `result-def` on a function
annotated `→ any` registers nothing and warns. Type variables in the
annotation stand for `any` in the alias, and if the function takes fewer
parameters than the annotation has arrows, the alias is still the final
return. `_` is allowed only as the final return type of a `result-def`
binding's `type:`; anywhere else (another annotation, a `types:` alias, an
`s"…"` used with `as-spec`) it is an error, and `type-def` on the same
binding warns and registers nothing.

**Common type forms in annotations**:

| Syntax             | Meaning                                |
|--------------------|----------------------------------------|
| `number`, `string`, `symbol`, `bool`, `null`, `datetime` | primitives |
| `any`              | gradual/unknown — no type errors       |
| `[T]`              | list of T                              |
| `NonEmpty([T])`    | non-empty list of T                    |
| `(A, B)`           | tuple                                  |
| `[A, B, C…]`       | prefix-list: fixed A, B then zero+ C (ASCII `...` = `…`); `[C…]` ≡ `[C]` |
| `{k: T, ..}`       | open record (at least k: T)            |
| `{k: T, ..r}`      | named row variable (extra fields in r) |
| `{..r, ..s}`       | row concatenation (union of r and s)   |
| `{k: T}`           | closed record — no other field allowed |
| `block`            | any block (no known shape), = `{..}`   |
| `block(T)`         | homogeneous block — all values type T (`Dict(T)` deprecated) |
| `"value"`          | literal string — subtype of `string`; c-string escapes for the quotes: `c"\"value\""` |
| `:name`            | literal symbol — subtype of `symbol`   |
| `A -> B`           | function                               |
| `A \| B`           | union                                  |
| `T?`               | null or `T` — sugar for `T \| null`    |
| `T!`               | a `T` that may fail — sugar for `T \| ExecutionError` |
| `A -> _`           | inferred return — only in a `result-def` binding's `type:` |
| `!T` (leading `!`) | asserted — checker trusts the annotation, does not verify the body ([gotcha](../appendices/syntax-gotchas.md#the--asserted-type-prefix)) |
| `ExecutionError`   | the type of a raised runtime error     |
| `a`, `b`           | type variable (kind `*`); a longer name must be used twice or bound by `forall`, or it is an unknown type |
| `m a`              | constructor application (`m` of kind `* -> *` applied to `a`) |
| `forall a. T`      | explicit quantification over kind-`*` variable |
| `forall (m :: * -> *) a. T` | explicit quantification with kind annotation |
| `IO(T)`            | IO action producing T                  |
| `Lens(a, b)`       | lens                                   |
| `Traversal(a, b)`  | traversal                              |

**User-defined monads**: `monad({ bind(m,f): ..., return(v): ... })`
derives the standard combinators (`map`, `then`, `and-then`, `join`,
`sequence`, `map-m`, `filter-m`) and annotates them with
`forall (m :: * -> *)` types.  The type checker understands them
polymorphically, so passing the wrong type triggers a warning:

```eu,notest
my-for: monad({bind(m, f): m mapcat(f), return(v): [v]})
[1, 2, 3] my-for.map(true)   # warning: expected a → b, found bool
```

**Important**: write a type as an `s"…"` string. Braces in it are part of
the type, so a record needs no escaping: `s"{name: string, ..} -> string"`.
Two forms do not fit in one. A literal string type needs quotes, so use a
c-string, `c"\"value\""`. An asserted type starts with `!`, which `s"…"`
rejects, so use a plain string, where record braces are doubled:
`"!{{name: string}}"`. Mind `|`/`->` precedence — bracket a union in argument
position: `c"(\"a\" | \"b\") -> bool"`.

**Partial functions**: functions that may raise a runtime error use the
`T!` postfix sugar — equivalent to `T | ExecutionError`.  Several
prelude functions are partial by nature:

```
nth      : number → [a] → a!         # out-of-range index
parse-as : symbol → string → any!    # invalid input format
lookup   : symbol → block(a) → a!     # key not found
```

A partial result flowing into `any` (unannotated code) is **silent** —
a warning fires only when the receiving position is explicitly annotated
as total:

```eu,notest
` { type: s"number" }
result: [1, 2, 3] nth(0)   # warning: expected number, found number!
```

**Flow-sensitive narrowing**: when a type-predicate test (`number?`,
`string?`, `bool?`, `null?`, `list?`, `block?`, `symbol?`) on an
annotated variable is used as the condition of `if`, `and`, `or`,
`cond`, or a structural wrapper (e.g. `then(t,f,c): if(c,t,f)`), the
checker narrows the variable's type in each branch.  Non-structural
wrappers (e.g. `my-if(c,t,_f): t`) are not recognised as branchers
and do not trigger narrowing.

**LSP alias navigation**: go-to-definition, hover (shows the alias name and
resolved type) and rename work on alias names written inside a plain
`type: "…"` string with no escapes. They do not yet work inside `s"…"` or
`c"…"` strings: after a rename, correct those references by hand.

See [Type Checking](../guide/type-checking.md) for the full guide.

### 1.6 Function Application

```eu,notest
# Standard call (NO whitespace before paren)
f(x, y)

# Catenation / pipeline (single argument, becomes LAST param)
x f                    # = f(x)
x f g h                # = h(g(f(x)))
[1,2,3] map(inc)       # map(inc, [1,2,3])

# Partial application (all functions are curried)
add(1)                 # returns a function that adds 1
[1,2,3] map(+ 10)     # section: adds 10 to each

# Sections (operator with gaps filled by implicit params)
(+ 1)                  # function: _ + 1
(* 2)                  # function: _ * 2
(> 3)                  # function: _ > 3
(/)                    # function: _ / _ (two params)
```

### 1.7 Lookup and Generalised Lookup

```eu,notest
# Simple property lookup (dot, precedence 90)
block.key
config.db.host

# Generalised lookup (evaluate RHS in block scope)
{ a: 3 b: 4 }.(a + b)        # 7
{ a: 3 b: 4 }.[a, b]         # [3, 4]
{ a: 3 b: 4 }."{a} and {b}"  # "3 and 4"
```

**Warning:** `.` binds very tightly (precedence 90). `list head.name`
groups `head.name` into one unit first, and *that unit* — not `list`
— is what gets applied: it parses as `head.name(list)`, not
`(list head).name`. Use parentheses: `(list head).name`.

### 1.8 Anaphora (Implicit Parameters)

| Type | Numbered | Unnumbered | Scope |
|------|----------|------------|-------|
| Expression | `_0`, `_1`, `_2` | `_` (each `_` = new param) | Expression |
| Block | `•0`, `•1`, `•2` | `•` (each `•` = new param) | Block |
| String | `{0}`, `{1}`, `{2}` | `{}` (each `{}` = new param) | String literal |

```eu,notest
# Expression anaphora
[1,2,3] map(_0 * _0)          # square: [1,4,9]
[1,2,3] filter(_ > 1)         # [2,3]

# Block anaphora (• = bullet, Option-8 on Mac)
{ x: • y: • }                 # two-param function returning block
[[1,2],[3,4]] map({ x: • y: • } uncurry)

# Pseudo-lambda via block anaphora + generalised lookup
{ x: • y: • }.(x + y)         # anonymous two-param function

# String anaphora
[1,2,3] map("item: {}")       # ["item: 1", "item: 2", "item: 3"]
"{1},{0}"                     # two-param function, reversed order
```

An unenclosed `_` takes in the whole expression it stands in, pipeline
included: `map(_ inc str.of)` maps one function. Parentheses, a call
argument or a list element end its scope; see
[Anaphora](../guide/anaphora.md#the-scope-of-_).

**Important:** anaphora cannot be nested. A block with its own `•` inside
another with its own (`{ x: • y: { z: • } }`) is an error. For complex
cases, use named functions.

### 1.9 Imports

```eu,notest
# Unit-level import (available everywhere in file)
{ import: "lib.eu" }

# Named import (access as namespace)
{ import: "cfg=config.yaml" }
host: cfg.host

# Multiple imports — MUST be in one block, NOT separate blocks
{ import: ["helpers.eu", "cfg=config.eu"] }

# WRONG: { import: "a.eu" }
#        { import: "b.eu" }   ← neither import is available

# Format override
{ import: "data=yaml@records.txt" }

# Scoped import (on specific declaration)
` { import: "math.eu" }
calculations: { result: advanced-calc(10) }

# Git import (transitive relative imports inside the fetched file
# are also resolved from the same repo/commit, not the local filesystem)
{ import: { git: "https://github.com/user/lib"
            commit: "abc123def456"
            import: "helpers.eu" } }

# Namespaced git import — prefix the repo-relative path with "name="
{ import: { git: "https://github.com/user/lib"
            commit: "abc123def456"
            import: "x=helpers.eu" } }
x.some-function()

# Streaming imports (lazy, for large files)
{ import: "events=jsonl-stream@events.jsonl" }
{ import: "rows=csv-stream@big.csv" }
{ import: "lines=text-stream@log.txt" }
```

**Import resolution order**: relative paths are resolved by searching:
1. The directory containing the importing `.eu` file (source-relative)
2. The current working directory, then the `-L` directories

The first file found is used. Only metadata imports: an `import` key in
ordinary data is just a key.

This means a file at `lib/utils.eu` that imports `"helpers/misc.eu"` will find
`lib/helpers/misc.eu` without needing `-L lib` on the command line. This works
transitively, so `lib/helpers/misc.eu` can in turn import `"sub/detail.eu"` and
it will resolve as `lib/helpers/sub/detail.eu`.

### 1.10 Quoted Identifiers

Single quotes turn any character sequence into a normal identifier:

```eu,notest
home: {
  '.bashrc': false
  'notes.txt': true
}
z: home.'notes.txt'
```

---

## 2. Operator Precedence Table

All values verified against `src/core/metadata.rs` (`named_precedence`)
and `lib/prelude.eu` operator metadata.

From highest (tightest) to lowest binding:

| Prec | Name | Assoc | Operators | Description |
|------|------|-------|-----------|-------------|
| 95 | -- | prefix | `↑` | Head (tight prefix) |
| 90 | lookup | left | `.` (built-in) | Property lookup |
| 90 | lookup | left | `~` | Safe key lookup (null-propagating) |
| 90 | call | left | (built-in) | Function call |
| 88 | bool-unary | prefix | `!`, `¬` | Boolean negation |
| 88 | bool-unary | postfix | `✓` | Not-null check (true if not null) |
| 88 | -- | right/left | `∘`, `;` | Composition (actual prec 88 from prelude) |
| 85 | exp | right | `^` | Power |
| 85 | exp | left | `!!` (nth) | Indexing |
| 80 | prod | left | `*`, `/`, `÷`, `%` | Multiplication, floor division, precise division, floor modulo |
| 80 | prod | left | `∩` | Set intersection |
| 75 | sum | left | `+`, `-` | Addition, subtraction |
| 75 | sum | left | `∪`, `∖` | Set union, set difference (`a ∖ b` is `a` minus `b`; `∖` is U+2216, not `\`) |
| 60 | shift | left | `≪`, `≫` | Shift left, shift right |
| 55 | bitwise | left | `&`, `\|`, `⊕` | Bitwise AND, OR, exclusive OR |
| 55 | -- | right | `‖` | List cons (prepend element) |
| 50 | cmp | left | `<`, `>`, `<=`, `>=` | Comparison |
| 50 | cmp | left | `⊆`, `⊇` | Subset, superset |
| 45 | append | left | `++` | List concatenation |
| 45 | append | left | `<<` | Deep merge |
| 42 | map | left | `<$>` | Functor map |
| 40 | eq | left | `=`, `!=` | Equality |
| 40 | eq | left | `∣`, `∤` | Divides, does not divide: `3 ∣ 12` is `m % n = 0`; `∣` is U+2223, not `\|` |
| 40 | eq | left | `∈`, `∉` | Set membership, non-membership |
| 35 | bool-prod | left | `&&`, `∧` | Logical AND |
| 30 | bool-sum | left | `\|\|`, `∨` | Logical OR |
| 20 | cat | left | *(catenation)* | Juxtaposition / pipeline |
| 15 | clause | left | `=>`, `⇒` | Cond clause builder (`condition => result`) |
| 10 | apply | left | `@` | Function application |
| 5 | meta | left | `//`, `//<<`, `//=`, `//=>`, `//=?`, `//=?>`, `//!` | Metadata and assertions |

**Named precedence levels** for use in operator metadata: `:lookup`,
`:call`, `:bool-unary`, `:exp`, `:prod`, `:sum`, `:shift`, `:bitwise`,
`:cmp`, `:append`, `:map`, `:eq`, `:bool-prod`, `:bool-sum`, `:cat`,
`:apply`, `:meta`.

**User-defined operators** default to left-associative, precedence 50
(`:cmp` level). Set custom values via metadata:

```eu,notest
` { associates: :right precedence: :sum }
(x +++ y): x + y
```

**Composition operators** `∘` and `;` are defined at precedence 88 in
the prelude (between bool-unary and exp):
- `f ∘ g` — compose right-to-left (`g` then `f`), right-associative
- `f ; g` — compose left-to-right (`f` then `g`), left-associative

---

## 3. Top 30 Prelude Functions

All signatures verified against `lib/prelude.eu`. Pipeline style shown
where idiomatic (catenated argument is always the **last** parameter).

### 3.1 List Functions

#### `map(f, l)` — transform each element

```
[1, 2, 3] map(inc)           # [2, 3, 4]
[1, 2, 3] map(* 10)          # [10, 20, 30]
["a","b"] map(str.to-upper)  # ["A", "B"]
```

#### `filter(p?, l)` — keep elements satisfying predicate

```
[1,2,3,4,5] filter(> 3)      # [4, 5]
[1,2,3,4,5] filter(pos?)     # [1, 2, 3, 4, 5]
```

#### `foldl(op, i, l)` — left fold

```
foldl(+, 0, [1,2,3,4,5])     # 15
[1,2,3,4,5] foldl(+, 0)      # 15 (the list is the last argument)
```

Note: `foldl` takes 3 args and the catenated list supplies the last
one, so both forms above work. You can also partially apply it:

```
sum: foldl-strict(+, 0)
[1,2,3,4,5] sum              # 15
```

#### `foldl-strict(op, i, l)` — left fold with a strict accumulator

Same arguments as `foldl`, but the accumulator is evaluated at each step, so a
long fold runs in constant stack. `sum`, `product` and `count` use it. Prefer
it over `foldl` when `op` is strict in the accumulator (`+`, `max`); keep
`foldl` where the accumulator may be unneeded or lazy.

```
range(0, 1000000) foldl-strict(max, 0)   # 999999
```

#### `seq(a, b)` — force `a`, return `b`

Evaluates `a` to weak head normal form (only the outermost constructor of a
list or block), then returns `b`. An error in `a` surfaces; `b` is not
evaluated first. Use it to force a loop's accumulator before the tail call so
the stack stays constant. In a pipeline the subject is `b`: `x seq(a)` is
`seq(a, x)`. `foldl-strict` and `iota` are written with it.

```
count-up(a, n): (n = 0) then(a, seq(a, count-up(a + 1, n - 1)))
```

#### `foldr(op, i, l)` — right fold

```
foldr(cons, [], [1,2,3])      # [1, 2, 3] (identity)
foldr(++, [], [[1,2],[3,4]])  # [1, 2, 3, 4]
```

#### `head(xs)` — first element (panics if empty)

```
[10, 20, 30] head            # 10
```

The type checker warns if `xs` could be empty (`List(T)` or `List(Never)`).
Use `nil?` narrowing or annotate as `NonEmpty([T])` to suppress.  On a
`Tuple([A, B, ...])` literal, `head` synthesises the precise type `A`.

#### `tail(xs)` — all but first (panics if empty)

```
[10, 20, 30] tail            # [20, 30]
```

On a `Tuple([A, B, C])`, `tail` synthesises `Tuple([B, C])`.

#### `cons(h, t)` — prepend element to list

```
cons(0, [1, 2, 3])           # [0, 1, 2, 3]
```

`cons` and `‖` return `NonEmpty([a])` — the result is guaranteed non-empty.

#### `reverse(l)` — reverse a list

```
[1, 2, 3] reverse            # [3, 2, 1]
```

#### `count(l)` — number of elements

```
[10, 20, 30] count           # 3
```

#### `zip(l1, l2)` — pair elements from two lists

```
zip([:a,:b,:c], [1,2,3])     # [[:a,1], [:b,2], [:c,3]]
```

#### `concat(ls)` — flatten one level of nesting

```
concat([[1,2], [3], [4,5]])   # [1, 2, 3, 4, 5]
```

#### `mapcat(f, l)` — map then concatenate (flatMap)

```
["ab","cd"] mapcat(str.letters)  # ["a","b","c","d"]
```

#### `take(n, l)` — first n elements

```
[1,2,3,4,5] take(3)          # [1, 2, 3]
[1,2,3] take(1.5)            # error: take count 1.5 must be an integer
```

A non-integer count or index is an error in `take`, `drop`, `split-at`,
`rotate`, `nth`, `update-nth`, `window`, `window-all` and the `sample`
functions. `range` takes bounds, not a count, and accepts non-integers.

#### `drop(n, l)` — remove first n elements

```
[1,2,3,4,5] drop(3)          # [4, 5]
[1,2,3] drop(5)              # [] (stops at the end of the list)
```

#### `any(p?, l)` — true if any element satisfies p?

```
[1, 2, 3] any(> 2)           # true
[1, 2, 3] any(> 5)           # false
```

#### `all(p?, l)` — true if all elements satisfy p?

```
[2, 4, 6] all(> 0)           # true
[2, 4, 6] all(> 3)           # false
```

Both stop at the first element that decides the answer (so `ℕ all(< 3)` is
`false` and `ℕ any(> 3)` is `true`), and both run in constant stack.

### 3.2 Block Functions

#### `keys(b)` — list of keys (as symbols)

```
{ a: 1 b: 2 c: 3 } keys     # [:a, :b, :c]
```

#### `values(b)` — list of values

```
{ a: 1 b: 2 c: 3 } values   # [1, 2, 3]
```

#### `elements(b)` — list of [key, value] pairs

```
{ a: 1 b: 2 } elements       # [[:a, 1], [:b, 2]]
```

#### `merge(b1, b2)` — shallow merge (b2 overrides b1)

```
merge({ a: 1 }, { b: 2 })    # { a: 1 b: 2 }
{ a: 1 } { a: 2 }            # { a: 2 } (catenation = merge)
```

#### `has(s, b)` — does block have key s? (s is a symbol)

```
{ a: 1 b: 2 } has(:a)        # true
{ a: 1 b: 2 } has(:z)        # false
```

#### `lookup(s, b)` — look up key s (panics if missing)

```
{ a: 1 b: 2 } lookup(:b)     # 2
```

#### `lookup-or(s, d, b)` — look up key s with default d

```
{ a: 1 } lookup-or(:z, 99)   # 99
{ a: 1 } lookup-or(:a, 99)   # 1
```

#### `deep-find(k, b)` — find all values for key k at any depth

```
{ a: { x: 1 } b: { x: 2 } } deep-find(:x)    # [1, 2]
```

#### `deep-query(pattern, b)` — query with dot-separated glob pattern

`*` matches one level and `**` any number. A pattern that does not start
with `**` still matches at any depth, as if it did: `foo` is `**.foo` and
`a.b` is `**.a.b`. Lists are not searched (`deep-find` does search them).

```
{ a: { b: { c: 1 } } } deep-query("a.b.c")    # [1]
{ a: { x: 1 } b: { x: 2 } } deep-query("*.x") # [1, 2]
```

#### `select(ks, b)` — sub-block with only listed keys

```
{ a: 1 b: 2 c: 3 } select([:a, :c])   # { a: 1 c: 3 }
{ a: 1 b: 2 } select([])               # {}
{ a: 1 b: 2 } select([:z])             # {}
```

#### `dissoc(ks, b)` — sub-block with listed keys removed

```
{ a: 1 b: 2 c: 3 } dissoc([:a, :c])   # { b: 2 }
{ a: 1 b: 2 } dissoc([])               # { a: 1 b: 2 }
{ a: 1 b: 2 } dissoc([:z])             # { a: 1 b: 2 }
{ a: 1 } dissoc([:a])                  # {}
```

### 3.2a Sets and Vecs

Build a collection from a list with `of`; `from-list` is an alias of it
(the same function), pairing with `to-list`. Vec elements must be
primitives (numbers, strings, symbols); set elements may also be lists of
them, keyed as dict keys are (`[[1, 2]] set.of set.contains?([1, 2])` is
true), ordered after scalars.

```
s: [3, 1, 3, 2] set.of           # set of 1, 2, 3 (alias: set.from-list)
s set.to-list                    # [1, 2, 3] — sorted, duplicates removed
2 ∈ s                            # true
t: [2, 3, 4] set.of
s ∪ t                            # union: 1, 2, 3, 4
s ∩ t                            # intersection: 2, 3 (∩ binds tighter than ∪)
s ∖ t                            # s minus t: 1 (∖ is U+2216, not a backslash)
s ∩ t ⊆ s                        # true; ⊇ is superset; s set.subset?(t) is s ⊆ t
s set.min                        # 1; set.max is 3 — O(log n), error if empty
s set.pop-min                    # [1, rest]: rest is s without 1 — O(log n) worklist step
v: [10, 20, 30] vec.of           # O(1) indexed access (alias: vec.from-list)
v vec.nth(1)                     # 20
```

### 3.2b Dicts

A dict is a persistent dictionary ordered by key, with O(log n) `get`,
`assoc` and `dissoc`. Keys are numbers, strings, symbols, or lists of those
(nested at most 32 deep); `1` and `1.0` are the same key. Values are lazy
and computed at most once, so a dict can refer to itself as a memo table.
Collection argument last, as for sets.

```
d: [[:b, 2], [:a, 1]] dict.of    # alias: dict.from-list
d dict.get(:a)                   # 1 (an error if absent)
d dict.get-or(:z, 0)             # 0
d dict.contains?(:a)             # true (false if absent)
d dict.assoc([3, 4], :pt)        # list keys, e.g. coordinates
d dict.dissoc(:b) dict.size      # 1
d dict.to-list                   # [[:a, 1], [:b, 2]] — key order
```

To map a list of keys through a dict, use the dict-first forms `get-in`
and `get-in-or`, which take the dict (and the default) before the key:

```
[:b, :a] map(dict.get-in(d))         # [2, 1] (an error if a key is absent)
[:a, :z] map(dict.get-in-or(d, 0))   # [1, 0] — 0 for absent keys
dict.get-in-or(d, 0, :z)             # 0
```

Ordered operations, updates and merges:

```
d dict.keys                      # [:a, :b] (dict.values: [1, 2])
d dict.min                       # [:a, 1] (dict.max: [:b, 2])
d dict.pop-min                   # [:a, 1, rest] — rest is d without :a
d dict.range(:a, :b)             # the sub-dict with :a ≤ k < :b
d dict.update(:a, + 1, 0)        # :a mapped to 2 (lazily); absent keys start from 0
d dict.update-strict(:a, + 1, 0) # the same, evaluated now: use it for counting
b dict.merge-with(+, a)          # union of a and b, a's value + b's on collisions
{x: 1} dict.from-block           # dict keyed :x (dict.to-block converts back)
```

A dict keyed by `[priority, item]` is a priority queue: `pop-min` takes the
next item, `assoc` pushes one. Updates and merges store lazy values; in a
counting loop use `update-strict` or `merge-with-strict`, which evaluate each
new value, so no chain of unevaluated additions builds up.

Order across types: numbers < strings < symbols (by name) < lists
(lexicographic). Where `1` and `1.0` meet as keys of a dict or elements of a
set, the integer form is kept, whatever the order; `dict.of` keeps the last
value.
A dict renders as a mapping in key order (number keys as their rendered
text, string keys as their text, symbol keys as their name); a list key, or
two keys with the same text (`1` and `"1"`), is an error, so render
`dict.to-list` for those. Type: `dict(k, v)`, bare `dict` = `dict(any, any)`;
not the block type `block(T)`.

### 3.2c Arrays

`arr` holds n-dimensional arrays of numbers. Build one from nested lists
with `arr.of` (the shape comes from the nesting; ragged input is an error)
and read it back with `arr.to-nested`. An array has at most 32 dimensions. Axis-taking functions put the axis
first and the array last, for pipelines.

```
m: arr.of[[1, 2, 3], [4, 5, 6]]       # shape [2, 3]
m arr.dim(0)                          # 2 — a number, unlike arr.shape nth(0)
m arr.get[1, 0]                       # 4.0: elements are floats (also m !! [1, 0])
m arr.slice(0, 1)                     # row 1, as a rank-1 array
m arr.put(0, 1, arr.of[7, 8, 9])      # replace row 1 (inverse of slice)
m arr.swap(0, 0, 1)                   # swap rows 0 and 1
m arr.unstack(0)                      # list of row arrays
[r0, r1] arr.stack(0)                 # equal shapes, along a NEW axis
[m, arr.of[[7, 8, 9]]] arr.concat(0)  # along an EXISTING axis
arr.eye(3)                            # identity matrix
m arr.to-nested                       # [[1, 2, 3], [4, 5, 6]]
```

There is no `vstack`/`hstack`, `nrows`/`ncols` or `arr.from-rows`: use
`arr.stack`/`arr.concat` with an axis, `arr.dim(0)`/`arr.dim(1)` and
`arr.of`.

### 3.2d Array maths

Reductions take the axis first and the array last, and drop the axis they
reduce: a matrix gives a vector, a **vector gives a number** (not a rank-0
array), so `v arr.argmax(0)` can index a list. There are no whole-array
forms (`arr.sum(a)` with no axis does not exist): reduce each axis in turn.

```
m: arr.from-flat([2, 3], [1, -5, 3, 4, 5, -6])
m arr.sum(0)               # column sums, shape [3]
m arr.max(1)               # row maxima, shape [2]
m arr.sum(0) arr.sum(0)    # 2, a number
v arr.argmax(0)            # index of the first largest element of vector v
m arr.abs                  # element-wise; likewise m arr.neg
                           # (no arr.sqrt etc.: use arr.map(sqrt))
arr.dot(x, y)              # two vectors of equal length -> number
arr.matmul(m, b)           # [m,k] x [k,n] -> [m,n]; [m,k] x [k] -> [m]
arr.close?(0.000001, a, b) # test floats: same shape, |a_i - b_i| <= tol
                           # (write it out: 1e-6 is not a number literal);
                           # equal infinities are close, NaN never is
```

A reduction of a vector, or `arr.dot`, whose number result is not finite
(an infinity or NaN in the array, e.g. from `arr.div` by zero, or overflow)
is an **error** naming the function; it never reads as 0. Array results
keep non-finite elements, but reading one as a number (`arr.get`,
`arr.to-list`, `arr.neighbours`, and so `arr.to-nested`/`map`/`fold`) or
rendering it as output is the same kind of error, and `arr.argmax`/`arr.argmin` return the index of
the first NaN.

Inside the prelude's `arr` block, `sum`, `max`, `min` and `abs` name these
array functions, not the top-level ones.

### 3.2e Linear algebra (experimental)

`linalg` works on `arr` matrices (rank 2). It is **experimental**: names and
results may change. Pivots and free variables are 0-based column indices.

```
r: linalg.rref(a)          # { rref, pivots, rank }: Gauss-Jordan, partial pivoting
r.pivots                   # ascending columns holding a leading 1, e.g. [0, 2]
r.rank                     # count of pivots; rows from rank on are exactly 0
linalg.rref-tol(tol, a)    # absolute tolerance; rref uses 1e-9 x max|a_ij|
s: linalg.solve(a, b)      # b a vector of length rows(a)
                           # pivots: 1e-9 x max|a|; inconsistent: 1e-9 x max|[a|b]|
s.status                   # :unique, :underdetermined or :inconsistent
s.x                        # solution vector; free variables 0; null if inconsistent
s.free                     # free-variable columns; [] unless underdetermined
```

Results are floats: compare with `arr.close?`, not `=` (the leading 1s and
the zeros in pivot columns and zero rows are exact). There is no `det`,
`inverse`, `lu` or `qr`; an inverse is the right half of
`linalg.rref([a, arr.eye(n)] arr.concat(1)).rref`. Write tolerances out in
full (`0.000000001`): `1e-9` is not a number literal. An infinite or NaN entry,
or an elimination that overflows, is an error naming the `linalg` function.

### 3.3 String Functions (str namespace)

#### `str.split-on(re, s)` — split string on regex

```
"one-two-three" str.split-on("-")      # ["one", "two", "three"]
"a.b.c" str.split-on("[.]")           # ["a", "b", "c"]
```

#### `str.join-on(sep, l)` — join list with separator

```
["a", "b", "c"] str.join-on(", ")     # "a, b, c"
```

#### `str.to-upper(s)` — convert to upper case

```
"hello" str.to-upper                   # "HELLO"
```

#### `str.to-lower(s)` — convert to lower case

```
"GOODBYE" str.to-lower                 # "goodbye"
```

#### `str.matches?(re, s)` — does regex match anywhere in the string?

Anchor the pattern with `^…$` to test the whole string.

```
"hello" str.matches?("ell")           # true
"hello" str.matches?("^ell$")         # false
"hello" str.matches?("^h.*o$")        # true
"hello" str.matches?("^H")            # false
```

### 3.4 Combinators

See also: `identity(v)`, `const(k, _)`, `compose(f, g, x)`,
`flip(f, x, y)`, `complement(p?)`, `curry(f, x, y)`,
`uncurry(f, l)`, `cond(l)`.

`cond` takes one list: clauses built with `=>` / `⇒` (precedence 15),
then the default value as the last element.  Each clause is `condition => result`; the first
true clause wins:

```eu,notest
classify(n): cond[n < 0 => "negative", n > 100 => "huge", "normal"]
```

Flow-sensitive narrowing applies inside each `cond` clause when the
condition is a type-predicate test on an annotated variable.

### 3.5 Type Predicates

```eu,notest
42 number?          # true
"hi" string?        # true
:foo symbol?        # true
true bool?          # true
{} block?           # true
[] list?            # true
42 string?          # false
```

All predicates take one argument and return a boolean. `datetime?(v)` is also available for zoned-datetime values.

### 3.5a Type Specs — `as-spec`

Convert a type annotation (an `s"…"` type-data value) to a `match?`-compatible pattern:

```eu,notest
schema: s"{ name: string, age: number }" as-spec

{name: "Alice", age: 30}     match?(schema)  # true
{name: "Alice", age: "old"}  match?(schema)  # false
```

**Mapping:**

| Type form | Pattern produced |
|---|---|
| `Number`, `String`, `Symbol`, `Bool`, `Null`, `DateTime`, `Any` | Corresponding predicate (`number?`, `string?`, …) |
| `{ k: T }` record | Block pattern `{k: T-spec, …}` (open matching, extra keys ignored) |
| `[T]` list | Predicate: `list? ∧ all(T-spec)` |
| `A \| B` union | Predicate: true if value matches any branch |
| `T?` nullable | Predicate: `null?` or `T-spec` |
| `T!` fallible | `T-spec` |
| `(T1, T2, …)` tuple | List pattern `[T1-spec, T2-spec, …]` (exact length) |
| `[A, B, C…]` prefix-list | Predicate: `list?` of length ≥ prefix, each prefix element matches, remainder matches the tail spec |
| `A → B` function | Predicate: `__SATURATED not` (checks it is a function) |
| `forall …` | Erase quantifier, spec the body |
| Type variables | `any?` (unconstrained at runtime) |

### 3.5b Structural Contracts — `validate` and `ensure`

`as-spec`/`match?` answer one bit. For external data at an ingress
boundary, `lib/contract.eu` gives a **located report** instead.

```eu,notest
{ import: "contract.eu" }

schema: s"{ name: string, port: number, tags?: [string] }"

# A report — a list of blocks. [] means conformant. No SHAPE of data makes
# it raise (see the caveat below).
report: { name: "web", port: "8080" } validate(schema)
# => [{ path: "port", kind: :type-mismatch, expected: "number", found: "string" }]

# Data returned unchanged on success; raises EU-EVAL-CONTRACT otherwise.
config: { name: "web", port: 8080 } ensure(schema)
```

Both take the receiver **last**, so `data validate(spec)` reads correctly.

| `kind` | `path` points at | `expected` | `found` |
|---|---|---|---|
| `:type-mismatch` | the value | rendered type | runtime type name |
| `:missing` | the containing record | the missing key | `:absent` |
| `:unexpected` | the record | `:closed` | list of surplus keys |
| `:length` | the list | required length | actual length |

Paths are strings for reading, not eucalypt source: `servers[2].port`, `""`
at the root, `'my key'` for a non-identifier key. An indexed path does not
evaluate as written (`[2]` is a list literal, so `servers[2]` is
catenation) — navigate with `(xs nth(2)).port` or a lens.

- A **closed** spec (`{a: number}`) reports surplus keys; an **open** one
  (`{a: number, ..}` or `{a: number, ..r}`) ignores them — the spec literal
  means the same thing statically and at runtime.
- `k?: T` — absent is conformant, present must match.
- **Only the paths the spec names are forced.** Key enumeration (and so
  closedness detection) never forces a value; `any`, `top` and type
  variables force nothing at all. A spec is safe to apply to a value with
  diverging subtrees it does not name.
- **The raise caveat**: no *shape* of data makes `validate` raise, but it
  propagates a raise from forcing a value the spec **names** — total with
  respect to shape, not to evaluation.
- A malformed **spec** raises `panic("validate: not a type spec")` — a
  different error from a contract violation, so a schema typo cannot
  masquerade as bad data.
- Literal types (`"prod"`, `:ok`) are checked by equality, here and by
  `as-spec` alike.

See [Structural Contracts](../guide/contracts.md).

### 3.6 Command-line Argument Parsing

#### `parse-args(defaults, args)` — structured CLI argument parsing

Parse `args` (a list of strings, typically `io.args`) against `defaults`:

```eu,notest
` :suppress
defaults: {
  ` { short: :v  doc: "Verbose"  flag: true }
  verbose: false
  ` { short: :o  doc: "Output file" }
  output: "out.yaml"
  ` { doc: "Repeat count" }
  count: 1
}

main: io.args parse-args(defaults)
```

Returns defaults block with parsed values overridden, plus `args` key for positional arguments.

**Metadata keys:** `short` (symbol, short flag), `doc` (string, help text), `flag` (bool, toggle).

**Supported forms:** `--key value`, `--key=value`, `--flag`, `-x`, `-xy` (combined shorts), positionals, `--help`.

See `docs/reference/prelude/io.md` for full documentation.

---

## 4. Pipeline Patterns and Idioms

### 4.1 Basic Pipeline

Read left to right: data flows through transformations.

```eu,notest
[1, 2, 3, 4, 5]
  filter(> 2)
  map(* 10)
  reverse
# Result: [50, 40, 30]
```

### 4.2 Pipeline with Named Stages

Use `:suppress` to hide intermediate data values from output. Note: `:suppress` is only needed on data declarations that would otherwise appear in rendered output. Functions do not need `:suppress` — they are not rendered.

```eu,notest
` :suppress
raw-data: [
  { name: "alice" score: 85 }
  { name: "bob" score: 92 }
  { name: "charlie" score: 78 }
]

result: raw-data
  filter(_.score >= 90)
  map(_.name)
  map(str.to-upper)
```

### 4.3 Conditional Pipeline

Use `then(true-val, false-val)` at the end of a pipeline:

```eu,notest
[1, 2, 3] count (> 2) then("many", "few")   # "many"
```

Or use `when(p?, f, x)` to conditionally transform:

```eu,notest
5 when(> 3, * 10)   # 50 (condition met, apply * 10)
2 when(> 3, * 10)   # 2  (condition not met, pass through)
```

### 4.4 Configuration Layering with Deep Merge

```eu,notest
base: {
  server: { host: "0.0.0.0" port: 8080 workers: 4 }
  logging: { level: "info" format: "json" }
}

production: base << {
  server: { workers: 16 }
  logging: { level: "warn" }
}

development: base << {
  server: { host: "localhost" }
  logging: { level: "debug" format: "text" }
}
```

### 4.5 Building Blocks from Lists

```eu,notest
# Zip keys and values into a block
zip-kv([:x, :y, :z], [1, 2, 3])
# Result: { x: 1 y: 2 z: 3 }

# Reconstruct from element pairs
[[:a, 1], [:b, 2]] block
# Result: { a: 1 b: 2 }

# Merge a list of blocks
[{a: 1}, {b: 2}, {c: 3}] merge-all
# Result: { a: 1 b: 2 c: 3 }
```

### 4.6 Transforming Block Values

```eu,notest
# Apply function to all values
{ a: 1 b: 2 c: 3 } map-values(* 10)
# Result: { a: 10 b: 20 c: 30 }

# Transform keys
{ a: 1 b: 2 } map-keys(sym ∘ str.prefix("x-") ∘ str.of)
# Result: { x-a: 1 x-b: 2 }
```

### 4.7 Nested Block Modification

```eu,notest
config: { server: { db: { port: 5432 } } }

# Set a nested value
config alter([:server, :db, :port], 3306)

# Apply a function to a nested value
config update([:server, :db, :port], inc)

# Shallow merge into a nested block (replaces nested blocks)
config merge-at([:server, :db], { host: "10.0.0.1" })

# Deep merge into a nested block (preserves nested blocks)
config deep-merge-at([:server, :db], { host: "10.0.0.1" })
```

### 4.8 Grouping and Sorting

```eu,notest
# Sort numbers
[5, 3, 1, 4, 2] qsort(<)           # [1, 2, 3, 4, 5]
[30, 10, 20] sort-nums              # [10, 20, 30]

# Sort by extracted key
people sort-by-num(_.age)

# Group by key function
items group-by(_.category)
```

### 4.9 Composition

```eu,notest
# Right-to-left composition (g then f)
shout: str.to-upper ∘ str.suffix("!")
"hello" shout   # "HELLO!"

# Left-to-right composition (f then g)
process: filter(> 0) ; map(* 2)
[-1, 2, -3, 4] process   # [4, 8]
```

### 4.10 Handling Data from External Sources

```eu,notest
# CSV (values are always strings, use num to convert)
{ import: "rows=transactions.csv" }
total: rows map(_.amount num) foldl(+, 0)

# Command-line arguments
name: io.args head-or("World")
greeting: "Hello, {name}!"

# Environment variables
home: io.env lookup-or(:HOME, "/tmp")
```

### 4.11 Infinite Lists

```eu,notest
# Infinite repetition
repeat(:x) take(4)                   # [:x, :x, :x, :x]

# Infinite sequence of integers
ints-from(1) take(5)                 # [1, 2, 3, 4, 5]

# Range (finite)
range(1, 6)                          # [1, 2, 3, 4, 5]
range(6, 1)                          # [] (empty when e <= b)

# Infinite iteration
iterate(* 2, 1) take(6)             # [1, 2, 4, 8, 16, 32] (elements evaluated as each cell is reached)
```

---

## 5. Common Pitfalls

### 5.1 Catenation Applies the LAST Argument

When using pipeline style, the catenated value becomes the **last**
parameter. `[1,2,3] map(inc)` means `map(inc, [1,2,3])` because the
list is the last argument.

So `foldl(op, init, list)` can be written `[1,2,3] foldl(+, 0)`, or
partially applied: `sum: foldl(+, 0)` then `[1,2,3] sum`.

### 5.2 Dot Binds Tighter Than Catenation

`.` has precedence 90 vs catenation at 20. So:

```eu,notest
list head.name    # WRONG: parses as head.name(list)
(list head).name  # RIGHT: get head, then lookup .name
```

The `↑` prefix operator (precedence 95) binds even tighter: `↑xs.name`
= `(↑xs).name`.

### 5.3 No Whitespace in Call Syntax

Whether `(`, `[`, or `{` immediately follows the callee (no space) is
what distinguishes a call from catenation:

```eu,notest
f(x)    # function call
f (x)   # catenation: applies x to f, as x(f)
f[1,2]  # juxtaposed call with list argument
f [1,2] # catenation: tries to call the list with f, an error
f{a: 1} # juxtaposed call with block argument
f {a: 1}# catenation: calls the block with f, not f with the block
```

### 5.4 map vs mapcat

- `map(f, l)` — applies `f` to each element, preserving list structure
- `mapcat(f, l)` — applies `f` (which must return a list) and
  concatenates all results

```eu,notest
["ab","cd"] map(str.letters)     # [["a","b"], ["c","d"]]
["ab","cd"] mapcat(str.letters)  # ["a", "b", "c", "d"]
```

### 5.5 Simple Lookup vs Generalised Lookup

**Simple lookup** (`.name`): Key lookup restricted to the block's
own bindings. Outer scope is never consulted.

```eu,notest
{ x: 1 }.x              # => 1 (key found)
{ x: 1 }.y              # => key error (even if y exists in outer scope)
```

**Generalised lookup** (`.{ block }`, `.(expr)`, `."string"`,
`.[list]`): RHS evaluated in the block's scope. Block bindings
shadow outer scope; names not in the block fall through to outer
scope.

```eu,notest
y: 5
{ x: 1 }.(x + y)        # => 6 (x from block, y from outer)
{ x: 1 }.{ sum: x + y } # => { sum: 6 }
```

**Runtime lookup**: `lookup(:key, block)` / `block lookup(:key)` —
dynamic key lookup using a symbol value. Use when the key is
computed or stored in a variable.

**Monadic blocks in lookup position** use implicit return and see
the LHS bindings:

```eu,notest
{ x: 1 }.{ :let y: x + 10 }.y   # => 11
```

### 5.6 merge vs deep-merge (<<)

- `merge(a, b)` — shallow merge; nested blocks in `b` completely
  replace those in `a`
- `deep-merge(a, b)` / `a << b` — recursively merges nested blocks,
  but lists are still replaced entirely
- Both, and catenation (`a b`), combine all the metadata of `a` and `b`, doc
  strings and `:suppress` included, key by key; `b` wins. Metadata that is
  not a block cannot be combined: then that of `b` stands alone, or that of
  `a` if `b` has none

### 5.7 has Takes a Symbol, Not a String

```eu,notest
{ a: 1 } has(:a)       # true
{ a: 1 } has("a")      # WRONG: "a" is a string, not symbol :a
```

Use `sym("a")` to convert a string to a symbol if needed.

### 5.8 deep-find Takes a Symbol, Not a String

```eu,notest
{ a: { x: 1 } } deep-find(:x)     # [1] — correct
{ a: { x: 1 } } deep-find("x")    # WRONG — takes a symbol
```

`deep-find`, `deep-find-first`, and `deep-find-paths` take a symbol key,
matching the rest of the prelude (`has(:key)`, `lookup-or(:key, ...)`).

### 5.9 A Binding That Refers to Itself Is an Error

```eu,notest
name: "foo"
x: { name: name }    # ERROR: binding 'name' refers to itself
```

The inner `name` shadows the outer one. Use a different name or
generalised lookup.

### 5.10 Anaphora Scope Limits

- Expression anaphora (`_`, `_0`) take in the whole expression they stand
  in, across operators and catenation, but stop at parentheses, a call
  argument or a list element ([the rule](../guide/anaphora.md#the-scope-of-_))
- Block anaphora (`•`, `•0`) are scoped to the enclosing block
- String anaphora (`{}`, `{0}`) are scoped to the enclosing string
- None of the anaphora types can be nested; a `•` block inside a block with
  its own `•` is an error

### 5.11 Functions That Do NOT Exist

The following are commonly assumed but are **not** in the prelude:

- `flatten` — use `concat` (flattens one level)
- `unique` — does not exist in prelude
- `even?` / `odd?` — do not exist (use `2 ∣ x` / `2 ∤ x`, or `x % 2 = 0`; `∣` is U+2223 divides, not `|`)
- `ceil` — use `ceiling` (or bracket notation `⌈n⌉`); `round` and `trunc` do exist (below)
- `select(ks, b)` — **exists**: `{ a: 1, b: 2, c: 3 } select([:a, :c])` → `{ a: 1, c: 3 }`
- `dissoc(ks, b)` — **exists**: `{ a: 1, b: 2 } dissoc([:a])` → `{ b: 2 }`

These **do exist** and are commonly available:

- `str.trim(s)` — trims leading/trailing whitespace
- `str.replace(pattern, replacement, s)` — replaces all regex matches
- `str.contains?(pattern, s)` — true if `s` contains a match for regex `pattern`
- `str.starts-with?(re, s)` — true if `s` starts with regex match
- `str.ends-with?(re, s)` — true if `s` ends with regex match
- `abs(n)` — absolute value
- `mulmod(a, b, m)`, `powmod(b, e, m)`, `modinv(a, m)` — exact modular arithmetic for 64-bit signed integers (no overflow from `a * b % m`); result in `[0, m)`
- `ln(x)`, `log2(x)`, `log10(x)`, `log(b, x)` (base first: `1000 log(10)` is 3), `exp(x)`, `sqrt(x)` — float results; an argument outside the domain (`x <= 0` for logs, `x < 0` for `sqrt`, base `<= 0` or 1) or an `exp` overflow is an error, never NaN or infinity
- `round(x)`, `trunc(x)` — nearest integer with halves rounded **away from zero** (`round(2.5)` is 3, `round(-2.5)` is -3; not to even), and the integer part towards zero (`trunc(-2.7)` is -2); an integer comes back unchanged, and the result is an integer within the 64-bit signed range, as for `floor` and `ceiling`
- `ilog(b, n)` — exact integer floor log: the largest `k` with `b^k <= n`, integer arithmetic only; `b` an integer `>= 2`, `n` an integer `>= 1`
- `crt[[r, m], ...]` — Chinese remainder theorem: least `x ≥ 0` with `x ≡ r (mod m)` for every pair; moduli must be pairwise coprime (else a `modinv` error); `[] crt` is 0
- `gcd(a, b)`, `lcm(a, b)` — integer greatest common divisor / least common multiple, non-negative; `gcd(0, b)` is `|b|`, `lcm(0, _)` is 0; a non-integer is an error
- `enumerate(xs)` — `[[0, x0], [1, x1], ...]`; `find(p?, xs)` — first match or `null`; `index-of(x, xs)` — 0-based index or `null`
- `frequencies(xs)` — dict of element → count (elements must be valid dict keys)
- `combinations(n, xs)`, `permutations(xs)` — lazy lists of lists, in input order; `combinations(0, xs)` is `[[]]`, `permutations([])` is `[[]]`
- `merge-intervals(is)` — closed integer `[lo, hi]` intervals; overlapping or adjacent ones merge (`lo2 <= hi1 + 1`: `[1, 3]` + `[4, 6]` give `[1, 6]`, `[1, 3]` + `[5, 6]` stay separate); an interval list without exactly two elements, a non-number or non-integer bound, or an inverted interval (`lo > hi`), is an error naming `merge-intervals`
- `str.reverse(s)` — reverse by character
- `str.to-upper(s)` / `str.to-lower(s)` — case conversion (not `str.upper` / `str.lower`)

### 5.12 str.split-on Uses Regex, Not Literal Strings

```eu,notest
"a.b.c" str.split-on(".")     # WRONG: "." matches any char
"a.b.c" str.split-on("[.]")   # RIGHT: escaped dot in regex
```

All `str.match`, `str.split`, `str.matches?` functions use regex
patterns.

### 5.13 `if` With Anaphora Does Not Create a Rule Function

```eu,notest
# WRONG: _ creates an anaphoric function, if evaluates it as a boolean
data deep-transform(if(_ symbol?, :replaced, null))

# RIGHT: use a named function as the rule
replace-syms(v): if(v symbol?, :replaced, null)
data deep-transform(replace-syms)
```

`if` evaluates its first argument as a condition. `_ symbol?` in
that position creates a function, not a boolean. Use a named
function or `when` instead.

### 5.14 `keys` Returns Symbols

Block keys are symbols. `keys` returns a list of symbols — do NOT
`map(sym)` over them:

```eu,notest
{a: 1, b: 2} keys         # [:a, :b] — already symbols
{a: 1, b: 2} keys map(sym)  # WRONG: sym expects a string
```

### 5.15 Use `deep-transform` for Recursive Rewrites

`deep-transform(rule, data)` applies `rule` at each node. Return a
value to replace, or `null` to recurse into children. Eliminates
hand-rolled recursive `if(block?, ..., if(list?, ...))` dispatch:

```eu,notest
# Replace all symbols matching a set
rename(v): if(v ∈ ks, prefix(v), null)
data deep-transform(rename)
```

### 5.16 Use `map-elements` and `bimap` for Block Transforms

`map-elements(f, blk)` applies `f` to each `[key, value]` pair and
rebuilds the block. Combine with `bimap` for point-free transforms:

```eu,notest
blk map-elements(bimap(rename-key, transform-value))
```

### 5.17 `{x: x}` Is Always Self-Reference

Every declaration inside a block literal sees *itself* — including its
own right-hand side. `{x: x}` does **not** copy an outer `x` into the
block; it creates a self-referential binding that refers to itself.
This most often bites function parameters:

```eu,notest
# WRONG — an error: cmd refers to itself, not the parameter
shell-spec(cmd): { :io-shell cmd: cmd, timeout: 30 }

# CORRECT — use a different name so the parameter isn't shadowed
shell-spec(c): { :io-shell cmd: c, timeout: 30 }
```

To transform a value and keep its name use a `:let` block (see 5.18)
or pick a different local name.

### 5.18 Sequential Bindings: Use `:let` Blocks

Eucalypt has no `let … in` syntax. For sequential, non-self-referential
bindings, use a `:let` block:

```eu,notest
# WRONG — "unresolved variable 'in'"; 'let' is just a prelude value
result: let x: 1 in x + 2

# CORRECT — :let block; y can safely reference x
result: { :let x: 1  y: x + 2 }.y
```

`:let` RHS expressions see the *outer* scope (including prior `:let`
bindings), not themselves. This is the one place where `{name: name}`
is not self-reference — the RHS is evaluated before the new binding
takes effect:

```eu,notest
# Transform xs and keep its name — RHS xs is the function parameter
normalise(xs): { :let xs: xs map(clean) }.xs
```

### 5.19 Braces in Doc Strings

`{` in a string starts an interpolation, in a doc string too. The program
still runs, but `eu doc` shows no text for the declaration, and nothing
warns you. A doc string with doubled braces, `{{` and `}}`, is lost in the
same way. Describe a block in words instead:

```eu,notest
# WRONG — eu doc shows run(opts) with no description
` "Provide options e.g. {stdin: s}"
run(opts): opts

# CORRECT — no braces
` "`run(opts)` - run with options, such as a block with a `stdin` field"
run(opts): opts
```

Backticks are fine: a doc string is Markdown, so use them for code.

### 5.20 `:suppress` Leaks Through References

`` ` :suppress `` hides a binding from rendered output, but the flag
travels with the **value**. If you reference a suppressed value, the
field it lands in is also silently suppressed:

```eu,notest
# WRONG — log4j is suppressed, so @id silently disappears
` :suppress
log4j: "pkg:maven/log4j-core@2.17.1"

entry: { '@id': log4j }   # renders as {} — @id is gone

# CORRECT — suppress the container, reference members directly
` :suppress
purls: { log4j: "pkg:maven/log4j-core@2.17.1" }

entry: { '@id': purls.log4j }   # @id is present and correct
```

Only suppress a binding you do not reference elsewhere. To hide values
you *do* reference, group them in a suppressed block and look up members
from it.

### 5.21 Cons Pattern Only Valid in Function Parameters

The `[h : t]` destructuring pattern is only valid in a **function
parameter position**. In a list expression the colon is an error:

```eu,notest
# VALID — cons pattern in function parameter
first([h : t]): h

# INVALID — colon is not a list separator in expressions
bad: [1 : [2, 3]]   # error: a list cannot contain ':'
```

In expressions, use the `‖` cons operator or `cons` prelude function:

```eu,notest
built: 1 ‖ [2, 3]        # => [1, 2, 3]
also: cons(1, [2, 3])     # => [1, 2, 3]
```

### 5.22 Prefer `when` Over `if` for Conditional Transforms

`when(pred?, f, x)` applies `f` when the predicate is satisfied and
passes `x` through unchanged. It is cleaner than `if(pred?(x), f(x),
x)` because it avoids repeating `x`:

```eu,notest
# Prefer — no repetition
x when(number?, + 1)

# Avoid — x appears three times
if(x number?, x + 1, x)
```

### 5.23 Anaphor Scoping: Parentheses Are Opaque

Parentheses create a new anaphor scope. Anaphors inside parens form a
lambda at the paren level, not at the enclosing expression:

```eu,notest
(_0 + _1) / 2   # WRONG: (_0 + _1) is its own 2-arg lambda;
                #  / 2 then tries to divide a function by 2

# Correct: use a named helper
avg2(a, b): (a + b) / 2
```

**Subsumption**: if the enclosing expression already has a direct
anaphor, inner paren groups become *transparent* — their anaphors join
the outer scope:

```eu,notest
# _0✓ makes the outer expression anaphoric, so _0 inside count(_0)
# is subsumed — both refer to the same parameter
_0✓ && count(_0) >= 4    # λ(a). a != null && count(a) >= 4
```

Without the outer `_0✓`, the `_0` inside `count(_0)` would form a
separate lambda at the ArgTuple level.

Only an explicit anaphor (`_`, `_0`) subsumes. A **section** — an
operator with a gap, as in `(+ 1)` or `xs ‖` — is always a closed
function at its own parentheses, argument or declaration, wherever it
sits. It neither joins nor subsumes an enclosing lambda:

```eu,notest
[1, (+ 1)] ‖         # λ(r). [1, λ(a). a + 1] ‖ r   — one parameter
_ map(+ 1)            # λ(xs). xs map(λ(a). a + 1)   — not mixed anaphora
filter(_ > 1, ys) ++  # λ(r). filter(λ(a). a > 1, ys) ++ r
```

### 5.24 A Loop With a Lazy Accumulator Uses O(n) Stack

When a loop's step is a *parameter*, the accumulator stays lazy and builds a
chain `f(f(f(x)))` forced at the end: about 2M stack frames at 1e6 steps. A
named step does not have this problem. Force the accumulator with `seq`, or
use `iterate`, which is strict:

```eu,notest
times(f, n, x): (n = 0) then(x, times(f, n - 1, f(x)))              # O(n) stack
```

```eu
times(f, n, x): (n = 0) then(x, seq(x, times(f, n - 1, f(x))))      # constant stack

a: times(+ 3, 1000, 0) //=> 3000
b: iterate(+ 3, 0) nth(1000) //=> 3000                              # constant stack
```

See the [Advent of Code cookbook](../guide/advent-of-code.md#loops-with-a-lazy-accumulator).

---

## 6. Quick CLI Reference

```sh
eu file.eu                  # Evaluate, output YAML
eu -j file.eu               # Output JSON
eu -x toml file.eu          # Output TOML
eu -x text file.eu          # Output plain text
eu -e 'expression'          # Evaluate inline expression
eu data.yaml transform.eu   # Names in data.yaml are visible in transform.eu; renders transform.eu
eu name=data.json app.eu    # Named input
eu -t target file.eu        # Render specific target
eu list-targets file.eu     # List available targets
eu test file.eu             # Run embedded tests
eu fmt file.eu              # Format source
eu fmt --write file.eu      # Format in place
eu -o output.json file.eu   # Write to file (format inferred)
eu -Q file.eu               # Suppress prelude
eu --seed 42 file.eu        # Deterministic random
eu -e 'io.args' -- arg1 arg2  # Pass arguments
```

---

## 7. Complete str Namespace Reference

All functions verified against `lib/prelude.eu`:

| Function | Signature | Description |
|----------|-----------|-------------|
| `str.of` | `of(e)` | Convert a number, symbol, string, boolean, null or datetime to string; a datetime as `cal.format` writes it |
| `str.split` | `split(s, re)` | Split string `s` on regex `re` |
| `str.split-on` | `split-on(re, s)` | Split `s` on regex `re` (pipeline-friendly) |
| `str.join` | `join(l, sep)` | Join list `l` with separator `sep` |
| `str.join-on` | `join-on(sep, l)` | Join `l` with `sep` (pipeline-friendly) |
| `str.match` | `match(s, re)` | Match `s` against regex, return [full, groups...] |
| `str.match-with` | `match-with(re, s)` | Match `s` against `re` (pipeline-friendly) |
| `str.extract` | `extract(re, s)` | Extract first capture group or error |
| `str.extract-or` | `extract-or(re, d, s)` | Extract first capture group or default `d` |
| `str.matches` | `matches(s, re)` | All matches of `re` in `s` |
| `str.matches-of` | `matches-of(re, s)` | All matches (pipeline-friendly) |
| `str.matches-with` | `matches-with(re, s)` | All matches, each as `[whole, g1, ...]` |
| `str.matches?` | `matches?(re, s)` | True if `re` matches anywhere in `s`; anchor with `^…$` for the whole string |
| `str.letters` | `letters(s)` | List of individual characters |
| `str.len` | `len(s)` | String length in characters |
| `str.reverse` | `reverse(s)` | Reverse by character |
| `str.format` | `format(spec, x)` | Printf-style format (`%d %i %u %x %X %o %b %f %F %e %E %g %G %c %s %%`, flags `-` `0` `+`, width, precision; anything else, or a fraction given to `%d`, is an error); `255 str.format("%x")` |
| `str.fmt` | `fmt(x, spec)` | DEPRECATED — use `str.format` |
| `str.to-upper` | `to-upper(s)` | Convert to upper case |
| `str.to-lower` | `to-lower(s)` | Convert to lower case |
| `str.prefix` | `prefix(b, a)` | Prepend `b` onto `a` |
| `str.suffix` | `suffix(b, a)` | Append `b` onto `a` |
| `str.base64-encode` | `base64-encode(s)` | Base64 encode |
| `str.base64-decode` | `base64-decode(s)` | Base64 decode |
| `str.sha256` | `sha256(s)` | SHA-256 hash (lowercase hex) |
| `str.md5` | `md5(s)` | MD5 hash of the UTF-8 bytes (lowercase hex) |
| `str.code-points` | `code-points(s)` | List of Unicode code points, one per character |
| `str.from-code-points` | `from-code-points(ns)` | String from a list of code points (error for a surrogate or value above 0x10FFFF) |
| `ch.code-point` / `ch.of-code-point` | `ch.code-point(c)` / `ch.of-code-point(n)` | One character to its code point and back |

---

## 8. Assertion and Test Operators

All at precedence 5 (`:meta`).

**Expectations** (return boolean; panic in normal mode, return `false` in test mode):

| Operator | Description |
|----------|-------------|
| `e //= v` | Expect `e` equals `v`; returns `true` on success |
| `e //=? f` | Expect `f(e)` is `true`; returns `true` on success |
| `e //!` | Expect `e` is `true`; returns `true` on success |

**Assertions** (return `e`; panic in normal mode, return `false` in test mode):

| Operator | Description |
|----------|-------------|
| `e //=> v` | Assert `e` equals `v`; returns `e` on success |
| `e //=?> f` | Assert `f(e)` is `true`; returns `e` on success |

Assertions are useful in pipelines — they validate a value and pass
it through:

```eu,notest
(data //=?> non-nil?) map(process) //=?> non-nil?
```

These operators bind more loosely than catenation, so an assertion in the
middle of a pipeline needs parentheses. Without them,
`data //=?> non-nil? map(process)` tests `data` with `non-nil? map(process)`.
The last one needs none: it checks the whole pipeline.

All expectation and assertion operators use the same unified
`__EXPECT` BIF. On failure, they emit a diagnostic showing the
expected and actual values.

**Metadata operators:**

| Operator | Description |
|----------|-------------|
| `e // m` | Attach metadata block `m` to value `e` |
| `e //<< m` | Merge `m` into existing metadata of `e` |

`meta(e)` gives all the metadata of `e`. `without-meta(e)` gives `e` with
every layer removed, so a copy of a `:suppress` declaration is written out
and one of a tagged value has no tag; `e // {}` removes nothing. Metadata on
the values inside `e` stays.

**Debug intrinsics** (low-level BIFs for diagnostics and test infrastructure):

| BIF | Signature | Description |
|-----|-----------|-------------|
| `__DBG_REPR(v)` | `unk → str` | Render any eucalypt value as a compact human-readable string (e.g. `42`, `"hello"`, `:foo`, `true`, `null`, `[]`, `{block}`) |
| `__EXPECT(actual, repr, pass, ret)` | `unk × str × bool × unk → unk` | Unified expectation/assertion: returns `ret` on success; on failure emits diagnostic and panics (normal) or returns `false` (test mode) |
| `__DBG(label, v)` | `str × unk → unk` | Print debug output to stderr; return `v` transparently |

---

## 9. Debug Tracing

**Operators and functions for inspecting values at runtime.**

| Form | Description |
|------|-------------|
| `▶ v` | Print `v` to stderr and return it transparently. Prefix operator, precedence 85. |
| `v dbg{}` | Print `v` to stderr and return it transparently. |
| `v dbg{label: "x"}` | Print `x: <repr>` to stderr and return `v` transparently. |

Output format: `▶ <repr>` or `▶ label: <repr>`.

`▶` is intentionally prominent — the Unicode triangle is hard to overlook
in a code review.

## 10. Version Requirements

A file that depends on a recent feature should say which version it needs,
with the `requires:` key in its unit metadata:

```eu
{ requires: ">=0.8" }
a: 1
```

The value is a semver constraint. It is checked when the file is loaded,
also when another file imports it, and a version that does not satisfy it is
an error that names the constraint and the running version.

Put `requires:` in the file's one metadata block, beside `import:` and
`doc:`. The shipped libraries (`lens.eu`, `state.eu` and so on) do this:

```eu,notest
{ requires: ">=0.14"
  import: "helpers.eu"
  doc: "What this file is for" }
```

`eu.requires(">=0.8")` makes the same check as a function that returns
`null`. Don't use it for a file's own requirement: it has to be bound to a
name, and the binding is output (`_ : eu.requires(">=0.8")` adds a null `_`
key).

### Constraint syntax

Uses [semver constraint syntax](https://docs.rs/semver/latest/semver/#requirements):

| Constraint | Meaning |
|------------|---------|
| `">=0.8"` | Version 0.8.0 or later |
| `"^0.8"` | Compatible with 0.8 (i.e. 0.8.x) |
| `">=0.8, <1.0"` | 0.8.x up to but not including 1.0 |

Build metadata (`+N`) is ignored: `">=0.8"` matches `0.8.0+1685`.

---

## 11. Lens Library (`lib/lens.eu`)

The lens library provides composable, bidirectional accessors for
nested data. Import it with:

```eu,notest
{ import: "lens.eu" }
```

### What a Lens Is

A **lens** is a reusable description of a *position* within a data
structure. Once defined, the same lens can read the value at that
position (`view`), replace it (`over` with `->const`), or transform
it with a function (`over`) — always returning the complete, updated
structure.

A **traversal** extends this to *multiple* positions: `over` applies a
function at each focus and rebuilds the whole structure; `to-list-of`
collects all foci into a list.

### Core Operations

| Function | Signature | Description |
|----------|-----------|-------------|
| `view(lens, data)` | `Lens(a, b) → a → b` | Read the focused value |
| `over(optic, fn, data)` | `(Lens(a,b) \| Traversal(a,b)) → (b→b) → a → a` | Transform at each focus |
| `to-list-of(optic, data)` | `(Lens(a,b) \| Traversal(a,b)) → a → [b]` | Collect all foci into a list |
| `parts-of(traversal)` | `Traversal(a,b) → Lens(a,[b])` | Turn a traversal into a lens on the list of all foci |

**Setting a value**: use `over` with the `->` const operator to
replace rather than transform:

```eu,notest
data over(lens, -> "new-value")   # -> discards the old value
```

### Lens and Traversal Constructors

| Constructor | Type | Description |
|-------------|------|-------------|
| `at(key)` | `symbol → Lens({..}, a)` | Focus on block value at symbol key |
| `ix(n)` | `number → Lens([a], a)` | Focus on list element at index n |
| `item(pred)` | `(a→bool) → Lens([a], a)` | Focus on first list element matching predicate |
| `element(pred)` | `((sym,any)→bool) → Lens({..},[sym,any])` | Focus on first `[key,value]` pair matching predicate |
| `_value` | `Lens([a], a)` | Focus on value (index 1) of a `[key,value]` pair |
| `_key` | `Lens([a], a)` | Focus on key (index 0) of a `[key,value]` pair |
| `each` | `Traversal([a], a)` | Traverse all list elements |
| `filtered(pred)` | `(a→bool) → Traversal([a], a)` | Traverse only matching list elements |
| `each-element` | `Traversal({..}, [sym,any])` | Traverse all block kv pairs |
| `filtered-elements(pred)` | `((sym,any)→bool) → Traversal({..}, [sym,any])` | Traverse matching block kv pairs |

### Composition

Compose with `∘` (right-to-left) to focus deeper. A lens composed
with a traversal yields a traversal:

```eu,notest
# Equivalent compositions
at(:server) ∘ at(:db) ∘ at(:host)
‹:server :db :host›       # shorthand bracket form

# Mix key and index navigation
‹:items 0 :meta :title›   # at(:items) ∘ ix(0) ∘ at(:meta) ∘ at(:title)
```

The `‹›` bracket shorthand converts symbols to `at` lenses and
numbers to `ix` lenses, then composes them with `∘`. Lens function
values may also appear in the path: `‹element(by-key(_ = :b)) _value›`.

### Examples

```eu,notest
{ import: "lens.eu" }

config: { server: { db: { host: "localhost", port: 5432 } } }

# Read with view
host: config view(‹:server :db :host›)
# => "localhost"

# Update with over — whole config returned, rest unchanged
updated: config over(‹:server :db :host›, -> "10.0.0.5")
# => { server: { db: { host: "10.0.0.5", port: 5432 } } }

# Apply a function to a nested value
bumped: config over(‹:server :db :port›, + 1)
# => { server: { db: { host: "localhost", port: 5433 } } }
```

Traversal example — transform a field across every list element:

```eu,notest
{ import: "lens.eu" }

records: [{name: "a", score: 10}, {name: "b", score: 20}]

# Collect all scores
records to-list-of(each ∘ at(:score))   # => [10, 20]

# Double all scores
records over(each ∘ at(:score), * 2)
# => [{name: "a", score: 20}, {name: "b", score: 40}]

# Sort all scores as a group (parts-of)
[3, 1, 4, 1, 5] over(parts-of(each), sort-nums)   # => [1, 1, 3, 4, 5]
```

### Type Checker Integration

The type checker understands `Lens(a, b)` and `Traversal(a, b)` as
opaque types. Using `view` on a traversal (instead of `to-list-of`)
triggers a type warning. Composing incompatible optics (e.g.
`Lens(a, b) ∘ Lens(c, d)` where `b ≠ c`) also produces a warning.

See [Navigating Nested Data](../guide/navigating-nested-data.md) for
a complete tutorial including `~` safe navigation and `match?`.
