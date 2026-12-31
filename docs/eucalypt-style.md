# Eucalypt Style Guide

<!-- description: Idiomatic style: pipelines over nested calls, `then` over `if`, documentation metadata, and naming -->

Eucalypt is very flexible and allows you to write extremely ugly code.

Here is some general style guidance for writing eucalypt idiomatically.

## List access

- **`head`/`tail`** for list decomposition (variable-length, processing elements sequentially)
- **Destructuring parameters** (`f([a, b]): ...`, `f([h : t]): ...`, `f({x y}): ...`) for fixed-size tuples, records and head/tail splits: name the parts in the parameter list instead of calling accessors. See [Destructuring Parameters](guide/functions-and-combinators.md#destructuring-parameters).
- **`first`/`second`/`!! n`** for positional access into a tuple you have not destructured (for example in the middle of a pipeline)

Don't mix idioms on the same context. If you use `second(xs)`, use `first(xs)` not `head(xs)`. If you use `!! 2`, use `!! 0` and `!! 1` not `first` and `second`.

## Conditionals

- Prefer simple (unnested) conditionals.
- Use `<bool> then(a, b)` over `if(cond, a, b)` for simple
  conditionals.
- If nesting is unavoidable, use `if`, nested `then`s are confusing.
- Never mix `if()` and `then()` in the same expression — it looks like they go together and is confusing. 
- Prefer restructuring to eliminate conditionals altogether: use `nil?` guards, `max`, `min`, default values (`min-of-or`, `max-of-or`), etc.
- **`then(false, x)` and `then(true, x)` are antipatterns.** Refactor to
  disjunctions and conjunctions: `cond ∧ x`, `cond ∨ x`, etc.
  Use block bindings or parentheses to keep `∧`/`∨` separated from
  catenation pipelines:
  <!-- doctest setup
  xs: [1, 2]
  f(x): x + 1
  -->
  ```eu
  { ok: xs non-nil?
    result: xs map(f) sum
  }.(ok ∧ result > 0)   # => true
  ```

### Multi-way conditionals: `cond`

Use `cond` for three or more branches instead of nesting `if`. The `=>`
operator (precedence 15, left-associative; Unicode alias `⇒`) builds a
clause pair. The last list element is the default:

```eu
# Prefer: cond for multi-way dispatch
classify(n): cond[n < 0 => "negative", n > 100 => "huge", "normal"]

# Avoid: nested if
nested-classify(n): if(n < 0, "negative", if(n > 100, "huge", "normal"))
```

Rules:
- Use `cond` when there are **three or more branches**.
- Use `if` or `then` for a single two-way test.
- Use `when` for a **conditional transform** (pass-through if condition is false).
- `cond` integrates with the type checker's flow-sensitive narrowing: each
  clause condition narrows the variable's type within that branch.
- The `⇒` Unicode alias is accepted everywhere `=>` is (input via `>>` in
  the eucalypt input method).

## Catenation precedence

Catenation (juxtaposition / pipeline application) has a very low operator precedence (20). Every arithmetic, comparison and logical operator binds tighter, including `∧` (35), `∨` (30), `=` (40) and `+` (75). Only `=>` (15), `@` (10) and the metadata and assertion operators such as `//=>` (5) bind looser. This means infix operators steal adjacent atoms from catenation pipelines:

- `xs f(a) + 1` parses as `(f(a) + 1)(xs)` — `+` grabs `f(a)` and `1` into one unit, which is then applied to `xs` (not the reverse)
- `(k > 0) ∧ xs non-nil?` parses as `((k > 0) ∧ xs) non-nil?` — `∧` grabs `xs`
- `xs tail ++ [0]` parses as `(tail ++ [0])(xs)` — `++` grabs `tail` and `[0]` into one unit, which is then applied to `xs`

Fix with parens around the catenation: `(k > 0) ∧ (xs non-nil?)`, `(xs tail) ++ [0]`.

## Pipelines

- The clearest function definition is a straight pipeline. Structure programs to maximise them.
- Prefer pipeline (catenation) style: `xs head` not `head(xs)`, `xs map(f) filter(g)` not `filter(g, map(f, xs))`.
- Use `;` (compose) for point-free function definitions and embedding
  in pipelines: `abs ; (+ 1)`. 
- `∘` is also acceptable, particularly in mathematical of strongly FP contexts
- Partial application for pipeline steps: `map(area(ps head))`, `filter(spans?(j))`.

## Parameter order

Choose parameter order to support partial application and pipeline style:

- Put the "data" or "collection" parameter **last** so that partially applied functions slot into pipelines: `rank-point(rx, ry, [x, y])` takes the point last, so `pts map(rank-point(rx, ry))` reads as a pipeline step.
- Put "configuration" or "small" parameters **first** so they can be fixed early: `edges filter(spans?(j))`, `forbidden-sets par-map(count-paths(parse-graph(data), "svr"))`.
- If a function will be used as a `foldl` accumulator, match the `(acc, elem)` signature: `upgrade-with(ok?, p, best, q)` allows `qs foldl-strict(upgrade-with(ok?, p), 0)`.

The examples above are from `examples/aoc25/` (days 9 and 11). In miniature:

```eu
` "Is row `j` within the half-open span of vertical edge `[x, y-lo, y-hi]`?"
spans?(j, [_, y-lo, y-hi]): y-lo <= j ∧ j < y-hi

edges: [[0, 0, 4], [3, 2, 6], [5, 5, 9]]
crossings: edges filter(spans?(3)) map(first) //=> [0, 3]
```

When in doubt, ask: "how will this function most commonly be called?" and put the varying argument last.

## Naming

- Predicates end with `?`: `vertical?`, `nil?`, `spans?`.
- Use descriptive names: `vertical-edges` not `v-edges`.

### New prelude functions

The names in the prelude today follow several schemes, and stay as they are.
A function added to it follows this one:

- **One name.** No alias, and no second spelling of a function that an
  operator or an existing name already gives.
- **The value worked on comes last**, so that the function reads well in a
  pipeline: `xs take(3)`. No twin with the arguments the other way round
  either: a caller who needs one writes `flip` or a section.
- **Whole words, joined with `-`**, and lower case. In a namespace, the name
  does not repeat the namespace: `str.pad`, not `str.pad-str`.
- **Endings mean the same everywhere**: `?` for a function that returns a
  boolean, `-or` for one that takes a default to give in place of an error
  (`lookup-or`), and `-by` for one that takes a function giving the key to
  compare or group by (`sort-by`).

## Recursion

- Prefer folds, scans, or specific prelude algorithms over explicit recursion where possible.
- Mind cost when choosing a data structure: lists index in O(n) and blocks look up linearly (use a `dict` or a set for large keyed tables or membership). See the *Cost* notes in the [lists](reference/prelude/lists.md) and [blocks](reference/prelude/blocks.md) references.

## Documentation

- Use backtick string metadata (`` ` "..." ``) for documenting declarations. Backtick metadata attaches to the next declaration, so only use it when the comment is specific to that declaration.
- Use `#` comments for inline explanatory notes within blocks (e.g. section separators, notes that apply to a group of bindings rather than one declaration) and for disabling code.
- Doc metadata should be markdown: use backquotes for `param` and `function` names.

## Sections and anaphora

- Prefer sections without superfluous brackets: `iterate(+ 2, 0)` not `iterate((+ 2), 0)`, `map(* 2)` not `map((* 2))`.
- Prefer sections over anaphora when a section suffices: `map(* 2)` not `map(_ * 2)`.
- Use anaphora when the expression genuinely needs more than a simple section:  `map(_0 * _0 + 1)`.

## String building

- Use **string interpolation** for combining a fixed number of values: `"{pfx}{name}"` not `[pfx, name] str.join-on("")`.
- Interpolation auto-converts values — symbols, numbers, etc. No `str.of` needed: `"{:foo}"` gives `"foo"`.
- `str.join-on` is for joining a *list* of variable length, not for concatenating two known values.
- A string with empty braces is a function (a string anaphor): `names map("{}-suffixed")`.
- Interpolation braces take a name or a dotted lookup, with an optional format (`"{total:%.2f}"`). Bind a literal or a computed value to a name first.

## Call syntax

- Use **juxtaposed call syntax** with list/block arguments: `f[x, y]` not `f([x, y])`, `g{a: 1}` not `g({a: 1})`.
- More generally, avoid superfluous parentheses around arguments that are already delimited: lists `[...]`, blocks `{...}`, and strings `"..."` do not need wrapping parens.

## Blocks

- Use blocks for local bindings: `{ x: ... y: ... }.(x + y)`, but limit to one block, do not stack this construct
- Keep block "results"" in `.(...)` concise, preferably simple pipelines or expressions, or even just `{...}.result`
- **Dynamic generalised lookup**: a function can return a block whose names are then used as a namespace for subsequent pipelines, e.g. `prepare(w, data).(edges take(k) ...)` (`examples/aoc25/day08.eu`). Use very sparingly — it can defeat static analysis. Never nest or stack dynamic lookups.
- **Monadic blocks in lookup chains**: a monadic block after `.` gets implicit return and sees the LHS bindings. Use parens if you need an explicit return expression in lookup position: `ctx.(({ :let ... }.(expr)))`.
- **Capture scope with local bindings**: when helpers share parameters, move them inside a block so they capture from scope rather than threading parameters explicitly:
  ```eu
  # Before: f threaded through every helper
  helper(f, x): f(x) + 1
  before(f, xs): xs map(helper(f))

  # After: f captured from enclosing block
  after(f, xs): {
    helper(x): f(x) + 1
  }.(xs map(helper))
  ```
- **Reuse a name with `:let`**: an ordinary block binding sees *itself* on its
  right-hand side, so `{ xs: xs map(f) }` is self-reference — `xs` is the new
  binding, not an outer `xs` — which errors with "binding refers to itself" (or
  loops when the shadowed name is in function position, e.g. `{ f: f(x) }`). To
  transform a value and keep its name, use a sequential **`:let`** block, whose
  RHS sees the *outer* scope and prior bindings, not itself:
  <!-- doctest setup
  clean: str.to-lower
  -->
  ```eu
  normalise(xs): { :let xs: xs map(clean) }.xs   # RHS xs is the parameter
  ```
  Otherwise just pick a different local name: `{ cleaned: xs map(clean) }.cleaned`.

- **Defaulting values from an options block**: to fill in specific
  missing keys in a block from a defaults/options block, use
  `select` + merge rather than repeated `lookup-or` calls:
  <!-- doctest setup
  config: { db: "main" port: 80 }
  defaults: { host: "localhost" port: 8080 level: 1 }
  -->
  ```eu
  # Good: select the keys you want defaulted, merge under the input
  defaults select[:host, :port] config
  # => { host: "localhost" port: 80 db: "main" }

  # Avoid: verbose and repetitive
  { host: config lookup-or(:host, defaults.host)
    port: config lookup-or(:port, defaults.port)
    db: config.db }
  # => { host: "localhost" port: 80 db: "main" }
  ```
  The pattern is `defaults select[<keys-to-default>] input` — `select`
  restricts the defaults block to the keys you want, then merge
  applies them underneath the input (so input values win).

## Updating a field: block catenation or `set-value`

- **Fixed key: block catenation.** When the key is known where you write
  the code, catenate a block literal onto the block. It is a shallow merge:
  an existing key keeps its position, a new key goes at the end. Name the
  old value through the outer block, and parenthesise it before an infix
  operator (which would bind tighter than the catenation):
  <!-- doctest setup
  st: { buf: ["a"] n: 1 }
  ch: "b"
  -->
  ```eu
  st { buf: (st lookup-or(:buf, [])) ++ [ch] }   # => { buf: ["a", "b"] n: 1 }

  # Avoid for a fixed key
  st update-value-or(:buf, _ ++ [ch], [ch])   # => { buf: ["a", "b"] n: 1 }
  ```
  Catenate `{ ... }`, not `<<` (which merges deeply).
- **Computed key: `set-value` / `update-value`.** When the key is a value
  (a parameter, an element of a list of keys), use `set-value`,
  `update-value`, `update-value-or` or `alter-value`, which take the key as
  an argument.

## Prefer `when` over `if` for conditional transforms

- `when(pred?, f, x)` applies `f` when `pred?` matches, otherwise passes `x` through unchanged. Cleaner than `if(pred?(x), f(x), x)` which repeats `x`.
  <!-- doctest setup
  x: 5
  -->
  ```eu
  # Before: x repeated in both branches
  if(x number?, x + 1, x)   # => 6

  # After
  x when(number?, + 1)   # => 6
  ```

## Prefer point-free composition

- Use `bimap`, `compose` (`;`), and partial application to eliminate intermediate named functions:
  <!-- doctest setup
  blk: { a: 1 b: 2 }
  rename(k): "new-{k}" sym
  process(v): v * 10
  -->
  ```eu
  # Before: named function to combine two transforms on a pair
  transform[k, v]: [rename(k), process(v)]
  blk map-elements(transform)   # => { new-a: 10 new-b: 20 }

  # After: bimap composes the two directly
  blk map-elements(bimap(rename, process))   # => { new-a: 10 new-b: 20 }
  ```

## Avoid nested `if` for type dispatch

- Nested `if(block?, ..., if(list?, ..., if(symbol?, ...)))` chains are hard to read. Prefer:
  - **`deep-transform`** for recursive structural rewriting — it handles the block/list/atom dispatch internally
  - **`when`** for single conditional transforms
  - **Named predicates** for readability

## Sets for membership

- Use sets (`set.of`) for repeated membership testing, not `any(= x)` over a list. Faster and reads better with `∈`:
  <!-- doctest setup
  v: :a
  f: str.of
  -->
  ```eu
  # Before
  options: [:a, :b, :c]
  options any(= v)   # => true

  # After
  allowed: set.of[:a, :b, :c]
  v ∈ allowed            # => true
  v when(∈ allowed, f)   # => "a"
  ```
