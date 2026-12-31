# Monads and the monad() Utility

<!-- description: Monadic blocks and bracket pairs, the list monad (`{ :for ... }`), and building custom monads with `monad()` -->

Eucalypt has first-class support for monadic programming. This chapter
explains the idea and the block syntax that goes with it, the list monad,
and the `monad()` utility, which builds a monad from just `bind` and
`return`.

These monads come with eucalypt:

| Block | Import | What it chains | Chapter |
|-------|--------|----------------|---------|
| `{ :io ... }` | none | Shell commands and other effects | [IO and Shell Commands](io.md) |
| `{ :random ... }` | none | Random values, drawn from a stream | [Date, Time, and Random Numbers](date-time-random.md#random-numbers) |
| `{ :for ... }` | none | The elements of lists | [below](#the-list-monad-list-comprehensions) |
| `{ :let ... }` | none | Plain values, one step at a time | [below](#monadic-blocks-and-generalised-lookup) |
| `{ :state ... }` | `state.eu` | Changes to a block | [The State Monad](state-monad.md) |
| `{ :do ... }` | `do.eu` | IO, random values and state together | [Combining Effects](do-monad.md) |

## What is a monad in eucalypt?

A *monad* is just two primitives, which are conventionally grouped in
a namespace.

| Primitive | Role |
|-----------|------|
| `return(v)` | Wrap a pure value as a monadic action |
| `bind(action, f)` | Run an action, pass its result to `f`, return a new action |

With these two primitives available an alternative interpretation of the block
structure, _monadic blocks_ can be used.

Other monadic functions — `map`, `then`, `join`, `sequence`, `map-m`,
`filter-m` — are typically provided in the same namespace and can be
derived automatically with the aid of the `monad` function.

Monads are required for performing [IO from eucalypt code](io.md) and
may be used to simplify random number access. Users may define monads
themselves and assign unicode brackets to them if they so wish.

---

## Monadic blocks

Eucalypt provides syntactic sugar for chaining monadic actions. A
block tagged with a monad namespace name desugars into nested `bind`
calls automatically.

The most common form tags the block with `:io`:

```eu,io
{ :io
  r: io.shell("echo hello")
  _: io.check(r)
}.(r.stdout)
```

This desugars to (pseudocode — `λ` is not real eucalypt syntax;
eucalypt has no lambda expressions):

<!-- notest: eucalypt has no lambda expressions -->
```text,notest
io.bind(io.shell("echo hello"),
  λr. io.bind(io.check(r),
    λ_. io.return(r.stdout)))
```

Each field becomes a `bind` step. The bound name is available in all
subsequent steps. The `.()` expression after the closing brace is the
return expression, wrapped in the monad's `return`.

### Key constraint: sequential binding

**Unlike normal blocks, names in a monadic block can only refer to
names bound in earlier steps.** Normal eucalypt blocks are
declarative — bindings can refer to each other in any order. Monadic
blocks are sequential — each step can only see what came before it,
because the desugaring nests each continuation inside the previous
one.

```eu,fails,io
# WRONG — b is not yet bound when a is evaluated
{ :io
  a: io.return(b.stdout)
  b: io.shell("echo 1")
}.(a)
```

```text
error: unresolved variable 'b'
...
```

```eu,io
# RIGHT — b is bound before a uses it
{ :io
  b: io.shell("echo 1")
  a: io.return(b.stdout)
}.(a str.trim)  # => "1"
```

### Patterns in steps

A step can take its result apart, with the patterns that function parameters
and [declarations](blocks-and-declarations.md#taking-a-value-apart) have:

```eu
pairs: [["a", 1], ["b", 2]]
labels: { :for [name, count]: pairs }.("{name}={count}")
# => ["a=1", "b=2"]
```

The names are in scope for later steps and for the return expression, and an
implicit return has a field for each of them:

```eu
{ :let {width height}: { width: 2, height: 3 }, area: width * height }
# => { width: 2, height: 3, area: 6 }
```

### Block anaphora

A monadic block that contains a [block anaphor](anaphora.md#block-anaphora),
in a step or in its return expression, is a function, as a plain block is:

```eu
doubles: { :for x: • }.(x * 2)
a: doubles([1, 2, 3])                       # => [2, 4, 6]
sums: { :for [x, y]: • }.(x + y)
b: sums([[1, 2], [3, 4]])                   # => [3, 7]
c: { :for x: •0, y: •1 }.[x, y]([1], [2])   # => [[1, 2]]
```

As with plain blocks, one with its own `•` cannot be inside another with its
own.

### Block metadata forms

Several syntax forms are available for monadic blocks:

| Form | Syntax | Monad source |
|------|--------|-------------|
| 1 | `{ :name decls }.expr` | Namespace `name` in scope |
| 2 | `{ { monad: name } decls }.expr` | Namespace `name` in scope |
| 3 | `{ { :monad namespace: name } decls }.expr` | Namespace `name` in scope |
| 4 | `{ { :monad bind: f return: r } decls }.expr` | Explicit `f`/`r` functions |

Form 1 is the most common — `{ :io ... }` tags a block with the `io`
namespace. The desugarer looks up `io.bind` and `io.return`
automatically.

### Custom bracket pairs

You can define bracket pairs for monadic notation using the `:monad`
metadata:

<!-- doctest setup
my-bind(m, f): f(m)
my-return(v): v
some-action: 1
other-action(x): x + 1
-->
```eu
⟦{}⟧: { :monad bind: my-bind  return: my-return }

result: ⟦ x: some-action  y: other-action(x) ⟧.(x + y)  # => 3
```

**Names:** each step has a name of its own, or `_` if its result is not
used; a repeated name is an error, and so is a step with parameters
(`f(x): …`), which has no place in a chain of actions. In form 4 `bind`
and `return` each give a single name: `bind: my.bind` is an error, and
`{ :monad namespace: my }` is the way to say it.

**Restrictions:** monad brackets cannot be empty (at least one
declaration is required), and cannot contain block metadata — the monad
tag goes on the outer block or in the bracket pair definition.

See the [syntax reference](../reference/syntax.md) for full details on
bracket pair definitions.

### Monadic blocks and generalised lookup

A monadic block can appear as the RHS of a generalised lookup,
inheriting bindings from the LHS:

```eu
# z sees x and y from the block on the left
{ x: 1, y: 2 }.{ :let z: x + y }  # => { z: 3 }
```

In lookup position, the monadic block **always uses implicit return**.
Any `.` after it is a separate lookup on the result — not a return
expression:

```eu
{ x: 1 }.{ :let y: x + 10 }.y      # => 11
{ x: 1 }.{ :let y: x + 10 }.(y)    # => 11
```

This follows from left-associativity: `A.B.C` is always `(A.B).C`.

To use an explicit return with a monadic block in lookup position,
wrap in parentheses:

```eu
{ x: 1 }.(({ :let y: x + 10 }.(y + 100)))   # => 111
```

---

## The monad() utility

`monad(m)` takes a block with `bind` and `return` fields and returns a
block of derived combinators:

<!-- doctest setup
my-bind(m, f): f(m)
my-return(v): v
my-efficient-map(f, action): f(action)
-->
```eu
my-monad: monad{bind: my-bind, return: my-return}
```

The returned block provides:

| Combinator | Description |
|-----------|-------------|
| `bind(action, f)` | Passed through from `m.bind` |
| `return(v)` | Passed through from `m.return` |
| `map(f, action)` | Apply pure function `f` to the result of an action (fmap) |
| `then(b, a)` | Sequence two actions, discarding the result of the first. Pipeline: `a m.then(b)` |
| `join(mm)` | Flatten a nested monadic value |
| `sequence(ms)` | Run a list of actions in order, collecting results |
| `map-m(f, xs)` | Apply `f` to each element of `xs`, then sequence |
| `filter-m(p, xs)` | Monadic filter: keep elements where `p` returns a truthy action |

### Building a monadic namespace

The typical pattern is to use `monad()` to produce the derived
operations and then **catenate** (merge) domain-specific operations on
top:

```eu
my-ns: monad{bind: my-bind, return: my-return} {
  twice(f, m): m my-bind(f) my-bind(f)
}
```

Since `monad()` includes `bind` and `return` in its result, there is
no need to repeat them in the right-hand block.

**Why catenation (not `<<`)?**  Catenation is shallow merge — the
right-hand block's fields override the left-hand block's fields at the
top level. `<<` is deep merge and is not appropriate here because the
derived combinators are not nested blocks.

**Overriding a derived combinator** — put the specialised
implementation in the right-hand block; it shadows the derived one:

```eu
my-ns: monad{bind: my-bind, return: my-return} {
  # override map with a more efficient implementation
  map(f, action): my-efficient-map(f, action)
}
```

---

## The list monad (list comprehensions)

The `for` namespace is a list monad — it turns `{ :for ... }` blocks
into list comprehensions. Each binding draws elements from a list,
and subsequent bindings can depend on earlier ones. The result is a
flat list of all the combinations.

### Mapping

The simplest use — apply an expression to each element of a list:

```eu
{ :for x: [1, 2, 3] }.(x * 2)    # => [2, 4, 6]
```

This is equivalent to `[1, 2, 3] map(* 2)` but the monadic block
form scales better when the transformation involves multiple steps.

### Cartesian products

Multiple bindings produce all combinations:

```eu
{ :for x: [1, 2], y: [10, 20] }.(x + y)
# => [11, 21, 12, 22]
```

### Dependent bindings

Later bindings can depend on earlier ones:

```eu
{ :for x: [1, 2, 3], y: [x, x * 10] }.(y)
# => [1, 10, 2, 20, 3, 30]
```

### Filtering

Bind to a filtered singleton list — `[x] filter(pred?)` returns
`[x]` when the predicate holds (continue) or `[]` when it doesn't
(eliminate that branch):

```eu
{ :for x: [1, 2, 3, 4, 5], _: [x] filter(> 3) }.(x)
# => [4, 5]
```

Filter and rebind in one step:

```eu
{ :for x: [1, "two", 3], n: [x] filter(number?) }.(n * 10)
# => [10, 30]
```

### Implicit return

Without an explicit return expression, the block synthesises a list
of blocks from the bindings other than `_`:

```eu
{ :for x: [:a, :b], y: [1, 2] }
# => [{x: :a, y: 1}, {x: :a, y: 2}, {x: :b, y: 1}, {x: :b, y: 2}]
```

### How it works

The list monad's `bind` is `mapcat` (flatMap) and `return` wraps a
value in a singleton list:

<!-- notest: definitions from the prelude, for reference -->
```text,notest
for.bind(m, f): m mapcat(f)
for.return(v): [v]
```

`for.sequence` produces cartesian products of lists:

```eu
for.sequence[[1, 2], [3, 4]]
# => [[1, 3], [1, 4], [2, 3], [2, 4]]
```

---

## Writing your own monad

Any pair of functions satisfying the monad laws can be wrapped with
`monad()`. Here is a minimal example — the identity monad, where
"wrapping" a value is a no-op:

```eu
` :suppress
id-bind(m, f): f(m)
` :suppress
id-return(a): a
` :suppress
id-monad: monad{bind: id-bind, return: id-return}

` { target: :example }
example: id-monad.map-m(inc, [1, 2, 3])
# => [2, 3, 4]
```

A more useful example — a "maybe" monad where `null` short-circuits
the computation:

```eu
` :suppress
maybe-return(v): v

` :suppress
maybe-bind(m, f): if(m = null, null, f(m))

` :suppress
maybe: monad{bind: maybe-bind, return: maybe-return}

safe-head(xs): if(xs nil?, null, xs head)

# Chain operations that may return null — short-circuits on first null
result: maybe.bind(safe-head([]), inc)   # => null
ok:     maybe.bind(safe-head([42]), inc) # => 43
```

---

## Type checking in monadic blocks

`eu check` understands monadic blocks. When a namespace has a known
element type (e.g. `io` uses `IO(a)`, `for` uses `[a]`), the checker
infers the types of bound variables automatically and warns if a binding
RHS has the wrong type.

<!-- doctest file=file.eu
a: 1
-->
```sh
eu check file.eu          # reports type warnings in monadic blocks
eu check file.eu --strict # treats type warnings as errors
```

See [Monadic block binding types](../reference/type-checking.md#monadic-block-binding-types)
for examples and a full explanation.

---

## Key concepts

- `monad(m)` takes `{bind, return}` and returns a block with `bind`,
  `return`, and six derived combinators
- Use **catenation** (juxtaposition) to merge derived and specialised
  operations — NOT `<<`
- Monadic blocks (`{ :io ... }`, `{ :name ... }`) desugar into nested
  `bind` calls — names are bound **sequentially**, not declaratively
- The `for` namespace is a list monad — `{ :for ... }` blocks are
  list comprehensions with filtering via `[x] filter(pred?)`
- The `let` namespace is the identity monad — `{ :let ... }` blocks
  give sequential bindings without block self-reference
