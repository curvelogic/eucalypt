# Type Checking

Eucalypt includes an advisory type checker that runs **unconditionally**
on every `eu` invocation (evaluate, dump, test). It never prevents your
code from running by default — all existing code continues to work
exactly as before. Think of it as a second pair of eyes that can catch
common mistakes before they become confusing runtime errors.

<!-- doctest file=file.eu
x: 1
-->
```sh
eu check file.eu              # check-only: report warnings, don't evaluate
eu check file.eu --strict     # treat type warnings as errors (exit 1)
eu file.eu --strict           # evaluate, but abort first if there are warnings
eu file.eu --suppress-type-warnings  # evaluate, showing no type warnings
```

Type issues are reported as **warnings**, not errors, and only abort
evaluation when `--strict` is passed. `--type-check` is a deprecated
no-op flag kept for backwards compatibility — type checking already
runs whether or not it is passed.

`--suppress-type-warnings` hides the warnings but does not change what
`--strict` decides: with both, a file that has type warnings is still
not run, and `eu` says how many it hid.

`eu check` checks **every declaration in every file you name**, used or
not, and in the files of yours that they import. Files fetched by a git
import are checked only as far as your own files use them. Files named
together see each other as they do in a run, so `b.eu` in
`eu check a.eu b.eu` can use the names that `a.eu` declares; check
unrelated files one at a time. A run checks only what its output needs.

A file that could not be checked always fails the check, with or
without `--strict`: one that is missing, that does not parse, or that
has an annotation which is not a type, and likewise a file it imports.

---

## What type checking catches

The checker is most useful for catching a handful of mistakes that are
easy to make and hard to debug:

- **Giving a condition that is not a boolean.** The conditions of `if`,
  `then` and `cond`, and both sides of `and` and `or`, are checked, as are
  the key and the block given to `lookup`.
- **Annotating a function as something else.** `f(x)` cannot be a
  `number`, and `f(x, y)` cannot be a `number -> number`.
- **Passing an IO action where a plain value is expected.** `io.shell`
  returns an `IO({..})`, not a block. Passing the action itself to a
  function that wants a block or a string warns. Looking up `.stdout` on it
  with a dot does not warn yet: that is an error when the program runs.
- **Accessing a missing or misspelled field on a block.** If you have
  a block typed as `{name: string, age: number}`, accessing `.naem` is
  a warning.
- **Type mismatches in pipelines.** Piping a `string` into a function
  expecting `number` produces a clear warning with a source location.
- **Using a lens on the wrong data.** `view(ix(0), { a: 1 })` warns,
  because `ix(0)` looks into a list.
- **Composing a number as a function.** `(-1)` is the number -1, not
  a section, so `(+ 1) ; (-1)` composes a number. The checker flags
  the operand and says how to write the section: `(- 1)` or `(_ - 1)`.

The checker works through inference — it does not require any
annotations in your code. Annotated prelude functions (like `map`,
`filter`, `str.of`, `io.shell`, `at`, `view`) propagate types through
your pipelines automatically.

## What type checking does not catch

- **Runtime-dependent values.** If a function returns `any` (because
  its type depends on a runtime value, like `lookup`), the checker
  makes no assumptions about the result. This is correct — eucalypt
  is gradual, not fully statically typed.
- **Calls to unannotated functions.** A function without a `type:`
  annotation is treated as `any -> any -> ... -> any`, so its
  arguments and result are not checked at a call. Its body is, with
  parameters of unknown type: `f(x): x + "a"` warns.
- **Dynamic block construction.** `block(kvs)` constructs a block
  from a list of pairs at runtime; the checker cannot know its shape.

---

## Adding type annotations

Annotations live in declaration metadata alongside doc strings:

```eu
` { doc: "`double(x)` - double a number."
    type: s"number -> number" }
double(x): x * 2
```

The `type:` value is a type written as an `s"…"` string, in which braces need
no escaping. Two forms need another kind of string: a
[literal string type](#literal-types), which holds quotes, is a `c"…"` string,
and an [asserted type](../appendices/syntax-gotchas.md#the--asserted-type-prefix),
which starts with `!`, is a plain one. You can
annotate as much or as little as you like. Unannotated declarations
default to `any`.

In a plain string, braces are an interpolation, so `type: "{name: string}"`
is not a type: it is ignored, with a warning that says so.

### Simple annotations

```eu
` { type: s"number -> number" }
square(x): x * x

` { type: s"string -> string -> string" }
greet(greeting, name): "{greeting}, {name}!"

` { type: s"[number] -> number" }
total: foldl(+, 0)
```

### Operators

Operators use the same metadata syntax:

```eu
` { doc: "`x |> f` - pipe x into f."
    type: s"a -> (a -> b) -> b"
    associates: :left
    precedence: 20 }
(x |> f): f(x)
```

An operator you define is checked as a function is: its body against its
`type:`, and the operands at each call.

The prelude's operators are checked in the same way, wherever they
appear: `5 + "a"`, `xs map(+ "a")` and `str.of ; (+ 1)` all warn.

<!-- doctest file=m.eu
x: 5 + "a"
-->
```console
$ eu check m.eu
warning: type mismatch calling '+': no matching overload
  ┌─ m.eu:1:8
  │
1 │ x: 5 + "a"
  │        ^^^ expected number | array, found "a"
```

- An operand of unknown type is accepted, as an argument is.
- An operand whose type says that it may fail, such as `nth(0, xs) + 1`,
  warns: `nth` gives a `T!` (see [`T!`](#t-a-t-that-may-fail)).
- `=` and `≠` compare values of any types, so they never warn.
- `t !! 1`, with a literal index, has the type of that element of a
  tuple, and `filter` with one of the prelude's type tests, such as
  `number?`, gives a list of that type.

A value that can never be called — a number, string, symbol, boolean,
null or date-time — passed where an operator takes a function is also
remembered. `inc ; 5` warns, since `;` composes two functions, and when
the value is later called, the runtime error names it and points back at
the operand it came from, however far away the call is:

<!-- doctest file=m.eu
f: (+ 1) ; (-1)
x: f(2)
-->
```console,fails
$ eu m.eu
warning: type mismatch calling ';': no matching overload
  ┌─ m.eu:1:13
  │
1 │ f: (+ 1) ; (-1)
  │             ^^ expected a → b | Lens(c, a) | Traversal(c, a), found number
  │
  = hint: (-1) is the number -1; for the section write (- 1) or (_ - 1)

error: tried to call the number -1 as a function
  help: only functions and blocks can be called with arguments
  ┌─ m.eu:2:4
  │
1 │ f: (+ 1) ; (-1)
  │             -- a number, passed to ';' where a function is expected
2 │ x: f(2)
  │    ^^^^
  │
  = hint: (-1) is the number -1; for the section write (- 1) or (_ - 1)
  = while evaluating (outermost first):
    - x at m.eu:2:4
```

---

## The type language

### Primitives

| Type       | Values                             |
|------------|------------------------------------|
| `number`   | integers and floats                |
| `string`   | strings                            |
| `symbol`   | symbolic atoms (`:key`, `:name`)   |
| `bool`     | `true`, `false`                    |
| `null`     | `null`                             |
| `datetime` | zoned date-time values             |
| `any`      | unknown — consistent with all types|

### Literal types

A **literal type** represents exactly one value. Literal types are
subtypes of their corresponding primitive:

| Type syntax     | Meaning                           | Subtype of |
|-----------------|-----------------------------------|------------|
| `"value"`       | the specific string `"value"`     | `string`   |
| `:name`         | the specific symbol `:name`       | `symbol`   |

Literal types are most useful in **discriminated unions** — type aliases
where a tag field distinguishes variants:

```eu
{ types: { Shape: c"\{type: \"circle\", radius: number, ..\} | \{type: \"rect\", w: number, h: number, ..\}" } }
```

Because writing complex union types inline is verbose, defining a `types:`
alias is the recommended approach. (Note the `c"..."` **c-string** — see
*Writing literal types in annotation strings* below. In a c-string a
literal brace is written `\{` and `\}`: `{{` is not an escape there.)

**Subtyping rules**:
- `"foo"` is consistent with `string` — a literal satisfies a string parameter
- `"foo" | string` simplifies to `string` — the specific literal is absorbed
- `:active` is consistent with `symbol` — same for symbols

**Writing literal types in annotation strings**: a literal string type is
written `"value"`, so its quotes need escaping inside the eucalypt
annotation string — use **c-string escapes**: `c"\"value\""`. (Neither a
plain `"…"` string nor `s"…"` processes `\"`.) Literal *symbol* types (`:name`)
have no quotes, so need no escaping.

Mind the precedence of `|` and `->`: as in most type languages `->` binds
tighter, so a union in *argument* position needs brackets.
`"circle" | "rect" -> bool` is the overload `"circle" | ("rect" -> bool)`
(see *Unions* below); the one-argument reading is
`("circle" | "rect") -> bool`.

```eu
# Literal string union as an argument: c-string escapes, bracketed union.
` { type: c"(\"circle\" | \"rect\") -> bool" }
shape-name?(s): s = "circle" ∨ s = "rect"

# Literal symbol union: no escaping needed, still bracketed.
` { type: s"(:ok | :err) -> bool" }
ok?(status): status = :ok

"rect" shape-name?  # => true
:err ok?            # => false
```

Most often you name the union in a `types:` alias, which avoids the
bracketing at the use site — the alias name is a single token:

```eu
{ types: { Status: c"\"ok\" | \"err\"" } }

` { type: s"Status -> bool" }
ok?(s): s = "ok"
```

### Lists

`[T]` is a homogeneous list of `T`:

```eu
` { type: s"[number] -> [string]" }
to-strings: map(str.of)

` { type: s"[a] -> a" }
first: head
```

`NonEmpty([T])` is a non-empty list guaranteed to have at least one element.
`head` and `tail` are safe on `NonEmpty([T])` without type warnings.

#### List literal synthesis

The checker assigns precise types to list literals:

| Literal         | Synthesised type      | Notes                                  |
|-----------------|-----------------------|----------------------------------------|
| `[]`            | `List(Never)`         | Empty — `head` on this warns           |
| `[42]`          | `Tuple([number])`     | 1–16 elements → Tuple with element types |
| `[42, "hello"]` | `Tuple([number, string])` | Heterogeneous; `head` gives `number` |
| `[e1..e17, ...]`| `[T1, …, T16, T…]`    | >16 elements → the first 16, then the rest |

`cons(h, t)` and `h ‖ t` both return a `NonEmpty` list, of the types of `h` and
of the items of `t`.

### Tuples

Tuples use parentheses with commas:

| Syntax    | Meaning          |
|-----------|------------------|
| `(A, B)`  | pair             |
| `(A, B, C)` | triple         |
| `(A,)`    | 1-tuple          |

Tuples appear naturally in lens element types and in functions like
`discriminate` that return pairs:

```eu
` { type: s"(a -> bool) -> [a] -> ([a], [a])" }
split-by(p, xs): [xs filter(p), xs remove(p)]

[1, 2, 3] split-by(> 1)  # => [[2, 3], [1]]
```

`head` on a `Tuple([A, B, ...])` returns the precise first-element type `A`
(not `A | B | ...`). `tail` returns `Tuple([B, ...])`:

```eu
[42, "hello"] head       # type: number
[42, "hello"] tail head  # type: string
```

#### A list is a list and a tuple

There is one kind of list at run time, and four ways to say what is in it. Each
of these types is a subtype of the next:

| Type                | Length    |
|---------------------|-----------|
| `(T, T)`            | exactly 2 |
| `[T, T…]`           | 1 or more |
| `NonEmpty([T])`     | 1 or more (another way to write `[T, T…]`) |
| `[T]`               | any       |

The type of a list, `[T]`, does not say how long the list is. So a list is
accepted where a tuple is wanted, in a call and in an annotation, if its items
suit, and a wrong length is found only when the program runs. Items suit if each
place takes one of the types that an item may have, and each of those types suits
a place: a `[symbol | number]` may be a `(symbol, number)`, but a
`[number | string]` is not taken for a `(number, number)`. An annotation is laxer
about such items, as it is elsewhere: it takes a `[number | string]` for a
`[number]`, and for a `(number, number)`.

A length that is known, as that of a literal is, is checked:

```eu,warns
` { type: s"(number, number) -> number" }
gap(p): (p second) - (p first)

[1, 5] map(inc) gap  # => 4
[1, 5, 9] gap        # warns: three numbers are not a pair
```

```text
warning: type mismatch calling 'gap'
...
```

The first call is accepted, because a `[number]` may be a pair. A list of the
wrong items, such as `["a", "b"] map(identity) gap`, warns too: its type is
`["a" | "b"]`. So does `[] gap`, as an empty list is no pair.

A type variable that meets lists of different lengths stands for a list that may
be any of them:

```eu
` { type: s"a -> a -> a" }
either(x, y): x

either([1, 2], [1, 2, 3])  # => [1, 2]
```

Here `a` is `[number, number, number…]`. A variable that a function must be given
does not change once the function has been seen: after `pair` for an `a -> any`,
where `pair` takes a `(number, number)`, a list of three warns. This is so even
for a function that takes any list, such as `count`: give the variable an
annotated list, of type `[number]`, if later ones may be of other lengths.

A variable stands for the very strings and symbols that it is given, so
`[[:asc], [:desc]] concat` is an `[:asc | :desc]`. It stands for `symbol` once it
has to take something else of that type.

The named pair accessors `first`/`key` (index 0) and `second`/`value` (index 1)
are also precise on `Tuple` — the checker recognises their `head ∘ tail^n`
composition as a **projection** and returns the exact element type:

```eu
pair: ["alice", 42]
pair key    # type: string  (index 0)
pair value  # type: number  (index 1)
second(pair) # type: number  (index 1)
```

Any user-defined function whose body is `xs tail head` (or `xs tail tail head`,
etc.) acquires the same precise projection typing automatically.

`drop` with a literal count keeps the shape of what is left, so a
heterogeneous list such as an imported XML element can be mapped or
filtered after its tag and attributes are dropped. A binding that is
just `drop(n)` for a literal `n` (or an alias of one) is treated the same
way:

```eu
el: [:item, {}, [:a, {}], [:b, {}]]
content: drop(2)
el drop(2)   # type: ((:a, {..}), (:b, {..}))
el content   # type: ((:a, {..}), (:b, {..}))
el drop(9)   # type: [never], the type of []  (nothing left)
```

A count that is not a literal falls back to `drop`'s own type, `[a]`.

### Prefix-lists

A **prefix-list** sits between a fixed tuple and a homogeneous list: a
fixed-shape **prefix** followed by a homogeneous variable **tail**. It uses
brackets, with the last element carrying a trailing ellipsis:

| Syntax                             | Meaning                                        |
|------------------------------------|------------------------------------------------|
| `[A, B, C…]`                       | an `A`, then a `B`, then zero or more `C`       |
| `[A, B, C...]`                     | the same — ASCII `...` is accepted for `…`      |
| `[C…]`                             | normalises to `[C]` (a plain homogeneous list)  |

The ellipsis binds to the immediately preceding element, which may be a grouped
union: `[symbol, block, (string | Element)…]`. Both `…` (U+2026, canonical —
what `Display` emits) and ASCII `...` are accepted. A comma-separated bracket
type **without** a trailing ellipsis is an error — fixed tuples remain `(A, B)`.

The canonical use is the hiccup/markup element shape `[tag, attrs, …content]`:

```eu
{ types: { Element: s"[symbol, block, (string | Element)…]" } }

` { type: s"Element → symbol" }
tag: head

` { type: s"Element → block" }
attrs: second

` { type: s"Element → [string | Element]" }
content: _ tail tail

sample: [:div, {}, "a", "b"]
result: [sample tag, sample attrs, sample content]
```

Subtyping is covariant throughout. A literal element `[:div, {}, "a", "b"]`
(which synthesises to a `Tuple`) checks against a prefix-list annotation because
`Tuple <: PrefixList`. Projection is precise: `head` gives the first prefix
element, `second` the next, and `tail` drops one prefix element (eventually
normalising to `[tail]`). A named projection **past** the fixed prefix lands in
the tail, which may be empty at runtime, so it synthesises as `T!` (`T |
ExecutionError`) rather than bare `T`.

A `[T]` list is not a subtype of a prefix-list, since it might be too short, but
it is accepted where one is wanted if its items suit, as it is
[for a tuple](#a-list-is-a-list-and-a-tuple). Each place in the prefix, and the
tail, must take one of the types that an item may have: a
`[symbol | block | string]` may be a markup element, and a `[string]` may not.
An empty list, or a literal that is too short, warns.

### Records

Records describe the shape of blocks:

| Syntax           | Meaning                                             |
|------------------|-----------------------------------------------------|
| `{k: T}`         | closed record — the key `k` of type `T` and no other |
| `{k: T, ..}`     | open record — at least `k: T`, may have more        |
| `{k: T, ..r}`    | named row variable — `r` captures the extra fields  |
| `{..r, ..s}`     | row concatenation — union of row `r` and row `s`    |
| `block`          | any block (no known shape)                          |

```eu
` { type: s"{name: string, age: number, ..} -> string" }
greet-person(p): "Hello, {p.name}!"
```

Open records are more commonly useful — most block-processing functions
don't require a specific shape.

A **closed** record rejects any field it does not name, in an annotation, in an
argument and inside a list or another record. `validate` applies the same rule
to data when the program runs ([Structural Contracts](contracts.md)). Write `..`
when more fields are welcome:

```eu,warns
` { type: s"{host: string}" }
closed: { host: "a", port: 80 }   # warning: expected {host: string}

` { type: s"{host: string, ..}" }
open: { host: "a", port: 80 }     # accepted
```

```text
warning: expression type does not match annotation
...
```

The checker warns about fields it knows of. A value whose type is itself open,
such as `{host: string, ..}`, is accepted for `{host: string}`, because it may
have no other field.

#### `lookup` with a literal key

When `lookup(:key, block)` is called with a **literal symbol** key, the checker
resolves the field type precisely:

```eu,fails
` { type: "!{{name: string, age: number}}" }
person: { name: "Alice", age: 30 }

lookup(:name, person)   # type: string  (precise)
lookup(:age, person)    # type: number  (precise)
lookup(:naem, person)   # a key typo in a closed record
```

```text
warning: unknown record key :naem
...
```

- **Closed record + known key** → exact field type.
- **Closed record + absent key** → `any` + a static warning (key typo caught before runtime).
- **Open record + absent key** → `any`, no warning (the key may be present at runtime).
- **`block(V)` + any literal key** → `V`.
- **Non-literal key** → `any` (key value unknown at check time; may fail at runtime).

### block(T)

`block(T)` represents a homogeneous block — a block where every value has
the same type `T`. Use this when you know what the values are but not what
the keys are:

```eu
` { type: s"block(number)" }
scores: { alice: 95 bob: 87 carol: 92 }
```

Bare `block` means `block(any)`: any block at all, the same as `{..}`.

Key prelude functions are annotated with `block` types:

| Function     | Type                                |
|--------------|-------------------------------------|
| `map-values` | `(a -> b) -> block(a) -> block(b)`  |
| `values`     | `block(a) -> [a]`                   |
| `keys`       | `block(a) -> [symbol]`              |
| `group-by`   | `(a -> any) -> [a] -> block([a])`   |

A closed record is a subtype of the corresponding `block(T)` type when
all its field values share a common type. An open record, or a record
annotated `block(T)`, is consistent with `block(T)` for gradual typing
purposes.

`Dict(T)` is the old spelling of `block(T)`. It is still accepted for one
release and means the same type, but each annotation or alias that uses it
draws a warning pointing to `block(T)`.

### dict(k, v)

`dict(k, v)` — lowercase, with two parameters — is the type of a
[dict](dicts.md), the persistent dictionary ordered by key, with keys of
type `k` and values of type `v`. It is a different type from the block type
`block(T)` above. Bare `dict` means `dict(any, any)`. A dict is persistent,
so `dict(k, v)` is covariant in both parameters: a `dict(number, never)` is
a `dict(number, string)`.

```eu
` { type: s"dict([number], number)" export: :suppress }
dist: dict.of[[[0, 0], 0]]

dist dict.get([0, 0])  # => 0
```

The `dict` functions carry these types, for example:

| Function       | Type                                                     |
|----------------|----------------------------------------------------------|
| `dict.of`      | `[(k, v)] -> dict(k, v)`                                 |
| `dict.get`     | `k -> dict(k, v) -> v`                                   |
| `dict.get-or`  | `any -> d -> dict(k, v) -> (v \| d)`                     |
| `dict.contains?` | `any -> dict(k, v) -> bool`                           |
| `dict.assoc`   | `j -> w -> dict(k, v) -> dict(k \| j, v \| w)`           |
| `dict.update`  | `j -> ((v \| d) -> w) -> d -> dict(k, v) -> dict(k \| j, v \| w)` |
| `dict.range`   | `any -> any -> dict(k, v) -> dict(k, v)`                 |
| `dict.to-list` | `dict(k, v) -> [(k, v)]`                                 |
| `dict.pop-min` | `dict(k, v) -> (k, v, dict(k, v))`                       |

Results such as `pop-min`'s are fixed tuples, so destructuring them
(`[k, v, rest]`) gives each part its own type. Keys of different types in
one dict are allowed at run time (they order numbers < strings < symbols <
lists), so the signatures do not tie a default, a new key or value, or a
range bound to the dict's own types: `dict.get-or(:b, null)` on a dict of
numbers, `dict.range(0, :z)`, and an `assoc` or `update` that brings in a
new key or value type all check clean. `dict.get` keeps the precise
`k -> dict(k, v) -> v`, so a lookup's result has the dict's value type.

### set, vec and array

The other built-in collections have type names of their own. None takes
a parameter, so their elements are not tracked.

| Type    | Values                                                       |
|---------|--------------------------------------------------------------|
| `set`   | a [set](../reference/prelude/sets.md), ordered, of primitives and lists |
| `vec`   | a [vec](../reference/prelude/arrays.md#vecs), a flat vector of primitives with indexed access |
| `array` | an [array](../reference/prelude/arrays.md#n-dimensional-arrays), an n-dimensional array of numbers |

Each is distinct from lists and from each other: passing a list where a
`vec` is expected draws a warning.

```eu
` { type: s"number -> vec -> string" }
letter-at(i, v): v vec.nth(i)

third: "eucalypt" str.letters vec.of letter-at(2) //=> "c"
```

### Row polymorphism

**Named row variables** allow functions that preserve the shape of records
they do not inspect. The `merge` function is annotated:

```eu
` { type: s"{..r} -> {..s} -> {..r, ..s}" }
merge: __MERGE
```

Here `r` and `s` are row variables that capture the fields from each
input. The result contains both sets of fields.

Row variables propagate through function applications: if a function
with a named row in its type is applied to a concrete record, the
checker unifies the known fields and binds the row variable to the
remaining fields.

#### Inference for unannotated block combinators

When a lambda parameter is **used as a block** — projected (`.field`),
merged (the prelude's `merge`), or passed to a block-typed function — the
checker allocates a fresh row variable for it automatically, even
without an explicit `type:` annotation. A function of your own named
`merge` is not the prelude's, so its arguments acquire no block
requirement.

```eu
# No annotation needed — f infers {..r} -> {..s} -> {..r, ..s}
f(a, b): a merge(b)

base: { x: 1 }
ext: { y: "hello" }
result: base f(ext)   # result : {x: number, y: string}
```

The checker uses a **use-driven** approach: only parameters that appear
in a block position acquire row variables. Parameters used arithmetically
(`x + y`) stay `any`, avoiding spurious warnings.

A projection that only runs when the parameter is already a block does
not count. In a branch guarded by `block?` on that parameter, the
parameter is left `any`, so other arguments are still accepted. The
guarded branch is the first arm of `then` or `if` under `x block?` (the
second under `x block? not`), the second argument of `and(x block?, …)`,
or the second argument of `or(x block? not, …)`. `cond` clauses are not
recognised:

```eu
h(x): x block? then(x.a, 0)
h(3)           # no warning: x.a only runs for a block
```

A projection on the unguarded side, or of a different parameter inside
the guarded branch, still counts.

### Functions

Arrow `->` is right-associative. Multi-argument functions are curried:

```eu
# a -> b -> c  means  a -> (b -> c)
` { type: s"a -> b -> a" }
const(k, _): k
```

### Unions

`|` expresses "either type". Useful for overloaded functions:

```eu
` { type: s"number -> number | string -> string" }
to-upper-or-double(x): if(x number?, x * 2, x str.to-upper)

to-upper-or-double(4)    # => 8
to-upper-or-double("a")  # => "A"
```

Overloaded operators use union types:

<!-- notest: the types of two operators -->
```text,notest
+   : number -> number -> number | array -> array -> array
      | array -> number -> array | number -> array -> array
<   : number -> number -> bool | string -> string -> bool | symbol -> symbol -> bool
      | datetime -> datetime -> bool
```

A call uses the overload whose parameters take the arguments. When an argument
of unknown type suits several, the result is the type they agree on, or `any`.
When an argument may be of several types, each must suit an overload. So must
the arguments after it, whichever type it is, and the result may be that of any
of those overloads:

```eu,warns
` { type: s"(number | string) → bool" }
f(x): x < 1       # warns: a string cannot be compared with 1

` { type: s"(number | array) → (number | array)" }
g(x): x + 1       # a number or an array
```

```text
warning: type mismatch calling '<': no matching overload
...
```

### Recursive types

A **recursive alias** is an alias whose definition refers back to itself.
The type checker resolves it to an equirecursive `μ`-type automatically —
no special syntax is needed. Define recursive aliases with the `types:`
metadata key:

```eu
{ types: { Json: s"number | string | bool | null | [Json] | block(Json)" } }

` { type: s"Json → string" }
describe: str.of
```

`Json` unfolds to `number | string | bool | null | [Json] | block(Json)`,
and any value whose type is a subtype of any variant passes without
warning.  The type always *displays* as its alias name (`Json`) — never
as the (infinite) unfolded form.

**Unit metadata** (the bare block at the top of a file, no `` ` ``) is
the natural place for type aliases shared across a whole file. Declaration
metadata (with `` ` ``) can also carry a `types:` block to scope aliases
to a single binding:

```eu
` { types: { Tree: s"{value: number, children: [Tree]}" } }
root: { value: 1, children: [] }
```

**Mutual recursion** — aliases that reference each other are handled:
the first alias expanded in an annotation becomes the outer `μ` binder.

### Type variables

Lowercase identifiers are type variables, universally quantified at
the declaration level:

```eu
` { type: s"(a -> b) -> [a] -> [b]" }
my-map(f, xs): if(xs nil?, [], cons(f(xs head), my-map(f, xs tail)))
```

At call sites, type variables are instantiated from the argument types.
`map(str.of, [1, 2])` instantiates `a = number, b = string`, giving
result type `[string]`.

A name that is neither a type nor an [alias](#type-aliases) is reported
as an unknown type, so that a misspelling does not turn checking off:
`Pointt` is, and so is `nubmer`, which could only be a type variable that
relates nothing to anything. A lowercase name of one letter may be used
once, as `b` is in `a -> b -> a`; a longer one has to be used twice or
more in the type, or be bound with `forall`, as in
`forall item. item -> number`. The same goes for the types in an alias and
in a [contract](contracts.md).

### Higher-kinded type variables

Type variables can range over *type constructors* (types that take
arguments), not just ordinary types.  A **kind** describes the arity
of a type constructor:

- `*` — an ordinary type (e.g. `number`, `[string]`)
- `* -> *` — a unary type constructor (e.g. `List`, `IO`)
- `* -> * -> *` — a binary type constructor (e.g. `Lens`, `dict`)

Declare a constructor variable with a kind annotation using `::`:

```eu
` { type: s"forall (m :: * -> *) a. m a -> m a" }
hk-id(x): x
```

Without a kind annotation, type variables default to kind `*` (ordinary
types).  The `forall` keyword makes quantification explicit and allows
kind annotations.  Implicit quantification (writing `a` directly in
the type string) still works for kind-`*` variables.

**Constructor application** uses juxtaposition:

| Annotation          | Meaning                                   |
|---------------------|-------------------------------------------|
| `m a`               | Apply constructor variable `m` to type `a` |
| `forall (m :: * -> *) a. m a -> m a` | Identity for any unary functor |
| `forall a. a -> a`  | Polymorphic identity                       |

The built-in constructors `List`, `IO`, `block`, `NonEmpty`, `Random`,
and `State` all have kind `* -> *`.  `Lens` and `Traversal` have kind
`* -> * -> *`.

### Special types

| Type             | Meaning                                               |
|------------------|-------------------------------------------------------|
| `any`            | gradual/dynamic — no errors involving `any`           |
| `top`            | supertype of everything — nothing useful can be done with it |
| `never`          | bottom type — unreachable code, empty collections     |
| `ExecutionError` | the type of a raised runtime error (see `T!` below) |

### `T?`: null or `T`

`T?` is short for `T | null`, and a warning writes that union as `T?`:

```eu,warns
` { type: s"number → string?" }
name(n): (n = 1) then("one", null)

` { type: s"string → number" }
size(s): s str.letters count

result: size(name(1))   # warning: expected string, found string?
```

```text
warning: type mismatch calling 'size'
...
```

An optional field is something else: in `{port?: number}` the key may be absent,
but if it is there its value is a number. Write `{port: number?}` for a key that
is always there and may be null, and `{port?: number?}` for both.

### `T!`: a `T` that may fail

Some functions can fail at runtime — for example `nth` raises an error
when the index is out of range, and `parse-as` raises an error when the
string is not valid in the given format.  These are called **partial
functions**.

Their type signatures end in `!`:

```text
nth      : number → [a] → a!         # may raise an error if index out of range
parse-as : symbol → string → any!    # may raise an error if string is not valid
lookup   : symbol → block(a) → a!     # may raise an error if key not found
```

`T!` is short for `T | ExecutionError`.  The two forms are
completely interchangeable in type annotations:

```eu
` { type: s"number → [a] → a!" }
safe-nth(n, l): l nth(n)       # explicitly partial

` { type: s"number → [a] → a | ExecutionError" }
also-safe-nth(n, l): l nth(n)  # identical — same type, different spelling
```

**Gradual self-limiting**: a partial result flowing into unannotated
(`any`) code is **silent** — `ExecutionError <: any`.  A warning fires
only when a partial result is used in a position that has been explicitly
annotated as total:

```eu,warns
` { type: s"number" }
result: [1, 2, 3] nth(0)
```

```text
warning: expression type does not match annotation
  ┌─ example.eu:2:1
  │
2 │ result: [1, 2, 3] nth(0)
  │ ^^^^^^^^^^^^^^^^^^^^^^^^ expected number, found number!
```

The prelude is annotated, so a parameter such as the `number` of `inc` is such a
position. A type variable is not: in a call it stands for any type, `T!`
included, and the result is then a `T!` too.

```eu,warns
xs: [1, 2, 3]
same: xs nth(0) identity   # no warning: identity is a → a, so this is a number!
next: xs nth(0) inc        # warning: expected number, found number!
```

```text
warning: type mismatch calling 'inc'
...
```

In the body of your own function, a type variable of its annotation stands for a
type that the caller chooses, so `xs nth(0)` as the body of an `[a] → a` warns.
A `T!` inside a list is found where a call wants, say, a `[number]`, but not under an
annotation: `cons(xs nth(0), xs)` as the body of an `[a] → [a]` does not warn.

`xs !! 0` does not warn: the type of `!!` leaves out that it may fail.

Functions that are total by input refinement (`head`/`tail` require
`NonEmpty([a])`) are **not** partial — they keep their total types.
`T!` documents the *residual* partiality that refinement cannot remove.

A `!` at the **start** of a type is different: it marks an annotation that the
checker trusts without checking the body
([gotcha](../appendices/syntax-gotchas.md#the--asserted-type-prefix)).

---

## IO actions

`IO(T)` is a proper type constructor, not a block with metadata.
IO actions have dedicated runtime representations — they are
genuinely distinct from the values they produce.

This is the type checker's most valuable capability: catching the
common mistake of treating an IO action as its result:

```eu,fails
# WRONG: io.shell returns an IO({..}), not a block
name: io.shell("echo hello") lookup(:stdout)
```

```text
warning: type mismatch calling 'lookup'
  ┌─ example.eu:2:7
  │
2 │ name: io.shell("echo hello") lookup(:stdout)
  │       ^^^^^^^^^^^^^^^^^^^^^^ expected {..}, found IO({..})
...
```

```eu,io
# RIGHT: extract fields inside the monad
io.shell("echo hello") io.map(_.stdout)  # => c"hello\n"
```

The prelude IO functions are typed:

| Function         | Type                              |
|------------------|-----------------------------------|
| `io.shell(cmd)`  | `string -> IO(block)`             |
| `io.return(a)`   | `a -> IO(a)`                      |
| `io.bind(a, c)`  | `IO(a) -> (a -> IO(b)) -> IO(b)` |
| `io.map(f, a)`   | `(a -> b) -> IO(a) -> IO(b)`     |
| `io.fail(msg)`   | `string -> IO(a)`                 |

`IO(T)` is opaque. The only way to work with the value inside is
through `io.bind`, `io.map`, or the IO runner. This prevents IO
values from leaking into pure data.

---

## Monadic block binding types

When `eu check` encounters a monadic block, it uses the monad's element
type to infer the types of bound variables. Each binding in a `{ :ns
... }` block should be an action in that monad; the checker unwraps the
monad layer and gives the bound name the result type.

### The list monad: `{ :for ... }`

The `for` namespace is the list monad. Binding a name draws elements
from a list, so the bound variable gets the list's element type. Here `x` is
a number and `s` a string:

```eu
{ :for x: [1, 2, 3] }.(x * 2)   # => [2, 4, 6]
{ :for s: ["a", "b"] }.(s)       # => ["a", "b"]
```

If you bind a non-list, `eu check` warns:

```eu,fails
{ :for x: 42 }.(x)
```

```text
warning: expression type does not match annotation
  ┌─ '{ :for x: 42 }.(x)':1:8
  │
1 │ { :for x: 42 }.(x)
  │        ^ expected [a], found number
...
```

### The IO monad: `{ :io ... }`

The `io` namespace is typed with `IO(a)`. Each binding must be an IO
action; the bound variable gets the inner type:

```eu,io
{ :io
  r: io.shell("echo hello")   # r : block  (IO(block) unwrapped)
  _: io.check(r)
}.(r.stdout)                  # stdout lookup on block  ✓
```

The most common mistake the checker catches is binding a plain value
instead of an IO action:

```eu,io,fails
{ :io
  cmd: 42
}.(cmd)
```

```text
warning: expression type does not match annotation
...
2 │   cmd: 42
  │   ^^^ expected IO(a), found number
...
```

### The state monad: `{ :random ... }` and `{ :state ... }`

State monads wrap actions as functions of a state value. The checker
validates that each binding is a valid monadic action for that namespace.
Bound variables receive the result type (the `value` component):

```eu
roll: { :random
  d6:  random.int(6)     # d6  : number
  d20: random.int(20)    # d20 : number
}.[d6, d20]
```

### The identity monad: `{ :let ... }`

`{ :let ... }` blocks use the identity monad — every binding is a plain
value, so bound variables keep their inferred types directly:

```eu
{ :let
  x: 1 + 1               # x : number
  s: str.of(x)           # s : string
}.(x + 1)                # number + number  ✓
```

### User-defined monads: `monad()`

`monad({ bind(m, f): ..., return(v): ... })` derives the standard
monad combinators (`map`, `then`, `and-then`, `join`, `sequence`,
`map-m`, `filter-m`) and annotates them with higher-kinded types using
`forall (m :: * -> *)`: `map` is `(a → b) → m a → m b`, `join` is
`m (m a) → m a`, and so on.

`monad()` accepts any block with `bind` and `return`, so the checker
cannot work out `m` from the call itself. It takes `m` from the
binding's `monad:` metadata instead, which names the monad's wrapper
type with `a` as the element:

```eu
` { monad: s"[a]" }
my-for: monad({bind(m, f): m mapcat(f), return(v): [v]})
```

Here `m` is the list constructor, so `my-for.map` is checked as
`(a → b) → [a] → [b]` and misuse warns:

```eu,continues,fails
my-for.map(inc, 41)
```

```text
warning: argument type does not match function parameter
  ┌─ 'my-for.map(inc, 41)':1:17
  │
1 │ my-for.map(inc, 41)
  │                 ^^ expected [number], found number
...
```

The monads of the prelude are checked in the same way: `io.map(inc, 41)`
warns that an `IO(number)` is expected.

Other type variables in the metadata, such as `stream` in the random
monad's `stream → {value: a, rest: stream}`, are not fixed by it and
are read as `any`. An identity monad, such as `let`, declares
`monad: s"a"`, so `double({ :let x: "s" }.(x))` warns when `double`
takes a number. A wrapper with several type variables, none of them
`a`, names no element, and the monad stays unchecked.

#### Monads without a wrapper type

A monad declared with `monad: true`, or with no `monad:` metadata at
all, has an unknown wrapper: its derived combinators accept any
action, and a block built with them (for example
`{ :ident x: 1 }.{ a: x }.(a)`) is not mistaken for its first
binding's type. Give the monad a `monad:` wrapper type to have its
combinators checked.

The `monad:` type is also what the language server uses for
element-type inlay hints inside a monadic block (e.g. `x: number`
instead of `x: [number]`).

### What the checker validates

`eu check` reports a warning when:

- A binding's RHS type is inconsistent with the monad's expected action
  type (e.g. `number` in an `:io` block instead of `IO(a)`)
- A bound variable is used in a way inconsistent with its unwrapped type
  (e.g. calling `.stdout` on a `number`)

The checker does **not** require annotations — it infers binding types
from the monad's known type signature and the RHS expression type.

When using an LSP-enabled editor, inlay hints display the inferred
element type next to each bound variable name, e.g. `x: number` inside
a `{ :for x: [...] }` block.

---

## Lens and traversal types

The lens library is typed with two opaque type constructors:

| Type              | Meaning                                      |
|-------------------|----------------------------------------------|
| `Lens(a, b)`      | focuses on a single `b` within an `a`        |
| `Traversal(a, b)` | focuses on zero or more `b`s within an `a`   |

`Lens(a, b)` is a subtype of `Traversal(a, b)`.

| Function | Type |
|---|---|
| `at(key)` | `symbol -> Lens(block, any)` |
| `ix(n)` | `number -> Lens([a], a)` |
| `view(lens, data)` | `Lens(a, b) -> a -> b` |
| `over(lens, fn, data)` | `Lens(a, b) \| Traversal(a, b) -> (b -> b) -> a -> a` |

Composition of lenses via `∘` chains optic types:
- `Lens(a, b) ∘ Lens(b, c)` → `Lens(a, c)`
- `Lens(a, b) ∘ Traversal(b, c)` → `Traversal(a, c)`

The checker warns when a lens is used on data of another type. It does not
yet check that the two sides of a `∘` fit together:

```eu,fails
{ import: "lens.eu" }

host: at(:server) ∘ at(:host)
wrong: { a: 1 } view(ix(0))
```

```text
warning: argument type does not match function parameter
  ┌─ example.eu:4:8
  │
4 │ wrong: { a: 1 } view(ix(0))
  │        ^^^^^^^^ expected [a], found {a: number, ..}
...
```

---

## Type aliases

For complex or repeated types, define aliases at the top of your file
using unit metadata:

<!-- doctest file=data.eu
people: []
-->
```eu
{ import: "data.eu"
  types: { Person: s"{name: string, age: number, email: string | null, ..}"
           Response: s"{status: number, body: string | null}" } }

` { type: s"[Person] -> [string]" }
names: map(_.name)

` { type: s"Response -> bool" }
success?(r): r.status < 400
```

Alternatively, use `type-def:` on a declaration to name the type of
a canonical value:

```eu
` { type-def: "Point" }
origin: { x: 0, y: 0 }
# Defines: Point = {x: number, y: number, ..}
# And: origin : Point

` { type: s"Point -> Point -> number" }
distance(a, b): ((b.x - a.x)^2 + (b.y - a.y)^2) abs
```

An alias may be used in the same block before the declaration that
defines it. It belongs to that block: one of the same name in a block
inside it is another alias, for that block alone, and does not change what
the outer one means.

Combine `type:` and `type-def:` to override inference:

```eu
` { type-def: "Person"
    type: s"{name: string, age: number, email: string | null, ..}" }
nobody: { name: "", age: 0, email: null }
```

---

## A worked example

Consider a small data processing pipeline with type annotations:

```eu
{ types: { Record: s"{id: number, name: string, active: bool, ..}" } }

` { type: s"[Record] -> [Record]" }
active-records: filter(_.active)

` { type: s"[Record] -> block" }
index-by-id: group-by(_.id)

` { type: s"Record -> string" }
summary(r): "[{r.id}] {r.name}"
```

With these annotations in place, the checker can verify downstream
code:

```eu,continues
records: [{ id: 1 name: "a" active: true }, { id: 2 name: "b" active: false }]

# Fine: map over active records, produce strings
ok: records active-records map(summary)  # => ["[1] a"]
```

```eu,fails,continues
# Wrong: filter expects (a -> bool), but str.of has type any -> string
bad: records filter(str.of)
```

```text
warning: type mismatch calling 'filter'
...
```

---

## Open vs. closed records

An **open record** `{k: T, ..}` says "has at least this key", allowing
additional fields. A **closed record** `{k: T}` says "has exactly this
key".

In practice, open records are more useful because eucalypt blocks
typically have variable shapes:

```eu
# Open: works with any block that has a .name field
` { type: s"{name: string, ..} -> string" }
get-name(b): b.name

# Closed: only works with blocks of exactly this shape
` { type: s"{name: string}" }
exact-block: { name: "Alice" }
```

Width subtyping means `{x: number, y: number}` is a subtype of
`{x: number, ..}` — a more specific block satisfies a less specific
requirement.

A block literal synthesises as an open record, since the checker cannot
rule out members it does not see. It still checks against a closed
record annotation when the fields the annotation names are present with
consistent types, but a field the annotation does not name is reported.
This holds for a block on its own and for blocks inside a
list literal, which check against a list of records element by element:

```eu
` { type: s"number -> [{ r: number }]" }
rows(d): [{ r: d }, { r: 0 }]
```

A block passed as a function argument is checked against a closed record
parameter by subtyping on its fields: a tuple field satisfies a list
field, and a symbol a union containing it, so `{ index: [1, 2] }` passes
a parameter typed `{ index: [number] }`. As in an annotated binding, a
field the closed parameter does not name is reported, unless it is
optional in the block's type and so may be absent.

---

## Namespace typing

Functions within namespace blocks (`str`, `arr`, `set`, etc.) are
annotated in the same way:

```eu
text: {
  ` { type: s"any -> string" }
  show: str.of

  ` { type: s"string -> number" }
  len(s): s str.letters count
}

"abc" text.len  # => 3
```

The checker synthesises the block's record type from its members, so
`text.len` resolves to `string -> number` via standard record field
lookup.

---

## Flow-sensitive narrowing

After a recognised branch on a type predicate, the checker narrows the
tested variable's type within each branch:

```eu
# x : number | string | null
# In the true branch, x is narrowed to `null`.
# In the false branch, x is narrowed to `number | string` (null subtracted).
` { type: s"(number | string | null) -> string" }
describe(x): if(x null?, "nothing", if(x string?, x, str.of(x)))
```

Recognised predicates: `number?`, `string?`, `symbol?`, `bool?`, `list?`,
`block?`, `nil?`, `null?`, `non-nil?`. `x = null` narrows as `x null?`
does, and `x ✓` and `x != null` (or `≠`) as its opposite. The prelude's `not` (or `¬`)
applied to a condition swaps its true-branch and false-branch narrowing.
A test inside a branch adds to what the branch already knows, and each
clause of a `cond` knows that the ones before it failed. A test never
loses detail: where `xs` is `[number] | null`, `xs list?` leaves
`[number]`.
Only the prelude's predicates and `not` are recognised, identified by
what each name is bound to: a local binding of the same name to anything
else narrows nothing, while a binding to the same definition as the
prelude's (`number?: __ISNUMBER`, or `non-nil?: nil? complement` over the
prelude's `nil?` and `complement`) narrows as the prelude's does.

`nil?` narrows a `[T]` to `NonEmpty([T])` in the **false** branch (the
list is non-empty), enabling `head` without a type warning:

```eu
` { type: s"[number] -> number" }
safe-head(xs): if(xs nil?, 0, xs head)   # no warning — xs is NonEmpty([number]) in false branch
```

Recognised branchers: `if` (three-argument), `and`, `or`, `cond`.
A user-defined brancher that aliases or wraps one of these inherits its
narrowing — but only if the prelude's `if`/`and`/`or`/`cond` is used,
not a local rebinding.

## `cond` — multi-way conditional

`cond` dispatches a list of `condition => result` clauses, returning the
first result whose condition is true. A trailing bare expression is the
default:

```eu
classify(n): cond[n < 0 => "negative", n > 100 => "huge", "normal"]
```

The `=>` operator (precedence 15, left-associative) builds a clause pair.
The Unicode alias `⇒` is equivalent. Both forms are recognised by the
checker for flow-sensitive narrowing through each clause.

---

## Prelude type cache

The checker builds the prelude's type information once per process and
caches it.  Every subsequent file is checked in **standalone mode** —
only the user file is loaded, and the cached prelude summary (binding
types, type aliases, branch-shape classification) is seeded into the
checker before it begins.

This means:

- The prelude is **fully checked** on the first call — every prelude
  binding is a root in standalone mode, unlike the merged-then-pruned
  path which only ever checks the subset reachable from the user file.
- Each subsequent LSP re-check or `eu check` invocation **skips the
  ~2 200-line prelude entirely**, giving a measurably faster response.
- Results are identical to the merged check: prelude references resolve
  to the same types, predicate narrowing fires on `number?`/`string?`/
  etc., and user-defined brancher wrappers around prelude combinators
  are recognised.

The cache is keyed on the embedded prelude source and lives in process
memory — it persists for the lifetime of the `eu` or LSP server process
but is not written to disk.

---

## Runtime type reflection (`reflect.eu`)

The type annotations discussed so far are consumed by the checker at
*check time*. Sometimes you want to work with a type as an ordinary
**value** at *runtime* — to inspect its structure, or to turn it into a
predicate that validates data. The `reflect.eu` library provides that
bridge. Import it the same way as any other library:

```eu
{ import: "reflect.eu" }
```

### Type-data values and the `s"…"` prefix

The **s-string** prefix `s"…"` parses a type expression — the same
type language used in `type:` annotations — into a first-class
**type-data** value. A type-data value renders as its canonical string
form:

```eu
{ import: "reflect.eu" }
t: s"{ name: string, age: number }"
```

```yaml
t: "{age: number, name: string}"
```

### `to-data` and `from-data`

`to-data(v)` projects a type-data value into a structured, tagged list
you can traverse with ordinary list and block functions. Each node is a
list whose head is a `:t-*` symbol tag (`:t-prim`, `:t-list`, `:t-fn`,
`:t-union`, `:t-record`, `:t-field`, `:t-tuple`, `:t-partial` for `T?`, `:t-fallible` for `T!`, and so on):

```eu
{ import: "reflect.eu" }
a: s"[number]" to-data
# => [:t-list, [:t-prim, :number]]

b: s"{ name: string }" to-data
# => [:t-record, { name: [:t-field, :required, [:t-prim, :string]] }, false]
```

The third element of a `:t-record` node is the record's **closedness**:
`false` for a closed record (`{k: T}`), `true` for an open one
(`{k: T, ..}`). A named row variable (`{k: T, ..r}`) collapses to the same
boolean — extra fields are permitted either way, and a runtime consumer
cannot interpret a type variable, so none ever appears in projected data.

The element is additive growth of the versioned `t-*` surface: a
hand-written two-element `[:t-record, {…}]` remains valid and is read as
**closed**, so existing hand-built type data keeps working.

`from-data(td)` is the inverse — it rebuilds a type-data value from such
a tagged list, so the two round-trip:

```eu
{ import: "reflect.eu" }
r: s"{ name: string, age: number }" to-data from-data

# Constructing type-data by hand from tags:
h: [:t-list, [:t-prim, :string]] from-data
```

```yaml
r: "{age: number, name: string}"
h: "[string]"
```

`to-data` passes non-type-data values through unchanged, so it is safe to
apply speculatively.

### `type-str`: naming a type from its tags

`type-str(td)` renders a `t-*` tagged list back to its canonical type-DSL
string, without wrapping the result as a type-data value. Reach for it when
you are already walking the tagged list and want to *name* the type you are
looking at — for instance to tell a user what a value was expected to be:

```eu
{ import: "reflect.eu" }
s: s"{ name: string, .. }" to-data type-str
# => "{{name: string, ..}}"
```

`type-str` is total: a tag it does not recognise renders as `"any"` rather
than raising. `from-data` is exactly `type-str` followed by the type-data
wrap.

### `as-spec`: types as runtime validators

`as-spec(t)` converts a type-data value into a **`match?`-compatible
pattern** — a predicate you can test data against at runtime. This is the
most directly useful reflection operation: it turns a type into a schema
check.

```eu
{ import: "reflect.eu" }
schema: s"{ name: string, age: number }" as-spec

good: { name: "Alice", age: 30 } match?(schema)   # => true
bad:  { name: "Alice", age: "old" } match?(schema) # => false
```

Record matching is **open** — extra keys in the data are ignored, only the
named fields are checked. The mapping covers the common type forms:

| Type form | Runtime check |
|---|---|
| `number`, `string`, `symbol`, `bool`, `null`, `datetime` | the corresponding predicate (`number?`, `string?`, …) |
| `any` and type variables | `any?` (always matches) |
| `[T]` list | `list?` and every element matches `T` |
| `{ k: T, … }` record | each named field present and matching (open — extra keys ignored) |
| `(A, B, …)` tuple | a list of exactly that length, element-wise |
| `[A, B, C…]` prefix-list | `list?` of length ≥ the prefix, prefix element-wise, remainder matches the tail |
| `T \| U` union | either `T` or `U` |
| `T?` nullable | `null?` or `T` |
| `T!` fallible | `T` |
| `A → B` function | is a function (not yet saturated) |

Nested forms compose as you would expect:

```eu
{ import: "reflect.eu" }
spec: s"{ tags: [string] }" as-spec
a: { tags: ["x", "y"] } match?(spec)   # => true
b: { tags: [1, 2] }     match?(spec)   # => false
```

## Summary

| What                     | How                                              |
|--------------------------|--------------------------------------------------|
| Run the checker          | `eu check file.eu`                               |
| Treat warnings as errors | `eu check file.eu --strict`                      |
| Annotate a declaration   | `` ` { type: s"number -> number" } ``             |
| Any block                | `block`                                          |
| Open record              | `{k: T, ..}`                                     |
| Closed record            | `{k: T}`                                         |
| Named row variable       | `{k: T, ..r}`                                   |
| Row concatenation        | `{..r, ..s}`                                     |
| Homogeneous block        | `block(T)`; bare `block` = `{..}`                |
| Ordered dict (`dict.*`)  | `dict(k, v)`; bare `dict` = `dict(any, any)`     |
| IO action                | `IO(T)`                                          |
| Lens                     | `Lens(a, b)`                                     |
| Traversal                | `Traversal(a, b)`                                |
| Literal string type      | `"value"` — c-string escapes: `c"\"value\""`     |
| Literal symbol type      | `:name`                                           |
| Type variable            | lowercase identifier: `a`, `b`, `s`              |
| Explicit quantification  | `forall a. T` or `forall (m :: * -> *) a. T`    |
| Constructor variable     | `m :: * -> *` in a `forall` binder               |
| Constructor application  | `m a` (juxtaposition in type expressions)        |
| Union type               | `A \| B`                              |
| NonEmpty list            | `NonEmpty([a])`                       |
| Empty list literal       | `[]` synthesises as `List(Never)`     |
| Short list literal       | `[a, b]` synthesises as `Tuple([A, B])` (1–16 elements) |
| `nil?` false-branch      | `[T]` narrowed to `NonEmpty([T])`     |
| Type alias (unit meta)   | `{ types: { Name: s"..." } }`          |
| Type alias (declaration) | `` ` { type-def: "Name" } ``          |
| Cond clause              | `condition => result`                 |
| Multi-way conditional    | `cond[c1 => r1, c2 => r2, default]`   |
