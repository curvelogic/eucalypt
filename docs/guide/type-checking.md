# Type Checking

<!-- description: A short introduction to the gradual type checker: running it, what it does and does not catch, and annotating declarations -->

In this chapter you will learn:

- What the type checker looks for, and how to run it
- How to annotate a declaration with its type
- How to write the types you need most
- Where to find the rest

Eucalypt has a type checker that runs every time `eu` does. It is
advisory: it prints **warnings**, and unless you ask otherwise your
program still runs. Think of it as a second pair of eyes that catches
common mistakes before they become confusing errors.

## Running the checker

<!-- doctest file=file.eu
x: 1
-->
```sh
eu check file.eu              # check-only: report warnings, don't evaluate
eu check file.eu --strict     # treat type warnings as errors (exit 1)
eu file.eu --strict           # evaluate, but abort first if there are warnings
eu file.eu --suppress-type-warnings  # evaluate, showing no type warnings
```

`eu check` checks **every declaration in every file you name**, used or
not, and in the files of yours that they import. A run checks only what its
output needs. [Running the checker](../reference/type-checking.md#running-the-checker)
has the details.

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

## Adding type annotations

Annotations live in declaration metadata alongside doc strings:

```eu
` { doc: "`double(x)` - double a number."
    type: s"number -> number" }
double(x): x * 2
```

The `type:` value is a type written as an `s"…"` string, in which braces need
no escaping. Two forms need another kind of string: a
[literal string type](../reference/type-checking.md#literal-types), which
holds quotes, is a `c"…"` string, and an
[asserted type](../appendices/syntax-gotchas.md#the--asserted-type-prefix),
which starts with `!`, is a plain one. You can annotate as much or as
little as you like.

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

## The types you need most

| Type | Values |
|------|--------|
| `number`, `string`, `symbol`, `bool`, `null` | The simple values |
| `any` | Anything: the checker asks nothing of it |
| `[T]` | A list of `T` |
| `(A, B)` | A pair: a list of exactly an `A` and a `B` |
| `block` | Any block |
| `{name: string, ..}` | A block with at least a `name`, which is a string |
| `{name: string}` | A block with a `name` and nothing else |
| `A -> B` | A function from `A` to `B` |
| `A \| B` | Either an `A` or a `B` |
| `T?` | A `T`, or null |

A single lowercase letter, such as `a`, is a **type variable**: it stands
for any type, but the same one wherever it appears. `[a] -> a` takes a list
of anything and returns one of its elements.
[Type variables](../reference/type-checking.md#type-variables) has the rest
of the rules.

Prefer the open form, `{name: string, ..}`, for a parameter: most functions
use some of a block's fields and don't mind what else it holds.

The checker's own messages use these types, and one more that often
appears in them: `T!` is a `T` from a call that may fail, such as the
`number!` of `xs nth(0)`
([the reference explains it](../reference/type-checking.md#t-a-t-that-may-fail)).

## A worked example

Consider a small data processing pipeline with type annotations. The
`types:` key in the metadata at the top of a file gives a type a name, here
`Record`, to use in the annotations below it:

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

## Where to go next

The [Type Checking Reference](../reference/type-checking.md) has the whole
type language, and says how the checker treats
[IO actions](../reference/type-checking.md#io-actions),
[monadic blocks](../reference/type-checking.md#monadic-block-binding-types),
[lenses](../reference/type-checking.md#lens-and-traversal-types) and
[tests such as `number?`](../reference/type-checking.md#flow-sensitive-narrowing).

The checker sees your program, not the data given to it when it runs. To
check that, use the same types as [Structural Contracts](contracts.md).

## Key Concepts

- Type warnings go to standard error and stop nothing, unless you pass
  `--strict`
- `eu check` checks a file without running it
- Annotations are optional: `` ` { type: s"number -> number" } `` before a
  declaration
- What has no annotation is inferred, or is `any`
