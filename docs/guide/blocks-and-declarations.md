# Blocks and Declarations

<!-- description: Blocks, property/function/operator declarations, units, comments, metadata annotations, scope, and visibility -->

In this chapter you will learn:

- What blocks are and how they relate to structured data formats
- The types of declarations: property, function, and operator, and those
  that take a value apart
- How top-level files work as implicit blocks (units)
- How to annotate declarations with metadata

## Blocks

A **block** is eucalypt's fundamental data structure. It corresponds to
a JSON object, a YAML mapping, or a TOML table: an ordered collection
of named values.

Blocks are written with curly braces:

```eu
person: {
  name: "Alice"
  age: 30
  role: "engineer"
}
```

Running this file produces:

```yaml
person:
  name: Alice
  age: 30
  role: engineer
```

Blocks can be nested:

```eu
config: {
  database: {
    host: "localhost"
    port: 5432
  }
  cache: {
    host: "localhost"
    port: 6379
  }
}
```

## Property Declarations

The simplest declaration is a **property declaration**: a name followed
by a colon and an expression.

```eu
greeting: "Hello, World!"
count: 42
pi: 3.14159
active: true
nothing: null
```

These declare names bound to values. The values can be any expression:
numbers, strings, booleans, `null`, lists, blocks, or computed
expressions.

A block, or a file, declares each key once. A key (a property,
function or operator) declared twice in one block is an error:

```eu,fails
{ a: 1 a: 2 }
```

```text
error: duplicate key in block: 'a'
...
```

To replace a key's value, merge another block over it
(`base << { a: 3 }`). Wherever a key gets two values other than in one
literal, the last wins, however the block is then read: in a merge, in
a block made from a list with `block`, and in imported JSON, YAML and
CSV. EDN, TOML and XML forbid the repeat themselves, so importing one is
an error. The key keeps its first place in the order.

Two keys are the same if they are equal: `1` and `1.0`, or one instant in
two time zones. Equality is settled for symbols, numbers, date-times,
`true`, `false` and `null`; a key of any other kind, such as a list, is
the same as no other.

`block` turns a key that is a string into the symbol with its text, so a
lookup finds it and `keys` and `elements` give the symbol. The functions
that make their result with `block`, such as `zip-kv`, `map-keys` and
`group-by`, do the same. The type checker expects symbols, so it still
warns about a string written as a key. Metadata on the string is not kept.

To know which value is the last, reading any entry of a block made with
`block` calculates all of its keys, though not their values. A key cannot
therefore depend on another entry of the same block.

```eu
from-list: ([[:a, 1], [:b, 2], [:a, 3]] block).a //=> 3
from-strings: (["a b", "c"] group-by(str.split-on(" ") ; head)).a //=> ["a b"]
```

### Commas are Optional

Declarations can be separated by commas or simply by whitespace.
Line endings are not significant. All of these are equivalent:

```eu
a: { x: 1 y: 2 z: 3 }
b: { x: 1, y: 2, z: 3 }
c: { x: 1, y: 2, z: 3, }
```

```sh
eu -e '{ x: 1 y: 2 z: 3 }'
```

```yaml
x: 1
y: 2
z: 3
```

### Symbols

Symbols are written with a colon prefix and behave like interned
strings. They are used as keys and as lightweight identifiers:

```eu
status: :active
tag: :important
```

```yaml
status: active
tag: important
```

## Function Declarations

Adding a parameter list creates a **function declaration**:

```eu
greet(name): "Hello, {name}!"
double(x): x * 2

message: greet("World")
result: double(21)
```

```yaml
message: "Hello, World!"
result: 42
```

Functions are not rendered in the output -- only property values
appear. Functions can take multiple parameters:

```eu
add(x, y): x + y
total: add(3, 4)
```

```yaml
total: 7
```

## Operator Declarations

You can define custom infix operators using symbolic names:

```eu
(x <+> y): [x, y]
pair: 1 <+> 2
```

```yaml
pair:
  - 1
  - 2
```

Prefix and postfix unary operators are also possible:

```eu
(!! x): x * x
squared: !! 5
```

```yaml
squared: 25
```

Operator precedence and associativity are controlled through metadata
annotations (covered below). See the
[Operators](operators.md) chapter for full details.

> **Note:** While function declarations are namespaced to their block,
> operators do not have a namespace and are available only where they
> are in scope.

## Taking a Value Apart

A list pattern or a block pattern in place of the name declares a name for
each part of a value:

```eu
[low, high]: [1, 10]
{ host port: database-port }: { host: "db.local", port: 5432, user: "app" }
[first-day : other-days]: ["Mon", "Tue", "Wed"]
```

```yaml
low: 1
high: 10
host: db.local
database-port: 5432
first-day: Mon
other-days:
  - Tue
  - Wed
```

These are the patterns that function parameters have (see
[Destructuring Parameters](functions-and-combinators.md#destructuring-parameters)):
`{ port: database-port }` takes the field `port` and names it
`database-port`, patterns nest, and `_` stands for a part you do not want.
Fields that a block pattern does not mention, such as `user`, are left out.

Each name is an ordinary declaration of the block, so it can be used anywhere
in it, before the pattern too, and becomes a key of the block. The names must
differ from each other and from the other keys.

The value is evaluated once at most, and only as far as the names you use need
it. A part that is missing is an error when its name is used, not before:

```eu
known: { [x, y]: [3] }.x       # => 3
```

Metadata before a pattern goes to each of its names. `` ` :suppress `` is the
common case, for parts that you need but do not want in the output:

```eu
` :suppress
[numerator, denominator]: [3, 4]

ratio: "{numerator}/{denominator}"
```

```yaml
ratio: 3/4
```

A `type:` is the type of the whole value, and gives each name the type of its
part. Metadata that is for one name, such as `target:`, is an error: declare
the whole value under a name of its own, and take that apart.

Patterns work in [monadic blocks](monads.md#patterns-in-steps) too.

## Units: Top-Level Blocks

The top-level of a `.eu` file is itself a block, called a **unit**.
It does not need surrounding braces. So this file:

```eu
name: "Alice"
age: 30
```

...is equivalent to a block `{ name: "Alice" age: 30 }` and produces:

```yaml
name: Alice
age: 30
```

## Comments

Comments start with `#` and continue to the end of the line:

```eu
# This is a comment
name: "Alice"  # inline comment
```

## Declaration Metadata

Metadata can be attached to any declaration by placing it between a
leading backtick and the declaration:

```eu
` "A friendly greeting"
greeting: "Hello!"

` { doc: "Add two numbers" }
add(x, y): x + y
```

A bare string is shorthand for documentation metadata.

Some metadata keys activate special behaviour:

- `:suppress` -- hides the declaration from output (still visible to importers)
- `:internal` -- hides from output AND importers (unit-private)
- `:target` -- marks the declaration as an export target
- `:main` -- marks the default target
- Any other bare symbol -- marks a named target

Nothing can be shown in the output and yet hidden from importers. What is
rendered is a field of the file's block, and `import: "m=file.eu"` reaches
every field, as `m.name`.

```eu
` :suppress
helper(x): x + 1

` { target: :my-output }
output: {
  result: helper(41)
}
```

Running `eu file.eu -t my-output` renders only the `output` block.

Bare symbols are a shortcut for target metadata — `` ` :my-output ``
is equivalent to `` ` { target: :my-output } ``.  The special symbol
`:target` uses the declaration's own name:

```eu
` :target
report: { total: 42 }
# equivalent to ` { target: :report }
```

## Block and Unit Metadata

A single expression may precede the declarations in any block and is
treated as metadata for that block. At the top level of a file (the
unit), this means the first item, if it is an expression rather than a
declaration, becomes metadata for the entire unit:

```eu
{ doc: "Configuration generator" }

host: "localhost"
port: 8080
```

Write a single block, a string or a symbol there. Any other expression is
legal but does nothing, so `eu` warns about it: two blocks side by side, or
`port = 8080` where `port: 8080` was meant.

Unit metadata can use the prelude and the names of any inputs before the
file, but not the file's own declarations.

## Scope and Visibility

Names declared in a block are visible within that block and in any
nested blocks:

```eu
x: 99
inner: {
  y: x + 1  # x is visible here
}
```

```yaml
x: 99
inner:
  y: 100
```

Names in nested blocks can shadow outer names:

```eu
x: 1
inner: {
  x: 2
  y: x  # refers to inner x
}
```

```yaml
x: 1
inner:
  x: 2
  y: 2
```

> **Warning:** Be careful with self-reference. Writing `name: name`
> inside a block is an error (`binding 'name' refers to itself`),
> because the declaration `name` refers to itself. This is true regardless of
> whether `name` is defined in an outer scope.

## Key Concepts

- **Blocks** are ordered collections of named values (like JSON
  objects or YAML mappings)
- **Property declarations** bind a name to a value
- **Function declarations** bind a name to a function (not rendered in
  output)
- **A pattern** in place of a name declares a name for each part of a
  value
- **Operator declarations** define custom infix, prefix, or postfix
  operators
- **Metadata** annotations control export, documentation, and other
  special behaviour
- The top-level file is a unit: an implicit block without braces
