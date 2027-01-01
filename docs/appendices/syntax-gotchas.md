# Syntax Gotchas

<!-- description: Common pitfalls including operator precedence issues, absence of lambda syntax, and single-quote identifier behaviour -->

This document records unintuitive consequences of Eucalypt's syntax
design decisions that can lead to subtle bugs or confusion.

## Operator Precedence Issues

Eucalypt's catenation (juxtaposition) operator has **very low
precedence (20)** — lower than all arithmetic, comparison and logical
operators. This means infix operators bind more tightly than
catenation, which can produce surprising parses.

Only `=>` (15), `@` (10), and the metadata and assertion operators (5) bind
more loosely. The [Operator Precedence
Table](../reference/prelude/operators.md) lists every operator.

### Field Access vs Catenation

**Problem**: The lookup operator (`.`) has higher precedence (90) than
catenation (precedence 20), which can lead to unexpected parsing.

**Gotcha**: Writing `objects head.id` groups `head.id` into one unit
first, and *that unit* — not `objects` — is what gets applied. It is
parsed as `head.id(objects)`, rather than `(objects head).id`.

**Example**:
```eu,fails
objects: range(0, 5) map{ id: • }
result: objects head.id  # Parsed as: head.id(objects)
```

```text
warning: field 'id' read from a value that is not a block
...
error: cannot look up a key on a function value
...
```

Correct syntax requires parentheses:

```eu
objects: range(0, 5) map{ id: • }
result: (objects head).id  # => 0
```

Both messages point at `head`.

**Solution**: Always use parentheses to group the expression you want to
access fields from:
- Use `(expression).field` instead of `expression target.field`
- Be explicit about precedence when combining catenation with field access

The `↑` (head) prefix operator (precedence 95) binds even tighter than
`.` (90), so it has the same gotcha one level up: `↑xs.id` means
`(↑xs).id`, not `↑(xs.id)`.

### Arithmetic After a Pipeline

**Problem**: Infix operators like `+`, `-`, `*` have higher precedence
than catenation. When an infix operator follows a pipeline (catenation
chain), it binds to the last function in the chain, not to the result
of the whole pipeline.

**Gotcha**: Infix operators bind tighter than catenation, so
`xs foldl(+, 0) + 1` means `xs (foldl(+, 0) + 1)`, which is not
`(xs foldl(+, 0)) + 1`. The `+` is applied to the partial application
`foldl(+, 0)`, which is a type error, and the result is then applied to
`xs`.

**Example**:
<!-- doctest setup
xs: [1, 2, 3]
-->
```eu,fails
# WRONG — fails at runtime:
n: xs foldl(+, 0) + 1        # Means: xs (foldl(+, 0) + 1)
```

```text
...
error[EU-EVAL-TYPE]: type mismatch: expected number, found a function
...
  = note: 'xs foldl(+, 0) + 1' was read as 'xs (foldl(+, 0) + 1)'; parenthesise the pipeline: '(xs foldl(+, 0)) + 1'
...
```

Use parentheses, or split it into two bindings:

```eu
n: (xs foldl(+, 0)) + 1  # => 7

m: xs foldl(+, 0)
total: m + 1  # => 7
```

**Error Messages**: the error is raised at the operator — `type mismatch:
expected number, found a function` when it receives the partial
application, or `tried to call the number … as a function`, naming the
number, when its result is called with the pipeline. Either way it carries a
note stating the parse, as here.

The note is shown only when the step's function is likely to be what the
operator received: not when the step starts with a literal (`xs 1 + 2`),
and not when an operator on the way took a right operand that may itself
be a function, such as a call (`xs 1 + nth(0)`, `xs nth(0) = (k + 1)`).
Parenthesising the pipeline would fix nothing there.

The note appears only when the operator expression was written without
parentheses as a pipeline step. Inside an expression-anaphor lambda, such
as `map(_ nth(0) = 1)`, it states the parse but suggests no parentheses:
`(_ nth(0))` would make the parentheses the anaphor's scope.

**Rule of thumb**: If a pipeline result feeds into an infix operator,
always use parentheses around the pipeline or bind it to a name first.

### `=` Compares, `:` Declares

**Problem**: `=` is the equality operator. `total = 3` declares nothing, and
what it does depends on where it is:

```eu,warns,file=equals.eu
xs: [1, 2, 3]

n: count = 3     # false: `count` is a function, and is no number

settings: {
  xs = 4         # metadata of the block, which has no `xs`
  depth: 2
}
```

```console
$ eu equals.eu
warning: 'count' is a function, so comparing it with a number is always false
  ┌─ equals.eu:3:10
  │
3 │ n: count = 3     # false: `count` is a function, and is no number
  │          ^
  │
  = '=' compares; to declare 'count', write 'count: …'
  = '=' binds more tightly than a pipeline; to compare a result of 'count', use parentheses, as in '(x count) = …'

warning: 'xs = …' declares nothing: at the start of a block it is taken as metadata
  ┌─ equals.eu:6:6
  │
6 │   xs = 4         # metadata of the block, which has no `xs`
  │      ^
  │
  = '=' compares; to declare 'xs', write 'xs: …'

---
xs:
  - 1
  - 2
  - 3
n: false
settings:
  depth: 2
```

After another declaration, `xs = 4` is the end of that declaration's value,
because a declaration may run over several lines. Where the name is defined
nowhere, `total = 3` is an error.

**Rule**: Write `name: value` to declare. To compare the result of a pipeline,
put it in parentheses: `(xs count) = 3`.

## Anaphora and Function Syntax

### Lambda Syntax Does Not Exist

**Problem**: Eucalypt does **not** have lambda expressions or arrow
functions. There is no syntax for anonymous multi-parameter functions.

**Gotcha**: `->` is a **prefix operator**: `-> k` is `const(k)`, a
function that ignores its argument and returns `k`. After another
expression it is therefore a pipeline step: `5 -> 6` means `5 (-> 6)` and
gives `6`. Writing `x -> x + 1` does not create a function of `x`: it looks
up an existing `x`, discards it, and gives `x + 1`. With no `x` in scope it
is the error `unresolved variable 'x'`.

**Invalid Examples**:
<!-- notest: none of it is eucalypt -->
```eu,notest
# NONE of these create functions in Eucalypt:
map(\x -> x + 1)     # Invalid syntax
map(|x| x + 1)       # Invalid syntax
map(fn(x) => x + 1)  # Invalid syntax
filter(x -> x > 0)   # -> makes a const function, not a lambda!
```

**Correct Approach**: Use sections, anaphora (`_`, `_0`, `_1`), named
functions, or partial application:
```eu
# Operator sections (preferred for simple cases):
[1, 2] map(+ 1)         # => [2, 3]
[1, 2] map(^ 2)         # => [1, 4]
[-1, 2] filter(> 0)     # => [2]

# Identity anaphor — passes an identity function:
[1, 2] map(_)           # => [1, 2]

# Anaphora in expressions:
[1, 2] map(_ + 1)       # => [2, 3]
[-1, 2] filter(_ > 0)   # => [2]

# Multiple `_` — each is a separate parameter:
f: (_ * _)
f(3, 4)                 # => 12

# Numbered anaphora for same-param reuse:
sq: (_0 * _0)
sq(5)                   # => 25

# Using named function + partial application:
add-one(x): x + 1
[1, 2] map(add-one)     # => [2, 3]

# For multi-parameter needs, define a named helper:
has-y(y, h): first(h) = y
[[1, :a], [2, :b]] filter(has-y(2))   # => [[2, :b]]
```

**Important**: Each `_` introduces a **separate** parameter. `_ * _`
is a 2-arg function (like `(_0 * _1)`), not `(_0 * _0)`. Use numbered
anaphora `_0 * _0` when you need to reference the same parameter twice.

**A lone `_` (or `_0`) inside a call is the identity function**: the
argument's scope ends at the parentheses or comma round it, so `xs nth(_)`
passes `nth` the identity function, not an index. (A lone `_1` or `_2` is
not the identity: it is a function of two or three parameters returning
its last, but it is still a function, not a value.) When a function then arrives
where a value was wanted, the error carries a note stating it:

<!-- notest: one line of a message -->
```text,notest
note: in 'nth(_)', '_' is the whole argument, so the argument is the identity function: an expression anaphor's scope ends at the parentheses round it
```

**Reference**: See [Anaphora](../guide/anaphora.md) for detailed
explanation of anaphora usage.

### Anaphor Scoping: Parens Are Opaque

**Problem**: Parentheses create an anaphor scope boundary. Anaphors
inside parens form a lambda at the paren level, not at the enclosing
expression.

**Scoping rules**:

1. **Parens are opaque by default** — anaphors inside parens create a
   lambda scoped to that paren group. This applies to both `_` and
   `_0`/`_1`.

2. **Subsumption** — if the enclosing expression already has direct
   anaphors, inner paren groups become transparent (their anaphors
   join the outer scope).

3. **ArgTuples follow the same rules** — function call arguments are
   opaque unless subsumed by an outer anaphoric scope.

4. **Sections are always closed** — only explicit anaphora (`_`,
   `_0`) subsume. A section's implied gap (`(+ 1)`, `xs ‖`) is bound
   at its own parentheses, argument or declaration, wherever it sits:
   it never becomes a parameter of an enclosing lambda, and paren
   groups inside a section are opaque as usual.

**Examples**:
<!-- doctest setup
tag(x): x
xs: [1]
-->
```eu
# Parens opaque — paren group forms its own lambda:
(_ + 1)               # λ(a). a + 1
(_ * _)               # λ(a, b). a * b
(_ = :quux) ∘ tag     # (λ(a). a = :quux) ∘ tag  ✓ composition works

# Without parens — whole expression is the lambda body:
_ + 1                 # λ(a). a + 1   (same result here)
_ * _                 # λ(a, b). a * b

# Without parens it is one lambda, though not an average:
_0 + _1 / 2           # λ(a, b). a + b/2  — note: b is halved, not sum

# Subsumption: outer _ makes inner (_ * _) transparent:
_ + (_ * _)           # λ(a, b, c). a + (b * c)  ✓

# ArgTuple opaque by default:
map(_ + 1)            # map(λ(a). a + 1)   ✓
filter(_ > 0)         # filter(λ(a). a > 0)  ✓

# ArgTuple subsumed when outer has anaphors:
_0 * (_1 + 2)         # λ(a, b). a * (b + 2)  ✓

# Sections are closed, inside another section or an explicit lambda:
[1, (+ 1)] ‖          # λ(r). [1, λ(a). a + 1] ‖ r  ✓
_ map(+ 1)            # λ(xs). xs map(λ(a). a + 1)  ✓
```

**Common mistake**: Expecting `(_0 + _1) / 2` to be a 2-argument
averaging function. Under the opaque parens model, `(_0 + _1)` forms
its own lambda and `/ 2` tries to divide that lambda by 2 — a type
error. Use a named helper instead:
```eu
avg2(a, b): (a + b) / 2
zip-with(avg2, [1, 2], [3, 4])  # => [2, 3]
```

**Expanding scope with subsumption**: The subsumption rule can be
exploited to make the outer expression anaphoric, causing inner paren
groups to become transparent.  A common idiom is to place a direct
anaphor — such as a not-nil check `_0✓` — at the outer level:

```eu
# _0✓ makes the whole expression anaphoric in _0,
# so _0 inside count(_0) is subsumed — both refer to the same parameter.
long?: _0✓ && count(_0) >= 4    # λ(a). a != null && count(a) >= 4
long?([1, 2, 3, 4])             # => true
```

Without the outer `_0✓`, the `_0` inside `count(_0)` would form a
separate lambda at the ArgTuple level, and the outer `&&` would see a
function value rather than a boolean.  The not-nil postfix `✓` is
often the most natural way to introduce the outer anaphor when you
want to also guard against null.

### A Bare Numeral in Interpolation Braces Is an Anaphor Index

**Problem**: Inside a string, `{...}` is interpolation, and a **bare
number** in the braces — `"{42}"` — is not the literal text `42`. It is
**numbered string anaphora**: `{0}`, `{1}`, `{2}`, … refer to the 1st,
2nd, 3rd positional argument of the string-as-a-function. So `{42}` makes
the string a **function of 43 arguments**, referencing the 43rd.

**Gotcha**: This is silent. A string with a bare-numeral brace becomes a
function value, and functions are not rendered — so the whole binding just
vanishes from the output with no error:

```eu
answer: "the answer is {42}"   # answer is now a 43-arg function
other: 1
```

```yaml
other: 1
```

`answer` produced no output at all. Forcing the value turns the silence into
an error instead:

```console,fails
$ eu -e '"{42}"'
error: this partial application supplies 1 and leaves 42 of 43 arguments, but the limit is 16 of each
...
```

**Fixes**:

```eu
# Literal braces — double them
answer: "the answer is {{42}}"

# Interpolate the number 42 — bind it to a name first
n: 42
answer-n: "the answer is {n}"
```

```yaml
answer: "the answer is {42}"
n: 42
answer-n: the answer is 42
```

**Rule**: a number inside interpolation braces is always an anaphor index,
never a literal. Use `{{` `}}` for literal braces, and interpolate values
through named bindings (`{name}`) or a format specifier (`{value:%d}`),
never a bare numeral. Small indices bite the same way — `"{0}"` is a
one-argument function, not the digit zero.

## Metadata vs Comments

### Backtick Is Metadata, Not a Comment

**Problem**: The backtick (`` ` ``) attaches metadata to the **next**
declaration. It is not a comment syntax.

**Gotcha**: Writing `` ` "some text" `` with no declaration following
it causes a parse error, often reported at an unexpected location
(e.g., line 1).

**Example**:
```eu,fails
config: {
  port: 80
  ` "This is not a comment"
}
```

```text
error: empty expression where a value was expected
  ┌─ example.eu:3:3
  │
3 │   ` "This is not a comment"
  │   ^
  │   │
  │   missing ':' after declaration head
  │   malformed declaration head
```

Use `#` for comments, and attach metadata to a declaration:

```eu
# This is a comment

` "Documentation for my-fn"
my-fn(x): x + 1
```

**Rule**: Use `#` for comments. Only use `` ` `` when you intend to
attach metadata to the immediately following declaration.

## Single Quote Identifiers

### Single Quotes Are Not String Delimiters

**Problem**: Single quotes (`'`) in Eucalypt are used to create
identifiers, not strings.

**Gotcha**: Coming from languages where single quotes delimit strings,
developers might expect `'text'` to be a string literal.

**Key Rules**:
- Single quotes create **normal identifiers** that can contain any characters
- The identifier name is the content *between* the quotes (quotes are stripped)
- This is the only use of single quotes in Eucalypt
- String literals use double quotes (`"`) only

**Examples**:
```eu
# Single quotes create identifiers (variable names):
'my-file.txt': "content"     # Creates identifier: my-file.txt
home: {
  '.bashrc': false           # Creates identifier: .bashrc
  '.emacs.d': false          # Creates identifier: .emacs.d
  'notes.txt': true          # Creates identifier: notes.txt
}

# Access using lookup:
z: home.'notes.txt'          # => true

# NOT string literals: this compares two references to a variable
hello: 1
same: ('hello' = hello)      # => true
```

## Hyphens and Digits Are Identifier Characters — `x-2` Is One Name

**Problem**: Eucalypt identifiers are kebab-case: after its first
character, a name may contain hyphens, digits and `*`, among others
([the full rule](../reference/operators-and-identifiers.md#which-characters-make-a-name)).
So `x-2` is not `x - 2` — it lexes as a **single identifier**
named `x-2`:

```eu,fails
x: 10
r: x-2        # r is not 8 — 'x-2' is one name
```

```text
error: unresolved variable 'x-2'
...
```

**Gotcha**: this is asymmetric with the other arithmetic operators,
because `+`, `/`, `<`, `>`, `=` and friends are **not** identifier
characters, but `-` and `*` **are**:

```eu
x: 10
x-1: "one name"
x*2: "also one name"

x+1        # => 11
x-1        # => "one name"
x*2        # => "also one name"
```

Leading digits also disambiguate — a name cannot start with a digit, so
`2-x` is `2 - x`, while `x-2` is one name. And a
space after the hyphen forces the operator reading, but a space *before*
it makes the `-2` a negative literal in catenation position:

```eu
x: 10
2-x        # => -8
x - 2      # => 8
```

```eu,fails
x: 10
r: x -2
```

```text
error: tried to call the number -2 as a function
...
```

**Rule**: put spaces around `-` (and `*`) whenever you mean the arithmetic
operator next to a name: write `x - 2`, never `x-2`. This bites hardest
right after another operator, where the eye reads arithmetic but the lexer
reads a name: `n * x-2` is `n * (x-2)` with `x-2` unresolved; you want
`n * x - 2`.

## Division Operators

### `/` Is Floor Division

**Problem**: The `/` operator performs **floor division** (integer
division), not precise division.

**Gotcha**: `7 / 2` evaluates to `3`, not `3.5`.

**Example**:
```eu
7 / 2    # => 3
7 ÷ 2    # => 3.5
```

**Rule**: Use `÷` for exact/precise division. Use `/` only when you
want integer (floor) division.

## Cons Patterns vs Normal Lists

The `[h : t]` cons pattern is only valid as a **function parameter** or as the
**head of a declaration**. In a list literal the colon is an error:

```eu
# Valid — cons pattern in a function parameter
list-head([h : t]): h
list-head([1, 2])   # => 1

# Valid — cons pattern as the head of a declaration
[one : others]: [1, 2, 3]
```

```eu,fails
bad: [1 : [2, 3]]
```

```text
error: a list cannot contain ':'
...
```

In expression context, use the `‖` cons operator (precedence 55) or the
`cons` prelude function:

```eu
xs: [1, 2, 3]
first: xs head         # => 1
rest: xs tail          # => [2, 3]
built: 1 ‖ [2, 3]     # => [1, 2, 3]
also: cons(1, [2, 3])  # => [1, 2, 3]
```

## Block-Dot Lookup Applies to Any Block Literal

The generalised lookup syntax `{...}.field` and `{...}.(expr)` works on any
block literal, not only IO monadic blocks.  The dot binds the lookup to the
block immediately to its left:

```eu
# Field lookup on a plain block
{ x: 1, y: 2 }.x          # => 1

# Parenthesised expression scoped over the block's bindings
{ x: 1, y: 2 }.(x + y)    # => 3
```

The same syntax is used for the return expression of an IO monadic block:

```eu,io
{ :io r: io.shell("echo hello") }.(r.stdout)
{ :io r: io.shell("echo hello") }.r
```

**Precedence**: `.` binds tightly (precedence 90), so the lookup attaches to
the block literal, not to the result of any surrounding expression.  Use
parentheses when you need to apply a lookup to a computed value:

<!-- doctest setup
list: [{ name: "a" }]
-->
```eu
# `list head.name` is parsed as `list (head.name)`, which is not wanted
(list head).name  # => "a"
```

**IO monadic block desugaring**: `{ :io r: cmd }.(expr)` desugars to
`io.bind(cmd, lambda(r). io.return(expr))`.  The `.()` return expression is
part of the general block-dot syntax, not IO-specific.

**Bare-expression files**: A `.eu` file containing only a block-dot
expression (no outer `key:` declaration) is supported when the expression
starts with a block literal `{...}`:

```eu,io
# This works as a standalone .eu file:
{ :io r: io.shell("echo hello") }.(r.stdout)
```

## Block Field Names Shadow Outer Bindings — `{x: x}` Is Always Self-Reference

**Problem**: Every declaration inside a block literal introduces a new binding
that is visible to all other expressions in that block, including its own
right-hand side.  The name on the left of `:` immediately shadows any outer
binding with the same name, so `{x: x}` does **not** copy an outer `x` into the
block — it creates a self-referential binding that refers to itself:

```eu,fails
# WRONG — cmd refers to itself, not the function parameter
shell-spec(cmd): {:io-shell cmd: cmd, timeout: 30}
```

```text
error: binding 'cmd' refers to itself — this will always diverge
...
```

**Why it bites functions**: When a function parameter has the same name as a
block field you want to populate, the RHS expression sees the block's own
binding rather than the parameter.

**Fix**: Use a different name for the function parameter so it is not shadowed:

```eu
# Correct: parameter c is not shadowed by the block field cmd
shell-spec(c): {:io-shell cmd: c, timeout: 30}
```

**Rule**: Never write `{key: key}` expecting it to read an outer binding named
`key`.  If you need a block field to hold a value from an outer scope, the outer
name and the field name must differ.

## A Name Is Given Once in Each Block, Parameter List and Monadic Block

**Problem**: `{ a: 1 a: 2 }`, `f(x, x): x` and `{ :let a: 1 a: a + 1 }` are
errors. A name in one literal stands for one value, so a repeat is a mistake
that would hide one of them.

**Solution**: merge to replace a value (`{ a: 1 } << { a: 2 }`), and give each
step of a monadic block its own name. `_` may be repeated as a parameter, or as
the name of a step whose result is not used:

```eu
second(_, x, _): x
stepped: { :let a: 1 b: a + 1 _: b }.(a + b) //=> 3
```

A step of a monadic block cannot have parameters: define the function outside
the block, or bind the name to a function value (`f: (_ + 1)`).

**Reference**: [One value for each key](../guide/blocks-and-declarations.md) and
[Monadic blocks](../guide/monads.md)

---

## Sequential Bindings: Use `:let` Blocks, Not `let … in`

Eucalypt has no `let … in` expression syntax (as in Haskell or Standard ML).
Writing `result: let x: 1 in x + 2` fails before anything runs, with
`unresolved variable 'in'`: `let` is a prelude value (the identity monad) and
`in` is not defined.

An ordinary block is often enough, because its bindings can refer to each
other: `{ x: 1  y: x + 2 }.y` is `3`. A **`:let` block** binds in sequence, so
each right-hand side sees only what came before:

```eu
result: {
  :let x: 1
  y: x + 2
}.y
```

What `:let` adds is that a binding may **reuse a name from the enclosing
scope** — the one case where `name: name …` is not self-reference — because
its right-hand side is evaluated in the outer scope, before the new binding
takes effect:

```eu
normalise(xs): { :let xs: xs map(_ + 1) }.xs
shifted: normalise([1, 2, 3])   # => [2, 3, 4]
```

This is the idiom to reach for when an ordinary `{ name: name … }` would
self-reference — common when a renderer maps over a parameter it would rather
keep calling by its own name.

## Multiple Imports Go in One Metadata Block

A file has one unit metadata expression — whatever comes before its first
declaration. If you need multiple imports, list them in that
single block. Do NOT write separate blocks for each import.

```eu
# WRONG — two blocks side by side are a catenation, not a metadata block
{ import: "state.eu" }
{ import: "lens.eu" }

# RIGHT — one metadata block with a list of imports
{ import: ["state.eu", "lens.eu"] }

# RIGHT — one block with imports and other metadata
{ import: ["state.eu", "lens.eu"]
  doc: "My module" }
```

The wrong pattern is legal, and that is the trap. Everything before the
first declaration is the unit's metadata, and here that is a catenation of
two blocks rather than one block. `eu` finds no keys to act on, so
**neither** block does its job: names from both files are unresolved, and
a `requires:` or `types:` in either is not applied. `eu` warns that there is
more than one block. (The files are still loaded, so a missing one is an
error.)

The same goes for any other expression at the start of a file or block.
`count = 3` above the first declaration is read as metadata, with a warning
(see [`=` Compares, `:` Declares](#-compares--declares)).
A file that holds only `[1, 2] map(inc)` is `{}`, also with a warning: name
the result (`result: [1, 2] map(inc)`) or use `eu -e`.

## Writing Types in Annotations

### Use `s"…"` for a Type

Write the value of `type:`, and of each alias in `types:`, as an `s"…"`
string. Braces in it belong to the type, so a record is written as it
reads:

```eu
{ types: { Person: s"{name: string, age: number, ..}" } }

` { type: s"Person -> string" }
greet(p): "Hello, {p.name}!"

` { type: s"{..r} -> {..r}" }
pass-through(x): x
```

A plain `"…"` string also works, but there `{` starts an interpolation:

```eu,fails
# WRONG — the braces start an interpolation
` { type: "{name: string, ..} -> string" }
greet(p): "Hello, {p.name}!"
```

```text
...
error: unresolved variable 'string, ..'
...
```

You may see such types with doubled braces, `"{{name: string, ..}} ->
string"`. That is the same type.

### Literal Types in Annotations

Two things to remember when a `type:` annotation contains literal types:

- **Literal string types need c-string escapes for the quotes** —
  `c"\"block\" | \"log\""`. A plain `"..."` string does not process `\"`.
  An `s"…"` string cannot hold quotes at all.
  (Literal *symbol* types like `:block` have no quotes, so `s"…"` is
  fine.)
- **Mind `|`/`->` precedence** — `->` binds tighter, so a disjunction in
  argument position needs brackets: `(:block | :log) -> bool`, not
  `:block | :log -> bool` (which is an overloaded-function type). Naming
  the union in a `types:` alias avoids the question.

## The `!` Asserted-Type Prefix

A `type:` (or `types:`) annotation string that begins with `!` is an
**asserted** annotation: the checker **trusts it without verifying the
body**. The `!` is stripped and the remainder parsed as the type; the
declaration is simply taken to have that type, whatever its right-hand
side actually is.

**Why it exists**: it lets you hand the checker a type it could not (or
should not) infer — for example a **closed** record shape so that
`lookup(:key, …)` resolves precisely, where the inferred open shape would
not warn on a key typo. This is the `!{{…}}` you may see in the
[Type Checking Reference](../reference/type-checking.md).

An `s"…"` string rejects the `!`, so an asserted type is written in a plain
string, with record braces doubled:

```eu,fails
` { type: "!{{name: string, age: number}}" }
person: { name: "Alice", age: 30 }

name: person lookup(:naem)
```

```text
warning: unknown record key :naem
...
```

**Gotcha**: because the body is not checked, an asserted annotation
**silences a genuine mismatch**. A plain annotation catches it; adding `!`
makes the warning disappear:

```eu,file=plain.eu,warns
# Plain annotation — the checker verifies the body and WARNS:
` { type: s"number" }
x: "hello"
```

```eu,file=asserted.eu
# Asserted — the checker trusts the annotation and stays SILENT:
` { type: "!number" }
x: "hello"
```

```console
$ eu check plain.eu
warning: expression type does not match annotation
  ┌─ plain.eu:3:1
  │
3 │ x: "hello"
  │ ^^^^^^^^^^ expected number, found "hello"

$ eu check asserted.eu
```

**Rule**: reach for `!` only to *supply* a type the checker cannot verify
for itself, never to quiet a warning you have not understood — an asserted
type is a promise the checker will believe and propagate to every use
site, so a wrong one hides the mistake and misleads everything downstream.

## Flow-Sensitive Narrowing and User-Defined Branchers

### `=>` (Clause) vs `//=>` (Assertion)

The `=>` / `⇒` operator (precedence 15) builds a `cond` clause
(`condition => result`).  It looks similar to the assertion meta-operator
`//=>` (precedence 5) but has a completely different purpose:

```eu
x: 5

# CLAUSE — builds a cond branch; the last element is the default
sign: cond[x > 0 => "positive", "non-positive"]

# ASSERTION — checks the expression equals the RHS and passes it through
checked: sign //=> "positive"
```

`//=>` goes after the expression it checks, not inside block metadata.
See [Testing](../guide/testing.md#inline-assertions).

Mixing these up produces confusing type or parse errors.

### Non-Structural Brancher Wrappers Disable Narrowing

Flow-sensitive narrowing only applies when the checker can verify that
a user function is a **structural pass-through** of `if` — i.e. its
body is exactly `if(condition, true-branch, false-branch)` with
arguments forwarded in order.  A wrapper that ignores one branch, reorders
arguments, or adds logic is treated as an opaque function:

```eu
# STRUCTURAL — recognised as If-shaped; narrowing fires
my-if(c, t, f): if(c, t, f)

` { type: s"(number | string) → number" }
safe-add(x): my-if(x number?, x + 1, 0)
```

```eu,warns
# NON-STRUCTURAL — not a brancher; narrowing does NOT fire
always-true(c, t, _f): t

` { type: s"(number | string) → number" }
safe2(x): always-true(x number?, x + 1, 0)
```

```text
warning: type mismatch calling '+': no matching overload
...
```

The second example warns because `x` keeps its declared type,
`number | string`, throughout the body: `always-true` does evaluate `x + 1`
when `x` is a string.

## `head` on an Empty List Produces a Type Warning

The type checker tracks list emptiness.  `[]` synthesises as `List(Never)`,
which means `head []` is flagged as a potential error:

```eu,fails
# WARNING — [] is List(Never); head on an empty list
bad: [] head
```

```text
warning: head of empty list
...
```

```eu
# OK — non-empty literal is Tuple([number]); head gives number
ok: [42] head  # => 42
```

To use `head` safely on a list of unknown size, guard with `nil?`:

```eu
` { type: s"[number] → number" }
safe-head(xs): if(xs nil?, 0, xs head)   # xs is NonEmpty([number]) in the false branch
```

Or annotate the input as `NonEmpty([T])` when the caller guarantees
non-emptiness.

## `:suppress` Leaks Through References

`` ` :suppress `` hides a binding from output, but the flag travels with
the binding's **value**. Reference that value somewhere else and the field
it lands in silently disappears too.

```eu
# WRONG — log4j is suppressed, so the @id field it feeds is dropped
` :suppress
log4j: "pkg:maven/log4j-core@2.17.1"

entry: { '@id': log4j }
```

```yaml
entry: {}
```

Suppress a **block** rather than a value you reference; members looked up
out of it are clean:

```eu
` :suppress
purls: { log4j: "pkg:maven/log4j-core@2.17.1" }

entry: { '@id': purls.log4j }
```

```yaml
entry:
  "@id": "pkg:maven/log4j-core@2.17.1"
```

**Rule**: only `` ` :suppress `` a binding you don't reference elsewhere; to
hide values you *do* reference, group them in a block and suppress that.

---

## Idiot Bracket Gotchas

### Single-Item Idiot Brackets Still Pass a List

Idiot brackets always collect their contents into a **list** before
calling the function, even when there is only one item:

```eu
⟦ xs ⟧: xs        # xs is always a list

# Calls ⟦⟧([42]), not ⟦⟧(42)
single: ⟦ 42 ⟧   # => [42]
```

If you expect a scalar, extract the head or use a named parameter with
destructuring:

```eu
# Extract the head to use a single item as a scalar
⌈ [x] ⌉: x ceiling   # destructure the single element
⌈ 3.7 ⌉              # => 4
```

The prelude `⌈⌉` and `⌊⌋` bracket pairs do this automatically:
they destructure `[x]` so `⌈3.7⌉` works as expected.

### A Block Pattern Cannot Be the Bracket Parameter

Because the argument is always a list, a block pattern as the whole
parameter can never match, and `⟦{m}⟧: …` is reported as an error
("a block in a bracket pair declaration head must be empty"). An empty block,
`⟦{}⟧: { :monad … }`, is reserved for declaring a monadic bracket pair.
To destructure a single block item, put the block pattern in a list
pattern:

```eu
⟦ [{m}] ⟧: m
⟦ {m: 1} ⟧   # => 1
```

### Catenation Separates Items, Operators Don't

Items inside idiot brackets are separated where a pipeline would have a
catenation. Operators bind more tightly than that, so an operator
expression is one item without parentheses:

```eu
⟦ xs ⟧: xs

x: 1
⟦ 1 + 2 3 * 4 ⟧     # => [3, 12]
⟦ x + 1 ⟧           # => [2]
```

A pipeline is split into its steps, so parenthesise one that should be a
single item:

```eu
⟦ xs ⟧: xs count

⟦ [3, 4] count 5 ⟧     # => 3
⟦ ([3, 4] count) 5 ⟧   # => 2
```

### Juxtaposed Call After a Bracket Expression

A bracket expression can be followed immediately by `[args]` or
`{block}` to call the result with a further argument. This is valid
syntax, but be aware that the `[...]` is **not** parsed as list syntax
here — it is a juxtaposed call with a list argument:

```eu
⟦ [f] ⟧: f ∘ reverse

⟦ head ⟧[1, 2, 3]    # => 3
```

---

## Monad Bracket Restrictions

### Empty Monad Brackets Are an Error

A monadic block needs at least one declaration to bind. An empty one is the
error `monadic block must contain at least one declaration`, and an empty
bracket pair is the error `empty expression where a value was expected`:

```eu,fails
result: { :io }.42
```

```text
error: monadic block must contain at least one declaration
...
```

With at least one declaration it is correct:

```eu,io
{ :io r: io.return(42) }.r  # => 42
```

---

## Patterns as Declaration Heads

### One Space Decides: `f[k, v]:` or `f [k, v]:`

`f[k, v]: e`, with no space, defines a function `f` that takes a list apart.
`f [k, v]: e`, with one, declares `k` and `v`, and the `f` belongs to whatever
comes before. Both are valid, so a space too many or too few is not reported
as such:

```eu
sum-pair[k, v]: k + v
total: sum-pair[1, 2]        # => 3

scale: 10 [k, v]: [1, 2]     # three declarations: scale, k and v
```

Put a pattern on a line of its own, or after a comma, so that it is plain which
one you mean:

```eu
scale: 10
[k, v]: [1, 2]
```

A function body that ends in a name is where this bites: in
`{ a: b [c, d]: e }` the body of `a` is `b`, and in `{ a: b[c, d]: e }` a
function `b` is defined, and `a` is an error for want of a value.

### The Names Are in Scope in the Value

`{x y}: f(x)` does not take `x` from outside. As with
[`{x: x}`](#block-field-names-shadow-outer-bindings--x-x-is-always-self-reference),
the names that a declaration declares are visible in its own value, so this `x`
is the one being declared, and using it goes round for ever:

```eu,fails
# WRONG — x is the result, not the parameter
step({ x y }): { {x y}: { x: x + 1, y: y } }
moved: step({ x: 1, y: 2 })
```

Give the outer value a name that the pattern does not declare:

```eu
step(p): { {x y}: { x: p.x + 1, y: p.y } }
moved: step({ x: 1, y: 2 })     # => { x: 2, y: 2 }
```

Steps of a monadic block are different: `{ :let x: 1 {y}: { y: x } }` reads the
`x` of the step before, as each step sees only what came earlier.

---

## Block Pattern Gotchas

### A Shorthand Field After a Rename Needs a Comma

In a block pattern, as in a block literal, a declaration's body runs
until the next comma or declaration. Without a comma, a shorthand field
written after a rename becomes part of the rename's body:

```eu,fails
# WRONG — the body of `y` is `height x`, which is not a pattern
describe{y: height x}: "x={x} h={height}"
```

```text
error: block pattern field 'y' does not bind a name, list or block pattern
...
```

A comma ends the rename:

```eu
describe{y: height, x}: "x={x} h={height}"
describe{x: 1 y: 2}  # => "x=1 h=2"
```

Before the first declaration, commas between shorthand fields are
optional (`{x y}` and `{x, y}` are the same).

### A Field Body That Is Not a Pattern Is an Error

The body of a `field: pattern` declaration must be a name, a list
pattern or a block pattern. Any other body (`height x`, `3`, `[1, b]`,
`[]`, an operator name) is reported as "block pattern field 'y' does
not bind a name, list or block pattern", located at the body. The
usual cause is a missing comma, as above: `f{y: height x}` is an error,
and `f{y: height, x}` binds `height` and `x`.

### Stray Content in a Block Pattern Is an Error

Outside field bodies, a block pattern holds only shorthand names and
`field: pattern` declarations. A literal or other expression among the
shorthand names (`f{3, k: kk}`, `f{k: kk, 3}`) or a function or
operator declaration (`f{k: kk, g(x): x}`) is reported as "unexpected
content in block pattern".
