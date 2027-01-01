# Operators

<!-- description: Custom binary/prefix/postfix operators, precedence, associativity, assertion operators, metadata operator, deep merge, and functor map -->

In this chapter you will learn:

- How to define custom nullary, binary, prefix, and postfix operators
- How precedence and associativity work
- How to control operator behaviour with metadata
- The built-in operators provided by the prelude

## Defining Binary Operators

A binary operator is declared by writing the operand names and the
operator symbol in parentheses:

```eu
(x <+> y): x + y + 1

result: 3 <+> 4
```

```yaml
result: 8
```

Operator names use symbolic characters: `+`, `-`, `*`, `/`, `<`, `>`,
`|`, `&`, `!`, `@`, `#`, `~`, `^`, and any Unicode symbol or
punctuation characters.

## Nullary Operators

A nullary operator takes no operands — it is a constant written as a
symbol:

```eu
(∅): '__SET.EMPTY'
result: ∅ set.to-list
```

```yaml
∅: []
result: []
```

Unlike prefix/postfix/binary operator declarations, a nullary
declaration has no parameter list — structurally it is a property
declaration, so (unlike a function) it *is* rendered in the output.

The empty set `∅` is the only nullary operator in the standard prelude,
but you can define your own:

```eu
(★): 42
answer: ★
```

## Prefix and Postfix Operators

Prefix operators have the operator before the operand:

```eu
(¬ x): not(x)
result: ¬ true
```

```yaml
result: false
```

Postfix operators have the operator after the operand:

```eu
(x !!): x * x
result: 5 !!
```

```yaml
result: 25
```

## Precedence

Without precedence rules, operator expressions would be ambiguous. In
eucalypt, precedence determines which operators bind more tightly.

Each operator has a number, its precedence. The
[Operator Precedence Table](../reference/prelude/operators.md) lists them
all. Higher numbers bind more tightly:

```sh
eu -e '1 + 2 * 3'
```

```yaml
7
```

Because `*` (precedence 80) binds tighter than `+` (precedence 75),
this is parsed as `1 + (2 * 3)`, not `(1 + 2) * 3`.

## Associativity

When the same operator (or operators at the same precedence) appear
in sequence, associativity determines the grouping.

- **Left-associative**: `1 - 2 - 3` = `(1 - 2) - 3` = `-4`
- **Right-associative**: `a -> b -> c` = `a -> (b -> c)`

Most arithmetic and comparison operators are left-associative.

## Setting Precedence and Associativity

Use declaration metadata to control your operator's precedence and
associativity:

```eu
` { associates: :left
    precedence: :sum }
(x +++ y): x + y

` { associates: :right
    precedence: :prod }
(x *** y): x * y
```

Precedence can be specified as:
- A [named level](../reference/prelude/operators.md#precedence-levels),
  such as `:sum`, `:prod` or `:cmp`
- A numeric value: any integer (higher binds tighter)

A call or a lookup to the left of an operator is always complete first,
however tightly the operator binds: `f(x) ⊞ y` is `(f(x)) ⊞ y`, and
`a.b ⊞ y` is `(a.b) ⊞ y`. To the right, an operator above 90, or a
left-associative one at 90, takes only the name: `y ⊞ f(x)` is then
`(y ⊞ f)(x)`.

Associativity can be `:left`, `:right`, or omitted (defaults to
`:left`).

## Integer Overflow

Integers are signed 64-bit. When `+`, `-`, `*` or `^` on two such integers
gives a result outside that range, evaluation stops with a `numeric overflow` error
pointing at the operator, rather than losing precision:

```eu
a: 2 ^ 62    # 4611686018427387904, an integer
b: 2.0 ^ 63  # a float, as an operand is a float
```

```eu,fails
c: 2 ^ 63
```

```text
error: numeric overflow: result of operating on 2 and 63 is out of range
...
```

An integer written in source, or read from JSON, YAML, TOML or EDN, must
also fit in 64 bits: `99999999999999999999` is an error. Write
`99999999999999999999.0` for a float, which is rounded, or a string to keep
every digit. An integer from 2^63 to 2^64 - 1 is accepted, as an unsigned
one, except in TOML, whose largest integer is 2^63 - 1.

An integer raised to a negative integer power, such as `2 ^ (0 - 1)`, is
a float (`0.5`).

### Modular arithmetic

`mulmod(a, b, m)`, `powmod(b, e, m)` and `modinv(a, m)` work modulo `m`
without overflowing: they compute in 128 bits internally, so they are
exact for any 64-bit signed operands and moduli, where `a * b % m` would stop
with `numeric overflow` once `a * b` passes 2^63. Each returns the
residue in `[0, m)`, so negative operands are normalised:

```eu
big: mulmod(9223372036854775807, 9223372036854775806, 9223372036854775783)  # => 552
pow: powmod(3, 1000000000000, 1000000007)                                   # => 570188345
inv: modinv(3, 7)                                                           # => 5
neg: mulmod(-1, 1, 7)                                                       # => 6
```

Here `inv` is 5 because `3 * 5` is 15, which is 1 modulo 7.

The modulus must be at least 1 and the operands whole numbers: a float
such as `7.0` is read as `7`, and a fractional operand such as `2.5` is
an error; `powmod` takes
a non-negative exponent (for `b^-k`, use `powmod(modinv(b, m), k, m)`),
and `modinv(a, m)` is an error when `a` and `m` share a factor, as
`modinv(6, 9)` does.

`crt` combines congruences with the Chinese remainder theorem. It takes a
list of `[remainder, modulus]` pairs and returns the least non-negative `x`
that leaves each remainder, built on `mulmod` and `modinv`:

```eu
x: crt[[2, 3], [3, 5], [2, 7]] //=> 23
```

The moduli must be pairwise coprime, so `crt[[1, 6], [2, 9]]` is an
error even though that system has a solution, and their product must fit in
64 bits: a running product of the moduli, taken in list order, past 2^63 may stop with `numeric overflow`. Negative remainders are normalised, and `[] crt` is `0`.

## The Assertion Operators

Four of the operators provided for testing are:

### `//=` (expect equals)

Expects the left side to equal the right side at runtime, returning
`true` on success. Panics if false (or, in `eu test` mode, returns
`false` instead of panicking):

```eu
result: 2 + 2 //= 4   # result: true
```

### `//=>` (assert equals and return the value)

Like `//=` but returns the asserted *value* (not a boolean) on
success:

```eu
checked: 2 + 2 //=> 4   # checked: 4
```

### `//!` (expect true)

Expects the value on its left to be `true`, and returns `true` if it is.
Otherwise it does as `//=` does:

```eu
result: (2 > 1) //!   # result: true
```

### `//=!` (expect an error)

Expects the expression on its left to raise an error whose message contains
the string on its right, and returns `true` if it does. `""` accepts any
error. Otherwise it does as `//=` does:

```eu
result: [1, 2, 3] nth(9) //=! "out of range"   # result: true
```

[Testing](testing.md#expecting-an-error) says more about it.

These are useful for embedding tests and sanity checks in code.

## The Metadata Operator `//`

Attach metadata to any value:

```eu
tagged: 42 // { note: "the answer" }
```

The metadata can be retrieved with `meta`:

```eu,continues
note: meta(tagged).note
```

```yaml
note: the answer
```

See [Metadata](metadata.md) for more.

## The Deep Merge Operator `<<`

Deep merge combines two blocks, recursively merging nested blocks:

```eu
base: { a: { x: 1 y: 2 } b: 3 }
overlay: { a: { y: 9 z: 10 } }
result: base << overlay
```

```yaml
base:
  a:
    x: 1
    y: 2
  b: 3
overlay:
  a:
    y: 9
    z: 10
result:
  a:
    x: 1
    y: 9
    z: 10
  b: 3
```

## The Append Operator `++`

Concatenate two lists:

```sh
eu -e '[1, 2] ++ [3, 4]'
```

```yaml
- 1
- 2
- 3
- 4
```

## Dot Sections

The dot operator can be used as a section to create lookup functions:

```sh
eu -e '[{x: 1}, {x: 2}, {x: 3}] map(.x)'
```

```yaml
- 1
- 2
- 3
```

## Idiot Brackets

Eucalypt lets you define custom Unicode bracket pairs that wrap and
transform an expression. These are called *idiot brackets* (inspired
by *idiom brackets* from applicative functor notation, but they are a
general bracket overloading mechanism).

```eu
⌈ xs ⌉: xs map(_ * 2)

each-doubled: ⌈ 3 4 5 ⌉
```

```yaml
each-doubled:
  - 6
  - 8
  - 10
```

The declaration `⌈ xs ⌉: body` defines a function named `⌈⌉` that
takes one argument. Using `⌈ a b c ⌉` in an expression collects the
items into a list and calls the function with `[a, b, c]`.

Any matching Unicode bracket pair can be used:

| Open | Close | Name |
|------|-------|------|
| `⟦`  | `⟧`   | Mathematical white square brackets |
| `⟨`  | `⟩`   | Mathematical angle brackets |
| `⟪`  | `⟫`   | Mathematical double angle brackets |
| `⌈`  | `⌉`   | Ceiling brackets |
| `⌊`  | `⌋`   | Floor brackets |
| `«`  | `»`   | French guillemets |

(and several others — see the
[syntax reference](../reference/syntax.md) for the full list.)

Idiot brackets can also be given a monadic interpretation for
sequencing — see [Monads and the monad() Utility](monads.md) for
details on bracket pair definitions with `:monad` metadata.

## Key Concepts

- Operators are declared with symbolic names in parentheses:
  `(x op y):`, `(op x):`, `(x op):`
- **Precedence** controls binding strength; higher numbers bind
  tighter
- **Associativity** determines grouping for equal-precedence
  operators
- Use metadata to set `precedence` and `associates` on custom
  operators
- The prelude provides standard arithmetic, comparison, boolean, and
  utility operators
