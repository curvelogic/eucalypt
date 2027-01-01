# Operators and Identifiers

<!-- description: Normal and operator identifiers, scope rules, single-quote identifiers, and prefix operators -->

Eucalypt distinguishes two different types of identifier, *normal*
identifiers, like `x`, `y`, `α`, `א`, `ziggety-zaggety`, `zoom?`, and
*operator identifiers* like `*`, `@`, `&&`, `∧`, `∘`, `⊙⊙⊙`, `<>` and
so on.

It is entirely a matter of the component characters which category an
identifier falls into.

## Which characters make a name

A **normal identifier**:

- starts with a letter of any script, or `_`, `$`, `?` or `•`
- continues with letters and digits of any script, and `_`, `$`, `?`, `!`,
  `-` and `*`

So `x-2`, `x*2` and `done!` are each one name, and `2x` is not a name.

A name that starts with `λ` gives a warning: 0.18 will reserve `λ` there, for
lambdas. Quote the name, as in `'λ': 1`, or, if it is called with arguments,
give it another, as a quoted name cannot be followed by them. `λ` stays usable
after the first character (`fooλ`), in a symbol (`:λ`) and in a string.

An **operator identifier** is made of any of `. ! @ % ^ & * | > < / + = - ~ ;`
and `\`, and any other Unicode symbol or punctuation character that is not a
bracket or a quotation mark. `$` and `?` can appear in one, but not first. It
holds no letters, digits or `_`.

Neither can contain `:`, `,`, `"`, `'`, or brackets, which are special in
eucalypt. A `#` starts a comment and a backtick starts metadata.

Any sequence of characters at all can be treated as a normal
identifier by surrounding them in single quotes. This is the only use
of single quotes in eucalypt. This can be useful when you want to use
file paths or other external identifiers as block keys for instance:

```eu
home: {
  '.bashrc': false
  '.emacs.d': false
  'notes.txt': true
}

z: home.'notes.txt'  # => true
```

## Normal identifiers

Normal identifiers are brought into scope by declarations and can be
referred to without qualification in their own block or in more
nested blocks:

```eu
x: {
  z: 99
  foo: z //=> 99
  bar: {
    y: z //=> 99
  }
}
```

They can be accessed from within other blocks using the lookup
operator:

```eu
x: {
  z: 99
}

y: x.z //=> 99
```

They can be overridden using generalised lookup:

```eu
z: 99
y: { z: 100 }."z is {z}" //=> "z is 100"
```

They can be shadowed:

```eu
z: 99
y: { z: 100 r: z //=> 100 }
```

But beware trying to access the outer value:

```eu,fails
name: "foo"
x: { name: name }
```

```text
error: binding 'name' refers to itself — this will always diverge
...
```

Accessing shadowed values is not yet easily possible unless you can
refer to an enclosing block and use a lookup.

## Prefix operators

Some operators are defined as prefix (unary) operators rather than
infix (binary) operators. Most bind tightly to the expression that
follows. The unary minus `∸` binds more tightly than `*` and `+`, but less
tightly than `^`, so `2 * ∸ 3 + 1` is -5 and `∸ 2 ^ 2` is -4.

For example, the `↑` operator is a tight-binding prefix form of `head`:

```eu
xs: [1, 2, 3]
first: ↑xs  //=> 1
```

Because it binds tightly (precedence 95), it works naturally in
pipelines without parentheses:

```eu
xs: [[1, 2], [3, 4]]
result: xs map(↑)  # map head over list of lists
```

Other prefix operators include `!` and `¬` for boolean negation, and
`∸` for numeric negation.

## Operator identifiers

Operator identifiers are more limited than normal identifiers.

They are brought into scope by operator declarations and available
without qualification in their own block and more nested blocks:

```eu
( l -->> r): "{l} shoots arrow at {r}"

x: {
  y: 2 -->> 3 //=> "2 shoots arrow at 3"
}
```

...and can be shadowed:

```eu
(l !!! r): l + r

y: {
  (l !!! r): l - r
  z: 100 !!! 1 //=> 99
}
```

But:

- they cannot be accessed by lookup, so there is no way of forming a
  qualified name to access an operator
- they cannot be overridden by generalised lookup

## Operator Precedence Table

Operator precedence determines how operator expressions are parsed
when parentheses are omitted — higher numbers bind more tightly. The
[Operator Precedence Table](prelude/operators.md) lists every operator with
its precedence and grouping. It is generated from the prelude.

**User-defined operators** default to left-associative, precedence 50.
Set custom values via metadata:

```eu
` { associates: :right precedence: :sum }
(x +++ y): x + y
```

The [named levels](prelude/operators.md#precedence-levels), such as `:sum`,
are on the same page.
