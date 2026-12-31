# YAML Embedding

<!-- description: The eu, eu::suppress, and eu::fn YAML tags for embedding eucalypt expressions in YAML files -->

Eucalypt can be embedded in YAML files via the following tags:

- `eu`
- `eu::suppress`
- `eu::fn`

The YAML embedding is not as capable as the native Eucalypt syntax but
it is rich enough to be used for many YAML templating use cases,
particularly when combined with the ability to specify several inputs
on the command line.

## Evaluating eucalypt expressions

As you would expect, YAML mappings correspond to Eucalypt blocks and
bind names just as Eucalypt blocks do and YAML sequences correspond to
Eucalypt lists.

YAML allows a wide variety of forms of expressing these (block styles
and flow styles), to the extent that JSON is valid YAML.

Eucalypt expressions can be evaluated using the `!eu` tag and have
access to all the names defined in the YAML unit and any others
brought into scope by specifying inputs on the command line.

```yaml,file=example.yaml
values:
  x: world
  y: hello

result: !eu '"{values.y} {values.x}!"'
```

```sh
eu example.yaml
```

...will render as:

```yaml
values:
  x: world
  y: hello
result: hello world!
```

The text after the tag is a eucalypt expression, so a eucalypt string needs
its own quotes inside YAML's. YAML removes the outer pair: `!eu "{x}"` is the
expression `{x}`, not a string.

## Suppressing rendering

Items can be hidden using the `!eu::suppress` tag. This is equivalent
to `:suppress` metadata in the eucalypt syntax. It hides a mapping, a list or
a single value, which expressions can still use.

```yaml,file=example.yaml
values: !eu::suppress
  x: world
  y: hello

result: !eu '"{values.y} {values.x}!"'
```

```sh
eu example.yaml
```

...will render as:

```yaml
result: hello world!
```

The tag hides the item where it is written. An alias (`*name`) of an anchored
mapping, or a merge (`<<: *name`) of its entries, is still rendered.

## Defining functions

Functions can be defined using `!eu::fn` and supplying an argument
list:

```yaml,file=example.yaml
values: !eu::suppress
  x: world
  y: hello
  greet: !eu::fn (h, w) "{h} {w}!"

result: !eu values.greet(values.y, values.x)
```

```sh
eu example.yaml
```

...will render as:

```yaml
result: hello world!
```

A function is not data, so the output has no `greet`, with or without
`!eu::suppress` on what holds it. An `!eu` expression that turns out to be a
function is usually a mistake, such as a missing argument, so that gives a
warning:

```yaml,file=f.yaml
x: 2
double: !eu "(_ * x)"
four: !eu double(2)
```

```sh,warns
eu f.yaml
```

...will render as:

```yaml
x: 2
four: 4
```

...with this on standard error:

```text
warning: the '!eu' value 'double' is a function, so the output leaves it out
  ┌─ f.yaml:2:13
...
```

## The escape hatch

Larger chunks of eucalypt syntax can be embedded using YAML's support
for larger chunks of text, combined with `!eu`. Using this workaround
you can access capabilities of eucalypt that are not yet available in
the YAML embedding. (Although operators cannot be made available in
YAML blocks because of the way that operator names are bound - see
[Operators and Identifiers](../reference/operators-and-identifiers.md).)

```yaml,file=example.yaml
block: !eu |
  {
    x: 99
    (l ^^^ r): "{l} <_> {r}"
    f(n): n ^^^ x
  }

result: !eu block.f(99)
```

```sh
eu example.yaml
```

...will render as:

```yaml
block:
  x: 99
result: 99 <_> 99
```
