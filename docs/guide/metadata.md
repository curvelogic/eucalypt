# Metadata

<!-- description: Attaching, reading and removing metadata, metadata on declarations, YAML tags, and version assertions -->

In this chapter you will learn:

- How to attach metadata to a value, read it back and remove it
- What metadata on a declaration does
- How to write YAML tags
- How to state the version of `eu` that a file needs

Every value in eucalypt can carry **metadata**: a block of additional
information that does not appear in the rendered output but can be
inspected and used programmatically.

## Attaching Metadata

Use the `//` operator to attach metadata to a value:

```eu
answer: 42 // { note: "the answer to everything" }
```

The value `42` is rendered normally; the metadata is hidden:

```yaml
answer: 42
```

## Reading Metadata

Use `meta` to retrieve the metadata block:

```eu
answer: 42 // { note: "the answer to everything" }
note: meta(answer).note
```

```yaml
answer: 42
note: the answer to everything
```

## Deep Merge Metadata

Use `//<< ` to deep-merge additional metadata onto existing metadata:

```eu
x: 1 // { a: 1 }
y: x //<< { b: 2 }
result: meta(y)
```

```yaml
x: 1
y: 1
result:
  a: 1
  b: 2
```

## Removing Metadata

`without-meta` gives a value with none of its metadata, however many layers
it has:

```eu
x: 1 // { a: 1 } // { b: 2 }
result: x without-meta meta
```

```yaml
x: 1
result: {}
```

## Declaration Metadata

Declaration metadata (written with the backtick syntax) is separate
from value metadata. It controls how eucalypt processes the
declaration:

```eu
` { doc: "A helper" export: :suppress }
helper(x): x + 1
```

Key metadata properties:
- `doc` -- documentation string
- `export: :suppress` -- hide from output (still visible to importers)
- `export: :internal` -- hide from output AND importers (unit-private)
- `target` -- mark as an export target
- `import` -- import other files
- `associates` / `precedence` -- operator fixity (see
  [Operators](operators.md) for details)

`eu` warns if one of its own keys has a value it cannot use, or if a key or
symbol is nearly one of its own (`` ` :supress ``). Any other key is yours.
See [Keys that `eu` reads](../reference/agent-reference.md#keys-that-eu-reads)
for the full list.

## YAML Tags

Metadata can carry a `tag` key which renders as a YAML tag:

```eu
ref: :my-resource // { tag: "!Ref" }
```

```yaml
ref: !Ref my-resource
```

Lists, blocks, sets, vecs and arrays can have a tag as well. In a list, the
contents of a tagged item start on the next line:

```eu
rules: [{ name: "a" } // { tag: "!Rule" }]
```

```yaml
rules:
  - !Rule
    name: a
```

A value can have several layers of metadata, such as the doc string of its
declaration over a `//`. The outermost layer that has a `tag` gives the tag,
as `meta` would, and the same goes for `export`. So a documented copy of a
`:suppress` declaration is hidden too, unless it says otherwise:

```eu
` :suppress
base: { a: 1 }

` "The defaults"
copy: base

` { doc: "The defaults, written out" export: :normal }
shown: base

` "A reference"
ref: :my-resource // { tag: "!Ref" }
```

```yaml
shown:
  a: 1
ref: !Ref my-resource
```

This is useful for generating CloudFormation, Kubernetes, and other
tagged YAML formats.

## Version Assertions

State the version of `eu` a file needs in its unit metadata:

```eu
{ requires: ">=0.8" }
a: 1
```

Access build metadata:

```eu
info: {
  version: eu.build.version
  prelude: eu.prelude.version
}
```

## Key Concepts

- `//` attaches hidden information to a value, and `meta` retrieves it
- `//<<` deep-merges more metadata onto what is there, and
  `without-meta` removes it all
- Metadata before a declaration, after a backtick, tells eucalypt how to
  treat it
- A `tag` key renders as a YAML tag
- `requires:` in unit metadata states the version a file needs
