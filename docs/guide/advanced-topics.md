# Advanced Topics

In this chapter you will learn:

- How the metadata system works
- How to use sets for unique collections
- How to search deep structures with `deep-find` and `deep-query`
- Format specifiers and formatting techniques
- Type predicates and other utilities

## The Metadata System

Every value in eucalypt can carry **metadata**: a block of additional
information that does not appear in the rendered output but can be
inspected and used programmatically.

### Attaching Metadata

Use the `//` operator to attach metadata to a value:

```eu
answer: 42 // { note: "the answer to everything" }
```

The value `42` is rendered normally; the metadata is hidden:

```yaml
answer: 42
```

### Reading Metadata

Use `meta` to retrieve the metadata block:

```eu
answer: 42 // { note: "the answer to everything" }
note: meta(answer).note
```

```yaml
answer: 42
note: the answer to everything
```

### Deep Merge Metadata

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

### Removing Metadata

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

### Declaration Metadata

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

### YAML Tags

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

This is useful for generating CloudFormation, Kubernetes, and other
tagged YAML formats.

### Test expectations and assertions

The `//=` operator tests equality and returns a boolean, emitting a
diagnostic to stderr on failure:

```eu
result: 2 + 2 //= 4  # returns true; on failure, returns false and prints to stderr
```

The `//=>` operator asserts equality and panics on failure, and otherwise
returns the value it checked:

```eu
checked: 2 + 2 //=> 4
```

The `//!` operator tests that a value is `true`, returning a boolean and
emitting a diagnostic to stderr on failure:

```eu
result: (2 > 1) //!  # returns true; on failure, returns false and prints to stderr
```

## Debug Tracing

Use `▶` (U+25B6) to print any value to stderr and return it transparently:

<!-- doctest setup
x: 1
y: 2
data: [1, 2]
f(n): n + 1
-->
```eu
# Print y inline, and return it unchanged
x + ▶y  # => 3

# Print the function `head` in a pipeline
data map(f) ▶head  # => 2
```

For labelled output or pipeline use, prefer `dbg`:

<!-- doctest setup
value: 42
-->
```eu
value dbg{}                   # prints: ▶ <repr>
value dbg{label: "here"}      # prints: ▶ here: <repr>
```

Both `▶` and `dbg` return the value unchanged, so they can be inserted
anywhere without affecting the result.

`▶` is intentionally prominent — the Unicode triangle is hard to overlook
in a code review.


## Sets

Sets are collections of unique numbers, strings and symbols, and lists
of them (such as `[x, y]` grid points), provided by the `set` namespace. A set is held as a persistent balanced tree (the
same structure as a [dict](dicts.md)), so `set.add`, `set.remove` and
`set.contains?` take time logarithmic in the set's size, `set.size` is
constant, and each new set shares most of its structure with the old
one. `set.to-list` returns the elements in order: numbers first (by
value), then strings, then symbols (by name), then lists (element by
element, a shorter list first when one is a prefix of the other). List
elements are compared exactly as [dict](dicts.md) keys are.

```sh
eu -e '[[2, 1], [1, 2], [1, 2]] set.of set.add([0, 5]) set.to-list'
```

```yaml
- - 0
  - 5
- - 1
  - 2
- - 2
  - 1
```

An element that is neither a number, string or symbol nor a list of
them — a block, a boolean, a function, or a list holding one — is an
error in `set.of`, `set.add` and `set.remove`, and simply not a member
for `set.contains?`.

### Creating Sets

```sh
eu -e '[1, 2, 2, 3, 3, 3] set.of set.to-list'
```

```yaml
- 1
- 2
- 3
```

Duplicates are removed and elements are sorted. `set.from-list` is an
alias of `set.of` — the same function, pairing with `set.to-list`.

`1` and `1.0` are one element. Where both forms meet, in `set.of`,
`set.add`, `set.union` or `set.intersect`, the integer form is kept,
whatever the order. JSON output shows the form of each element (YAML output
writes `3.0` as `3`):

```sh
eu -j -e '[1.0, 2] set.of set.add(1) set.union([2.0, 3.0] set.of) set.to-list'
```

```json
[
  1,
  2,
  3.0
]
```

The empty set is written as `∅`:

```sh
eu -e '∅ set.to-list'
```

```yaml
[]
```

### Membership and Size

```sh
eu -e '[1, 2, 3] set.from-list set.contains?(2)'
```

```yaml
true
```

```sh
eu -e '[1, 2, 3] set.from-list set.size'
```

```yaml
3
```

```sh
eu -e '∅ set.empty?'
```

```yaml
true
```

### Adding and Removing

```sh
eu -e '∅ set.add(1) set.add(2) set.add(1) set.to-list'
```

```yaml
- 1
- 2
```

```sh
eu -e '[1, 2, 3] set.from-list set.remove(2) set.to-list'
```

```yaml
- 1
- 3
```

### Least and Greatest Elements

`set.min` and `set.max` return the least and greatest element, in
`set.to-list` order. `set.pop-min` and `set.pop-max` return
`[elem, rest]`, where `rest` is the set without that element. Each reads
one path through the tree, so takes time logarithmic in the set's size,
and each is an error on an empty set: test with `set.empty?` first.

```sh
eu -e '[5, 3, 9] set.of set.min'
```

```yaml
3
```

```sh
eu -e '[5, 3, 9] set.of set.pop-max'
```

```yaml
- 9
- - 3
  - 5
```

`set.pop-min` suits a worklist kept as a set, where `set.to-list head`
would walk and box the whole set at every step:

```eu
drain(s): (s set.empty?) then([], s set.pop-min step)
step[x, rest]: cons(x, drain(rest))
result: [3, 1, 2] set.of drain
```

```yaml
result:
  - 1
  - 2
  - 3
```

### Set Algebra

**Union:**

```eu
a: [1, 2] set.of
b: [2, 3] set.of
a set.union(b) set.to-list  # => [1, 2, 3]
```

**Intersection:**

```eu
a: [1, 2, 3] set.of
b: [2, 3, 4] set.of
a set.intersect(b) set.to-list  # => [2, 3]
```

**Difference:**

```eu
a: [1, 2, 3] set.of
b: [2, 3] set.of
a set.diff(b) set.to-list  # => [1]
```

**Operators:** `∪`, `∩` and `∖` are operator forms of union,
intersection and difference. `a ∖ b` is `a` minus `b`, and `∖` is
U+2216 SET MINUS, not a backslash. `∩` binds tighter than `∪` and `∖`,
as in mathematics, and all three bind tighter than the comparisons:

```eu
a: [1, 2, 3] set.from-list
b: [2, 3, 4] set.from-list
c: [3, 4, 5] set.from-list
(a ∪ b ∩ c) set.to-list  # => [1, 2, 3, 4]
(a ∖ b) set.to-list  # => [1]
```

**Subset and superset:** `a ⊆ b` is true when every element of `a` is
in `b`, and `a ⊇ b` when every element of `b` is in `a`. The function
form is `set.subset?`, which takes its subject last, so
`a set.subset?(b)` reads "`a` is a subset of `b`":

```eu
a: [1, 2] set.from-list
b: [1, 2, 3] set.from-list
a ⊆ b  # => true
a ⊇ b  # => false
a set.subset?(b)  # => true
```

## Deep Find

`deep-find` recursively searches a nested block structure for all
values of a given key, which is a symbol:

```sh
eu -e 'deep-find(:host, { server: { host: "10.0.0.1" db: { host: "10.0.0.2" } } })'
```

```yaml
- 10.0.0.1
- 10.0.0.2
```

### `deep-find-first`

Return just the first match, or a default:

```sh
eu -e 'deep-find-first(:host, "unknown", { server: { host: "10.0.0.1" } })'
```

```yaml
10.0.0.1
```

### `deep-find-paths`

Return the key paths to each match:

```sh
eu -e 'deep-find-paths(:host, { server: { host: "a" db: { host: "b" } } })'
```

```yaml
- - server
  - host
- - server
  - db
  - host
```

## Deep Query

`deep-query` provides a more powerful pattern-based search using
dot-separated patterns with wildcards. The pattern is a string, where
`deep-find` takes a symbol. It searches nested blocks only, not lists.

### Bare Key (Recursive Search)

A bare key name searches recursively (equivalent to `**.key`):

```sh
eu -e 'deep-query("port", { web: { port: 80 } db: { port: 5432 } })'
```

```yaml
- 80
- 5432
```

### Dotted Path

A dotted path matches those keys one inside the other. It need not start at
the top: a pattern that does not begin with `**` matches at any depth, as if
it did:

```sh
eu -e 'deep-query("server.host", { server: { host: "10.0.0.1" port: 80 } })'
```

```yaml
- 10.0.0.1
```

### Wildcard `*`

`*` matches exactly one level, whatever its key:

```sh
eu -e 'deep-query("*.port", { web: { port: 80 } db: { port: 5432 } name: "app" })'
```

```yaml
- 80
- 5432
```

### Double Wildcard `**`

`**` matches any depth:

```sh
eu -e 'deep-query("config.**.port", { config: { port: 9090 nested: { deep: { port: 3000 } } } })'
```

```yaml
- 9090
- 3000
```

### Variants

- `deep-query-first(pattern, default, block)` -- first match or
  default
- `deep-query-paths(pattern, block)` -- key paths of matches

## Type Predicates

Test the type of a value:

```sh
eu -e '{ a: 1 } block?'
```

```yaml
true
```

```sh
eu -e '[1, 2] list?'
```

```yaml
true
```

## Sorting

### `qsort`

Sort with a custom comparison:

```sh
eu -e '["banana", "apple", "cherry"] qsort(<)'
```

```yaml
- apple
- banana
- cherry
```

Sort by a derived key. Here `str.letters ; count` is a forward
composition (see
[Functions and Combinators](functions-and-combinators.md)) that
extracts the letter count:

```eu
` :suppress
shorter(a, b): (a str.letters count) < (b str.letters count)

words: ["one", "two", "three", "four", "five", "six"]
by-length: words qsort(shorter)
```

```yaml
words:
  - one
  - two
  - three
  - four
  - five
  - six
by-length:
  - one
  - two
  - six
  - four
  - five
  - three
```

The prelude also provides `sort-by(key-fn, cmp)` as a convenience for
this pattern:

<!-- doctest setup
words: ["one", "three"]
-->
```eu
by-length: words sort-by(str.letters ; count, <)
```

### `sort-nums`

Sort numbers in ascending order:

```sh
eu -e '[30, 10, 20] sort-nums'
```

```yaml
- 10
- 20
- 30
```

## Grouping

### `group-by`

Group list elements by a key function:

```eu
items: [
  { type: "fruit" name: "apple" },
  { type: "veg" name: "carrot" },
  { type: "fruit" name: "banana" }
]

grouped: items group-by(.type)
```

```yaml
items:
  - type: fruit
    name: apple
  - type: veg
    name: carrot
  - type: fruit
    name: banana
grouped:
  fruit:
    - type: fruit
      name: apple
    - type: fruit
      name: banana
  veg:
    - type: veg
      name: carrot
```

## Format Specifiers

Format specifiers in interpolation control output formatting. They use
printf-style codes after a colon inside the interpolation braces.

```eu
results: {
  n: 42
  padded: "{n:%06d}"
  pi: 3.14159
  float: "{pi:%.2f}"
  h: 255
  hex: "{h:%x}"
}
```

```yaml
results:
  n: 42
  padded: "000042"
  pi: 3.14159
  float: "3.14"
  h: 255
  hex: ff
```

The value in the braces must be a name (or a dotted lookup): a literal such
as `{42:%d}` is not formatted.

The conversions, flags, widths and precisions are listed in
[Format Specifiers](string-interpolation.md#format-specifiers).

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

- **Metadata** (`//`) attaches hidden information to values; `meta`
  retrieves it
- **Sets** (`set.*`) provide unique collections with union,
  intersection, and difference
- **Deep find** recursively searches nested blocks by key name
- **Deep query** supports pattern-based search with `*` and `**`
  wildcards
- **Type predicates** (`block?`, `list?`) test value types
- `qsort` sorts with custom comparators; format specifiers control
  numeric output
- `requires:` in unit metadata states the version a file needs
