# Sets

<!-- description: Creating sets, membership, adding and removing, least and greatest elements, set algebra and its operators -->

Sets are collections of unique numbers, strings, symbols, booleans and
`null`, and lists of them (such as `[x, y]` grid points), provided by the
`set` namespace.
The [prelude reference](../reference/prelude/sets.md) documents each
function.

A set is held as a persistent balanced tree (the same structure as a
[dict](dicts.md)), so `set.add`, `set.remove` and
`set.contains?` take time logarithmic in the set's size, `set.size` is
constant, and each new set shares most of its structure with the old
one. `set.to-list` returns the elements in order: `null`, then `false`,
then `true`, then numbers (by value), strings, symbols (by name) and
lists (element by element, a shorter list first when one is a prefix of
the other). Elements are compared exactly as [dict](dicts.md) keys are,
but a dict key cannot be, or contain, a boolean or `null`.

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

```sh
eu -e '["a", 1, true, null, false, true] set.of set.to-list'
```

```yaml
- ~
- false
- true
- 1
- a
```

Anything else — a block, a date-time, a function, or a list holding one —
is an error in `set.of`, `set.add` and `set.remove`, and simply not a member
for `set.contains?`.

## Creating Sets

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

## Membership and Size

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

## Adding and Removing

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

## Least and Greatest Elements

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

## Set Algebra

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

## Key Concepts

- `set.of` makes a set from a list, dropping duplicates, and `set.to-list`
  lists its elements in order
- `set.add`, `set.remove` and `set.contains?` take time logarithmic in the
  size of the set
- `∪`, `∩` and `∖` are union, intersection and difference; `⊆` and `⊇`
  compare sets
