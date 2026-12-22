# Sets

## Set Operations

| Function | Description |
|----------|-------------|
| `set.of` | Create a set from list `xs` of primitive values or lists of them, in one pass (duplicates removed; of `1` and `1.0`, which are equal, the integer form is kept) |
| `set.from-list` | Alias of `set.of`: create a set from list `xs` of primitive values or lists of them |
| `set.to-list` | Return sorted list of elements in set `s`: numbers, then strings, then symbols, then lists |
| `set.add` | Add element `e` to set `s`. If `s` holds an equal element, the integer form of the two is kept (`1` over `1.0`) |
| `set.remove` | Remove element `e` from set `s` |
| `set.contains?` | True if set `s` contains element `e` |
| `set.size` | Return number of elements in set `s` |
| `set.min` | Return the least element of set `s` (in `set.to-list` order); an error if `s` is empty. O(log n) |
| `set.max` | Return the greatest element of set `s` (in `set.to-list` order); an error if `s` is empty. O(log n) |
| `set.pop-min` | Return `[elem, rest]` for the least element of set `s`, where `rest` is `s` without it; an error if `s` is empty. O(log n): use it to take from a worklist set |
| `set.pop-max` | Return `[elem, rest]` for the greatest element of set `s`, where `rest` is `s` without it; an error if `s` is empty. O(log n) |
| `set.empty?(s)` | True if set `s` has no elements |
| `set.union` | Return union of sets `a` and `b`. Of equal elements the integer form is kept (`1` over `1.0`) |
| `set.intersect` | Return intersection of sets `a` and `b`. Of equal elements the integer form is kept (`1` over `1.0`) |
| `set.diff` | Return elements in set `a` that are not in set `b`. Pipeline form: `a set.diff(b)` is `a` minus `b` |
| `set.subset?(b, a)` | True if every element of set `a` is in set `b`. Pipeline form: `a set.subset?(b)` is true when `a` is a subset of `b` |
| `set.sample(k, s, stream)` | Random monad action: pick `n` random elements from set `s`. Returns value/rest block; a negative `n` samples nothing; a non-integer `n` is an error |
| `∅` | The empty set |
| `(l ∈ r)` | True if element `v` is a member of set `s` |
| `(l ∉ r)` | True if element `v` is not a member of set `s` |
| `(l ∪ r)` | Union of sets `a` and `b`, as `set.union(a, b)` |
| `(l ∩ r)` | Intersection of sets `a` and `b`, as `set.intersect(a, b)`. Binds tighter than `∪` |
| `(l ∖ r)` | Elements of set `a` that are not in set `b`, as `set.diff(b, a)`. `∖` is U+2216 SET MINUS, not a backslash |
| `(l ⊆ r)` | True if set `a` is a subset of set `b`, as `a set.subset?(b)` |
| `(l ⊇ r)` | True if set `a` is a superset of set `b`, as `b set.subset?(a)` |

```eu
s: set.of([1, 2, 3, 2, 1])
# s contains {1, 2, 3} (duplicates removed)
```

## Set Algebra

```eu
a: set.from-list([1, 2, 3])
b: set.from-list([2, 3, 4])
u: a set.union(b) set.to-list      //=> [1, 2, 3, 4]
i: a set.intersect(b) set.to-list  //=> [2, 3]
d: a set.diff(b) set.to-list       //=> [1]
d2: set.diff(b, a) set.to-list     //=> [1]
```

## Least and Greatest Elements

Each reads one path through the set's tree, so is O(log n), and each is
an error on an empty set.

```eu
s: set.of([5, 3, 9])
lo: s set.min                             //=> 3
hi: s set.max                             //=> 9
p: s set.pop-min                          # [3, rest]
rest: p second set.to-list                //=> [5, 9]
q: s set.pop-max first                    //=> 9
```
