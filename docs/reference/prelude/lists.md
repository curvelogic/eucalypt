# Lists

## Cost

Lists are singly linked: a list is consumed from the front.

| Operation | Cost |
|-----------|------|
| `head`, `tail`, `cons` | O(1) |
| `nth`, `!!`, `take(n)`, `drop(n)` | O(n) in the index on lists (`!!` is O(1) on arrays) — convert to a vec (`vec.of`) for O(1) indexed access |
| `count`, `last`, `reverse` | O(n) |
| `xs ++ ys` | O(length of `xs`) |
| `sort-nums`, `sort-strs`, `sort-by*` | O(n log n) |

Repeated `!!` over the same list in a loop is quadratic.

## Basic Operations

| Function | Description |
|----------|-------------|
| `cons` | Construct new list by prepending item `h` to list `t` |
| `snoc(x, l)` | Append element `x` to the end of list `l` |
| `(l ‖ r)` | Prepend element `x` to list `xs`. Right-associative cons operator |
| `head` | Return the head item of list `xs`, panic if empty |
| `(↑ x)` | Return first element of list `xs`. Tight-binding prefix operator |
| `nil?` | `true` if list `xs` is empty, `false` otherwise |
| `non-nil?` | `true` if list `xs` is non-empty, `false` otherwise |
| `null?` | `true` if `x` is null, `false` otherwise |
| `(x ✓)` | `true` if `x` is not null, `false` otherwise. Postfix not-null check operator |
| `coalesce(xs)` | Return the first non-null element from list `xs`, or null if all are null |
| `head-or(d, xs)` | Return the head item of list `xs` or default `d` if empty |
| `tail` | Return list `xs` without the head item. [] causes error |
| `tail-or(d, xs)` | Return list `xs` without the head item or `d` for empty list |
| `nil` | Identical to `[]`, the empty list |
| `first` | Return first item of list `xs` - error if the list is empty |
| `second(xs)` | Return second item of list - error if there is none |
| `second-or(d, xs)` | Return second item of list - default `d` if there is none |

## List Construction

| Function | Description |
|----------|-------------|
| `repeat(i)` | Return infinite list of instances of item `i` |
| `iterate(f, i)` | Return list of `i` with subsequent repeated applications of `f` to `i`. Strict: each element is evaluated to weak head normal form as its cell is reached, so `f` is applied (and an error in it surfaces) when the cell is reached rather than when the element is used, and a long walk runs in constant stack |
| `ints-from` | Return infinite list of integers from `n` upwards, alias `iota` for backwards compatibility |
| `range(b, e)` | Return list of ints from `b` to `e` (not including `e`); `[]` when `e` <= `b`. Strict: the counter is evaluated as each cell is demanded, so a long walk (`last`, `nth`, `foldl`) runs in constant stack |
| `cycle(l)` | Create infinite list by cycling elements of list `l` |

## Transformations

| Function | Description |
|----------|-------------|
| `take(n, l)` | Return initial segment of integer `n` elements from list `l`; `[]` when `n` <= 0. A non-integer `n` is an error |
| `drop(n, l)` | Return result of dropping integer `n` elements from list `l`; `l` unchanged when `n` <= 0, `[]` when `n` exceeds the length of `l`. A non-integer `n` is an error |
| `take-while(p?, l)` | Initial elements of list `l` while `p?` is true |
| `take-until(p?)` | Initial elements of list `l` while `p?` is false |
| `drop-while(p?, l)` | Skip initial elements of list `l` while `p?` is true |
| `drop-until(p?)` | Skip initial elements of list `l` while `p?` is false |
| `map(f, l)` | Map function `f` over list `l` |
| `map2(f, l1, l2)` | Map function `f` over lists `l1` and `l2`, until the shorter is exhausted |
| `cross(f, xs, ys)` | Apply `f` to every combination of elements from `xs` and `ys` (cartesian product) |
| `filter(p?, l)` | Return list of elements of list `l` that satisfy predicate `p?` |
| `remove(p?, l)` | Return list of elements of list `l` that do not satisfy predicate `p?` |
| `reverse(l)` | Reverse list `l` |

## Combining Lists

| Function | Description |
|----------|-------------|
| `zip-with` | Map function `f` over lists `l1` and `l2`, until the shorter is exhausted |
| `zip` | List of pairs of elements `l1` and `l2`, until the shorter is exhausted |
| `append(l1, l2)` | Concatenate two lists `l1` and `l2` |
| `prepend` | Concatenate two lists with `l1` after `l2` |
| `concat(ls)` | Concatenate all lists in `ls` together |
| `mapcat(f)` | Map items in l with `f` and concatenate the resulting lists |
| `zip-apply(fs, vs)` | Apply fns in list `fs` to corresponding values in list `vs`, until shorter is exhausted |

## Splitting Lists

| Function | Description |
|----------|-------------|
| `split-at(n, l)` | Split list into two at `n`th item and return pair; `[[], l]` when `n` <= 0; a non-integer `n` is an error |
| `split-after(p?, l)` | Split list where `p?` becomes false and return pair |
| `split-when(p?, l)` | Split list where `p?` becomes true and return pair |
| `window(n, step, l)` | List of lists of sliding windows over list `l` of size `n` and offset `step`; a size or step that is not a positive integer is an error |
| `partition(n)` | List of lists of non-overlapping segments of list `l` of size `n`; a size that is not a positive integer is an error |
| `discriminate(pred, xs)` | Return pair of `xs` for which `pred(_)` is true and `xs` for which `pred(_)` is false |

## Folds and Scans

| Function | Description |
|----------|-------------|
| `foldl(op, i, l)` | Left fold operator `op` over list `l` starting from value `i` |
| `foldl-strict(op, i, l)` | As `foldl`, but the accumulator is evaluated to weak head normal form at each step, so a long fold runs in constant stack instead of building a chain of unevaluated `op` calls (for a scalar accumulator; a list or block accumulator is forced only to its outermost constructor). Use it where `op` is strict in the accumulator, as `+` and `max` are. `op(i, x)` is evaluated even where `op` would ignore it, so an error there surfaces where `foldl` would have skipped it |
| `foldr(op, i, l)` | Right fold operator `op` over list `l` ending with value `i` |
| `scanl(op, i, l)` | Left scan operator `op` over list `l` starting from value `i`. Strict: each element is evaluated to weak head normal form as its cell is reached, so a long scan runs in constant stack and an error in a step surfaces when that cell is reached |
| `scanr(op, i, l)` | Right scan operator `op` over list `l` ending with value `i` |

## Predicates

| Function | Description |
|----------|-------------|
| `all-true?(l)` | True if and only if all items in list `l` are true. Stops at the first false item, so it can answer for an infinite list; tail-recursive, so a long list runs in constant stack |
| `all(p?, l)` | True if and only if all items in list `l` satisfy predicate `p?`. Stops at the first item that fails `p?`, and runs in constant stack |
| `any-true?(l)` | True if and only if any items in list `l` are true. Stops at the first true item, so it can answer for an infinite list; tail-recursive, so a long list runs in constant stack |
| `any(p?, l)` | True if and only if any items in list `l` satisfy predicate `p?`. Stops at the first item that satisfies `p?`, and runs in constant stack |

## Sorting

| Function | Description |
|----------|-------------|
| `group-by(k, xs)` | Group xs by key function returning block of key to subgroups, maintains order. A key that is a string becomes the symbol with its text |
| `qsort(lt, xs)` | Sort `xs` using 'less-than' function `lt`. Elements that compare equal keep their order |
| `sort-nums` | Sort list of numbers ascending (Rust-level intrinsic) |
| `sort-strs(xs)` | Sort list of strings or symbols ascending |
| `sort-zdts(xs)` | Sort list of zoned date-times ascending |
| `sort-by(key-fn, cmp, xs)` | Sort list `xs` by key extracted with `key-fn` using comparator `cmp` |
| `sort-by-num(key-fn)` | Sort list `xs` ascending by numeric key extracted with `key-fn` |
| `sort-by-str(key-fn)` | Sort list `xs` ascending by string key extracted with `key-fn` |
| `sort-by-zdt(key-fn)` | Sort list `xs` ascending by zoned date-time key extracted with `key-fn` |

### Sorting Examples

```eu
nums: [3, 1, 4, 1, 5] sort-nums          # [1, 1, 3, 4, 5]
words: ["banana", "apple", "cherry"] sort-strs  # ["apple", "banana", "cherry"]

people: [{name: "Zara" age: 30}, {name: "Alice" age: 25}]
by-name: people sort-by-str(.name)       # sorted by name
by-age: people sort-by-num(.age)         # sorted by age
```

## Other

| Function | Description |
|----------|-------------|
| `nth(n, l)` | Return `n`th item (from 0) of list if it exists, otherwise error; a negative or non-integer `n` is an error |
| `(l !! r)` | Return `n`th item of list `l` if it exists, otherwise error. For arrays, `n` must be a coordinate list (e.g. `[row, col]`) and !! delegates to `arr.get` |
| `count(l)` | Return count of items in list `l` |
| `last` | Return last element of list `l` |
| `over-sliding-pairs(f, l)` | Apply binary fn `f` to each overlapping pair in `l` to form new list |
| `differences` | Calculate difference between each overlapping pair in list of numbers `l` |

## Other

| Function | Description |
|----------|-------------|
| `rotate(n, l)` | Rotate list `l` left by `n` positions, wrapping when `n` exceeds the length; `l` unchanged when `n` <= 0; a non-integer `n` is an error |
| `transpose(rows)` | Transpose a matrix (list of lists). If the rows are not all the same length, it is an error to read the column where one ends |
| `update-nth(n, f, l)` | Apply `f` to element at index `n` in list `l`. An error if `n` is out of range, negative or not an integer |
| `update-first(p?, f, l)` | Apply `f` to the first element matching `p?` in list `l`. Returns `l` unchanged if no element matches |
| `reduce(op, l)` | Left fold with no initial value; uses first element as seed. Panics on empty list. Strict, as `foldl-strict`: each step's result is evaluated to weak head normal form, so a long list runs in constant stack, and an error in a step surfaces even where `op` would have discarded it |
| `tails(l)` | Return list of successive tails of `l`: `[l, tail(l), tail(tail(l)), ...]` |
| `iota(n)` | Return infinite list of integers from `n` upwards. `n` is left unevaluated for the first two cells, so `iota(panic) tail nil?` is `false`; from the third cell on it is evaluated as each cell is demanded, which keeps a long walk in constant stack |
| `ℕ` | The natural numbers: `[0, 1, 2, ...]` |
| `butlast(l)` | Return all elements of list `l` except the last |
| `unzip(pairs)` | List of pairs to pair of lists. Inverse of zip |
| `interleave(a, b)` | Alternate elements from lists `a` and `b`. When one is exhausted, the remainder of the other is appended |
| `enumerate(xs)` | Pair each element of `xs` with its 0-based index: `[[0, x0], [1, x1], ...]` |
| `find(p?, xs)` | The first element of `xs` satisfying `p?`, or `null` if none does (so a `null` result is ambiguous if `null` is itself a matching element) |
| `index-of(x, xs)` | The 0-based index of the first element of `xs` equal to `x`, or `null` if `x` is absent |
| `frequencies(xs)` | A dict mapping each distinct element of `xs` to the number of times it occurs. Elements must be valid dict keys (numbers, strings, symbols or lists of those). Runs in constant stack |
| `combinations(n, xs)` | All `n`-element combinations of `xs` as lists, in input order (lexicographic by position), produced lazily. `combinations(0, xs)` is `[[]]`; there are none if `n` exceeds the length of `xs` or is negative. A non-integer `n` is an error |
| `permutations(xs)` | All permutations of `xs` as lists, in input order (lexicographic by position), produced lazily. `permutations([])` is `[[]]`. Elements are distinguished by position, so duplicates give repeated permutations |
| `merge-intervals(is)` | Merge closed integer intervals `[lo, hi]`: sort by `lo`, then merge those that overlap or are adjacent. Sorted intervals `[lo1, hi1]` and `[lo2, hi2]` merge when `lo2 <= hi1 + 1`, so `[1, 3]` and `[3, 5]` give `[1, 5]`, `[1, 3]` and `[4, 6]` give `[1, 6]`, and `[1, 3]` and `[5, 6]` stay separate. Nested intervals are absorbed. Empty input gives `[]`. An interval list without exactly two elements, a non-number or non-integer bound, or an inverted interval (`lo > hi`), is an error naming `merge-intervals` |
| `window-all(n, step, l)` | Like window but includes the final short chunk even if smaller than `n`; a size that is not positive gives `[]`, otherwise a step that is not positive is an error; a non-integer size or step is an error |
| `partition-all(n)` | List of lists of non-overlapping segments of `l`, including any final short chunk; a size that is not positive gives `[]`; a non-integer size is an error |
| `group-consecutive-by(f, xs)` | Group consecutive elements where `f` returns equal values into sublists. Lazy: a group is produced without comparing its first element with the next, and each group's remaining elements are found as they are needed |
| `group-consecutive` | Group consecutive equal elements into sublists |
| `uniq(xs)` | Remove consecutive duplicates from a list. Lazy: an element is produced without comparing it with the next |
| `nub-by(key, xs)` | Remove duplicates from `xs`, keeping the first occurrence of each distinct `key(x)` value. Unlike `uniq`, works on non-consecutive duplicates |
| `split-on(pred, xs)` | Split list `xs` into sublists, breaking on elements that satisfy `pred`. Matching elements are discarded |
| `running-max` | Running maximum over a number list. `[3, 1, 4, 1]` → `[3, 3, 4, 4]`. (Rust-level intrinsic) |
| `running-min` | Running minimum over a number list. `[3, 1, 4, 1]` → `[3, 1, 1, 1]`. (Rust-level intrinsic) |
| `running-sum` | Cumulative sum over a number list. `[3, 1, 4, 1]` → `[3, 4, 8, 9]`. (Rust-level intrinsic) |
