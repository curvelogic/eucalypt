# Vecs and Arrays

## Vecs

> Functions for working with vecs — flat primitive sequences with O(1) indexed access.

| Function | Description |
|----------|-------------|
| `vec.of` | Convert list `xs` of primitive values to a vec for O(1) indexed access |
| `vec.from-list` | Alias of `vec.of`: convert list `xs` of primitive values to a vec |
| `vec.len` | Return the number of elements in vec `v` |
| `vec.nth` | Return the element at index `n` (0-based) in vec `v`; an index past the end, negative or not an integer is an error |
| `vec.slice` | Return a new vec with elements in the range `[from, to)` of `v`; indices past the end are clamped to the length, and a negative or non-integer index is an error |
| `vec.sample(n, v, stream)` | Random monad action: pick `n` random elements from vec `v` without replacement; a negative `n` samples nothing; a non-integer `n` is an error |
| `vec.shuffle(v, stream)` | Random monad action: return vec `v` in random order |
| `vec.to-list` | Convert vec `v` back to a cons-list |

## N-dimensional Arrays

| Function | Description |
|----------|-------------|
| `arr.zeros` | Create an array of zeros with the given shape list |
| `arr.fill` | Create an array filled with `val` with the given shape list |
| `arr.from-flat` | Create an array from a flat list of numbers with the given shape |
| `arr.get` | Get element at coordinate list `coords` in array `a`. Pipeline: `a arr.get(coords)` |
| `arr.set` | Return new array with element at `coords` set to `val`. Pipeline: `a arr.set(coords, val)` |
| `arr.shape` | Return shape of array `a` as a list of integers |
| `arr.rank` | Return number of dimensions of array `a` |
| `arr.length` | Return total number of elements in array `a` |
| `arr.to-list` | Return flat list of elements in row-major order |
| `arr.array?` | True if `x` is an array |
| `arr.transpose` | Reverse all axes of array `a` |
| `arr.reshape` | Reshape array `a` to new shape (total elements must match). Pipeline: `a arr.reshape(shape)` |
| `arr.slice(axis, idx, a)` | Take a slice along `axis` at `idx`, reducing rank by 1. Pipeline: `a arr.slice(axis, idx)` |
| `arr.add` | Element-wise addition; `b` may be a scalar |
| `arr.sub` | Element-wise subtraction; `b` may be a scalar |
| `arr.mul` | Element-wise multiplication; `b` may be a scalar |
| `arr.div` | Element-wise division; `b` may be a scalar |
| `arr.sum(axis, a)` | Sum the elements of `a` along `axis`, dropping that axis: a matrix gives a vector and a vector gives a number. An empty axis sums to 0. A number result that is not finite (from an infinity or NaN in `a`, or overflow) is an error; an array result may hold such elements. Pipeline: `a arr.sum(axis)` |
| `arr.max(axis, a)` | Largest element of `a` along `axis`, dropping that axis: a matrix gives a vector and a vector gives a number. A NaN along the axis is the result. A number result that is not finite (NaN or an infinity) is an error; an array result may hold such elements. An empty axis is an error, unless the result is itself empty. Pipeline: `a arr.max(axis)` |
| `arr.min(axis, a)` | Smallest element of `a` along `axis`, dropping that axis: a matrix gives a vector and a vector gives a number. A NaN along the axis is the result. A number result that is not finite (NaN or an infinity) is an error; an array result may hold such elements. An empty axis is an error, unless the result is itself empty. Pipeline: `a arr.min(axis)` |
| `arr.argmax(axis, a)` | Index along `axis` of the largest element of `a`, dropping that axis; on a tie, the first such index, and a NaN counts as the largest. A matrix gives a vector and a vector gives a number. An empty axis is an error, unless the result is itself empty. Pipeline: `a arr.argmax(axis)` |
| `arr.argmin(axis, a)` | Index along `axis` of the smallest element of `a`, dropping that axis; on a tie, the first such index, and a NaN counts as the smallest. A matrix gives a vector and a vector gives a number. An empty axis is an error, unless the result is itself empty. Pipeline: `a arr.argmin(axis)` |
| `arr.abs(a)` | Element-wise absolute value of array `a` |
| `arr.neg(a)` | Element-wise negation of array `a` |
| `arr.dot(a, b)` | Dot product of vectors `a` and `b`, a number. A result that is not finite (from an infinity or NaN in either vector, or overflow) is an error. The vectors must have equal lengths; anything else is an error naming both shapes |
| `arr.matmul(a, b)` | Matrix product of matrix `a` with matrix or vector `b`: shapes `[m, k]` and `[k, n]` give `[m, n]`, and `[m, k]` and `[k]` give `[m]`. Mismatched inner dimensions are an error naming both shapes |
| `arr.close?(tol, a, b)` | True when arrays `a` and `b` have equal shapes and every pair of corresponding elements differs by at most `tol` (an absolute tolerance). Arrays of different shapes are not close. As in numpy, an infinity is close only to an equal infinity (of the same sign), whatever `tol`, and a NaN is never close to anything |
| `arr.indices` | Return list of coordinate lists for all elements in row-major order |
| `arr.map(f, a)` | Apply `f` to each element, return new array of same shape |
| `arr.map-indexed(f, a)` | Apply `f(coords, val)` to each element, return new array of same shape |
| `arr.fold(f, init, a)` | Left-fold `f` over all elements of `a` in row-major order |
| `arr.neighbours(coords, offsets, a)` | Return list of values at valid neighbouring coordinates. Pipeline: `a arr.neighbours(coords, offsets)`. `offsets` is a list of offset lists (one per neighbour direction). Out-of-bounds neighbours are omitted |
| `arr.unit-arrays(shape)` | List of arrays with a single 1 at each coordinate position |
| `is-array?(x)` | True if `x` is an n-dimensional array |

### Reductions along an axis

`arr.sum(axis, a)`, `arr.max(axis, a)` and `arr.min(axis, a)` reduce an
array along one axis, and `arr.argmax(axis, a)` and `arr.argmin(axis, a)`
give the index along that axis of the largest or smallest element. Each
drops the axis it reduces, so a matrix gives a vector, and a vector gives a
number that can be used as one, as an index or in arithmetic. On a tie,
`arr.argmax` and `arr.argmin` give the first index. There are no
whole-array forms: reduce each axis in turn.

```eu
m: arr.from-flat([2, 3], [1, -5, 3, 4, 5, -6])
col-sums: m arr.sum(0) arr.to-list     //=> [5, 0, -3]
row-sums: m arr.sum(1) arr.to-list     //=> [-1, 3]
row-max: m arr.max(1) arr.to-list      //=> [3, 5]
col-min: m arr.min(0) arr.to-list      //=> [1, -5, -6]
pivots: m arr.argmax(0) arr.to-list    //=> [1, 1, 0]
total: m arr.sum(0) arr.sum(0)         //=> 2
first: arr.from-flat([4], [2, 7, 7, 1]) arr.argmax(0)  //=> 1
```

An empty axis sums to 0. Its maximum, minimum and their indices do not
exist, so `arr.max`, `arr.min`, `arr.argmax` and `arr.argmin` of an empty
axis are errors, unless the result is itself empty.

A NaN along an axis is the maximum and the minimum, and `arr.argmax` and
`arr.argmin` give its index. An array can hold an infinity or a NaN (from
`arr.div` by zero), but a eucalypt number cannot: a reduction of a vector,
or an `arr.dot`, whose result is not finite (an infinity, a NaN, or a sum
that overflows) is an error naming the function, such as `result of arr.max
is NaN, not a finite number`. A reduction whose result is an array keeps
any non-finite elements, and `arr.argmax` and `arr.argmin` give an index,
which is always finite, so a NaN along the axis gives its index there.

### Element-wise maths and products

`arr.abs(a)` and `arr.neg(a)` apply `abs` and negation to every element,
keeping the shape. `arr.dot(a, b)` is the dot product of two vectors of the
same length, a number. `arr.matmul(a, b)` multiplies a matrix by a matrix
(shapes `[m, k]` and `[k, n]` give `[m, n]`) or by a vector (`[m, k]` and
`[k]` give `[m]`):

```eu
m: arr.from-flat([2, 2], [1, -2, 3, -4])
mags: m arr.abs arr.to-list                  //=> [1, 2, 3, 4]
negs: m arr.neg arr.to-list                  //=> [-1, 2, -3, 4]
x: arr.from-flat([2], [1, 1])
d: arr.dot(x, x)                             //=> 2
mv: arr.matmul(m, x) arr.to-list             //=> [-1, -1]
mm: arr.matmul(m, m) arr.to-list             //=> [-5, 6, -9, 10]
```

Inner dimensions that do not match are an error naming both shapes:
`arr.matmul inner dimensions differ: the shapes are [2, 3] and [2, 2]`.
`arr.dot` of anything but two vectors of one length, or `arr.matmul` of a
first argument that is not a matrix, or a second that is neither a matrix
nor a vector, is an error naming both shapes too.

### Comparing arrays approximately

Floating-point results are seldom exactly equal to the numbers expected,
so test them with `arr.close?(tol, a, b)`: true when `a` and `b` have the
same shape and every pair of elements differs by at most `tol`. Arrays of
different shapes are not close. As in numpy, an infinity is close to an
equal infinity (of the same sign), whatever `tol`, and to nothing else; a
NaN is never close to anything.

```eu
expected: arr.from-flat([2], [1, 0.3])
got: arr.from-flat([2], [1.0000000000000002, 0.1 + 0.2])
exact: (got arr.to-list) = (expected arr.to-list)  //=> false
near: arr.close?(0.000001, expected, got)        //=> true
shapes: arr.close?(1, expected, arr.zeros([1, 2]))  //=> false
```
