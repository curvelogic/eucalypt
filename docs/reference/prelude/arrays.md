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
| `arr.of` | Create an array from nested lists of numbers, taking the shape from the nesting: `arr.of[[1, 2, 3], [4, 5, 6]]` has shape `[2, 3]`. Every list at one depth must have the same length; a ragged input is an error naming the index of the first list that differs. Anything but a list, a bare number included, is an error. Undoes `arr.to-nested` except for a rank-0 array and an array with a zero-length axis followed by other axes |
| `arr.to-nested(a)` | Convert array `a` to nested lists of numbers, one level of nesting per axis: a matrix becomes a list of rows. A rank-0 array gives its number. A zero-length axis gives empty lists, which lose the lengths of any axes after it. `arr.of` undoes this except for a rank-0 array (it rejects a bare number) and an array with a zero-length axis followed by other axes |
| `arr.eye` | The `n` × `n` identity matrix: ones on the diagonal, zeros elsewhere |
| `arr.get` | Get element at coordinate list `coords` in array `a`. Pipeline: `a arr.get(coords)` |
| `arr.set` | Return new array with element at `coords` set to `val`. Pipeline: `a arr.set(coords, val)` |
| `arr.shape` | Return shape of array `a` as a list of integers |
| `arr.dim` | The length of array `a` along `axis` (counting from 0): for a matrix, `a arr.dim(0)` is the number of rows and `a arr.dim(1)` the number of columns. An axis the array does not have is an error. Pipeline: `a arr.dim(axis)` |
| `arr.rank` | Return number of dimensions of array `a` |
| `arr.length` | Return total number of elements in array `a` |
| `arr.to-list` | Return flat list of elements in row-major order |
| `arr.array?` | True if `x` is an array |
| `arr.transpose` | Reverse all axes of array `a` |
| `arr.reshape` | Reshape array `a` to new shape (total elements must match). Pipeline: `a arr.reshape(shape)` |
| `arr.slice(axis, idx, a)` | Take a slice along `axis` at `idx`, reducing rank by 1. Pipeline: `a arr.slice(axis, idx)` |
| `arr.put` | Return a new array with the slice of `a` at `idx` along `axis` replaced by `sub`: the inverse of `arr.slice`, so `a arr.put(axis, idx, a arr.slice(axis, idx))` is `a`. `sub` must have the slice's shape (the shape of `a` without `axis`); a mismatch is an error. Pipeline: `a arr.put(0, 1, row)` replaces row 1 of a matrix |
| `arr.swap` | Return a new array with the slices of `a` at `i` and `j` along `axis` exchanged. Pipeline: `a arr.swap(0, 0, 2)` swaps rows 0 and 2 of a matrix |
| `arr.stack` | Join a non-empty list of arrays of equal shape along a new axis inserted at `axis`: stacking `n` arrays of shape `[w]` along axis 0 gives shape `[n, w]`, along axis 1 shape `[w, n]`. A shape mismatch is an error naming the element and both shapes; an empty list is an error |
| `arr.concat` | Join a non-empty list of arrays along the existing `axis`: their shapes must be equal except along `axis`, whose lengths add up. A shape mismatch is an error naming the element and both shapes; an empty list is an error |
| `arr.unstack` | The list of slices of `a` along `axis`, in order: undoing `arr.stack` (except along a zero-length axis, which gives an empty list, an error for `arr.stack`), so a matrix `arr.unstack(0)` gives its rows. Pipeline: `a arr.unstack(axis)` |
| `arr.add` | Element-wise addition; `b` may be a scalar |
| `arr.sub` | Element-wise subtraction; `b` may be a scalar |
| `arr.mul` | Element-wise multiplication; `b` may be a scalar |
| `arr.div` | Element-wise division; `b` may be a scalar |
| `arr.indices` | Return list of coordinate lists for all elements in row-major order |
| `arr.map(f, a)` | Apply `f` to each element, return new array of same shape |
| `arr.map-indexed(f, a)` | Apply `f(coords, val)` to each element, return new array of same shape |
| `arr.fold(f, init, a)` | Left-fold `f` over all elements of `a` in row-major order |
| `arr.neighbours(coords, offsets, a)` | Return list of values at valid neighbouring coordinates. Pipeline: `a arr.neighbours(coords, offsets)`. `offsets` is a list of offset lists (one per neighbour direction). Out-of-bounds neighbours are omitted |
| `arr.unit-arrays(shape)` | List of arrays with a single 1 at each coordinate position |
| `is-array?(x)` | True if `x` is an n-dimensional array |

### Building arrays and reading them back

An array holds numbers in a fixed shape: a list of lengths, one per axis.
`arr.of` takes the shape from nested lists, and `arr.to-nested` gives the
nested lists back, so a matrix is written and read as a list of rows:

```eu
m: arr.of[[1, 2, 3], [4, 5, 6]]
shape: m arr.shape          //=> [2, 3]
rows: m arr.dim(0)          //=> 2
cols: m arr.dim(1)          //=> 3
back: m arr.to-nested       //=> [[1, 2, 3], [4, 5, 6]]
```

Every list at one depth must have the same length. A ragged input, such as
`arr.of[[1, 2, 3], [4, 5]]`, is an error naming the first list that differs
(`arr.of element [1] has length 2, but element [0] has length 3`), and so
is anything that is not a list, a bare number included. `arr.of` and
`arr.to-nested` undo each other except in two cases. A zero-length axis
becomes empty lists, which lose the lengths of any axes after it
(`arr.zeros[0, 3] arr.to-nested` is `[]`), and a rank-0 array, such as a
slice of a vector, gives its number, which `arr.of` rejects.

`arr.dim(axis, a)` is a `number`, so it can bound a range or a loop without a
type warning, where `a arr.shape nth(0)` may fail and so is a `number?`.

`arr.eye(n)` is the `n` × `n` identity matrix:

```eu
i: arr.eye(3) arr.to-nested  //=> [[1, 0, 0], [0, 1, 0], [0, 0, 1]]
```

### Replacing and swapping slices

`arr.slice(axis, idx, a)` takes one slice out of an array; `arr.put(axis, idx,
sub, a)` puts one back, returning a new array with that slice replaced. `sub`
must have the slice's shape: the array's shape without `axis`.
`arr.swap(axis, i, j, a)` exchanges two slices. Each builds the new array in
one pass, so a row operation does not rebuild the array element by element:

```eu
m: arr.of[[1, 2, 3], [4, 5, 6]]
row-put: m arr.put(0, 1, arr.of[7, 8, 9]) arr.to-nested   //=> [[1, 2, 3], [7, 8, 9]]
col-put: m arr.put(1, 0, arr.of[0, 0]) arr.to-nested      //=> [[0, 2, 3], [0, 5, 6]]
row-swap: m arr.swap(0, 0, 1) arr.to-nested                 //=> [[4, 5, 6], [1, 2, 3]]
same: m arr.put(0, 1, m arr.slice(0, 1)) arr.to-nested      //=> [[1, 2, 3], [4, 5, 6]]
```

### Joining and splitting arrays

`arr.stack(axis, arrays)` joins arrays of one shape along a new axis, and
`arr.concat(axis, arrays)` joins arrays along an axis they already have,
whose lengths add up; their shapes must be equal on every other axis.
`arr.unstack(axis, a)` splits an array into the list of its slices along
`axis`, undoing `arr.stack` except along a zero-length axis (whose empty
list of slices `arr.stack` rejects):

```eu
rows: [arr.of[1, 2], arr.of[3, 4]]
by-row: rows arr.stack(0) arr.to-nested          //=> [[1, 2], [3, 4]]
by-col: rows arr.stack(1) arr.to-nested          //=> [[1, 3], [2, 4]]
m: arr.of[[1, 2], [3, 4]]
taller: [m, arr.of[[5, 6]]] arr.concat(0) arr.shape     //=> [3, 2]
wider: [m, arr.of[[0], [0]]] arr.concat(1) arr.to-nested //=> [[1, 2, 0], [3, 4, 0]]
cols: m arr.unstack(1) map(arr.to-list)          //=> [[1, 3], [2, 4]]
```

An empty list is an error. An element that is not an array is an error
naming its index, and a shape that does not fit names the element's index
and both shapes, for example
`arr.stack element 1 has shape [3], but element 0 has shape [2]`. There are
no `vstack` or `hstack` shorthands: name the axis.
