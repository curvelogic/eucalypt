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
any non-finite elements, but reading one as a number, with `arr.get`,
`arr.to-list` or `arr.neighbours` (and so `arr.to-nested`, `arr.map` and
`arr.fold`), or rendering it as output, is an error naming that function, such as `arr.get read an
element that is infinity, not a finite number`. On a `[0, 0]` array,
`arr.max(0)` gives an empty array, since no value is needed.
`arr.argmax` and `arr.argmin` give an index, which is always finite, so a
NaN along the axis gives its index there.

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
