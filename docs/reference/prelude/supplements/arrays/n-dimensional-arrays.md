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
