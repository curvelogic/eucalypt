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
