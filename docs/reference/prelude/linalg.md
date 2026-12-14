# Linear Algebra (experimental)

> **Experimental.** The `linalg` namespace is new: its names, its results and
> its tolerance rules may change in a later release without a deprecation
> period.

`linalg` works on matrices held as `arr` arrays of rank 2 (build one with
`arr.of` from a list of rows). It is written in eucalypt on top of the `arr`
functions.

### Row reduction

`linalg.rref(a)` reduces a matrix to reduced row echelon form by Gauss-Jordan
elimination with partial pivoting, and gives a block of three things:

- `rref` — the reduced matrix, the same shape as `a`. Its first `rank` rows
  each start with a 1, every other entry in that 1's column is exactly 0, and
  the remaining rows are exactly zero.
- `pivots` — the 0-based column indices of those leading 1s, ascending.
- `rank` — the number of pivots.

```eu
r: linalg.rref(arr.of[[1, 2, 3], [2, 4, 6], [1, 1, 1]])
pivots: r.pivots                 //=> [0, 1]
rank: r.rank                     //=> 2
reduced: r.rref arr.to-nested    //=> [[1, 0, -1], [0, 1, 2], [0, 0, 0]]
```

The arithmetic is floating-point, so entries other than the leading 1s and the
exact zeros can carry rounding error: compare them with `arr.close?` rather
than `=`.

An entry counts as zero when its magnitude is at most the tolerance. For
`linalg.rref` the tolerance is relative: 0.000000001 times the largest
magnitude in the matrix, so scaling a matrix does not change its rank.
`linalg.rref-tol(tol, a)` takes an absolute tolerance instead. A column whose
remaining entries are all within the tolerance has no pivot, and those
entries are set to exactly 0.

Every entry must be a finite number. A matrix (or, for `linalg.solve`, a
right-hand side) holding an infinity or a NaN is an error naming the function
called, and so is an elimination that overflows. Partial pivoting bounds the
multipliers for the rows below a pivot, but not for the rows above it, which
Gauss-Jordan elimination also clears, nor the division that normalises a
pivot row. So a matrix whose entries span a very wide range of magnitudes can
overflow, as can `linalg.rref-tol` with a very small tolerance that accepts a
tiny pivot.

### Solving linear systems

`linalg.solve(a, b)` solves `a x = b` for a matrix `a` of shape `[m, n]` and a
vector `b` of length `m`, by reducing the augmented matrix `[a | b]`. It gives
a block with `status`, `x` and `free`:

| `status` | `x` | `free` |
|----------|-----|--------|
| `:unique` | the solution, a vector of length `n` | `[]` |
| `:underdetermined` | one solution: every free variable 0 | the free variables' indices |
| `:inconsistent` | `null` | `[]` |

```eu
s: linalg.solve(arr.of[[1, 2, 0, 3], [0, 0, 1, 4]], arr.of[5, 6])
status: s.status                 //=> :underdetermined
free: s.free                     //=> [1, 3]
x: s.x arr.to-list               //=> [5, 0, 6, 0]
```

The free variables are the columns of `a` with no pivot. Any values for them
give a solution once the pivot variables are adjusted to match.

`linalg.solve` uses two relative tolerances. A column of `a` has a pivot only
where an entry exceeds 0.000000001 times the largest magnitude in `a`, as for
`linalg.rref(a)`, so a large `b` does not hide a pivot. The system is
inconsistent only where a reduced right-hand side entry with no pivot exceeds
0.000000001 times the largest magnitude in `a` and `b` together, so rounding
error in a large `b` is not mistaken for inconsistency:

```eu
big: linalg.solve(arr.of[[1]], arr.of[1000000000000])
status: big.status               //=> :unique
off: linalg.solve(arr.of[[1, 1], [1, 1]], arr.of[1000000000000, 1000001000000])
verdict: off.status              //=> :inconsistent
```

## Linear Algebra Functions

> Linear algebra on `arr` matrices: row reduction and linear systems. EXPERIMENTAL: names and results may change.

| Function | Description |
|----------|-------------|
| `linalg.rref(a)` | Reduced row echelon form of matrix `a` (a rank-2 array), as a block with keys `rref`, `pivots` and `rank`; see `linalg.rref-tol`. An entry is treated as zero when its magnitude is at most 0.000000001 times the largest magnitude in `a` (zero for an empty or all-zero matrix). EXPERIMENTAL |
| `linalg.rref-tol(tol, a)` | Reduced row echelon form of matrix `a` (a rank-2 array), treating an entry as zero when its magnitude is at most `tol` (a number, at least 0). Gauss-Jordan elimination with partial pivoting: in each column the pivot is the largest remaining entry by magnitude, the first on a tie. Gives a block: `rref`, an array of the shape of `a` whose first `rank` rows hold a leading 1, with every other entry of that 1's column exactly 0, and whose remaining rows are exactly zero; `pivots`, the ascending list of the 0-based columns that hold those leading 1s; and `rank`, the number of pivots. Other entries are floating-point: compare them with `arr.close?`. An entry of `a` that is infinite or NaN is an error, and so is an elimination that overflows to one. EXPERIMENTAL |
| `linalg.solve(a, b)` | Solve the linear system a x = b for matrix `a` (a rank-2 array of shape `[m, n]`) and vector `b` (a rank-1 array of length `m`), by Gauss-Jordan elimination of the augmented matrix `[a \| b]` with partial pivoting. Two tolerances apply: a column of `a` has a pivot only where an entry exceeds 0.000000001 times the largest magnitude in `a` (as for `linalg.rref(a)`), and the system is inconsistent only where a reduced right-hand side entry with no pivot exceeds 0.000000001 times the largest magnitude in `a` and `b` together; so scaling `b` alone does not change which columns of `a` have pivots. Gives a block with keys `status`, `x` and `free`. `status` is `:unique` when there is exactly one solution, `:underdetermined` when there are infinitely many, and `:inconsistent` when there is none. `x` is the solution vector (length `n`) when unique; when underdetermined, the particular solution with every free variable 0; and `null` when inconsistent. `free` is the ascending list of the 0-based indices of the free variables (the non-pivot columns of `a`): empty when unique or inconsistent. An entry of `a` or `b` that is infinite or NaN is an error. EXPERIMENTAL |
