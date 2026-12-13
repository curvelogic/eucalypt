//! N-dimensional array (tensor) type for the eucalypt VM.
//!
//! Arrays store `f64` values in a flat row-major buffer with shape
//! metadata. They provide O(1) coordinate-based indexing via stride
//! arithmetic.
//!
//! All storage lives in the GC heap (eu-oaz72.5): the shape and the
//! values are heap [`Array`]s of plain scalars, so the collector marks
//! and evacuates the buffers but traces nothing inside them. Operations
//! read through an `ndarray` view over the heap buffer and write their
//! result straight into a fresh heap buffer (eu-oaz72.159): no Rust-owned
//! intermediate array exists, so the result's storage is accounted by the
//! managed heap from the start.

use ndarray::{ArrayViewD, IxDyn};

use super::{
    alloc::{ScopedAllocator, StgObject},
    array::Array,
    collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
};
use crate::eval::error::ExecutionError;

/// An n-dimensional array of f64 values, stored entirely in the GC heap.
pub struct HeapNdArray {
    shape: Array<usize>,
    data: Array<f64>,
}

impl StgObject for HeapNdArray {}

impl GcScannable for HeapNdArray {
    fn scan<'a>(
        &'a self,
        scope: &'a dyn CollectorScope,
        marker: &mut CollectorHeapView<'a>,
        out: &mut Vec<ScanPtr<'a>>,
    ) {
        marker.scan_backing(&self.shape, scope, out);
        marker.scan_backing(&self.data, scope, out);
    }

    fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
        heap.update_backing(&mut self.shape);
        heap.update_backing(&mut self.data);
    }
}

impl HeapNdArray {
    /// Build an array of `shape` whose row-major elements come from
    /// `iter`, written directly into the heap. The iterator must yield
    /// exactly the product of `shape` items (callers guarantee it).
    fn build<'guard, A: ScopedAllocator<'guard>, I: IntoIterator<Item = f64>>(
        mem: &A,
        shape: &[usize],
        iter: I,
    ) -> Result<Self, ExecutionError> {
        let len: usize = shape.iter().product();
        let shape = Array::try_from_slice(mem, shape)?;
        let data = Array::try_from_exact_iter(mem, len, iter)?;
        Ok(HeapNdArray { shape, data })
    }

    /// An array of `shape` with every element `value`.
    pub fn filled<'guard, A: ScopedAllocator<'guard>>(
        mem: &A,
        shape: &[usize],
        value: f64,
    ) -> Result<Self, ExecutionError> {
        Self::build(mem, shape, std::iter::repeat(value))
    }

    /// The `n` × `n` identity matrix.
    pub fn identity<'guard, A: ScopedAllocator<'guard>>(
        mem: &A,
        n: usize,
    ) -> Result<Self, ExecutionError> {
        // Diagonal elements fall every `n + 1` places in row-major order.
        Self::build(
            mem,
            &[n, n],
            (0..n * n).map(|k| if k % (n + 1) == 0 { 1.0 } else { 0.0 }),
        )
    }

    /// An array of `shape` from flat row-major `values`, or `None` if the
    /// lengths disagree.
    pub fn from_flat<'guard, A: ScopedAllocator<'guard>>(
        mem: &A,
        shape: &[usize],
        values: &[f64],
    ) -> Result<Option<Self>, ExecutionError> {
        if shape.iter().product::<usize>() != values.len() {
            return Ok(None);
        }
        Self::build(mem, shape, values.iter().copied()).map(Some)
    }

    /// A read-only ndarray view over the heap buffer.
    pub fn view(&self) -> ArrayViewD<'_, f64> {
        ArrayViewD::from_shape(IxDyn(self.shape()), self.data.as_slice())
            .expect("HeapNdArray: shape and data length agree by construction")
    }

    /// Get the shape as a slice.
    pub fn shape(&self) -> &[usize] {
        self.shape.as_slice()
    }

    /// Get the number of dimensions (rank).
    pub fn rank(&self) -> usize {
        self.shape.len()
    }

    /// Get total number of elements.
    pub fn len(&self) -> usize {
        self.data.len()
    }

    /// Whether the array is empty.
    pub fn is_empty(&self) -> bool {
        self.data.is_empty()
    }

    /// Get element at the given coordinates. Returns None if out of bounds.
    pub fn get(&self, coords: &[usize]) -> Option<f64> {
        self.offset(coords)
            .and_then(|o| self.data.as_slice().get(o).copied())
    }

    /// The row-major offset of `coords`, or `None` if out of bounds or of
    /// the wrong rank.
    fn offset(&self, coords: &[usize]) -> Option<usize> {
        // Direct row-major offset: no view (and no shape validation) is
        // rebuilt per call. Shape and data agree by construction.
        let shape = self.shape();
        if coords.len() != shape.len() {
            return None;
        }
        let mut offset = 0usize;
        for (&c, &extent) in coords.iter().zip(shape) {
            if c >= extent {
                return None;
            }
            offset = offset * extent + c;
        }
        Some(offset)
    }

    /// A copy with the element at coords set to value, or `None` if
    /// `coords` is out of bounds.
    pub fn with_set<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
        coords: &[usize],
        value: f64,
    ) -> Result<Option<Self>, ExecutionError> {
        let Some(offset) = self.offset(coords) else {
            return Ok(None);
        };
        let data = self.data.as_slice();
        Self::build(
            mem,
            self.shape(),
            data.iter()
                .enumerate()
                .map(|(i, &x)| if i == offset { value } else { x }),
        )
        .map(Some)
    }

    /// The array reshaped to the given dimensions, or `None` if the element
    /// counts disagree.
    ///
    /// Only the shape is allocated: the result shares this array's data
    /// backing. That is sound because a `HeapNdArray`'s data is never
    /// written after construction (every operation builds a fresh buffer),
    /// and the collector traces a shared backing once and forwards both
    /// owners to the same evacuated copy.
    pub fn reshape<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
        new_shape: &[usize],
    ) -> Result<Option<Self>, ExecutionError> {
        if new_shape.iter().product::<usize>() != self.len() {
            return Ok(None);
        }
        Ok(Some(HeapNdArray {
            shape: Array::try_from_slice(mem, new_shape)?,
            data: self.data.clone(),
        }))
    }

    /// The transpose (axes reversed), stored row-major.
    pub fn transpose<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
    ) -> Result<Self, ExecutionError> {
        let t = self.view().reversed_axes();
        Self::build(mem, t.shape(), t.iter().copied())
    }

    /// The sub-array at `index` along `axis` (rank reduced by one), or
    /// `None` if either is out of bounds.
    pub fn slice_along<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
        axis: usize,
        index: usize,
    ) -> Result<Option<Self>, ExecutionError> {
        if axis >= self.rank() || index >= self.shape()[axis] {
            return Ok(None);
        }
        let full = self.view();
        let sub = full.index_axis(ndarray::Axis(axis), index);
        Self::build(mem, sub.shape(), sub.iter().copied()).map(Some)
    }

    /// The number of row-major elements one step along `axis` spans: the
    /// product of the extents after `axis`.
    fn axis_stride(&self, axis: usize) -> usize {
        self.shape()[axis + 1..].iter().product()
    }

    /// A copy with the sub-array at `index` along `axis` replaced by `sub`,
    /// the inverse of [`slice_along`](Self::slice_along). `None` if `axis`
    /// or `index` is out of bounds or `sub`'s shape is not the slice's
    /// shape (this array's shape without `axis`).
    pub fn with_put<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
        axis: usize,
        index: usize,
        sub: &HeapNdArray,
    ) -> Result<Option<Self>, ExecutionError> {
        if axis >= self.rank()
            || index >= self.shape()[axis]
            || sub.shape() != self.shape_without(axis).as_slice()
        {
            return Ok(None);
        }
        let stride = self.axis_stride(axis);
        let extent = self.shape()[axis];
        let data = self.data.as_slice();
        let sub_data = sub.data.as_slice();
        Self::build(
            mem,
            self.shape(),
            data.iter().enumerate().map(|(i, &x)| {
                if (i / stride) % extent == index {
                    // Element `i` lies in the replaced slice: its offset
                    // in `sub` drops the `axis` coordinate.
                    sub_data[(i / (stride * extent)) * stride + i % stride]
                } else {
                    x
                }
            }),
        )
        .map(Some)
    }

    /// A copy with the sub-arrays at `i` and `j` along `axis` exchanged,
    /// or `None` if `axis`, `i` or `j` is out of bounds.
    pub fn with_swap<'guard, A: ScopedAllocator<'guard>>(
        &self,
        mem: &A,
        axis: usize,
        i: usize,
        j: usize,
    ) -> Result<Option<Self>, ExecutionError> {
        if axis >= self.rank() || i >= self.shape()[axis] || j >= self.shape()[axis] {
            return Ok(None);
        }
        let stride = self.axis_stride(axis);
        let extent = self.shape()[axis];
        let data = self.data.as_slice();
        Self::build(
            mem,
            self.shape(),
            (0..data.len()).map(|k| {
                let c = (k / stride) % extent;
                // Moving from coordinate `c` to `to` along `axis` moves
                // the row-major offset by `(to - c) * stride`.
                let source = if c == i {
                    k - i * stride + j * stride
                } else if c == j {
                    k - j * stride + i * stride
                } else {
                    k
                };
                data[source]
            }),
        )
        .map(Some)
    }

    /// This array's shape with `axis` removed: the shape of a slice along
    /// it. `axis` must be in bounds.
    pub fn shape_without(&self, axis: usize) -> Vec<usize> {
        let mut shape = self.shape().to_vec();
        shape.remove(axis);
        shape
    }

    /// Join `parts`, which callers guarantee are non-empty and all of one
    /// shape, along a new axis inserted at `axis` (at most their rank).
    pub fn stack<'guard, A: ScopedAllocator<'guard>>(
        mem: &A,
        axis: usize,
        parts: &[&HeapNdArray],
    ) -> Result<Self, ExecutionError> {
        let part_shape = parts[0].shape();
        let mut shape = part_shape.to_vec();
        shape.insert(axis, parts.len());
        // Each part contributes one run of `inner` elements per step of
        // the axes before `axis`.
        let inner: usize = part_shape[axis..].iter().product();
        let outer: usize = part_shape[..axis].iter().product();
        let runs = (0..outer).flat_map(|o| {
            parts
                .iter()
                .flat_map(move |p| p.data.as_slice()[o * inner..(o + 1) * inner].iter())
        });
        Self::build(mem, &shape, runs.copied())
    }

    /// Join `parts`, which callers guarantee are non-empty, of one rank
    /// above `axis`, and of shapes equal except along `axis`, along the
    /// existing `axis`.
    pub fn concat<'guard, A: ScopedAllocator<'guard>>(
        mem: &A,
        axis: usize,
        parts: &[&HeapNdArray],
    ) -> Result<Self, ExecutionError> {
        let mut shape = parts[0].shape().to_vec();
        shape[axis] = parts.iter().map(|p| p.shape()[axis]).sum();
        let outer: usize = shape[..axis].iter().product();
        let runs = (0..outer).flat_map(|o| {
            parts.iter().flat_map(move |p| {
                // One step of the axes before `axis` spans a run of
                // `p.shape()[axis] * stride` of this part's elements.
                let run = p.shape()[axis] * p.axis_stride(axis);
                p.data.as_slice()[o * run..(o + 1) * run].iter()
            })
        });
        Self::build(mem, &shape, runs.copied())
    }

    /// Convert to a flat Vec of f64.
    pub fn to_flat_vec(&self) -> Vec<f64> {
        self.data.as_slice().to_vec()
    }

    /// Return all coordinate lists in row-major order.
    ///
    /// For an array of shape [d0, d1, ..., dn], returns a Vec of Vec<usize>
    /// where each inner Vec has length n.
    pub fn indices(&self) -> Vec<Vec<usize>> {
        let shape = self.shape();
        if shape.is_empty() {
            return vec![vec![]];
        }
        let n = self.len();
        // Compute strides: stride[k] = product(shape[k+1..])
        let mut strides = vec![1usize; shape.len()];
        for k in (0..shape.len().saturating_sub(1)).rev() {
            strides[k] = strides[k + 1] * shape[k + 1];
        }
        (0..n)
            .map(|flat| {
                shape
                    .iter()
                    .zip(strides.iter())
                    .map(|(&dim, &stride)| (flat / stride) % dim)
                    .collect()
            })
            .collect()
    }

    /// Return values at valid neighbouring coordinates.
    ///
    /// Given a coordinate list and a list of offset lists, adds each offset
    /// to the coordinate and returns the value at that position if it is
    /// within bounds (out-of-bounds neighbours are silently skipped).
    pub fn neighbours_values(&self, coords: &[usize], offsets: &[Vec<i64>]) -> Vec<f64> {
        let shape = self.shape();
        offsets
            .iter()
            .filter_map(|offset| {
                if offset.len() != coords.len() {
                    return None;
                }
                // Compute neighbour coords, checking bounds
                let neighbour: Vec<usize> = coords
                    .iter()
                    .zip(offset.iter())
                    .zip(shape.iter())
                    .map(|((&c, &o), &dim)| {
                        // An overflowing sum is out of bounds too.
                        let nc = i64::try_from(c).ok()?.checked_add(o)?;
                        if nc < 0 || nc >= dim as i64 {
                            None
                        } else {
                            Some(nc as usize)
                        }
                    })
                    .collect::<Option<Vec<usize>>>()?;
                self.get(&neighbour)
            })
            .collect()
    }

    /// Element-wise map with a function.
    pub fn map<'guard, A: ScopedAllocator<'guard>, F: Fn(f64) -> f64>(
        &self,
        mem: &A,
        f: F,
    ) -> Result<Self, ExecutionError> {
        Self::build(
            mem,
            self.shape(),
            self.data.as_slice().iter().map(|&x| f(x)),
        )
    }

    /// Element-wise binary operation, or `None` if the shapes differ.
    pub fn zip_with<'guard, A: ScopedAllocator<'guard>, F: Fn(f64, f64) -> f64>(
        &self,
        mem: &A,
        other: &HeapNdArray,
        f: F,
    ) -> Result<Option<Self>, ExecutionError> {
        if self.shape() != other.shape() {
            return Ok(None);
        }
        Self::build(
            mem,
            self.shape(),
            self.data
                .as_slice()
                .iter()
                .zip(other.data.as_slice())
                .map(|(&a, &b)| f(a, b)),
        )
        .map(Some)
    }

    /// Scalar broadcast: apply `f(element, scalar)` to every element.
    pub fn scalar_op<'guard, A: ScopedAllocator<'guard>, F: Fn(f64, f64) -> f64>(
        &self,
        mem: &A,
        scalar: f64,
        f: F,
    ) -> Result<Self, ExecutionError> {
        self.map(mem, |x| f(x, scalar))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::eval::memory::{heap::Heap, mutator::MutatorHeapView};

    fn heap_arr(view: &MutatorHeapView, shape: &[usize], vals: Vec<f64>) -> HeapNdArray {
        HeapNdArray::from_flat(view, shape, &vals).unwrap().unwrap()
    }

    #[test]
    fn zeros_creates_correct_shape() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = HeapNdArray::filled(&view, &[2, 3], 0.0).unwrap();
        assert_eq!(a.shape(), &[2, 3]);
        assert_eq!(a.len(), 6);
        assert_eq!(a.rank(), 2);
    }

    #[test]
    fn get_and_set() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 2], vec![1.0, 2.0, 3.0, 4.0]);
        assert_eq!(a.get(&[0, 0]), Some(1.0));
        assert_eq!(a.get(&[1, 1]), Some(4.0));
        assert_eq!(a.get(&[2, 0]), None);

        let b = a.with_set(&view, &[0, 1], 99.0).unwrap().unwrap();
        assert!(a.with_set(&view, &[2, 0], 1.0).unwrap().is_none());
        assert_eq!(b.get(&[0, 1]), Some(99.0));
        assert_eq!(a.get(&[0, 1]), Some(2.0)); // original unchanged
    }

    fn flat(a: &HeapNdArray) -> Vec<f64> {
        a.to_flat_vec()
    }

    #[test]
    fn put_replaces_one_slice_along_any_axis() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let row = heap_arr(&view, &[3], vec![7.0, 8.0, 9.0]);
        let col = heap_arr(&view, &[2], vec![0.0, -1.0]);
        let r = a.with_put(&view, 0, 1, &row).unwrap().unwrap();
        assert_eq!(flat(&r), vec![1.0, 2.0, 3.0, 7.0, 8.0, 9.0]);
        let c = a.with_put(&view, 1, 2, &col).unwrap().unwrap();
        assert_eq!(flat(&c), vec![1.0, 2.0, 0.0, 4.0, 5.0, -1.0]);
        // Shape mismatch, bad axis and bad index are rejected.
        assert!(a.with_put(&view, 0, 1, &col).unwrap().is_none());
        assert!(a.with_put(&view, 2, 0, &row).unwrap().is_none());
        assert!(a.with_put(&view, 0, 2, &row).unwrap().is_none());
        // Round trip with slice_along on a rank-3 array, middle axis.
        let cube = heap_arr(&view, &[2, 2, 2], (1..=8).map(f64::from).collect());
        let sub = heap_arr(&view, &[2, 2], vec![0.0; 4]);
        let p = cube.with_put(&view, 1, 1, &sub).unwrap().unwrap();
        assert_eq!(flat(&p), vec![1.0, 2.0, 0.0, 0.0, 5.0, 6.0, 0.0, 0.0]);
        let back = cube.slice_along(&view, 1, 0).unwrap().unwrap();
        let same = cube.with_put(&view, 1, 0, &back).unwrap().unwrap();
        assert_eq!(flat(&same), flat(&cube));
    }

    #[test]
    fn swap_exchanges_two_slices() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let rows = a.with_swap(&view, 0, 0, 1).unwrap().unwrap();
        assert_eq!(flat(&rows), vec![4.0, 5.0, 6.0, 1.0, 2.0, 3.0]);
        let cols = a.with_swap(&view, 1, 2, 0).unwrap().unwrap();
        assert_eq!(flat(&cols), vec![3.0, 2.0, 1.0, 6.0, 5.0, 4.0]);
        let same = a.with_swap(&view, 1, 1, 1).unwrap().unwrap();
        assert_eq!(flat(&same), flat(&a));
        assert!(a.with_swap(&view, 0, 0, 2).unwrap().is_none());
        assert!(a.with_swap(&view, 2, 0, 0).unwrap().is_none());
    }

    #[test]
    fn stack_inserts_a_new_axis() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2], vec![1.0, 2.0]);
        let b = heap_arr(&view, &[2], vec![3.0, 4.0]);
        let s0 = HeapNdArray::stack(&view, 0, &[&a, &b]).unwrap();
        assert_eq!(s0.shape(), &[2, 2]);
        assert_eq!(flat(&s0), vec![1.0, 2.0, 3.0, 4.0]);
        let s1 = HeapNdArray::stack(&view, 1, &[&a, &b]).unwrap();
        assert_eq!(s1.shape(), &[2, 2]);
        assert_eq!(flat(&s1), vec![1.0, 3.0, 2.0, 4.0]);
    }

    #[test]
    fn concat_joins_along_an_existing_axis() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 2], vec![1.0, 2.0, 3.0, 4.0]);
        let b = heap_arr(&view, &[2, 1], vec![5.0, 6.0]);
        let c1 = HeapNdArray::concat(&view, 1, &[&a, &b]).unwrap();
        assert_eq!(c1.shape(), &[2, 3]);
        assert_eq!(flat(&c1), vec![1.0, 2.0, 5.0, 3.0, 4.0, 6.0]);
        let r = heap_arr(&view, &[1, 2], vec![7.0, 8.0]);
        let c0 = HeapNdArray::concat(&view, 0, &[&a, &r]).unwrap();
        assert_eq!(c0.shape(), &[3, 2]);
        assert_eq!(flat(&c0), vec![1.0, 2.0, 3.0, 4.0, 7.0, 8.0]);
    }

    #[test]
    fn identity_has_ones_on_the_diagonal() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let i = HeapNdArray::identity(&view, 3).unwrap();
        assert_eq!(i.shape(), &[3, 3]);
        assert_eq!(flat(&i), vec![1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0]);
        assert_eq!(HeapNdArray::identity(&view, 0).unwrap().shape(), &[0, 0]);
    }

    #[test]
    fn reshape() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let b = a.reshape(&view, &[3, 2]).unwrap().unwrap();
        assert_eq!(b.shape(), &[3, 2]);
        assert_eq!(b.get(&[0, 0]), Some(1.0));
        assert_eq!(b.get(&[2, 1]), Some(6.0));
        assert!(a.reshape(&view, &[4, 2]).unwrap().is_none());
    }

    /// eu-oaz72.163: reshape allocates only the shape; the data backing is
    /// shared with the source, and a later `with_set` on either copies.
    #[test]
    fn reshape_shares_data_backing() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let b = a.reshape(&view, &[3, 2]).unwrap().unwrap();
        assert!(a.data.allocated_data().is_some());
        assert_eq!(a.data.allocated_data(), b.data.allocated_data());
        assert_ne!(a.shape.allocated_data(), b.shape.allocated_data());
        let c = b.with_set(&view, &[0, 0], 9.0).unwrap().unwrap();
        assert_ne!(c.data.allocated_data(), b.data.allocated_data());
        assert_eq!(a.get(&[0, 0]), Some(1.0));
        assert_eq!(b.get(&[0, 0]), Some(1.0));
        assert_eq!(c.get(&[0, 0]), Some(9.0));
    }

    #[test]
    fn neighbours_values_skips_out_of_bounds_and_wrong_rank() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let offsets = vec![
            vec![0, 1],
            vec![1, 0],
            vec![1, 2],
            vec![-1, 0],
            vec![0, 3],
            vec![0],
            vec![i64::MAX, 0],
        ];
        assert_eq!(a.neighbours_values(&[0, 0], &offsets), vec![2.0, 4.0, 6.0]);
        assert_eq!(
            a.neighbours_values(&[1, 2], &[vec![-1, -2], vec![0, -1]]),
            vec![1.0, 5.0]
        );
    }

    #[test]
    fn transpose_is_stored_row_major() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let t = a.transpose(&view).unwrap();
        assert_eq!(t.shape(), &[3, 2]);
        assert_eq!(t.get(&[0, 1]), Some(4.0));
        assert_eq!(t.to_flat_vec(), vec![1.0, 4.0, 2.0, 5.0, 3.0, 6.0]);
    }

    #[test]
    fn slice_along_axis() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2, 3], vec![1.0, 2.0, 3.0, 4.0, 5.0, 6.0]);
        let row0 = a.slice_along(&view, 0, 0).unwrap().unwrap();
        assert_eq!(row0.shape(), &[3]);
        assert_eq!(row0.to_flat_vec(), vec![1.0, 2.0, 3.0]);
        let col1 = a.slice_along(&view, 1, 1).unwrap().unwrap();
        assert_eq!(col1.to_flat_vec(), vec![2.0, 5.0]);
        assert!(a.slice_along(&view, 2, 0).unwrap().is_none());
    }

    #[test]
    fn zip_with_and_scalar_op() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[2], vec![1.0, 2.0]);
        let b = heap_arr(&view, &[2], vec![10.0, 20.0]);
        let c = a.zip_with(&view, &b, |x, y| x + y).unwrap().unwrap();
        assert_eq!(c.to_flat_vec(), vec![11.0, 22.0]);
        let d = a.scalar_op(&view, 10.0, |x, s| x * s).unwrap();
        assert_eq!(d.to_flat_vec(), vec![10.0, 20.0]);
    }

    #[test]
    fn get_matches_view_indexing() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let vals: Vec<f64> = (0..24).map(f64::from).collect();
        let arr = heap_arr(&view, &[2, 3, 4], vals);
        for i in 0..2 {
            for j in 0..3 {
                for k in 0..4 {
                    assert_eq!(
                        arr.get(&[i, j, k]),
                        arr.view().get(IxDyn(&[i, j, k])).copied()
                    );
                }
            }
        }
        assert_eq!(arr.get(&[2, 0, 0]), None);
        assert_eq!(arr.get(&[0, 3, 0]), None);
        assert_eq!(arr.get(&[0, 0]), None);
        assert_eq!(arr.get(&[0, 0, 0, 0]), None);
    }

    #[test]
    fn rank_zero_array() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = heap_arr(&view, &[], vec![7.0]);
        assert_eq!(a.rank(), 0);
        assert_eq!(a.len(), 1);
        assert_eq!(a.get(&[]), Some(7.0));
    }

    #[test]
    fn exact_iter_writes_in_place() {
        let heap = Heap::new();
        let view = MutatorHeapView::new(&heap);
        let a = Array::try_from_exact_iter(&view, 2, [1.0f64, 2.0, 3.0]).unwrap();
        assert_eq!(a.as_slice(), &[1.0, 2.0]);
        let b = Array::<f64>::try_from_exact_iter(&view, 0, std::iter::empty()).unwrap();
        assert!(b.is_empty());
    }
}
