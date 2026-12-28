//! Array (tensor) intrinsic implementations
//!
//! Provides construction, access, query, and transformation operations
//! on n-dimensional arrays backed by ndarray.

use ndarray::{ArrayView1, Axis};
use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::{display_f64, ExecutionError},
        machine::intrinsic::{
            AbiClosure, CallGlobal1, CallGlobal2, CallGlobal3, CallGlobal4, IntrinsicMachine,
            StgIntrinsic,
        },
        memory::{
            alloc::{ScopedAllocator, ScopedPtr},
            bump::MAX_ALLOC_SIZE,
            mutator::MutatorHeapView,
            ndarray::HeapNdArray,
            syntax::{Native, Ref},
        },
        types::IntrinsicType,
    },
};

use super::{
    force::{SeqKey, SeqList, SeqNumList},
    support::{
        machine_return_bool, machine_return_boxed_num, machine_return_heap_ndarray,
        machine_return_integer_lists, machine_return_num, native_type, ndarray_arg, num_arg,
    },
    syntax::{
        dsl::{app_bif, case, data, force, lambda, let_, local, lref, unbox_num, value},
        LambdaForm,
    },
    tags::DataConstructor,
};

// ---------------------------------------------------------------------------
// Construction
// ---------------------------------------------------------------------------

/// ARRAY.ZEROS(shape_list) — create an array of zeros
pub struct ArrayZeros;

impl StgIntrinsic for ArrayZeros {
    fn name(&self) -> &str {
        "ARRAY.ZEROS"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Force SeqNumList on the shape arg before calling execute
        let bif_index = self.bif_index();
        lambda(
            1, // [shape]
            force(
                SeqNumList.global(lref(0)),
                // [concrete_shape] [shape]
                app_bif(bif_index, vec![lref(0)]),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let shape = num_list_to_shape(machine, view, &args[0], "arr.zeros")?;
        machine_return_heap_ndarray(machine, view, HeapNdArray::filled(&view, &shape, 0.0)?)
    }
}

impl CallGlobal1 for ArrayZeros {}

/// ARRAY.FILL(shape_list, value) — create an array filled with value
pub struct ArrayFill;

impl StgIntrinsic for ArrayFill {
    fn name(&self) -> &str {
        "ARRAY.FILL"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Force SeqNumList on shape arg, then unbox+force value arg.
        //
        // Env trace (force uses from_closure, unbox uses env_from_data_args):
        // lambda:              lref(0)=shape, lref(1)=val
        // force(SeqNumList(shape)): lref(0)=concrete_shape, lref(1)=shape, lref(2)=val
        // unbox_num(val=lref(2)):   lref(0)=inner_num, lref(1)=concrete_shape, lref(2)=shape, lref(3)=val
        // force(inner_num):         lref(0)=raw_num, lref(1)=inner_num, lref(2)=concrete_shape, ...
        //
        // execute args: (shape=lref(2), val=lref(0))
        let bif_index = self.bif_index();
        lambda(
            2, // [shape, val]
            force(
                SeqNumList.global(lref(0)),
                unbox_num(
                    local(2),
                    force(local(0), app_bif(bif_index, vec![lref(2), lref(0)])),
                ),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let shape = num_list_to_shape(machine, view, &args[0], "arr.fill")?;
        let value = num_arg(machine, view, &args[1])?.as_f64().unwrap_or(0.0);
        machine_return_heap_ndarray(machine, view, HeapNdArray::filled(&view, &shape, value)?)
    }
}

impl CallGlobal2 for ArrayFill {}

/// ARRAY.FROM_FLAT(shape_list, values_list) — create from flat data
pub struct ArrayFromFlat;

impl StgIntrinsic for ArrayFromFlat {
    fn name(&self) -> &str {
        "ARRAY.FROM_FLAT"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Force SeqNumList on both shape and values args.
        // After first force: lref(0)=concrete_shape, lref(1)=shape, lref(2)=vals
        // After second force: lref(0)=concrete_vals, lref(1)=concrete_shape, lref(2)=shape, lref(3)=vals
        let bif_index = self.bif_index();
        lambda(
            2, // [shape, vals]
            force(
                SeqNumList.global(lref(0)),
                force(
                    SeqNumList.global(lref(2)),
                    app_bif(bif_index, vec![lref(1), lref(0)]),
                ),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let shape = num_list_to_shape(machine, view, &args[0], "arr.from-flat")?;
        let values = num_list_to_f64_vec(machine, view, &args[1])?;
        let smid = machine.annotation();
        let data_len = values.len();
        match HeapNdArray::from_flat(&view, &shape, &values)? {
            Some(arr) => machine_return_heap_ndarray(machine, view, arr),
            None => {
                let expected: usize = shape.iter().product();
                Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!(
                        "shape {shape:?} requires {expected} elements but {data_len} were provided"
                    ),
                ))
            }
        }
    }
}

impl CallGlobal2 for ArrayFromFlat {}

// ---------------------------------------------------------------------------
// Access and query
// ---------------------------------------------------------------------------

/// ARRAY.GET(coords_list, array) — get element at coordinates
///
/// Arg order is (coords, array) so pipeline style works:
/// `my_array arr.get([0, 1])` = `ARRAY.GET([0, 1], my_array)`
pub struct ArrayGet;

impl StgIntrinsic for ArrayGet {
    fn name(&self) -> &str {
        "ARRAY.GET"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // SeqNumList on coords (lref(0)), force array (lref(1)).
        // After SeqNumList force: lref(0)=concrete_coords, lref(1)=coords, lref(2)=array
        // After force(array):     lref(0)=forced_array, lref(1)=concrete_coords, lref(2)=coords, lref(3)=array
        //
        // execute args: (coords=lref(1), array=lref(0))
        // Result is boxed as BoxedNumber to match the default wrapper convention.
        let bif_index = self.bif_index();
        lambda(
            2, // [coords, array]
            force(
                SeqNumList.global(lref(0)),
                force(
                    local(2),
                    let_(
                        vec![value(app_bif(bif_index, vec![lref(1), lref(0)]))],
                        data(DataConstructor::BoxedNumber.tag(), vec![lref(0)]),
                    ),
                ),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let coords = num_list_to_coords("arr.get", machine, view, &args[0])?;
        let smid = machine.annotation();
        let arr = ndarray_arg(machine, view, &args[1])?;
        match arr.get(&coords) {
            Some(val) => machine_return_num(machine, view, finite_element(smid, "arr.get", val)?),
            None => Err(ExecutionError::ArrayNdIndexOutOfBounds(smid, coords)),
        }
    }
}

impl CallGlobal2 for ArrayGet {}

/// ARRAY.SET(array, coords_list, value) — return new array with element set
pub struct ArraySet;

impl StgIntrinsic for ArraySet {
    fn name(&self) -> &str {
        "ARRAY.SET"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Arg order: (coords, val, array) for pipeline use.
        // SeqNumList on coords (lref(0)), unbox+force val (lref(1)), force array (lref(2)).
        //
        // Env trace:
        // lambda:                    lref(0)=coords, lref(1)=val, lref(2)=array
        // force(SeqNumList(coords)): lref(0)=concrete_coords, lref(1)=coords, lref(2)=val, lref(3)=array
        // unbox_num(val=lref(2)):    lref(0)=inner_num, lref(1)=concrete_coords, lref(2)=coords, lref(3)=val, lref(4)=array
        // force(inner_num):          lref(0)=raw_num, lref(1)=inner_num, lref(2)=concrete_coords, lref(3)=coords, lref(4)=val, lref(5)=array
        // force(array=lref(5)):      lref(0)=forced_array, lref(1)=raw_num, lref(2)=inner_num, lref(3)=concrete_coords, ...
        //
        // execute args: (coords=lref(3), val=lref(1), array=lref(0))
        let bif_index = self.bif_index();
        lambda(
            3, // [coords, val, array]
            force(
                SeqNumList.global(lref(0)),
                unbox_num(
                    local(2),
                    force(
                        local(0),
                        force(
                            local(5),
                            app_bif(bif_index, vec![lref(3), lref(1), lref(0)]),
                        ),
                    ),
                ),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let coords = num_list_to_coords("arr.set", machine, view, &args[0])?;
        let smid = machine.annotation();
        let value = num_arg(machine, view, &args[1])?.as_f64().unwrap_or(0.0);
        let arr = ndarray_arg(machine, view, &args[2])?;
        match arr.with_set(&view, &coords, value)? {
            Some(new_arr) => machine_return_heap_ndarray(machine, view, new_arr),
            None => Err(ExecutionError::ArrayNdIndexOutOfBounds(smid, coords)),
        }
    }
}

impl CallGlobal3 for ArraySet {}

/// ARRAY.SHAPE(array) — return shape as a list of numbers
pub struct ArrayShape;

impl StgIntrinsic for ArrayShape {
    fn name(&self) -> &str {
        "ARRAY.SHAPE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        let shape = arr.shape();
        usize_slice_to_list(machine, view, shape)
    }
}

impl CallGlobal1 for ArrayShape {}

/// ARRAY.RANK(array) — return number of dimensions
pub struct ArrayRank;

impl StgIntrinsic for ArrayRank {
    fn name(&self) -> &str {
        "ARRAY.RANK"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        machine_return_num(machine, view, Number::from(arr.rank() as u64))
    }
}

impl CallGlobal1 for ArrayRank {}

/// ARRAY.LENGTH(array) — return total number of elements
pub struct ArrayLength;

impl StgIntrinsic for ArrayLength {
    fn name(&self) -> &str {
        "ARRAY.LENGTH"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        machine_return_num(machine, view, Number::from(arr.len() as u64))
    }
}

impl CallGlobal1 for ArrayLength {}

/// ARRAY.TO_LIST(array) — return flat list of numbers
pub struct ArrayToList;

impl StgIntrinsic for ArrayToList {
    fn name(&self) -> &str {
        "ARRAY.TO_LIST"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let arr = ndarray_arg(machine, view, &args[0])?;
        let values = arr.to_flat_vec();
        f64_vec_to_list(machine, view, smid, "arr.to-list", &values)
    }
}

impl CallGlobal1 for ArrayToList {}

/// ARRAY.ISARRAY(x) — check if argument is an array
pub struct ArrayIsArray;

impl StgIntrinsic for ArrayIsArray {
    fn name(&self) -> &str {
        "ARRAY.ISARRAY"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        // resolve_native returns Err for non-natives (e.g. lists, blocks).
        // In that case, the value is definitely not an array.
        let is_array = machine
            .resolve_native(view, &args[0])
            .map(|n| matches!(n, Native::NdArray(_)))
            .unwrap_or(false);
        machine_return_bool(machine, view, is_array)
    }
}

impl CallGlobal1 for ArrayIsArray {}

// ---------------------------------------------------------------------------
// Transformations
// ---------------------------------------------------------------------------

/// ARRAY.TRANSPOSE(array) — reverse all axes
pub struct ArrayTranspose;

impl StgIntrinsic for ArrayTranspose {
    fn name(&self) -> &str {
        "ARRAY.TRANSPOSE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        machine_return_heap_ndarray(machine, view, arr.transpose(&view)?)
    }
}

impl CallGlobal1 for ArrayTranspose {}

/// ARRAY.RESHAPE(array, new_shape) — reshape to new dimensions
pub struct ArrayReshape;

impl StgIntrinsic for ArrayReshape {
    fn name(&self) -> &str {
        "ARRAY.RESHAPE"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Arg order: (new_shape, array) for pipeline use.
        // SeqNumList on new_shape (lref(0)), force array (lref(1)).
        //
        // Env trace:
        // lambda:                       lref(0)=new_shape, lref(1)=array
        // force(SeqNumList(new_shape)): lref(0)=concrete_shape, lref(1)=new_shape, lref(2)=array
        // force(array=lref(2)):         lref(0)=forced_array, lref(1)=concrete_shape, lref(2)=new_shape, lref(3)=array
        //
        // execute args: (new_shape=lref(1), array=lref(0))
        let bif_index = self.bif_index();
        lambda(
            2, // [new_shape, array]
            force(
                SeqNumList.global(lref(0)),
                force(local(2), app_bif(bif_index, vec![lref(1), lref(0)])),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let new_shape = num_list_to_shape(machine, view, &args[0], "arr.reshape")?;
        let smid = machine.annotation();
        let arr = ndarray_arg(machine, view, &args[1])?;
        let old_total: usize = arr.shape().iter().product();
        match arr.reshape(&view, &new_shape)? {
            Some(reshaped) => machine_return_heap_ndarray(machine, view, reshaped),
            None => {
                let new_total: usize = new_shape.iter().product();
                Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!(
                        "cannot reshape {total} elements into shape {new_shape:?} \
                         ({new_total} elements required)",
                        total = old_total,
                    ),
                ))
            }
        }
    }
}

impl CallGlobal2 for ArrayReshape {}

/// ARRAY.SLICE(array, axis, index) — slice along axis, reducing rank
pub struct ArraySlice;

impl StgIntrinsic for ArraySlice {
    fn name(&self) -> &str {
        "ARRAY.SLICE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let arr = ndarray_arg(machine, view, &args[0])?;
        let axis = array_index(
            "arr.slice",
            "axis",
            num_arg(machine, view, &args[1])?.as_f64(),
            smid,
        )?;
        let index = array_index(
            "arr.slice",
            "index",
            num_arg(machine, view, &args[2])?.as_f64(),
            smid,
        )?;
        match arr.slice_along(&view, axis, index)? {
            Some(sliced) => machine_return_heap_ndarray(machine, view, sliced),
            None => Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "axis {axis} or index {index} is out of bounds for array of shape {:?}",
                    arr.shape()
                ),
            )),
        }
    }
}

impl CallGlobal3 for ArraySlice {}

/// ARRAY.ADD(a, b) — element-wise addition (array+array or array+scalar)
pub struct ArrayAdd;

impl StgIntrinsic for ArrayAdd {
    fn name(&self) -> &str {
        "ARRAY.ADD"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        array_binop(machine, view, &args[0], &args[1], |a, b| a + b)
    }
}

impl CallGlobal2 for ArrayAdd {}

/// ARRAY.SUB(a, b) — element-wise subtraction
pub struct ArraySub;

impl StgIntrinsic for ArraySub {
    fn name(&self) -> &str {
        "ARRAY.SUB"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        array_binop(machine, view, &args[0], &args[1], |a, b| a - b)
    }
}

impl CallGlobal2 for ArraySub {}

/// ARRAY.MUL(a, b) — element-wise multiplication
pub struct ArrayMul;

impl StgIntrinsic for ArrayMul {
    fn name(&self) -> &str {
        "ARRAY.MUL"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        array_binop(machine, view, &args[0], &args[1], |a, b| a * b)
    }
}

impl CallGlobal2 for ArrayMul {}

/// ARRAY.DIV(a, b) — element-wise division
pub struct ArrayDiv;

impl StgIntrinsic for ArrayDiv {
    fn name(&self) -> &str {
        "ARRAY.DIV"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        array_binop(machine, view, &args[0], &args[1], |a, b| a / b)
    }
}

impl CallGlobal2 for ArrayDiv {}

// ---------------------------------------------------------------------------
// Higher-order support
// ---------------------------------------------------------------------------

/// The coordinates of every element of an array of `shape`, in row-major (C)
/// order: one empty list for a rank-0 array, none for an empty one.
///
/// Made one at a time, since the list of them all is far larger than the
/// array.
fn row_major_coordinates(shape: Vec<usize>) -> impl Iterator<Item = Vec<usize>> {
    let len: usize = shape.iter().product();
    (0..len).map(move |flat| {
        let mut rest = flat;
        let mut coords: Vec<usize> = shape
            .iter()
            .rev()
            .map(|&extent| {
                let c = rest % extent;
                rest /= extent;
                c
            })
            .collect();
        coords.reverse();
        coords
    })
}

/// ARRAY.INDICES(array) — return list of coordinate lists in row-major order
///
/// For an array of shape [d0, d1, ..., dn], returns a eucalypt list of
/// n-element number lists, one per element, in row-major (C) order.
/// This enables `arr.map-indexed` in the prelude.
pub struct ArrayIndices;

impl StgIntrinsic for ArrayIndices {
    fn name(&self) -> &str {
        "ARRAY_INDICES"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        let coordinates = row_major_coordinates(arr.shape().to_vec());
        machine_return_integer_lists(machine, view, coordinates)
    }
}

impl CallGlobal1 for ArrayIndices {}

/// ARRAY.NEIGHBOURS(coords_list, offsets_flat_list, rank_num, array)
///
/// Given a coordinate list, a flat list of offsets (length = n_offsets * rank),
/// the rank, and an array, returns the values at all valid neighbouring
/// coordinates. Out-of-bounds neighbours are silently omitted.
///
/// The prelude wrapper `arr.neighbours(a, coords, offsets)` handles
/// flattening the offsets list-of-lists via `offsets mapcat(identity)` and extracts
/// `a arr.rank` before calling this intrinsic.
pub struct ArrayNeighbours;

impl StgIntrinsic for ArrayNeighbours {
    fn name(&self) -> &str {
        "ARRAY_NEIGHBOURS"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Args: (coords, offsets_flat, rank, array)
        //
        // Env trace:
        // lambda(4):                    lref(0)=coords, lref(1)=offsets_flat, lref(2)=rank, lref(3)=array
        // force(SeqNumList(coords)):    lref(0)=c_coords, lref(1)=coords, lref(2)=offsets_flat, lref(3)=rank, lref(4)=array
        // force(SeqNumList(offsets)):   lref(0)=c_offsets, lref(1)=c_coords, lref(2)=coords, lref(3)=offsets_flat, lref(4)=rank, lref(5)=array
        // unbox_num(rank=local(4)):     lref(0)=inner_rank, lref(1)=c_offsets, lref(2)=c_coords, lref(3)=coords, lref(4)=offsets_flat, lref(5)=rank, lref(6)=array
        // force(inner_rank=local(0)):   lref(0)=forced_rank, lref(1)=inner_rank, lref(2)=c_offsets, lref(3)=c_coords, lref(4)=coords, lref(5)=offsets_flat, lref(6)=rank, lref(7)=array
        // force(array=local(7)):        lref(0)=forced_array, lref(1)=forced_rank, lref(2)=inner_rank, lref(3)=c_offsets, lref(4)=c_coords, ...
        //
        // execute args: (coords=lref(4), offsets=lref(3), rank=lref(1), array=lref(0))
        let bif_index = self.bif_index();
        lambda(
            4, // [coords, offsets_flat, rank, array]
            force(
                SeqNumList.global(lref(0)),
                force(
                    SeqNumList.global(lref(2)),
                    unbox_num(
                        local(4),
                        force(
                            local(0),
                            force(
                                local(7),
                                app_bif(bif_index, vec![lref(4), lref(3), lref(1), lref(0)]),
                            ),
                        ),
                    ),
                ),
            ),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let coords = num_list_to_coords("arr.neighbours", machine, view, &args[0])?;
        let offsets_flat = num_list_to_offsets("arr.neighbours", machine, view, &args[1])?;
        let rank = num_arg(machine, view, &args[2])?.as_f64().unwrap_or(0.0) as usize;
        let arr = ndarray_arg(machine, view, &args[3])?;

        // Reshape flat offsets into Vec<Vec<i64>> using rank
        let offsets: Vec<Vec<i64>> = if rank == 0 || offsets_flat.is_empty() {
            vec![]
        } else {
            offsets_flat.chunks(rank).map(|c| c.to_vec()).collect()
        };

        let values = arr.neighbours_values(&coords, &offsets);
        let smid = machine.annotation();
        f64_vec_to_list(machine, view, smid, "arr.neighbours", &values)
    }
}

// ---------------------------------------------------------------------------
// Construction from and conversion to nested lists; shape and structure
// ---------------------------------------------------------------------------

/// ARRAY.OF(xss) — build an array from nested lists of numbers, taking the
/// shape from the nesting.
///
/// The wrapper deep-forces the argument with [`SeqKey`], which unboxes
/// every number and rebuilds every list at any depth, so `execute` reads
/// the whole structure without forcing. The extent of each axis is the
/// length of the first list at that depth; any list of another length, or
/// any element at the wrong depth, is a ragged input and an error naming
/// its index path.
pub struct ArrayOf;

impl StgIntrinsic for ArrayOf {
    fn name(&self) -> &str {
        "ARRAY.OF"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // lambda:                lref(0)=xss
        // force(SeqKey(xss)):    lref(0)=forced, lref(1)=xss
        let bif_index = self.bif_index();
        lambda(
            1, // [xss]
            force(SeqKey.global(lref(0)), app_bif(bif_index, vec![lref(0)])),
        )
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        // Anything but a list (a bare number included) is rejected: the
        // shape comes from the nesting, so there must be some.
        let not_list = |found: String| {
            ExecutionError::ArrayElement(
                smid,
                format!("arr.of expects nested lists of numbers, but was given {found}"),
            )
        };
        if let Ok(native) = machine.resolve_native(view, &args[0]) {
            return Err(not_list(with_article(&native_type(&native))));
        }
        let root = machine.resolve_closure(view, &args[0])?;
        if list_items(machine, view, &root, smid)?.is_none() {
            return Err(not_list(describe_value(machine, view, &root)));
        }

        // The shape: the length of the first list at each depth.
        let mut dims = Vec::new();
        let mut first = root.clone();
        while let Some(items) = list_items(machine, view, &first, smid)? {
            dims.push(items.len() as f64);
            match items.into_iter().next() {
                Some(head) => first = head,
                None => break,
            }
        }
        let shape = validate_shape(smid, "arr.of", &dims)?;

        let mut values = Vec::with_capacity(shape.iter().product());
        collect_nested(machine, view, &root, &shape, &mut values, smid)?;
        match HeapNdArray::from_flat(&view, &shape, &values)? {
            Some(arr) => machine_return_heap_ndarray(machine, view, arr),
            // Every element was checked against the shape as it was read.
            None => Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!("arr.of read {} elements for shape {shape:?}", values.len()),
            )),
        }
    }
}

impl CallGlobal1 for ArrayOf {}

/// The items of `value` if it is a (forced) list, or `None` if it is not
/// a list at all.
fn list_items(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
    smid: Smid,
) -> Result<Option<Vec<AbiClosure>>, ExecutionError> {
    let mut items = Vec::new();
    let mut current = value.clone();
    loop {
        match machine.data_tag(view, &current) {
            Some(tag) if tag == DataConstructor::ListCons.tag() => {
                let malformed = || ExecutionError::Panic(smid, "malformed cons cell".to_string());
                items.push(
                    machine
                        .data_field(view, &current, 0)
                        .ok_or_else(malformed)?,
                );
                current = machine
                    .data_field(view, &current, 1)
                    .ok_or_else(malformed)?;
            }
            Some(tag) if tag == DataConstructor::ListNil.tag() => return Ok(Some(items)),
            _ if items.is_empty() => return Ok(None),
            _ => {
                return Err(ExecutionError::NotValue(
                    smid,
                    "expected list data".to_string(),
                ))
            }
        }
    }
}

/// Read the elements of the nested list `root` into `out` in row-major
/// order, checking each level against `shape`.
///
/// The walk keeps its own stack of partly read lists rather than
/// recursing, so the depth of the nesting (the rank) is bounded by the
/// heap, not by the native stack.
fn collect_nested(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    root: &AbiClosure,
    shape: &[usize],
    out: &mut Vec<f64>,
    smid: Smid,
) -> Result<(), ExecutionError> {
    // Each frame is a list being read and the index of the item in hand;
    // `path` holds those indices, so it is the index path of `current`.
    let mut frames: Vec<(Vec<AbiClosure>, usize)> = Vec::new();
    let mut path: Vec<usize> = Vec::new();
    let mut current = root.clone();
    loop {
        if let Some(items) = check_nested(machine, view, &current, shape, &path, out, smid)? {
            if let Some(head) = items.first() {
                current = head.clone();
                frames.push((items, 0));
                path.push(0);
                continue;
            }
        }
        // Move to the next item, climbing out of every finished list.
        loop {
            let Some((items, index)) = frames.last_mut() else {
                return Ok(());
            };
            *index += 1;
            if let Some(item) = items.get(*index) {
                current = item.clone();
                if let Some(last) = path.last_mut() {
                    *last = *index;
                }
                break;
            }
            frames.pop();
            path.pop();
        }
    }
}

/// Check one element of an `arr.of` input, at index `path`, against
/// `shape`: a list of the right length gives its items to read next; a
/// number at full depth is pushed to `out`; anything else is an error
/// naming the element.
fn check_nested(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
    shape: &[usize],
    path: &[usize],
    out: &mut Vec<f64>,
    smid: Smid,
) -> Result<Option<Vec<AbiClosure>>, ExecutionError> {
    let depth = path.len();
    // The element every other at this depth is measured against, for an
    // error: the one reached by following first elements, whose index is
    // all zeros.
    let reference = || format_path(&vec![0; depth]);
    match (shape.get(depth), list_items(machine, view, value, smid)?) {
        (Some(&extent), Some(items)) => {
            if items.len() != extent {
                return Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!(
                        "arr.of element {} has length {}, but element {} has length {extent}",
                        format_path(path),
                        items.len(),
                        reference(),
                    ),
                ));
            }
            Ok(Some(items))
        }
        // A number where a list is expected is a ragged input; anything
        // else is the wrong kind of element at any depth.
        (Some(&extent), None) => match element_native(machine, view, value) {
            Some(Native::Num(_)) => Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "arr.of element {} is a number, but element {} is a list of length {extent}",
                    format_path(path),
                    reference(),
                ),
            )),
            _ => Err(ExecutionError::ArrayElement(
                smid,
                format!(
                    "arr.of element {} is {}, but arr.of takes nested lists of numbers and element {} is a list of length {extent}",
                    format_path(path),
                    describe_value(machine, view, value),
                    reference(),
                ),
            )),
        },
        (None, Some(_)) => Err(ExecutionError::ArrayShapeMismatch(
            smid,
            format!(
                "arr.of element {} is a list, but element {} is a number",
                format_path(path),
                reference(),
            ),
        )),
        (None, None) => match element_native(machine, view, value) {
            Some(Native::Num(n)) => {
                out.push(n.as_f64().unwrap_or(0.0));
                Ok(None)
            }
            _ => Err(ExecutionError::ArrayElement(
                smid,
                format!(
                    "arr.of element {} is {}; array elements must be numbers",
                    format_path(path),
                    describe_value(machine, view, value),
                ),
            )),
        },
    }
}

/// An index path as a coordinate list, e.g. `[1, 0]`.
fn format_path(path: &[usize]) -> String {
    let parts: Vec<String> = path.iter().map(|k| k.to_string()).collect();
    format!("[{}]", parts.join(", "))
}

/// The native value of a forced element: a raw native, or the contents of
/// a boxed number, string or symbol. Anything else, a list or block whose
/// first field happens to be native included, has none.
fn element_native(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
) -> Option<Native> {
    let dc: Option<DataConstructor> = machine
        .data_tag(view, value)
        .and_then(|tag| tag.try_into().ok());
    match dc {
        None
        | Some(
            DataConstructor::BoxedNumber
            | DataConstructor::BoxedString
            | DataConstructor::BoxedSymbol,
        ) => machine.value_native(view, value),
        Some(_) => None,
    }
}

/// Describe a forced value with its article, for an error: "a number",
/// "an array", "a list", "a block", and so on.
fn describe_value(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    value: &AbiClosure,
) -> String {
    let dc: Option<DataConstructor> = machine
        .data_tag(view, value)
        .and_then(|tag| tag.try_into().ok());
    match dc {
        Some(DataConstructor::BoxedTypeData) => "type data".to_string(),
        Some(DataConstructor::ListNil | DataConstructor::ListCons) => "a list".to_string(),
        Some(DataConstructor::Block) => "a block".to_string(),
        Some(DataConstructor::BoolTrue | DataConstructor::BoolFalse) => "a boolean".to_string(),
        Some(DataConstructor::Unit) => "null".to_string(),
        _ => match machine.value_native(view, value) {
            Some(native) => with_article(&native_type(&native)),
            None if dc.is_some() => "a structured value".to_string(),
            // No data tag and no native: an unsaturated lambda or partial
            // application.
            None => "a function".to_string(),
        },
    }
}

/// The article-prefixed name of an intrinsic type ("a number", "an array").
fn with_article(ty: &IntrinsicType) -> String {
    let name = ty.to_string();
    match name.chars().next() {
        Some('a' | 'e' | 'i' | 'o' | 'u') => format!("an {name}"),
        _ => format!("a {name}"),
    }
}

/// ARRAY.EYE(n) — the `n` × `n` identity matrix.
pub struct ArrayEye;

impl StgIntrinsic for ArrayEye {
    fn name(&self) -> &str {
        "ARRAY.EYE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let n = index_arg("arr.eye", "size", machine, view, &args[0])?;
        validate_shape(smid, "arr.eye", &[n as f64, n as f64])?;
        machine_return_heap_ndarray(machine, view, HeapNdArray::identity(&view, n)?)
    }
}

impl CallGlobal1 for ArrayEye {}

/// ARRAY.PUT(axis, idx, sub, array) — replace the slice at `idx` along
/// `axis` with `sub`: the inverse of ARRAY.SLICE.
pub struct ArrayPut;

impl StgIntrinsic for ArrayPut {
    fn name(&self) -> &str {
        "ARRAY.PUT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.put", "axis", machine, view, &args[0])?;
        let index = index_arg("arr.put", "index", machine, view, &args[1])?;
        let sub = array_operand("arr.put", "sub-array", machine, view, &args[2])?;
        let arr = array_operand("arr.put", "array", machine, view, &args[3])?;
        check_axis("arr.put", axis, arr.rank(), smid)?;
        check_index("arr.put", "index", index, axis, arr.shape(), smid)?;
        let slice_shape = arr.shape_without(axis);
        if sub.shape() != slice_shape.as_slice() {
            return Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "arr.put sub-array has shape {:?}, but a slice along axis {axis} of an array of shape {:?} has shape {slice_shape:?}",
                    sub.shape(),
                    arr.shape(),
                ),
            ));
        }
        match arr.with_put(&view, axis, index, &sub)? {
            Some(result) => machine_return_heap_ndarray(machine, view, result),
            None => Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!("arr.put could not place the sub-array at index {index} along axis {axis}"),
            )),
        }
    }
}

impl CallGlobal4 for ArrayPut {}

/// ARRAY.SWAP(axis, i, j, array) — exchange the slices at `i` and `j`
/// along `axis`.
pub struct ArraySwap;

impl StgIntrinsic for ArraySwap {
    fn name(&self) -> &str {
        "ARRAY.SWAP"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.swap", "axis", machine, view, &args[0])?;
        let i = index_arg("arr.swap", "index", machine, view, &args[1])?;
        let j = index_arg("arr.swap", "index", machine, view, &args[2])?;
        let arr = array_operand("arr.swap", "array", machine, view, &args[3])?;
        check_axis("arr.swap", axis, arr.rank(), smid)?;
        check_index("arr.swap", "index", i, axis, arr.shape(), smid)?;
        check_index("arr.swap", "index", j, axis, arr.shape(), smid)?;
        match arr.with_swap(&view, axis, i, j)? {
            Some(result) => machine_return_heap_ndarray(machine, view, result),
            None => Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!("arr.swap could not swap indices {i} and {j} along axis {axis}"),
            )),
        }
    }
}

impl CallGlobal4 for ArraySwap {}

/// ARRAY.DIM(axis, array) — the extent of `array` along `axis`.
pub struct ArrayDim;

impl StgIntrinsic for ArrayDim {
    fn name(&self) -> &str {
        "ARRAY.DIM"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.dim", "axis", machine, view, &args[0])?;
        let arr = array_operand("arr.dim", "array", machine, view, &args[1])?;
        check_axis("arr.dim", axis, arr.rank(), smid)?;
        let extent = arr.shape()[axis];
        machine_return_num(machine, view, Number::from(extent as u64))
    }
}

impl CallGlobal2 for ArrayDim {}

/// ARRAY.UNSTACK(axis, array) — the list of slices along `axis`, in order.
pub struct ArrayUnstack;

impl StgIntrinsic for ArrayUnstack {
    fn name(&self) -> &str {
        "ARRAY.UNSTACK"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.unstack", "axis", machine, view, &args[0])?;
        let arr = array_operand("arr.unstack", "array", machine, view, &args[1])?;
        check_axis("arr.unstack", axis, arr.rank(), smid)?;
        let mut items = Vec::with_capacity(arr.shape()[axis]);
        for index in 0..arr.shape()[axis] {
            let slice = arr.slice_along(&view, axis, index)?.ok_or_else(|| {
                ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!("arr.unstack could not take slice {index} along axis {axis}"),
                )
            })?;
            let ptr = view.alloc(slice)?.as_ptr();
            items.push(machine.native_value(view, Native::NdArray(ptr))?);
        }
        machine.return_closure_list(view, items)
    }
}

impl CallGlobal2 for ArrayUnstack {}

/// ARRAY.STACK(axis, arrays) — join equal-shape arrays along a new axis.
pub struct ArrayStack;

impl StgIntrinsic for ArrayStack {
    fn name(&self) -> &str {
        "ARRAY.STACK"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        join_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.stack", "axis", machine, view, &args[0])?;
        let parts = array_list_arg("arr.stack", machine, view, &args[1])?;
        let parts: Vec<&HeapNdArray> = parts.iter().map(|p| &**p).collect();
        let rank = parts[0].rank();
        if axis > rank {
            return Err(ExecutionError::ArrayArgument(
                smid,
                format!(
                    "arr.stack axis {axis} is out of bounds: arrays of rank {rank} stack along a new axis 0 to {rank}"
                ),
            ));
        }
        for (k, part) in parts.iter().enumerate().skip(1) {
            if part.shape() != parts[0].shape() {
                return Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!(
                        "arr.stack element {k} has shape {:?}, but element 0 has shape {:?}; stacked arrays must have equal shapes",
                        part.shape(),
                        parts[0].shape(),
                    ),
                ));
            }
        }
        let mut dims: Vec<f64> = parts[0].shape().iter().map(|&d| d as f64).collect();
        dims.insert(axis, parts.len() as f64);
        validate_shape(smid, "arr.stack", &dims)?;
        machine_return_heap_ndarray(machine, view, HeapNdArray::stack(&view, axis, &parts)?)
    }
}

impl CallGlobal2 for ArrayStack {}

/// ARRAY.CONCAT(axis, arrays) — join arrays along an existing axis.
pub struct ArrayConcat;

impl StgIntrinsic for ArrayConcat {
    fn name(&self) -> &str {
        "ARRAY.CONCAT"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        join_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let axis = index_arg("arr.concat", "axis", machine, view, &args[0])?;
        let parts = array_list_arg("arr.concat", machine, view, &args[1])?;
        let parts: Vec<&HeapNdArray> = parts.iter().map(|p| &**p).collect();
        check_axis("arr.concat", axis, parts[0].rank(), smid)?;
        let first = parts[0].shape();
        for (k, part) in parts.iter().enumerate().skip(1) {
            let shape = part.shape();
            let compatible = shape.len() == first.len()
                && shape
                    .iter()
                    .zip(first)
                    .enumerate()
                    .all(|(d, (a, b))| d == axis || a == b);
            if !compatible {
                return Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!(
                        "arr.concat element {k} has shape {shape:?}, but element 0 has shape {first:?}; joined arrays must have equal shapes except along axis {axis}"
                    ),
                ));
            }
        }
        let mut dims: Vec<f64> = first.iter().map(|&d| d as f64).collect();
        dims[axis] = parts.iter().map(|p| p.shape()[axis] as f64).sum();
        validate_shape(smid, "arr.concat", &dims)?;
        machine_return_heap_ndarray(machine, view, HeapNdArray::concat(&view, axis, &parts)?)
    }
}

impl CallGlobal2 for ArrayConcat {}

/// The wrapper for ARRAY.STACK and ARRAY.CONCAT: force a list of arrays
/// with [`SeqList`] (its spine, and each element only to WHNF, so a long
/// or infinite list given as an element is never walked), then unbox and
/// force the axis. A value that is not a non-empty list is passed through
/// at WHNF, so the intrinsic can name it in its error.
fn join_wrapper(index: usize) -> LambdaForm {
    let bif_index = crate::eval::intrinsics::bif_index(index);
    // In either branch the list is at lref(0) and the axis at lref(axis)
    // on entry. unbox_num then force push two frames:
    //   [raw_axis] [inner] [list] ...  so execute args: (lref(0), lref(2)).
    let call = |axis: usize| {
        unbox_num(
            local(axis),
            force(local(0), app_bif(bif_index, vec![lref(0), lref(2)])),
        )
    };
    lambda(
        2, // [axis, arrays]
        case(
            local(1),
            vec![(
                DataConstructor::ListCons.tag(),
                // [h t] [axis arrays]
                // force(SeqList(arrays)): [forced_list] [h t] [axis arrays]
                force(SeqList.global(lref(3)), call(3)),
            )],
            // Anything else, at WHNF: [forced] [axis arrays]
            call(1),
        ),
    )
}

/// Read a forced list of arrays for `func`, rejecting an empty list or an
/// element that is not an array, naming its index.
fn array_list_arg<'guard>(
    func: &str,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'guard>,
    arg: &Ref,
) -> Result<Vec<ScopedPtr<'guard, HeapNdArray>>, ExecutionError> {
    let smid = machine.annotation();
    let root = machine.resolve_closure(view, arg)?;
    let Some(items) = list_items(machine, view, &root, smid)? else {
        return Err(ExecutionError::ArrayElement(
            smid,
            format!(
                "{func} expects a list of arrays, but was given {}",
                describe_value(machine, view, &root)
            ),
        ));
    };
    if items.is_empty() {
        return Err(ExecutionError::ArrayArgument(
            smid,
            format!("{func} needs at least one array, but the list is empty"),
        ));
    }
    items
        .iter()
        .enumerate()
        .map(|(k, item)| match element_native(machine, view, item) {
            Some(Native::NdArray(ptr)) => Ok(view.scoped(ptr)),
            _ => Err(ExecutionError::ArrayElement(
                smid,
                format!(
                    "{func} element {k} is {}, not an array",
                    describe_value(machine, view, item)
                ),
            )),
        })
        .collect()
}

/// Read the array argument `what` of `func`, rejecting anything else
/// with an error naming the function and the argument.
fn array_operand<'guard>(
    func: &str,
    what: &str,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'guard>,
    arg: &Ref,
) -> Result<ScopedPtr<'guard, HeapNdArray>, ExecutionError> {
    let found = match machine.resolve_native(view, arg) {
        Ok(Native::NdArray(ptr)) => return Ok(view.scoped(ptr)),
        Ok(native) => with_article(&native_type(&native)),
        Err(_) => {
            let closure = machine.resolve_closure(view, arg)?;
            describe_value(machine, view, &closure)
        }
    };
    Err(ExecutionError::ArrayElement(
        machine.annotation(),
        format!("{func} {what} is {found}, not an array"),
    ))
}

/// Read an axis or index argument for `func` as a `usize`, rejecting a
/// negative or non-integer value.
fn index_arg(
    func: &str,
    what: &str,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<usize, ExecutionError> {
    let smid = machine.annotation();
    let n = num_arg(machine, view, arg)?.as_f64();
    array_index(func, what, n, smid)
}

/// Reject an `axis` that an array of `rank` does not have.
fn check_axis(func: &str, axis: usize, rank: usize, smid: Smid) -> Result<(), ExecutionError> {
    if axis < rank {
        Ok(())
    } else {
        Err(ExecutionError::ArrayArgument(
            smid,
            format!(
                "{func} axis {axis} is out of bounds for an array of rank {rank}{}",
                if rank == 0 {
                    String::new()
                } else {
                    format!(" (axes are 0 to {})", rank - 1)
                }
            ),
        ))
    }
}

/// Reject an `index` beyond the extent of `shape` along `axis` (which is
/// in bounds).
fn check_index(
    func: &str,
    what: &str,
    index: usize,
    axis: usize,
    shape: &[usize],
    smid: Smid,
) -> Result<(), ExecutionError> {
    let extent = shape[axis];
    if index < extent {
        Ok(())
    } else {
        Err(ExecutionError::ArrayArgument(
            smid,
            format!(
                "{func} {what} {index} is out of bounds for axis {axis} of length {extent} (array shape {shape:?})"
            ),
        ))
    }
}

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

/// Extract a list of coordinate offsets from a cons-list, rejecting a
/// non-integer offset rather than truncating it. An offset may be
/// negative; one too large for an `i64` saturates, which leaves the
/// neighbour it names out of bounds, as it is.
fn num_list_to_offsets(
    func: &str,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<Vec<i64>, ExecutionError> {
    let smid = machine.annotation();
    let nums = super::support::collect_num_list(machine, view, arg.clone())?;
    nums.into_iter()
        .map(|n| {
            require_integer(func, "offset", n, smid)?;
            Ok(n as i64)
        })
        .collect()
}

/// Reject a non-integer (or non-finite) array coordinate, offset, axis,
/// index or dimension `n`, naming the function and what `n` is.
fn require_integer(func: &str, what: &str, n: f64, smid: Smid) -> Result<(), ExecutionError> {
    if n.fract() != 0.0 || !n.is_finite() {
        Err(ExecutionError::ArrayNonIntegerIndex(
            smid,
            format!("{func} {what}"),
            n,
        ))
    } else {
        Ok(())
    }
}

/// Extract a list of array coordinates from a cons-list, rejecting a
/// negative or non-integer coordinate rather than truncating it.
fn num_list_to_coords(
    func: &str,
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<Vec<usize>, ExecutionError> {
    let smid = machine.annotation();
    let nums = super::support::collect_num_list(machine, view, arg.clone())?;
    nums.into_iter()
        .map(|n| array_index(func, "coordinate", Some(n), smid))
        .collect()
}

/// Convert a single array coordinate, axis or index to a `usize`,
/// rejecting a negative or non-integer value.
fn array_index(
    func: &str,
    what: &str,
    n: Option<f64>,
    smid: Smid,
) -> Result<usize, ExecutionError> {
    let n = n.unwrap_or(f64::NAN);
    require_integer(func, what, n, smid)?;
    if n < 0.0 {
        Err(ExecutionError::ArrayNegativeIndex(
            smid,
            format!("{func} {what}"),
            n,
        ))
    } else if n >= usize::MAX as f64 {
        // Converting would saturate and report the wrong number: name
        // the value given (capped for display), not `usize::MAX`.
        Err(ExecutionError::ArrayShapeMismatch(
            smid,
            format!(
                "{func} {what} {} is out of bounds: it exceeds the largest possible array index",
                display_f64(n)
            ),
        ))
    } else {
        Ok(n as usize)
    }
}

/// The most elements one array can hold: its values are a single heap
/// object of `f64`s, and the heap allocates no object larger than
/// [`MAX_ALLOC_SIZE`] bytes; nor can Rust allocate more than
/// `isize::MAX` bytes, the tighter of the two on 32-bit targets such as
/// wasm32.
const MAX_ARRAY_ELEMENTS: usize = element_limit(MAX_ALLOC_SIZE, isize::MAX as usize);

/// The most `f64` elements that fit in one allocation, given the heap's
/// largest object (`max_alloc` bytes) and the target's `isize::MAX`.
const fn element_limit(max_alloc: usize, isize_max: usize) -> usize {
    let bytes = if max_alloc < isize_max {
        max_alloc
    } else {
        isize_max
    };
    bytes / std::mem::size_of::<f64>()
}

/// The most dimensions an array may have.
const MAX_ARRAY_RANK: usize = 32;

/// Extract an array shape from a cons-list of numbers, for the array
/// function `function` (named in any error).
///
/// Every dimension is validated before anything is allocated, so that
/// no shape reaches `ndarray` that it would panic on or try to allocate
/// beyond the heap's largest object.
fn num_list_to_shape(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    function: &str,
) -> Result<Vec<usize>, ExecutionError> {
    let smid = machine.annotation();
    let dims = super::support::collect_num_list(machine, view, arg.clone())?;
    validate_shape(smid, function, &dims)
}

/// Check a shape given as numbers: at most [`MAX_ARRAY_RANK`] dimensions,
/// each a non-negative whole number, and the shape no larger than any array
/// can be. Every function that can create an array of a higher rank than
/// its arguments calls this.
///
/// The product of the dimensions, counting a zero dimension as 1, is held
/// to [`MAX_ARRAY_ELEMENTS`]. For an array with elements that product is
/// its element count. An empty array (some dimension zero) allocates
/// nothing, but rendering it emits one empty sequence per sub-array: a
/// shape such as `[1e18, 0]` would be accepted and then never finish
/// rendering, so it is rejected here with an error of its own.
///
/// Every non-zero dimension counts, wherever the zero is, so a
/// leading-zero shape such as `[0, 1e5, 1e5]` is rejected too, although
/// it renders as `[]`. The reason is that `arr.transpose` does not
/// re-validate the shape: it would turn `[0, 1e5, 1e5]` into
/// `[1e5, 1e5, 0]`, which would never finish rendering. Bounding the shape
/// where it is built keeps every rearrangement of it safe.
fn validate_shape(smid: Smid, function: &str, dims: &[f64]) -> Result<Vec<usize>, ExecutionError> {
    if dims.len() > MAX_ARRAY_RANK {
        return Err(ExecutionError::ArrayTooManyDimensions(
            smid,
            function.to_string(),
            dims.len(),
            MAX_ARRAY_RANK,
        ));
    }
    let empty = dims.contains(&0.0);
    let too_large = || {
        let rendered: Vec<String> = dims.iter().map(|d| display_f64(*d)).collect();
        let shape = format!("[{}]", rendered.join(", "));
        if empty {
            ExecutionError::ArrayEmptyShapeTooLarge(
                smid,
                function.to_string(),
                shape,
                MAX_ARRAY_ELEMENTS,
            )
        } else {
            ExecutionError::ArrayTooLarge(smid, function.to_string(), shape, MAX_ARRAY_ELEMENTS)
        }
    };
    let limit = MAX_ARRAY_ELEMENTS;
    let mut shape = Vec::with_capacity(dims.len());
    let mut count: usize = 1;
    for &d in dims {
        if d.is_finite() && d.fract() == 0.0 && d > limit as f64 {
            return Err(too_large());
        }
        let n = array_index(function, "dimension", Some(d), smid)?;
        if n != 0 {
            count = count
                .checked_mul(n)
                .filter(|&c| c <= limit)
                .ok_or_else(too_large)?;
        }
        shape.push(n);
    }
    Ok(shape)
}

/// Extract a list of numbers as f64 from a cons-list
fn num_list_to_f64_vec(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
) -> Result<Vec<f64>, ExecutionError> {
    super::support::collect_num_list(machine, view, arg.clone())
}

/// Build a cons-list of numbers from a slice of usize
fn usize_slice_to_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    values: &[usize],
) -> Result<(), ExecutionError> {
    super::support::machine_return_integers(machine, view, values.to_vec())
}

/// Build a cons-list of numbers from array elements read by `func`.
///
/// An array may hold infinities and NaN, but reading one as a number is
/// an error naming `func` (owner decision 81), not a silent 0.
fn f64_vec_to_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    smid: Smid,
    func: &str,
    values: &[f64],
) -> Result<(), ExecutionError> {
    for &x in values {
        finite_element(smid, func, x)?;
    }
    super::support::machine_return_num_list(machine, view, values.to_vec())
}

/// Dispatch a binary operation on arrays, supporting array+array and array+scalar
pub(crate) fn array_binop<F: Fn(f64, f64) -> f64>(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    a_ref: &Ref,
    b_ref: &Ref,
    f: F,
) -> Result<(), ExecutionError> {
    let a_native = machine.resolve_native(view, a_ref)?;
    let b_native = machine.resolve_native(view, b_ref)?;

    let smid = machine.annotation();
    match (a_native, b_native) {
        (Native::NdArray(a_ptr), Native::NdArray(b_ptr)) => {
            let a = view.scoped(a_ptr);
            let b = view.scoped(b_ptr);
            let a_shape = a.shape().to_vec();
            let b_shape = b.shape().to_vec();
            match a.zip_with(&view, &b, f)? {
                Some(result) => machine_return_heap_ndarray(machine, view, result),
                None => Err(ExecutionError::ArrayShapeMismatch(
                    smid,
                    format!("arrays have incompatible shapes {a_shape:?} and {b_shape:?} for element-wise operation"),
                )),
            }
        }
        (Native::NdArray(a_ptr), Native::Num(n)) => {
            let a = view.scoped(a_ptr);
            let scalar = n.as_f64().unwrap_or(0.0);
            machine_return_heap_ndarray(machine, view, a.scalar_op(&view, scalar, f)?)
        }
        (Native::Num(n), Native::NdArray(b_ptr)) => {
            let b = view.scoped(b_ptr);
            let scalar = n.as_f64().unwrap_or(0.0);
            machine_return_heap_ndarray(machine, view, b.scalar_op(&view, scalar, |x, s| f(s, x))?)
        }
        _ => Err(ExecutionError::ArrayShapeMismatch(
            smid,
            "array arithmetic requires at least one array operand; both arguments are scalars"
                .to_string(),
        )),
    }
}

// ---------------------------------------------------------------------------
// Maths: reductions along an axis, element-wise unary maths, products and
// approximate equality
// ---------------------------------------------------------------------------

/// How a non-finite value `x` is named in an error message: `NaN`,
/// `infinity` or `-infinity`.
pub(crate) fn non_finite_name(x: f64) -> &'static str {
    if x.is_nan() {
        "NaN"
    } else if x > 0.0 {
        "infinity"
    } else {
        "-infinity"
    }
}

/// Convert an array element read as a number by `func`, raising an error
/// naming `func` when the element is not finite.
fn finite_element(smid: Smid, func: &str, x: f64) -> Result<Number, ExecutionError> {
    Number::from_f64(x).ok_or_else(|| {
        let what = non_finite_name(x);
        ExecutionError::MathFunction(
            smid,
            format!(
                "{func} read an element that is {what}, not a finite number\n  \
                 help: an array may hold infinities and NaN (as from a division by zero), \
                 but reading one as a number is an error"
            ),
        )
    })
}

/// The number result `x` of the array function `func`, as a eucalypt
/// number. Array elements may be non-finite (an element-wise division by
/// zero), and a sum or product may overflow, but a eucalypt number cannot
/// hold an infinity or NaN, so a non-finite result is an error naming the
/// function rather than a number standing in for it.
fn finite_result(smid: Smid, func: &str, x: f64) -> Result<Number, ExecutionError> {
    Number::from_f64(x).ok_or_else(|| {
        let what = non_finite_name(x);
        let help = if x.is_nan() {
            "a NaN in the array (as from 0 / 0) propagates to the result"
        } else {
            "an element of the array is infinite (as from a division by zero), \
             or the result overflowed"
        };
        ExecutionError::MathFunction(
            smid,
            format!("result of {func} is {what}, not a finite number\n  help: {help}"),
        )
    })
}

/// Return an array of `shape` holding `values`, computed by the array
/// function `func`. The values always number the shape's elements; were
/// they not, that is reported as an error rather than a panic.
fn return_computed_array(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    func: &str,
    shape: &[usize],
    values: &[f64],
) -> Result<(), ExecutionError> {
    match HeapNdArray::from_flat(&view, shape, values)? {
        Some(result) => machine_return_heap_ndarray(machine, view, result),
        None => Err(ExecutionError::ArrayShapeMismatch(
            machine.annotation(),
            format!(
                "{func} computed {} values for an array of shape {shape:?}",
                values.len()
            ),
        )),
    }
}

/// A reduction along one axis of an array.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Reduction {
    Sum,
    Max,
    Min,
    ArgMax,
    ArgMin,
}

impl Reduction {
    /// The prelude function, for errors.
    fn function(self) -> &'static str {
        match self {
            Reduction::Sum => "arr.sum",
            Reduction::Max => "arr.max",
            Reduction::Min => "arr.min",
            Reduction::ArgMax => "arr.argmax",
            Reduction::ArgMin => "arr.argmin",
        }
    }

    /// Reduce one lane: the elements along the axis at one position of
    /// the other axes, in order. A lane is empty only for `Sum`, which
    /// gives 0; the caller rejects an empty axis for the others.
    fn lane(self, lane: ArrayView1<'_, f64>) -> f64 {
        let greater = |x: f64, best: f64| x > best;
        let less = |x: f64, best: f64| x < best;
        match self {
            // Folded from +0.0 so that an empty sum is 0, not -0.
            Reduction::Sum => lane.iter().fold(0.0, |acc, &x| acc + x),
            Reduction::Max => lane[extreme_index(lane, greater)],
            Reduction::Min => lane[extreme_index(lane, less)],
            Reduction::ArgMax => extreme_index(lane, greater) as f64,
            Reduction::ArgMin => extreme_index(lane, less) as f64,
        }
    }
}

/// The index of the first element of a non-empty lane that no later
/// element `beats`, so the first index wins a tie. A NaN wins outright
/// and propagates, as in numpy: the first NaN is the result.
fn extreme_index(lane: ArrayView1<'_, f64>, beats: impl Fn(f64, f64) -> bool) -> usize {
    let mut best = 0;
    for (i, &x) in lane.iter().enumerate() {
        if lane[best].is_nan() {
            break;
        }
        if x.is_nan() || beats(x, lane[best]) {
            best = i;
        }
    }
    best
}

/// Reduce `args[1]` along the axis `args[0]`, dropping that axis. A
/// vector reduces to a number rather than a rank-0 array, which could
/// not be used as one.
fn reduce_along_axis(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    args: &[Ref],
    reduction: Reduction,
) -> Result<(), ExecutionError> {
    let func = reduction.function();
    let smid = machine.annotation();
    let axis = array_index(
        func,
        "axis",
        num_arg(machine, view, &args[0])?.as_f64(),
        smid,
    )?;
    let arr = ndarray_arg(machine, view, &args[1])?;
    let shape = arr.shape().to_vec();
    if axis >= shape.len() {
        return Err(ExecutionError::ArrayShapeMismatch(
            smid,
            format!("{func} axis {axis} is out of bounds for an array of shape {shape:?}"),
        ));
    }
    let mut result_shape = shape.clone();
    result_shape.remove(axis);
    let result_len: usize = result_shape.iter().product();
    if shape[axis] == 0 && result_len > 0 && reduction != Reduction::Sum {
        return Err(ExecutionError::ArrayShapeMismatch(
            smid,
            format!(
                "{func} axis {axis} is empty in an array of shape {shape:?}, \
                 so it has no element to choose"
            ),
        ));
    }
    let reduced = arr.view().map_axis(Axis(axis), |lane| reduction.lane(lane));
    let values: Vec<f64> = reduced.iter().copied().collect();
    if result_shape.is_empty() {
        machine_return_boxed_num(machine, view, finite_result(smid, func, values[0])?)
    } else {
        return_computed_array(machine, view, func, &result_shape, &values)
    }
}

macro_rules! reduction_intrinsic {
    ($(#[$doc:meta])* $ty:ident, $name:literal, $reduction:expr) => {
        $(#[$doc])*
        pub struct $ty;

        impl StgIntrinsic for $ty {
            fn name(&self) -> &str {
                $name
            }

            fn execute(
                &self,
                machine: &mut dyn IntrinsicMachine,
                view: MutatorHeapView<'_>,
                _emitter: &mut dyn Emitter,
                args: &[Ref],
            ) -> Result<(), ExecutionError> {
                reduce_along_axis(machine, view, args, $reduction)
            }
        }

        impl CallGlobal2 for $ty {}
    };
}

reduction_intrinsic!(
    /// ARRAY.SUM(axis, array) — sum along `axis`, dropping it
    ArraySum,
    "ARRAY.SUM",
    Reduction::Sum
);
reduction_intrinsic!(
    /// ARRAY.MAX(axis, array) — maximum along `axis`, dropping it
    ArrayMax,
    "ARRAY.MAX",
    Reduction::Max
);
reduction_intrinsic!(
    /// ARRAY.MIN(axis, array) — minimum along `axis`, dropping it
    ArrayMin,
    "ARRAY.MIN",
    Reduction::Min
);
reduction_intrinsic!(
    /// ARRAY.ARGMAX(axis, array) — index of the first maximum along `axis`
    ArrayArgMax,
    "ARRAY.ARGMAX",
    Reduction::ArgMax
);
reduction_intrinsic!(
    /// ARRAY.ARGMIN(axis, array) — index of the first minimum along `axis`
    ArrayArgMin,
    "ARRAY.ARGMIN",
    Reduction::ArgMin
);

/// ARRAY.ABS(array) — element-wise absolute value
pub struct ArrayAbs;

impl StgIntrinsic for ArrayAbs {
    fn name(&self) -> &str {
        "ARRAY.ABS"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        machine_return_heap_ndarray(machine, view, arr.map(&view, f64::abs)?)
    }
}

impl CallGlobal1 for ArrayAbs {}

/// ARRAY.NEG(array) — element-wise negation
pub struct ArrayNeg;

impl StgIntrinsic for ArrayNeg {
    fn name(&self) -> &str {
        "ARRAY.NEG"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let arr = ndarray_arg(machine, view, &args[0])?;
        // `0 - x` rather than `-x`, so that 0 negates to 0, not -0, as
        // the scalar `negate` does.
        machine_return_heap_ndarray(machine, view, arr.map(&view, |x| 0.0 - x)?)
    }
}

impl CallGlobal1 for ArrayNeg {}

/// ARRAY.DOT(a, b) — the dot product of two vectors of equal length
pub struct ArrayDot;

impl StgIntrinsic for ArrayDot {
    fn name(&self) -> &str {
        "ARRAY.DOT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let a = ndarray_arg(machine, view, &args[0])?;
        let b = ndarray_arg(machine, view, &args[1])?;
        let (sa, sb) = (a.shape(), b.shape());
        if sa.len() != 1 || sb.len() != 1 {
            return Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "arr.dot needs two vectors (rank-1 arrays), but the shapes are {sa:?} and {sb:?}"
                ),
            ));
        }
        if sa != sb {
            return Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!("arr.dot vectors differ in length: the shapes are {sa:?} and {sb:?}"),
            ));
        }
        let product = a
            .view()
            .iter()
            .zip(b.view().iter())
            .fold(0.0, |acc, (&x, &y)| acc + x * y);
        // Returned boxed, with an unknown result type in the catalogue, so
        // the intrinsic runs at the call and its errors point there; a
        // `num()` result would defer it to whatever forces the number.
        machine_return_boxed_num(machine, view, finite_result(smid, "arr.dot", product)?)
    }
}

impl CallGlobal2 for ArrayDot {}

/// ARRAY.MATMUL(a, b) — matrix product of a matrix with a matrix or a
/// vector
pub struct ArrayMatmul;

impl StgIntrinsic for ArrayMatmul {
    fn name(&self) -> &str {
        "ARRAY.MATMUL"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let smid = machine.annotation();
        let a = ndarray_arg(machine, view, &args[0])?;
        let b = ndarray_arg(machine, view, &args[1])?;
        let (sa, sb) = (a.shape().to_vec(), b.shape().to_vec());
        if sa.len() != 2 || !(sb.len() == 1 || sb.len() == 2) {
            return Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "arr.matmul needs a matrix and then a matrix or a vector, \
                     but the shapes are {sa:?} and {sb:?}"
                ),
            ));
        }
        let (m, k) = (sa[0], sa[1]);
        if sb[0] != k {
            return Err(ExecutionError::ArrayShapeMismatch(
                smid,
                format!(
                    "arr.matmul inner dimensions differ: the shapes are {sa:?} and {sb:?}, \
                     and {k} columns do not match {} rows",
                    sb[0]
                ),
            ));
        }
        let n = if sb.len() == 2 { sb[1] } else { 1 };
        let result_shape = if sb.len() == 2 { vec![m, n] } else { vec![m] };
        // The product can be far larger than either factor.
        let dims: Vec<f64> = result_shape.iter().map(|&d| d as f64).collect();
        validate_shape(smid, "arr.matmul", &dims)?;

        let a_data = a.to_flat_vec();
        let b_data = b.to_flat_vec();
        let mut out = vec![0.0; m * n];
        for i in 0..m {
            let row = &mut out[i * n..(i + 1) * n];
            for p in 0..k {
                let aip = a_data[i * k + p];
                let b_row = &b_data[p * n..(p + 1) * n];
                for (o, &bpj) in row.iter_mut().zip(b_row) {
                    *o += aip * bpj;
                }
            }
        }
        return_computed_array(machine, view, "arr.matmul", &result_shape, &out)
    }
}

impl CallGlobal2 for ArrayMatmul {}

/// ARRAY.CLOSE(tol, a, b) — whether `a` and `b` have equal shapes and
/// every pair of elements is within absolute tolerance `tol`
pub struct ArrayClose;

impl StgIntrinsic for ArrayClose {
    fn name(&self) -> &str {
        "ARRAY.CLOSE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let tol = num_arg(machine, view, &args[0])?
            .as_f64()
            .unwrap_or(f64::NAN);
        let a = ndarray_arg(machine, view, &args[1])?;
        let b = ndarray_arg(machine, view, &args[2])?;
        let close = a.shape() == b.shape()
            && a.view()
                .iter()
                .zip(b.view().iter())
                .all(|(&x, &y)| elements_close(tol, x, y));
        machine_return_bool(machine, view, close)
    }
}

impl CallGlobal3 for ArrayClose {}

/// Whether two array elements are within absolute tolerance `tol`, as
/// numpy's `isclose` judges them: when either is infinite they are close
/// only if equal (an infinity of the same sign), whatever the tolerance;
/// otherwise their difference must be at most `tol`. A NaN is never close
/// to anything, since every comparison with it is false.
fn elements_close(tol: f64, x: f64, y: f64) -> bool {
    if x.is_infinite() || y.is_infinite() {
        x == y
    } else {
        (x - y).abs() <= tol
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn shape_of(dims: &[f64]) -> Result<Vec<usize>, ExecutionError> {
        validate_shape(Smid::default(), "arr.zeros", dims)
    }

    #[test]
    fn whole_dimensions_are_accepted() {
        assert_eq!(shape_of(&[2.0, 3.0]).unwrap(), vec![2, 3]);
        assert_eq!(shape_of(&[]).unwrap(), Vec::<usize>::new());
        assert_eq!(shape_of(&[-0.0]).unwrap(), vec![0]);
        let max = MAX_ARRAY_ELEMENTS as f64;
        assert_eq!(shape_of(&[max]).unwrap(), vec![MAX_ARRAY_ELEMENTS]);
        // An empty array allocates nothing, but its other dimensions
        // multiply to the number of empty sub-arrays it renders, which is
        // held to the same limit.
        assert_eq!(shape_of(&[0.0, max]).unwrap(), vec![0, MAX_ARRAY_ELEMENTS]);
        assert_eq!(shape_of(&[max, 0.0]).unwrap(), vec![MAX_ARRAY_ELEMENTS, 0]);
        assert_eq!(shape_of(&[0.0, 1e4, 1e4]).unwrap(), vec![0, 10_000, 10_000]);
    }

    #[test]
    fn fractional_and_non_finite_dimensions_are_rejected() {
        for d in [2.5, -0.5, f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
            assert!(
                matches!(
                    shape_of(&[d]),
                    Err(ExecutionError::ArrayNonIntegerIndex(_, _, _))
                ),
                "{d} accepted"
            );
        }
    }

    #[test]
    fn fractional_dimension_above_the_limit_is_non_integer_not_too_large() {
        assert!(matches!(
            shape_of(&[MAX_ARRAY_ELEMENTS as f64 + 0.5]),
            Err(ExecutionError::ArrayNonIntegerIndex(_, _, _))
        ));
    }

    #[test]
    fn negative_dimensions_are_rejected() {
        assert!(matches!(
            shape_of(&[3.0, -1.0]),
            Err(ExecutionError::ArrayNegativeIndex(_, _, _))
        ));
    }

    #[test]
    fn element_limit_respects_the_allocation_limit_of_the_target() {
        // 64-bit: the heap's largest object is the binding limit.
        assert_eq!(
            element_limit(u32::MAX as usize, i64::MAX as usize),
            536_870_911
        );
        // wasm32: `isize::MAX` (2^31 - 1 bytes) is, so a shape that fits
        // the heap but not a `Vec` is rejected rather than panicking with
        // "capacity overflow" when ndarray allocates it.
        assert_eq!(
            element_limit(u32::MAX as usize, i32::MAX as usize),
            268_435_455
        );
        assert!(MAX_ARRAY_ELEMENTS * std::mem::size_of::<f64>() <= isize::MAX as usize);
    }

    #[test]
    fn oversized_shapes_are_rejected() {
        let max = MAX_ARRAY_ELEMENTS as f64;
        for dims in [
            vec![1e20],
            vec![max + 1.0],
            vec![1e5, 1e5],
            vec![1e5, 1e5, 1e5, 1e5],
        ] {
            assert!(
                matches!(
                    shape_of(&dims),
                    Err(ExecutionError::ArrayTooLarge(_, _, _, _))
                ),
                "{dims:?} accepted"
            );
        }
    }

    #[test]
    fn empty_shapes_with_too_many_sub_arrays_are_rejected() {
        // Rendering `[1e18, 0]` would emit 1e18 empty rows (eu-oaz72.99).
        let max = MAX_ARRAY_ELEMENTS as f64;
        for dims in [
            vec![1e18, 0.0],
            vec![max + 1.0, 0.0],
            vec![1e5, 1e5, 0.0],
            vec![0.0, 1e10, 1e10],
            vec![0.0, 1e20],
        ] {
            let Err(err) = shape_of(&dims) else {
                panic!("{dims:?} accepted");
            };
            assert!(
                matches!(err, ExecutionError::ArrayEmptyShapeTooLarge(_, _, _, _)),
                "{dims:?}: {err}"
            );
            // The message must not claim the empty array has too many
            // elements: it has none.
            assert!(!err.to_string().contains("elements"), "{err}");
        }
    }
}
