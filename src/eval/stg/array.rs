//! Array (tensor) intrinsic implementations
//!
//! Provides construction, access, query, and transformation operations
//! on n-dimensional arrays backed by ndarray.

use std::convert::TryInto;

use ndarray::{ArrayView1, Axis};
use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::{display_f64, ExecutionError},
        machine::intrinsic::{
            CallGlobal1, CallGlobal2, CallGlobal3, IntrinsicMachine, StgIntrinsic,
        },
        memory::{
            bump::MAX_ALLOC_SIZE,
            mutator::MutatorHeapView,
            ndarray::HeapNdArray,
            syntax::{Native, Ref},
        },
    },
};

use super::{
    force::SeqNumList,
    support::{
        machine_return_bool, machine_return_boxed_num, machine_return_heap_ndarray,
        machine_return_num, machine_return_num_list_of_lists, ndarray_arg, num_arg,
    },
    syntax::{
        dsl::{app_bif, data, force, lambda, let_, local, lref, unbox_num, value},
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
            Some(val) => machine_return_num(
                machine,
                view,
                Number::from_f64(val).unwrap_or_else(|| Number::from(0)),
            ),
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        let arr = ndarray_arg(machine, view, &args[0])?;
        let values = arr.to_flat_vec();
        f64_vec_to_list(machine, view, &values)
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        let indices: Vec<Vec<f64>> = arr
            .indices()
            .into_iter()
            .map(|coords| coords.into_iter().map(|c| c as f64).collect())
            .collect();
        machine_return_num_list_of_lists(machine, view, indices)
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
/// flattening the offsets list-of-lists via `offsets concat` and extracts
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
        let bif_index: u8 = self.index().try_into().unwrap();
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
        f64_vec_to_list(machine, view, &values)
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

/// Check a shape given as numbers: each dimension a non-negative whole
/// number, and the shape no larger than any array can be.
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
    let nums: Vec<f64> = values.iter().map(|&n| n as f64).collect();
    super::support::machine_return_num_list(machine, view, nums)
}

/// Build a cons-list of numbers from a Vec of f64
fn f64_vec_to_list(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    values: &[f64],
) -> Result<(), ExecutionError> {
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

/// The number result `x` of the array function `func`, as a eucalypt
/// number. Array elements may be non-finite (an element-wise division by
/// zero), and a sum or product may overflow, but a eucalypt number cannot
/// hold an infinity or NaN, so a non-finite result is an error naming the
/// function rather than a number standing in for it.
fn finite_result(smid: Smid, func: &str, x: f64) -> Result<Number, ExecutionError> {
    Number::from_f64(x).ok_or_else(|| {
        let (what, help) = if x.is_nan() {
            (
                "NaN",
                "a NaN in the array (as from 0 / 0) propagates to the result",
            )
        } else {
            (
                if x > 0.0 { "infinity" } else { "-infinity" },
                "an element of the array is infinite (as from a division by zero), \
                 or the result overflowed",
            )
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
