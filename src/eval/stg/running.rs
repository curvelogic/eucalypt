//! Running aggregate intrinsics: running-max, running-min, running-sum

use crate::eval::{
    emit::Emitter,
    error::ExecutionError,
    machine::intrinsic::{CallGlobal1, IntrinsicMachine, StgIntrinsic},
    memory::{mutator::MutatorHeapView, number::ExactNum, syntax::Ref},
};

use super::{
    arith::add_numbers,
    support::{collect_numbers, machine_return_numbers},
};

/// `running-max(nums)` — running maximum over a number list.
/// `[3, 1, 4, 1]` → `[3, 3, 4, 4]`
pub struct RunningMax;

impl StgIntrinsic for RunningMax {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let mut nums = collect_numbers(machine, view, args[0].clone())?;
        for i in 1..nums.len() {
            if ExactNum::from_number(&nums[i]) <= ExactNum::from_number(&nums[i - 1]) {
                nums[i] = nums[i - 1].clone();
            }
        }
        machine_return_numbers(machine, view, nums)
    }
}

impl CallGlobal1 for RunningMax {}

/// `running-min(nums)` — running minimum over a number list.
/// `[3, 1, 4, 1]` → `[3, 1, 1, 1]`
pub struct RunningMin;

impl StgIntrinsic for RunningMin {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let mut nums = collect_numbers(machine, view, args[0].clone())?;
        for i in 1..nums.len() {
            if ExactNum::from_number(&nums[i]) >= ExactNum::from_number(&nums[i - 1]) {
                nums[i] = nums[i - 1].clone();
            }
        }
        machine_return_numbers(machine, view, nums)
    }
}

impl CallGlobal1 for RunningMin {}

/// `running-sum(nums)` — cumulative sum over a number list.
/// `[3, 1, 4, 1]` → `[3, 4, 8, 9]`
pub struct RunningSum;

impl StgIntrinsic for RunningSum {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let mut nums = collect_numbers(machine, view, args[0].clone())?;
        for i in 1..nums.len() {
            nums[i] = add_numbers(machine.annotation(), &nums[i - 1], &nums[i])?;
        }
        machine_return_numbers(machine, view, nums)
    }
}

impl CallGlobal1 for RunningSum {}
