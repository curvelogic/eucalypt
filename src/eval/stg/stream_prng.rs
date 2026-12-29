//! Intrinsics for opaque PRNG stream values backed by SplitMix64.
//!
//! These intrinsics expose `Native::Prng(u64)` — an opaque state word —
//! through six operations:
//!
//! - `STREAM_NEW`     — seed a new stream from an integer
//! - `STREAM_VALUE`   — read the current float value without advancing
//! - `STREAM_ADVANCE` — advance the state, returning the new stream
//! - `STREAM_FLOAT`   — convenience: returns `[float, advanced_stream]`
//! - `STREAM_INT`     — returns `[int_in_0_to_n, advanced_stream]`
//! - `STREAM_SPLIT`   — split one stream into two independent streams

use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::ExecutionError,
        machine::intrinsic::{CallGlobal1, CallGlobal2, IntrinsicMachine, StgIntrinsic},
        memory::{
            mutator::MutatorHeapView,
            syntax::{Native, Ref},
        },
    },
};

use super::{
    prng::{seed_to_u64, splitmix64},
    support::{machine_return_num, num_arg, prng_arg},
    tags::DataConstructor,
};

/// Return a `Native::Prng(state)` atom as the machine result.
fn machine_return_stream(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    state: u64,
) -> Result<(), ExecutionError> {
    let v = machine.native_value(view, Native::Prng(state))?;
    machine.set_result(v)
}

/// Build and return a two-element list `[first, second]` where both
/// elements are `Native::Prng` values.
fn machine_return_stream_pair(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    first: u64,
    second: u64,
) -> Result<(), ExecutionError> {
    let a = machine.native_value(view, Native::Prng(first))?;
    let b = machine.native_value(view, Native::Prng(second))?;
    machine.return_closure_list(view, vec![a, b])
}

/// Build and return a two-element list `[float, stream]`.
///
/// The float is wrapped in `BoxedNumber` as eucalypt expects.
fn machine_return_float_stream(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    float_val: f64,
    stream_state: u64,
) -> Result<(), ExecutionError> {
    let n = Number::from_f64(float_val).ok_or_else(|| {
        ExecutionError::Panic(Smid::default(), "STREAM produced invalid float".to_string())
    })?;
    let num = machine.native_value(view, Native::Num(n))?;
    let boxed = machine.data_value(view, DataConstructor::BoxedNumber.tag(), &[num])?;
    let stream = machine.native_value(view, Native::Prng(stream_state))?;
    machine.return_closure_list(view, vec![boxed, stream])
}

/// Build and return a two-element list `[int, stream]`.
///
/// The integer is wrapped in `BoxedNumber` as eucalypt expects.
fn machine_return_int_stream(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    int_val: u64,
    stream_state: u64,
) -> Result<(), ExecutionError> {
    let num = machine.native_value(view, Native::Num(Number::from(int_val)))?;
    let boxed = machine.data_value(view, DataConstructor::BoxedNumber.tag(), &[num])?;
    let stream = machine.native_value(view, Native::Prng(stream_state))?;
    machine.return_closure_list(view, vec![boxed, stream])
}

// ─── STREAM_NEW ──────────────────────────────────────────────────────────────

/// `STREAM_NEW(seed)` — create a new stream from an integer seed.
///
/// Returns `Native::Prng(state)` where `state` is derived from the seed
/// via `seed_to_u64`.
pub struct StreamNew;

impl StgIntrinsic for StreamNew {
    fn name(&self) -> &str {
        "STREAM_NEW"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let seed_num = num_arg(machine, view, &args[0])?;
        let state = seed_to_u64(&seed_num);
        machine_return_stream(machine, view, state)
    }
}

impl CallGlobal1 for StreamNew {}

// ─── STREAM_VALUE ─────────────────────────────────────────────────────────────

/// `STREAM_VALUE(stream)` — read the current float value `[0, 1)` without
/// advancing the stream state.
pub struct StreamValue;

impl StgIntrinsic for StreamValue {
    fn name(&self) -> &str {
        "STREAM_VALUE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let state = prng_arg(machine, view, &args[0])?;
        let (_, z) = splitmix64(state);
        let float_val = (z >> 11) as f64 / ((1u64 << 53) as f64);
        let result = Number::from_f64(float_val).ok_or_else(|| {
            ExecutionError::Panic(
                Smid::default(),
                "STREAM_VALUE produced invalid float".to_string(),
            )
        })?;
        machine_return_num(machine, view, result)
    }
}

impl CallGlobal1 for StreamValue {}

// ─── STREAM_ADVANCE ──────────────────────────────────────────────────────────

/// `STREAM_ADVANCE(stream)` — advance the SplitMix64 state, returning a new
/// stream with the next state.
pub struct StreamAdvance;

impl StgIntrinsic for StreamAdvance {
    fn name(&self) -> &str {
        "STREAM_ADVANCE"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let state = prng_arg(machine, view, &args[0])?;
        let (next_state, _) = splitmix64(state);
        machine_return_stream(machine, view, next_state)
    }
}

impl CallGlobal1 for StreamAdvance {}

// ─── STREAM_FLOAT ─────────────────────────────────────────────────────────────

/// `STREAM_FLOAT(stream)` — convenience intrinsic returning `[float, stream]`.
///
/// Advances the state and returns both the float value in `[0, 1)` and the
/// new stream in a two-element list.
pub struct StreamFloat;

impl StgIntrinsic for StreamFloat {
    fn name(&self) -> &str {
        "STREAM_FLOAT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let state = prng_arg(machine, view, &args[0])?;
        let (next_state, z) = splitmix64(state);
        let float_val = (z >> 11) as f64 / ((1u64 << 53) as f64);
        machine_return_float_stream(machine, view, float_val, next_state)
    }
}

impl CallGlobal1 for StreamFloat {}

// ─── STREAM_INT ───────────────────────────────────────────────────────────────

/// The bound of a random integer: a whole number greater than 0. An integral
/// float such as `5.0` is accepted.
fn int_bound(n: &Number) -> Option<u64> {
    n.as_u64()
        .or_else(|| {
            let f = n.as_f64()?;
            (f.fract() == 0.0 && (0.0..u64::MAX as f64).contains(&f)).then_some(f as u64)
        })
        .filter(|n| *n > 0)
}

/// `STREAM_INT(n, stream)` — return `[random_int_in_0_to_n, advanced_stream]`.
///
/// The random integer is computed as `splitmix64_output % n`; `n` must be a
/// whole number greater than 0.
/// Returns the advanced stream alongside the integer.
pub struct StreamInt;

impl StgIntrinsic for StreamInt {
    fn name(&self) -> &str {
        "STREAM_INT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let n_num = num_arg(machine, view, &args[0])?;
        let n = int_bound(&n_num)
            .ok_or_else(|| ExecutionError::RandomIntBound(machine.annotation(), n_num))?;
        let state = prng_arg(machine, view, &args[1])?;
        let (next_state, z) = splitmix64(state);
        let int_val = z % n;
        machine_return_int_stream(machine, view, int_val, next_state)
    }
}

impl CallGlobal2 for StreamInt {}

// ─── STREAM_SPLIT ─────────────────────────────────────────────────────────────

/// `STREAM_SPLIT(stream)` — split one stream into two independent streams.
///
/// Uses the SplitMix64 next state and mixed output as the two new seeds:
/// `state_a = next_state`, `state_b = z` (the mixed output word).
pub struct StreamSplit;

impl StgIntrinsic for StreamSplit {
    fn name(&self) -> &str {
        "STREAM_SPLIT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let state = prng_arg(machine, view, &args[0])?;
        let (next_state, z) = splitmix64(state);
        machine_return_stream_pair(machine, view, next_state, z)
    }
}

impl CallGlobal1 for StreamSplit {}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_random_integer_bound_is_a_whole_number_above_zero() {
        let float = |f| Number::from_f64(f).unwrap();
        assert_eq!(int_bound(&Number::from(7)), Some(7));
        assert_eq!(int_bound(&float(5.0)), Some(5));
        for n in [
            Number::from(0),
            Number::from(-2),
            float(0.0),
            float(1.5),
            float(-3.0),
            float(1e30),
        ] {
            assert_eq!(int_bound(&n), None, "{n}");
        }
    }
}
