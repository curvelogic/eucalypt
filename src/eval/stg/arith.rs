//! Intrinsics for arithmetic functions

use std::rc::Rc;

use num_bigint::BigUint;
use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::ExecutionError,
        machine::intrinsic::{
            CallGlobal1, CallGlobal2, CallGlobal3, IntrinsicMachine, StgIntrinsic,
        },
        memory::{
            mutator::MutatorHeapView,
            number::ExactNum,
            syntax::{Native, Ref},
        },
    },
};

use super::{
    array::array_binop,
    support::{machine_return_bool, machine_return_num, num_arg},
    syntax::{
        dsl::{app_bif, case, force, lambda, local, lref},
        LambdaForm, StgSyn,
    },
    tags::DataConstructor,
};

/// Check if a number is zero
fn is_zero(n: &Number) -> bool {
    n.as_i64() == Some(0) || n.as_u64() == Some(0) || n.as_f64() == Some(0.0)
}

/// Define floor division and floor modulus for one signed integer type,
/// so the i64 path and the exact mixed i64/u64 (i128) path share one
/// definition. Each is `None` on division by zero or overflow (as
/// `checked_div` / `checked_rem` are, so `MIN % -1` is `None` too).
macro_rules! floor_div_mod {
    ($div:ident, $rem:ident, $t:ty) => {
        /// Floor division for signed integers (rounds toward negative
        /// infinity).
        ///
        /// Differs from Rust's truncating `/` for negative dividends:
        /// `-7 floor_div 2 = -4` vs `-7 / 2 = -3`.
        fn $div(a: $t, b: $t) -> Option<$t> {
            let d = a.checked_div(b)?;
            let r = a.checked_rem(b)?;
            // If remainder is non-zero and its sign differs from the
            // divisor, truncation rounded the wrong way — correct by
            // subtracting 1.
            if r != 0 && ((r ^ b) < 0) {
                Some(d - 1)
            } else {
                Some(d)
            }
        }

        /// Floor modulus for signed integers (result has same sign as
        /// divisor).
        ///
        /// Differs from Rust's truncating `%` for negative dividends:
        /// `-7 floor_mod 3 = 2` vs `-7 % 3 = -1`.
        fn $rem(a: $t, b: $t) -> Option<$t> {
            let r = a.checked_rem(b)?;
            if r != 0 && ((r ^ b) < 0) {
                Some(r + b)
            } else {
                Some(r)
            }
        }
    };
}

floor_div_mod!(floor_div_i64, floor_mod_i64, i64);
floor_div_mod!(floor_div_i128, floor_mod_i128, i128);

/// An integer operand (in i64 or u64 range) widened to i128, or `None`
/// for a float.
///
/// Arithmetic on two i64 operands stays in i64 (overflow is a numeric
/// range error). When either operand is a u64 above `i64::MAX`, the
/// operation is computed exactly in i128 and the result returned as an
/// integer if it fits i64 or u64 (`int_number`), so
/// `18446744073709551615 + -5` is an exact integer rather than a float.
///
/// The asymmetry is intended (plan §6, two i64s stay i64): a result is
/// bounded by the range of its operands' representation, not by the
/// value. `9223372036854775807 + 1` (two i64s) overflows the i64 range
/// and is an error, while `9223372036854775808 + 1` (a u64-range operand)
/// is computed exactly and gives the u64 `9223372036854775809`.
fn exact_int(n: &Number) -> Option<i128> {
    n.as_i64()
        .map(i128::from)
        .or_else(|| n.as_u64().map(i128::from))
}

/// An exact integer result as a `Number`: an i64 when it fits, else a u64,
/// else `None` (a numeric range error at the call site).
fn int_number(v: i128) -> Option<Number> {
    if let Ok(i) = i64::try_from(v) {
        Some(Number::from(i))
    } else {
        u64::try_from(v).ok().map(Number::from)
    }
}

/// Convert a floored/truncated f64 to an integer Number when possible,
/// falling back to f64 representation for values outside i64 range.
fn num_from_floored(val: f64) -> Option<Number> {
    if val.is_finite() && val >= i64::MIN as f64 && val <= i64::MAX as f64 {
        let i = val as i64;
        if (i as f64) == val {
            return Some(Number::from(i));
        }
    }
    Number::from_f64(val)
}

/// ADD(l, r) - add l to r
pub struct Add;

impl StgIntrinsic for Add {
    fn name(&self) -> &str {
        "ADD"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        arithmetic_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        // Dispatch to array arithmetic if either operand is an NdArray
        let a_native = machine.resolve_native(view, &args[0]);
        let b_native = machine.resolve_native(view, &args[1]);
        if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
            if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                return array_binop(machine, view, &args[0], &args[1], |a, b| a + b);
            }
        }

        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let total = l.checked_add(r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(total))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let total =
                l.checked_add(r)
                    .and_then(int_number)
                    .ok_or(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        x,
                        y,
                    ))?;
            machine_return_num(machine, view, total)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            if let Some(ret) = Number::from_f64(l + r) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Add {}

/// SUB(l, r) - sub r from l
pub struct Sub;

impl StgIntrinsic for Sub {
    fn name(&self) -> &str {
        "SUB"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        arithmetic_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        // Dispatch to array arithmetic if either operand is an NdArray
        let a_native = machine.resolve_native(view, &args[0]);
        let b_native = machine.resolve_native(view, &args[1]);
        if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
            if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                return array_binop(machine, view, &args[0], &args[1], |a, b| a - b);
            }
        }

        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let result = l.checked_sub(r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(result))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let result =
                l.checked_sub(r)
                    .and_then(int_number)
                    .ok_or(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        x,
                        y,
                    ))?;
            machine_return_num(machine, view, result)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            if let Some(ret) = Number::from_f64(l - r) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Sub {}

/// MUL(l, r) - mul r from l
pub struct Mul;

impl StgIntrinsic for Mul {
    fn name(&self) -> &str {
        "MUL"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        arithmetic_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        // Dispatch to array arithmetic if either operand is an NdArray
        let a_native = machine.resolve_native(view, &args[0]);
        let b_native = machine.resolve_native(view, &args[1]);
        if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
            if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                return array_binop(machine, view, &args[0], &args[1], |a, b| a * b);
            }
        }

        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let product = l.checked_mul(r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(product))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let product =
                l.checked_mul(r)
                    .and_then(int_number)
                    .ok_or(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        x,
                        y,
                    ))?;
            machine_return_num(machine, view, product)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            if let Some(ret) = Number::from_f64(l * r) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Mul {}

/// DIV(l, r) - floor division (rounds toward negative infinity, always integer)
pub struct Div;

impl StgIntrinsic for Div {
    fn name(&self) -> &str {
        "DIV"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        arithmetic_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        // Dispatch to array arithmetic if either operand is an NdArray
        let a_native = machine.resolve_native(view, &args[0]);
        let b_native = machine.resolve_native(view, &args[1]);
        if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
            if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                return array_binop(machine, view, &args[0], &args[1], |a, b| a / b);
            }
        }

        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if is_zero(&y) {
            return Err(ExecutionError::DivisionByZero(
                machine.annotation(),
                "floor division (/)".to_string(),
            ));
        }

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let result = floor_div_i64(l, r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(result))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let result = floor_div_i128(l, r).and_then(int_number).ok_or(
                ExecutionError::NumericRangeError(machine.annotation(), x, y),
            )?;
            machine_return_num(machine, view, result)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            let result = (l / r).floor();
            if let Some(n) = num_from_floored(result) {
                machine_return_num(machine, view, n)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Div {}

/// MOD(l, r) - floor modulus (result has same sign as divisor)
pub struct Mod;

impl StgIntrinsic for Mod {
    fn name(&self) -> &str {
        "MOD"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if is_zero(&y) {
            return Err(ExecutionError::DivisionByZero(
                machine.annotation(),
                "modulo (%)".to_string(),
            ));
        }

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let result = floor_mod_i64(l, r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(result))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let result = floor_mod_i128(l, r).and_then(int_number).ok_or(
                ExecutionError::NumericRangeError(machine.annotation(), x, y),
            )?;
            machine_return_num(machine, view, result)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            let q = (l / r).floor();
            let result = l - r * q;
            if let Some(ret) = Number::from_f64(result) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Mod {}

/// Unbox any boxed native type (number, string, symbol, or ZDT).
///
/// Each branch extracts the inner native value to local(0). The
/// fallback handles values that are already unboxed atoms.
fn unbox_any(scrutinee: Rc<StgSyn>, then: Rc<StgSyn>) -> Rc<StgSyn> {
    case(
        scrutinee,
        vec![
            (DataConstructor::BoxedNumber.tag(), then.clone()),
            (DataConstructor::BoxedString.tag(), then.clone()),
            (DataConstructor::BoxedSymbol.tag(), then.clone()),
            (DataConstructor::BoxedZdt.tag(), then.clone()),
        ],
        then,
    )
}

/// Build a fast-path wrapper for a polymorphic two-argument BIF.
///
/// The outer `case` forces x to WHNF and dispatches on its tag:
///
/// **Boxed x** (BoxedNumber/String/Symbol/Zdt):
/// - inner_x at L(0); full unbox+force chain for both args.
/// - Environment path: `[inner_x][x,y]` → force → `[raw_x][inner_x][x,y]`
///   → unbox_any(L(3)=y) → force → `[raw_y]...[raw_x]...`
///   → BIF(lref(2)=raw_x, lref(0)=raw_y)
///
/// **Native x** (already unboxed, e.g. Num/Str/Sym/NdArray):
/// - x(native) at L(0), original [x,y] at L(1..); y is at L(2).
/// - Inner `case` forces y to WHNF:
///   - Boxed y: inner_y at L(0) → force → raw_y at L(0), x(native) at L(2)
///     → BIF(lref(2)=x_native, lref(0)=raw_y)
///   - Native y: y(native) at L(0), x(native) at L(1)
///     → BIF(lref(1)=x_native, lref(0)=y_native) — **no `force` frames**
///
/// For the native/native fast path this saves two env-frame allocations
/// compared with routing through `unbox_any` + `force` for each arg.
fn binary_wrapper(index: usize) -> LambdaForm {
    // ── Boxed-x path: full unbox + force for both args ──────────────
    // After boxed-x branch: [inner_x][x,y]  L(0)=inner_x, L(2)=x, L(3)=y
    // After force inner_x:  [raw_x][inner_x][x,y]  L(0)=raw_x, L(3)=y
    // After unbox_any(L(3)): any-y branch/fallback puts inner/native at L(0),
    //   raw_x slides to L(1) or higher.
    // After force y:  L(0)=raw_y, ..., L(2)=raw_x
    let bif_full = app_bif(index as u8, vec![lref(2), lref(0)]);
    let force_y_full = force(local(0), bif_full);
    let unbox_y_full = unbox_any(local(3), force_y_full);
    let force_x_full = force(local(0), unbox_y_full);

    // ── Native-x + boxed-y path ──────────────────────────────────────
    // After outer fallback:  [x(nat)][x,y]  L(0)=x(nat), L(2)=y
    // After boxed-y branch:  [inner_y][x(nat)][x,y]  L(0)=inner_y, L(1)=x(nat)
    // After force inner_y:   [raw_y][inner_y][x(nat)]...  L(0)=raw_y, L(2)=x(nat)
    let bif_nx_fy = app_bif(index as u8, vec![lref(2), lref(0)]);
    let force_inner_y = force(local(0), bif_nx_fy);

    // ── Native-x + native-y fast path ────────────────────────────────
    // After outer fallback + y fallback:
    //   [y(nat)][x(nat)][x,y]  L(0)=y(nat), L(1)=x(nat)
    let bif_nx_ny = app_bif(index as u8, vec![lref(1), lref(0)]);

    // Inner dispatch on y when x is already native (y is at L(2))
    let check_y = case(
        local(2),
        vec![
            (DataConstructor::BoxedNumber.tag(), force_inner_y.clone()),
            (DataConstructor::BoxedString.tag(), force_inner_y.clone()),
            (DataConstructor::BoxedSymbol.tag(), force_inner_y.clone()),
            (DataConstructor::BoxedZdt.tag(), force_inner_y),
        ],
        bif_nx_ny,
    );

    // Outer dispatch on x: boxed → full path; native → fast path
    let body = case(
        local(0),
        vec![
            (DataConstructor::BoxedNumber.tag(), force_x_full.clone()),
            (DataConstructor::BoxedString.tag(), force_x_full.clone()),
            (DataConstructor::BoxedSymbol.tag(), force_x_full.clone()),
            (DataConstructor::BoxedZdt.tag(), force_x_full),
        ],
        check_y,
    );

    lambda(2, body)
}

/// Build a wrapper for a polymorphic two-argument comparison intrinsic.
///
/// Delegates to `binary_wrapper` which applies a native/native fast path
/// to avoid redundant env-frame allocations when both args are already
/// unboxed natives.
fn comparison_wrapper(index: usize) -> LambdaForm {
    binary_wrapper(index)
}

/// Build a wrapper for a polymorphic two-argument arithmetic intrinsic.
///
/// Like `comparison_wrapper`, delegates to `binary_wrapper`. The `execute`
/// methods are responsible for returning the correct result type:
/// `machine_return_boxed_num` for scalar results, `machine_return_heap_ndarray`
/// for array results.
fn arithmetic_wrapper(index: usize) -> LambdaForm {
    binary_wrapper(index)
}

/// Ordering comparison between two numbers by exact value, agreeing
/// with set, vec and dict key order ([`ExactNum`]). Returns an error if
/// either is NaN, which has no place in the numeric order.
fn num_ord(smid: Smid, x: &Number, y: &Number) -> Result<std::cmp::Ordering, ExecutionError> {
    let is_nan = |n: &Number| n.as_f64().is_some_and(f64::is_nan);
    if is_nan(x) || is_nan(y) {
        return Err(ExecutionError::NumericDomainError(
            smid,
            x.clone(),
            y.clone(),
        ));
    }
    Ok(ExactNum::from_number(x).cmp(&ExactNum::from_number(y)))
}

/// Polymorphic ordered comparison. Dispatches on native type, computes
/// the ordering, and applies the given predicate.
fn ordered_cmp(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    args: &[Ref],
    pred: fn(std::cmp::Ordering) -> bool,
    name: &str,
) -> Result<bool, ExecutionError> {
    let x = machine.resolve_native(view, &args[0])?;
    let y = machine.resolve_native(view, &args[1])?;
    match (x, y) {
        (Native::Num(ref nx), Native::Num(ref ny)) => {
            Ok(pred(num_ord(machine.annotation(), nx, ny)?))
        }
        (Native::Str(sx), Native::Str(sy)) => {
            let ls = &*view.scoped(sx);
            let rs = &*view.scoped(sy);
            Ok(pred(ls.as_str().cmp(rs.as_str())))
        }
        (Native::Sym(sx), Native::Sym(sy)) => {
            let pool = machine.symbol_pool();
            let ls = pool.resolve(sx);
            let rs = pool.resolve(sy);
            Ok(pred(ls.cmp(rs)))
        }
        (Native::Zdt(ref dx), Native::Zdt(ref dy)) => Ok(pred(dx.cmp(dy))),
        _ => Err(ExecutionError::ComparisonTypeMismatch(
            machine.annotation(),
            name.to_string(),
        )),
    }
}

/// GT(l, r) l > r
pub struct Gt;

impl StgIntrinsic for Gt {
    fn name(&self) -> &str {
        "GT"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        comparison_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let result = ordered_cmp(machine, view, args, std::cmp::Ordering::is_gt, ">")?;
        machine_return_bool(machine, view, result)
    }
}

impl CallGlobal2 for Gt {}

/// GTE(l, r) l >= r
pub struct Gte;

impl StgIntrinsic for Gte {
    fn name(&self) -> &str {
        "GTE"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        comparison_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let result = ordered_cmp(machine, view, args, std::cmp::Ordering::is_ge, ">=")?;
        machine_return_bool(machine, view, result)
    }
}

impl CallGlobal2 for Gte {}

/// LT(l, r) l < r
pub struct Lt;

impl StgIntrinsic for Lt {
    fn name(&self) -> &str {
        "LT"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        comparison_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let result = ordered_cmp(machine, view, args, std::cmp::Ordering::is_lt, "<")?;
        machine_return_bool(machine, view, result)
    }
}

impl CallGlobal2 for Lt {}

/// LTE(l, r) l <= r
pub struct Lte;

impl StgIntrinsic for Lte {
    fn name(&self) -> &str {
        "LTE"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        comparison_wrapper(self.index())
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let result = ordered_cmp(machine, view, args, std::cmp::Ordering::is_le, "<=")?;
        machine_return_bool(machine, view, result)
    }
}

impl CallGlobal2 for Lte {}

/// CEIL(x)
pub struct Ceil;

impl StgIntrinsic for Ceil {
    fn name(&self) -> &str {
        "CEILING"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;

        if x.is_i64() || x.is_u64() {
            machine_return_num(machine, view, x)
        } else if let Some(val) = x.as_f64() {
            if let Some(ret) = Number::from_f64(val.ceil()) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    Number::from(0),
                ))
            }
        } else {
            unreachable!();
        }
    }
}

impl CallGlobal1 for Ceil {}

/// FLOOR(x)
pub struct Floor;

impl StgIntrinsic for Floor {
    fn name(&self) -> &str {
        "FLOOR"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;

        if x.is_i64() || x.is_u64() {
            machine_return_num(machine, view, x)
        } else if let Some(val) = x.as_f64() {
            if let Some(ret) = Number::from_f64(val.floor()) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    Number::from(0),
                ))
            }
        } else {
            unreachable!();
        }
    }
}

impl CallGlobal1 for Floor {}

/// The result of rounding a float to a whole value, as a `Number`: an
/// integer when it lies in the 64-bit integer range `[-2^63, 2^64)`, else the
/// whole-valued float itself, as `floor` returns it; `None` when the value is
/// not finite.
fn whole_number(val: f64) -> Option<Number> {
    // 2^64 as an f64 is exact; every finite value below it and at or above
    // -2^63 converts to i128 without loss once it is whole.
    const TWO_POW_64: f64 = 18_446_744_073_709_551_616.0;
    if val.is_finite() && val >= i64::MIN as f64 && val < TWO_POW_64 {
        int_number(val as i128).or_else(|| Number::from_f64(val))
    } else {
        Number::from_f64(val)
    }
}

/// Apply a float rounding function to a number argument, as `ROUND` and
/// `TRUNC` do: an integer argument is returned unchanged, a float is
/// rounded by `f` and returned as [`whole_number`] gives it, and a
/// non-finite float is a numeric domain error, as for `FLOOR` and `CEILING`.
fn round_with(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    args: &[Ref],
    f: fn(f64) -> f64,
) -> Result<(), crate::eval::error::ExecutionError> {
    let x = num_arg(machine, view, &args[0])?;

    if x.is_i64() || x.is_u64() {
        return machine_return_num(machine, view, x);
    }
    match x.as_f64().and_then(|val| whole_number(f(val))) {
        Some(ret) => machine_return_num(machine, view, ret),
        None => Err(ExecutionError::NumericDomainError(
            machine.annotation(),
            x,
            Number::from(0),
        )),
    }
}

/// ROUND(x) - the nearest integer to `x`, rounding halves away from zero
/// (as `f64::round` does): `ROUND(2.5)` is 3 and `ROUND(-2.5)` is -3.
pub struct Round;

impl StgIntrinsic for Round {
    fn name(&self) -> &str {
        "ROUND"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        round_with(machine, view, args, f64::round)
    }
}

impl CallGlobal1 for Round {}

/// TRUNC(x) - the integer part of `x`, truncating towards zero:
/// `TRUNC(2.7)` is 2 and `TRUNC(-2.7)` is -2.
pub struct Trunc;

impl StgIntrinsic for Trunc {
    fn name(&self) -> &str {
        "TRUNC"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), crate::eval::error::ExecutionError> {
        round_with(machine, view, args, f64::trunc)
    }
}

impl CallGlobal1 for Trunc {}

/// POW(base, exp) - raise base to the power exp
///
/// For integer base and non-negative integer exponent, returns an
/// integer result, raising a numeric range (overflow) error when the
/// result is out of range, as `ADD` and `MUL` do. A float result only
/// when an operand is a float, or for a negative integer exponent
/// (whose result is not in general an integer); these use f64 powf.
pub struct Pow;

impl StgIntrinsic for Pow {
    fn name(&self) -> &str {
        "POW"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let base = num_arg(machine, view, &args[0])?;
        let exp = num_arg(machine, view, &args[1])?;

        // Integer base with non-negative integer exponent: integer
        // result or overflow error, never a silent float.
        if !base.is_f64() {
            if let Some(e) = exp.as_u64() {
                let result = match (base.as_i64(), base.as_u64()) {
                    (Some(b), _) => checked_int_pow(b, e).map(Number::from),
                    (None, Some(b)) => checked_uint_pow(b, e).map(Number::from),
                    (None, None) => None,
                };
                return match result {
                    Some(n) => machine_return_num(machine, view, n),
                    None => Err(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        base,
                        exp,
                    )),
                };
            }
        }

        // Float operand or negative integer exponent: f64 arithmetic
        if let (Some(b), Some(e)) = (base.as_f64(), exp.as_f64()) {
            let result = b.powf(e);
            if let Some(ret) = Number::from_f64(result) {
                machine_return_num(machine, view, ret)
            } else if result.is_nan() && b < 0.0 && e.fract() != 0.0 {
                // Negative base raised to a fractional exponent produces a complex number.
                Err(ExecutionError::ComplexResult(
                    machine.annotation(),
                    base,
                    exp,
                ))
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    base,
                    exp,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                base,
                exp,
            ))
        }
    }
}

/// Integer exponentiation with overflow checking
fn checked_int_pow(base: i64, exp: u64) -> Option<i64> {
    match base {
        // Bases whose powers never grow, whatever the exponent
        0 | 1 => Some(if exp == 0 { 1 } else { base }),
        -1 => Some(if exp.is_multiple_of(2) { 1 } else { -1 }),
        _ => base.checked_pow(u32::try_from(exp).ok()?),
    }
}

/// Exponentiation of a base above `i64::MAX` with overflow checking
fn checked_uint_pow(base: u64, exp: u64) -> Option<u64> {
    base.checked_pow(u32::try_from(exp).ok()?)
}

impl CallGlobal2 for Pow {}

/// PDIV(l, r) - precise division (always returns exact float result)
pub struct PreciseDiv;

impl StgIntrinsic for PreciseDiv {
    fn name(&self) -> &str {
        "PDIV"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if is_zero(&y) {
            return Err(ExecutionError::DivisionByZero(
                machine.annotation(),
                "precise division (\u{00f7})".to_string(),
            ));
        }

        if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            if let Some(ret) = Number::from_f64(l / r) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for PreciseDiv {}

/// QUOT(l, r) - truncation division (rounds toward zero)
pub struct Quot;

impl StgIntrinsic for Quot {
    fn name(&self) -> &str {
        "QUOT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if is_zero(&y) {
            return Err(ExecutionError::DivisionByZero(
                machine.annotation(),
                "truncation division (quot)".to_string(),
            ));
        }

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let result = l.checked_div(r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(result))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let result =
                l.checked_div(r)
                    .and_then(int_number)
                    .ok_or(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        x,
                        y,
                    ))?;
            machine_return_num(machine, view, result)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            let result = (l / r).trunc();
            if let Some(n) = num_from_floored(result) {
                machine_return_num(machine, view, n)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Quot {}

/// REM(l, r) - truncation remainder (result has same sign as dividend)
pub struct Rem;

impl StgIntrinsic for Rem {
    fn name(&self) -> &str {
        "REM"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;

        if is_zero(&y) {
            return Err(ExecutionError::DivisionByZero(
                machine.annotation(),
                "remainder (rem)".to_string(),
            ));
        }

        if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
            let result = l.checked_rem(r).ok_or(ExecutionError::NumericRangeError(
                machine.annotation(),
                x,
                y,
            ))?;
            machine_return_num(machine, view, Number::from(result))
        } else if let (Some(l), Some(r)) = (exact_int(&x), exact_int(&y)) {
            let result =
                l.checked_rem(r)
                    .and_then(int_number)
                    .ok_or(ExecutionError::NumericRangeError(
                        machine.annotation(),
                        x,
                        y,
                    ))?;
            machine_return_num(machine, view, result)
        } else if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
            if let Some(ret) = Number::from_f64(l % r) {
                machine_return_num(machine, view, ret)
            } else {
                Err(ExecutionError::NumericDomainError(
                    machine.annotation(),
                    x,
                    y,
                ))
            }
        } else {
            Err(ExecutionError::NumericDomainError(
                machine.annotation(),
                x,
                y,
            ))
        }
    }
}

impl CallGlobal2 for Rem {}

// ── Modular arithmetic (eu-oaz72.24) ─────────────────────────────────
//
// `mulmod`, `powmod` and `modinv` take i64 operands and moduli and compute
// in i128, so `a * b % m` and modular exponentiation are exact across the
// whole i64 range: both factors are reduced into [0, m) first, so their
// product is below 2^126. Results are the non-negative residue in [0, m).

/// The value of `n` as an i64 if it is a whole number in the i64 range,
/// whether stored as an integer or as a float such as `7.0`. The one rule
/// for reading an integer operand, shared by the modular-arithmetic and
/// bitwise intrinsics (`require_i64`).
fn whole_i64(n: &Number) -> Option<i64> {
    if let Some(i) = n.as_i64() {
        Some(i)
    } else if let Some(u) = n.as_u64() {
        i64::try_from(u).ok()
    } else {
        // 2^63 is exactly representable and is the first float past i64::MAX.
        n.as_f64()
            .filter(|f| f.fract() == 0.0 && *f >= -(2f64.powi(63)) && *f < 2f64.powi(63))
            .map(|f| f as i64)
    }
}

/// Extract an i64 operand for a modular-arithmetic intrinsic, rejecting
/// fractional numbers and numbers outside the i64 range.
fn modular_operand(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    function: &str,
    role: &str,
) -> Result<i128, ExecutionError> {
    let n = num_arg(machine, view, arg)?;
    if let Some(i) = whole_i64(&n) {
        return Ok(i128::from(i));
    }
    let fractional = n
        .as_f64()
        .is_some_and(|f| f.fract() != 0.0 || !f.is_finite());
    let problem = if fractional {
        "a whole number"
    } else {
        "in the 64-bit signed range"
    };
    Err(ExecutionError::ModularArithmetic(
        machine.annotation(),
        format!(
            "{function} requires each argument to be {problem}, but the {role} is {}",
            crate::eval::error::display_number(&n)
        ),
    ))
}

/// Extract a modulus, which must be a positive integer.
fn modular_modulus(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    function: &str,
) -> Result<i128, ExecutionError> {
    let m = modular_operand(machine, view, arg, function, "modulus")?;
    if m <= 0 {
        return Err(ExecutionError::ModularArithmetic(
            machine.annotation(),
            format!(
                "{function} requires a positive modulus, but the modulus is {m}\n  \
                 help: the result of {function} lies in [0, m), so m must be at least 1"
            ),
        ));
    }
    Ok(m)
}

/// `a * b mod m` for `0 <= a, b < m <= i64::MAX`: exact in i128.
fn mulmod_i128(a: i128, b: i128, m: i128) -> i128 {
    (a * b) % m
}

/// `b ^ e mod m` by square-and-multiply, for `e >= 0` and `m >= 1`.
fn powmod_i128(b: i128, mut e: i128, m: i128) -> i128 {
    let mut base = b.rem_euclid(m);
    let mut acc = 1 % m;
    while e > 0 {
        if e & 1 == 1 {
            acc = mulmod_i128(acc, base, m);
        }
        base = mulmod_i128(base, base, m);
        e >>= 1;
    }
    acc
}

/// Inverse of `a` modulo `m >= 1` by the extended Euclidean algorithm:
/// `Ok(x)` with `0 <= x < m` and `a * x = 1 (mod m)`, or `Err(gcd)` when
/// `gcd(a, m) != 1` and no inverse exists.
fn modinv_i128(a: i128, m: i128) -> Result<i128, i128> {
    let (mut r0, mut r1) = (a.rem_euclid(m), m);
    let (mut s0, mut s1) = (1i128, 0i128);
    while r1 != 0 {
        let q = r0 / r1;
        (r0, r1) = (r1, r0 - q * r1);
        (s0, s1) = (s1, s0 - q * s1);
    }
    // r0 = gcd(a mod m, m); for m = 1 every value is invertible (to 0).
    if r0 == 1 || m == 1 {
        Ok(s0.rem_euclid(m))
    } else {
        Err(r0)
    }
}

/// Return an i128 residue in [0, m) with m <= i64::MAX as a number.
fn return_residue(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    r: i128,
) -> Result<(), ExecutionError> {
    // A residue lies in [0, m) and m <= i64::MAX, so this cannot fail.
    let r = i64::try_from(r).map_err(|_| {
        ExecutionError::Panic(
            machine.annotation(),
            format!("modular residue {r} out of the i64 range"),
        )
    })?;
    machine_return_num(machine, view, Number::from(r))
}

/// MULMOD(a, b, m) - `a * b mod m`, exact for all i64 operands
pub struct MulMod;

impl StgIntrinsic for MulMod {
    fn name(&self) -> &str {
        "MULMOD"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let a = modular_operand(machine, view, &args[0], "mulmod", "first factor")?;
        let b = modular_operand(machine, view, &args[1], "mulmod", "second factor")?;
        let m = modular_modulus(machine, view, &args[2], "mulmod")?;
        let r = mulmod_i128(a.rem_euclid(m), b.rem_euclid(m), m);
        return_residue(machine, view, r)
    }
}

impl CallGlobal3 for MulMod {}

/// POWMOD(b, e, m) - `b ^ e mod m` for `e >= 0`, exact for all i64 operands
pub struct PowMod;

impl StgIntrinsic for PowMod {
    fn name(&self) -> &str {
        "POWMOD"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let b = modular_operand(machine, view, &args[0], "powmod", "base")?;
        let e = modular_operand(machine, view, &args[1], "powmod", "exponent")?;
        let m = modular_modulus(machine, view, &args[2], "powmod")?;
        if e < 0 {
            return Err(ExecutionError::ModularArithmetic(
                machine.annotation(),
                format!(
                    "powmod requires a non-negative exponent, but the exponent is {e}\n  \
                     help: for b^-k mod m, use powmod(modinv(b, m), k, m)"
                ),
            ));
        }
        let r = powmod_i128(b, e, m);
        return_residue(machine, view, r)
    }
}

impl CallGlobal3 for PowMod {}

/// MODINV(a, m) - the inverse of `a` modulo `m`, an error if none exists
pub struct ModInv;

impl StgIntrinsic for ModInv {
    fn name(&self) -> &str {
        "MODINV"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let a = modular_operand(machine, view, &args[0], "modinv", "value")?;
        let m = modular_modulus(machine, view, &args[1], "modinv")?;
        match modinv_i128(a, m) {
            Ok(r) => return_residue(machine, view, r),
            Err(g) => Err(ExecutionError::ModularArithmetic(
                machine.annotation(),
                format!(
                    "{a} has no inverse modulo {m}, because gcd({a}, {m}) = {g}\n  \
                     help: modinv(a, m) exists only when a and m are coprime"
                ),
            )),
        }
    }
}

impl CallGlobal2 for ModInv {}

/// Return a float result of a unary maths function.
///
/// `f64` results here are finite by construction (each caller rejects
/// arguments outside its domain first, and `EXP` checks for overflow), so
/// the `from_f64` failure path is defensive only.
fn return_float(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    function: &str,
    x: &Number,
    result: f64,
) -> Result<(), ExecutionError> {
    // Adding positive zero turns a negative zero (`sqrt(-0.0)`) into zero.
    match Number::from_f64(result + 0.0) {
        Some(n) => machine_return_num(machine, view, n),
        None => Err(ExecutionError::MathFunction(
            machine.annotation(),
            format!(
                "result of {function}({}) is not a finite number",
                crate::eval::error::display_number(x)
            ),
        )),
    }
}

/// Extract the argument of a logarithm, which must be positive.
fn log_argument(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    function: &str,
) -> Result<(Number, f64), ExecutionError> {
    let x = num_arg(machine, view, arg)?;
    match x.as_f64() {
        Some(f) if f > 0.0 => Ok((x, f)),
        _ => Err(ExecutionError::MathFunction(
            machine.annotation(),
            format!(
                "{function} requires a positive argument, but the argument is {}\n  \
                 help: the logarithm is defined only for numbers greater than zero",
                crate::eval::error::display_number(&x)
            ),
        )),
    }
}

/// LN(x) - natural logarithm; `x <= 0` is an error
pub struct Ln;

impl StgIntrinsic for Ln {
    fn name(&self) -> &str {
        "LN"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let (x, f) = log_argument(machine, view, &args[0], "ln")?;
        return_float(machine, view, "ln", &x, f.ln())
    }
}

impl CallGlobal1 for Ln {}

/// LOG2(x) - base-2 logarithm by `f64::log2`; `x <= 0` is an error
pub struct Log2;

impl StgIntrinsic for Log2 {
    fn name(&self) -> &str {
        "LOG2"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let (x, f) = log_argument(machine, view, &args[0], "log2")?;
        return_float(machine, view, "log2", &x, f.log2())
    }
}

impl CallGlobal1 for Log2 {}

/// LOG10(x) - base-10 logarithm by `f64::log10`; `x <= 0` is an error
pub struct Log10;

impl StgIntrinsic for Log10 {
    fn name(&self) -> &str {
        "LOG10"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let (x, f) = log_argument(machine, view, &args[0], "log10")?;
        return_float(machine, view, "log10", &x, f.log10())
    }
}

impl CallGlobal1 for Log10 {}

/// EXP(x) - `e` raised to the power `x`; a result too large to represent
/// is a numeric-overflow error, never infinity
pub struct Exp;

impl StgIntrinsic for Exp {
    fn name(&self) -> &str {
        "EXP"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let result = x.as_f64().map(f64::exp).filter(|r| r.is_finite());
        match result {
            Some(r) => return_float(machine, view, "exp", &x, r),
            None => Err(ExecutionError::MathFunction(
                machine.annotation(),
                format!(
                    "numeric overflow: result of exp({}) is out of range\n  \
                     help: the result exceeds the largest representable floating-point number",
                    crate::eval::error::display_number(&x)
                ),
            )),
        }
    }
}

impl CallGlobal1 for Exp {}

/// SQRT(x) - square root by `f64::sqrt`; `x < 0` is an error
pub struct Sqrt;

impl StgIntrinsic for Sqrt {
    fn name(&self) -> &str {
        "SQRT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        match x.as_f64() {
            Some(f) if f >= 0.0 => return_float(machine, view, "sqrt", &x, f.sqrt()),
            _ => Err(ExecutionError::MathFunction(
                machine.annotation(),
                format!(
                    "result of sqrt({}) is not a real number\n  \
                     help: the square root of a negative number is complex; use a non-negative argument",
                    crate::eval::error::display_number(&x)
                ),
            )),
        }
    }
}

impl CallGlobal1 for Sqrt {}

/// Exact integer floor logarithm: the largest `k` with `b^k <= n`, for
/// `b >= 2` and `n >= 1`, by integer arithmetic only. Returns 0 for any
/// `b < 2`, so it terminates whatever it is given; callers reject such a
/// base first.
fn ilog_exact(b: &BigUint, n: &BigUint) -> u64 {
    let (mut p, mut k) = (BigUint::from(1u8), 0u64);
    if *b < BigUint::from(2u8) {
        return 0;
    }
    loop {
        p *= b;
        if p > *n {
            return k;
        }
        k += 1;
    }
}

/// The exact value of `n` as a non-negative integer, if it is a whole
/// number no smaller than zero: an integer of any size eucalypt holds, or
/// a whole-valued float such as `1000.0` or `2.0 ^ 100`, which is an
/// integer exactly (a finite float's mantissa times a power of two).
fn whole_biguint(n: &Number) -> Option<BigUint> {
    if let Some(u) = n.as_u64() {
        Some(BigUint::from(u))
    } else if n.as_i64().is_some() {
        // An integer not representable as u64 is negative.
        None
    } else {
        let f = n.as_f64()?;
        if !f.is_finite() || f.fract() != 0.0 || f < 0.0 {
            return None;
        }
        if f == 0.0 {
            return Some(BigUint::from(0u8));
        }
        let bits = f.to_bits();
        let exponent = ((bits >> 52) & 0x7ff) as i64;
        // A whole, non-zero float is normal (subnormals are below 1).
        let mantissa = (bits & ((1u64 << 52) - 1)) | (1u64 << 52);
        let shift = exponent - 1075;
        Some(if shift >= 0 {
            BigUint::from(mantissa) << (shift as u64)
        } else {
            // Whole, so the bits shifted out are all zero.
            BigUint::from(mantissa >> ((-shift) as u64))
        })
    }
}

/// Extract an `ILOG` operand: a whole number no smaller than `min`.
fn ilog_operand(
    machine: &mut dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    arg: &Ref,
    role: &str,
    min: u8,
) -> Result<BigUint, ExecutionError> {
    let n = num_arg(machine, view, arg)?;
    match whole_biguint(&n) {
        Some(i) if i >= BigUint::from(min) => Ok(i),
        _ => Err(ExecutionError::MathFunction(
            machine.annotation(),
            format!(
                "ilog requires the {role} to be an integer of at least {min}, but the {role} is {}",
                crate::eval::error::display_number(&n)
            ),
        )),
    }
}

/// ILOG(b, n) - exact integer floor logarithm of `n` to base `b`
///
/// An intrinsic rather than prelude code so that the computation is
/// integer arithmetic on the operands' integer values whatever their
/// representation: prelude arithmetic follows the representation of its
/// operands, so a whole-valued float argument would run in floating point.
pub struct ILog;

impl StgIntrinsic for ILog {
    fn name(&self) -> &str {
        "ILOG"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let b = ilog_operand(machine, view, &args[0], "base", 2)?;
        let n = ilog_operand(machine, view, &args[1], "argument", 1)?;
        machine_return_num(machine, view, Number::from(ilog_exact(&b, &n)))
    }
}

impl CallGlobal2 for ILog {}

/// Extract an i64 from a Number, accepting integer-valued floats
/// (which arise from intrinsics like `sort-nums` that convert via f64).
fn require_i64(n: &Number, smid: crate::common::sourcemap::Smid) -> Result<i64, ExecutionError> {
    whole_i64(n).ok_or_else(|| {
        let detail = if let Some(u) = n.as_u64() {
            format!("{u} is out of the i64 range for bitwise operations")
        } else if let Some(f) = n.as_f64() {
            if f.fract() == 0.0 {
                format!(
                    "{} is out of the i64 range for bitwise operations",
                    crate::eval::error::display_f64(f)
                )
            } else {
                format!(
                    "got {}, which is not a whole number",
                    crate::eval::error::display_f64(f)
                )
            }
        } else {
            "value cannot be represented as an integer".to_string()
        };
        ExecutionError::BitwiseIntegerRequired(smid, detail)
    })
}

/// BITAND(l, r) - bitwise AND
pub struct BitAnd;

impl StgIntrinsic for BitAnd {
    fn name(&self) -> &str {
        "BITAND"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;
        let smid = machine.annotation();
        let result = require_i64(&x, smid)? & require_i64(&y, smid)?;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal2 for BitAnd {}

/// BITOR(l, r) - bitwise OR
pub struct BitOr;

impl StgIntrinsic for BitOr {
    fn name(&self) -> &str {
        "BITOR"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;
        let smid = machine.annotation();
        let result = require_i64(&x, smid)? | require_i64(&y, smid)?;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal2 for BitOr {}

/// BITXOR(l, r) - bitwise XOR
pub struct BitXor;

impl StgIntrinsic for BitXor {
    fn name(&self) -> &str {
        "BITXOR"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;
        let smid = machine.annotation();
        let result = require_i64(&x, smid)? ^ require_i64(&y, smid)?;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal2 for BitXor {}

/// BITNOT(n) - bitwise NOT (flip all 64 bits)
pub struct BitNot;

impl StgIntrinsic for BitNot {
    fn name(&self) -> &str {
        "BITNOT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let smid = machine.annotation();
        let result = !require_i64(&x, smid)?;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal1 for BitNot {}

/// SHL(n, k) - left shift n by k bits
pub struct Shl;

impl StgIntrinsic for Shl {
    fn name(&self) -> &str {
        "SHL"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;
        let smid = machine.annotation();
        let n = require_i64(&x, smid)?;
        let k = require_i64(&y, smid)?;
        if !(0..64).contains(&k) {
            return Err(ExecutionError::BitshiftRangeError(smid, k));
        }
        let result = n << k;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal2 for Shl {}

/// SHR(n, k) - arithmetic right shift n by k bits
pub struct Shr;

impl StgIntrinsic for Shr {
    fn name(&self) -> &str {
        "SHR"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let y = num_arg(machine, view, &args[1])?;
        let smid = machine.annotation();
        let n = require_i64(&x, smid)?;
        let k = require_i64(&y, smid)?;
        if !(0..64).contains(&k) {
            return Err(ExecutionError::BitshiftRangeError(smid, k));
        }
        let result = n >> k;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal2 for Shr {}

/// POPCOUNT(n) - count set bits
pub struct PopCount;

impl StgIntrinsic for PopCount {
    fn name(&self) -> &str {
        "POPCOUNT"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let n = require_i64(&x, machine.annotation())?;
        let result = n.count_ones() as i64;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal1 for PopCount {}

/// CTZ(n) - count trailing zeros (position of lowest set bit; 64 if zero)
pub struct Ctz;

impl StgIntrinsic for Ctz {
    fn name(&self) -> &str {
        "CTZ"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let n = require_i64(&x, machine.annotation())?;
        let result = n.trailing_zeros() as i64;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal1 for Ctz {}

/// CLZ(n) - count leading zeros
pub struct Clz;

impl StgIntrinsic for Clz {
    fn name(&self) -> &str {
        "CLZ"
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let x = num_arg(machine, view, &args[0])?;
        let n = require_i64(&x, machine.annotation())?;
        let result = n.leading_zeros() as i64;
        machine_return_num(machine, view, Number::from(result))
    }
}

impl CallGlobal1 for Clz {}

#[cfg(test)]
pub mod tests {

    use super::*;
    use crate::eval::{
        intrinsics,
        memory::syntax::Native,
        stg::{panic::Panic, runtime::Runtime, syntax::dsl::*, testing},
    };

    pub fn runtime() -> Box<dyn Runtime> {
        testing::runtime(vec![Box::new(Add), Box::new(Pow), Box::new(Panic)])
    }

    #[test]
    pub fn test_boxed_add() {
        let syntax = letrec_(
            vec![
                value(box_num(2)),
                value(box_num(3)),
                value(app(
                    gref(intrinsics::index("ADD").unwrap()),
                    vec![lref(0), lref(1)],
                )),
            ],
            unbox_num(local(2), local(0)),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.native_return(), Some(Native::Num(5.into())));
    }

    #[test]
    pub fn test_unboxed_add() {
        // ADD called directly (bypassing the wrapper) returns a native atom via
        // machine_return_num.  native_return() should give Some(Num(4)).
        let syntax = letrec_(
            vec![],
            app_bif(intrinsics::index_u8("ADD"), vec![num(2), num(2)]),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert!(m.terminated());
        // Result is a native atom — native_return() should yield Some(Num(4)).
        assert_eq!(m.native_return(), Some(Native::Num(4.into())));
    }

    #[test]
    pub fn test_unboxed_pow_int() {
        let syntax = letrec_(
            vec![],
            app_bif(intrinsics::index_u8("POW"), vec![num(2), num(10)]),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.native_return(), Some(Native::Num(1024.into())));
    }

    #[test]
    pub fn test_unboxed_pow_zero_exp() {
        let syntax = letrec_(
            vec![],
            app_bif(intrinsics::index_u8("POW"), vec![num(5), num(0)]),
        );
        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.native_return(), Some(Native::Num(1.into())));
    }

    #[test]
    fn test_floor_div_i64() {
        assert_eq!(floor_div_i64(7, 2), Some(3));
        assert_eq!(floor_div_i64(-7, 2), Some(-4));
        assert_eq!(floor_div_i64(7, -2), Some(-4));
        assert_eq!(floor_div_i64(-7, -2), Some(3));
        assert_eq!(floor_div_i64(6, 3), Some(2));
        assert_eq!(floor_div_i64(-6, 3), Some(-2));
        assert_eq!(floor_div_i64(0, 5), Some(0));
    }

    #[test]
    fn test_floor_mod_i64() {
        assert_eq!(floor_mod_i64(7, 3), Some(1));
        assert_eq!(floor_mod_i64(-7, 3), Some(2));
        assert_eq!(floor_mod_i64(7, -3), Some(-2));
        assert_eq!(floor_mod_i64(-7, -3), Some(-1));
        assert_eq!(floor_mod_i64(6, 3), Some(0));
        assert_eq!(floor_mod_i64(0, 5), Some(0));
    }

    #[test]
    fn test_whole_number() {
        assert_eq!(whole_number(3.0), Some(Number::from(3_i64)));
        assert_eq!(whole_number(-3.0), Some(Number::from(-3_i64)));
        assert_eq!(whole_number(-0.0), Some(Number::from(0_i64)));
        assert_eq!(whole_number(i64::MIN as f64), Some(Number::from(i64::MIN)));
        // Above i64::MAX but below 2^64: an unsigned integer.
        assert_eq!(
            whole_number(9_300_000_000_000_000_000.0),
            Some(Number::from(9_300_000_000_000_000_000_u64))
        );
        // 2^64 and beyond, and below -2^63: the float itself.
        assert_eq!(
            whole_number(18_446_744_073_709_551_616.0),
            Number::from_f64(18_446_744_073_709_551_616.0)
        );
        assert_eq!(whole_number(-1e19), Number::from_f64(-1e19));
        assert_eq!(whole_number(1e300), Number::from_f64(1e300));
        assert_eq!(whole_number(f64::INFINITY), None);
        assert_eq!(whole_number(f64::NAN), None);
    }

    #[test]
    fn test_num_from_floored() {
        assert_eq!(num_from_floored(3.0), Some(Number::from(3_i64)));
        assert_eq!(num_from_floored(-4.0), Some(Number::from(-4_i64)));
        assert_eq!(num_from_floored(0.0), Some(Number::from(0_i64)));
    }
}
