//! The `__EXPECT` intrinsic — unified test expectation with stderr diagnostics.
//!
//! `__EXPECT(actual, expected_repr, pass)` is the core of the unified
//! expectation operators (`//=`, `//!`). On failure it emits a diagnostic
//! to stderr and returns `false`; on success it returns `true`.
//!
//! `__EXPECT_ERROR(actual, text)` is the core of `//=!`, which expects an
//! error, and fails in the same way.

use std::convert::TryInto;

use crate::common::depth::MAX_EXPECTATION_DEPTH;
use crate::eval::{
    emit::Emitter,
    error::ExecutionError,
    machine::{
        cx::{Args, Cx, Handle},
        intrinsic::{CallGlobal2, CallGlobal4, IntrinsicMachine, Rooted, StgIntrinsic},
    },
    memory::{mutator::MutatorHeapView, syntax::Ref},
    stg::support::{machine_return_bool, str_arg},
};

use super::{debug::render_debug_repr_forced, tags::DataConstructor};

/// Resolve a strict bool argument to a Rust bool.
///
/// Since `pass` is declared strict in the intrinsic catalogue, it
/// will have been evaluated to WHNF before `execute` runs, so we
/// only need to check the data constructor tag.
fn resolve_bool(machine: &dyn IntrinsicMachine, view: MutatorHeapView<'_>, r: &Ref) -> bool {
    let closure = match machine.resolve_closure(view, r) {
        Ok(c) => c,
        Err(_) => return false,
    };
    match machine.data_tag(view, &closure) {
        Some(tag) => {
            let dc: Result<DataConstructor, _> = tag.try_into();
            matches!(dc, Ok(DataConstructor::BoolTrue))
        }
        _ => false,
    }
}

/// The diagnostic for a failed expectation. `lib/test.eu` looks for its first
/// two words.
fn mismatch(expected: &str, actual: &str) -> String {
    format!("EXPECT FAILED: expected {expected}, got {actual}")
}

/// `__EXPECT(actual, expected_repr, pass, success_value)` — unified
/// expectation / assertion BIF.
///
/// Behaviour:
/// - `pass` is `true` → return `success_value` unchanged.
/// - `pass` is `false` → emit a "EXPECT FAILED" diagnostic to stderr
///   with the expected representation and the actual value rendered
///   by `render_debug_repr`, then:
///   - In test mode: return `false`.
///   - In normal mode: raise `AssertionFailed` error.
///
/// The `actual` argument is lazy (not forced by the wrapper) so that
/// unforced thunks render as `<unevaluated>` in failure messages.
///
/// For boolean expectations (`//=`, `//!`, `//=?`), pass `true` as
/// `success_value`. For pass-through assertions (`//=>`, `//=?>`),
/// pass the actual value as `success_value`.
///
/// `expected_repr` and `pass` are strict. `success_value` is lazy
/// (only returned on success, never inspected on failure).
pub struct Expect;

impl StgIntrinsic for Expect {
    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        // args[0] = actual value (lazy — rendered only on failure)
        // args[1] = expected representation string (strict)
        // args[2] = pass boolean (strict)
        // args[3] = success return value (lazy — returned on success)
        let pass = resolve_bool(machine, view, &args[2]);

        if pass {
            // Return the success value (args[3]) as-is
            let closure = machine.resolve_closure(view, &args[3])?;
            machine.set_result(closure)
        } else {
            let expected_repr = str_arg(machine, view, &args[1])?;
            let actual_repr = render_debug_repr_forced(machine, view, &args[0]);
            machine.record_diagnostic(mismatch(&expected_repr, &actual_repr));

            if machine.test_mode() {
                // Test mode: return false, continue execution
                machine_return_bool(machine, view, false)
            } else {
                // Normal mode: panic with assertion failure
                Err(ExecutionError::AssertionFailed(
                    machine.annotation(),
                    Box::new((actual_repr, expected_repr)),
                ))
            }
        }
    }
}

impl CallGlobal4 for Expect {}

/// `__EXPECT_ERROR(actual, text)` — expect evaluating `actual`, in full, to
/// raise an error whose message contains `text`.
///
/// - If it does, return `true`.
/// - If `actual` has a value, or raises another error, fail as [`Expect`]
///   does: `false` in test mode, an `AssertionFailed` error otherwise.
/// - An error that is not the program's own
///   ([`ExecutionError::is_program_error`]) is passed on: it is never the one
///   a test expects.
pub struct ExpectError;

impl StgIntrinsic for ExpectError {}

impl Rooted for ExpectError {
    fn run<'f>(
        &self,
        cx: &mut Cx<'f, '_>,
        _emitter: &mut dyn Emitter,
        _args: Args,
    ) -> Result<(), ExecutionError> {
        // Where the assertion is, before evaluating anything moves it.
        let annotation = cx.annotation();
        if cx.evaluation_depth() >= MAX_EXPECTATION_DEPTH {
            return Err(ExecutionError::ExpectationsTooDeep(annotation));
        }
        let reported = cx.diagnostic_count();
        let outcome = cx.frame(|cx| {
            let actual = cx.force_arg_any(0)?;
            let shown = cx.copy(actual);
            evaluate_fully(cx, actual)?;
            Ok(cx.debug_repr(shown))
        });
        let text = cx.str(1)?.to_string();
        let (met, found) = match outcome {
            Ok(value) => (false, value),
            Err(e) if !e.is_program_error() => return Err(e),
            Err(e) => {
                let message = e.shown_message(|smid| cx.is_user_location(smid));
                let shown = message.lines().next().unwrap_or_default();
                (message.contains(&text), format!("the error: {shown}"))
            }
        };
        if met {
            // An assertion that failed on the way was the error, or part of
            // it. Not in test mode, where it gave `false` instead: its value
            // may be read again, and its report is not made twice.
            if !cx.test_mode() {
                cx.forget_diagnostics(reported);
            }
        } else {
            let expected = if text.is_empty() {
                "an error".to_string()
            } else {
                format!("an error containing {text:?}")
            };
            cx.record_diagnostic(mismatch(&expected, &found));
            if !cx.test_mode() {
                return Err(ExecutionError::AssertionFailed(
                    annotation,
                    Box::new((found, expected)),
                ));
            }
        }
        let tag = if met {
            DataConstructor::BoolTrue
        } else {
            DataConstructor::BoolFalse
        };
        let result = cx.alloc(|heap| heap.data(tag, &[]))?;
        cx.give(result)
    }
}

impl CallGlobal2 for ExpectError {}

/// How many parts the evaluated value in a slot has: the fields of a list
/// cell, block or box, or the values of a dict. Anything else, a function or
/// an IO action among them, has none.
fn part_count(cx: &Cx<'_, '_>, value: Handle<'_>) -> usize {
    match cx.constructor(value) {
        Some(
            DataConstructor::IoReturn
            | DataConstructor::IoBind
            | DataConstructor::IoAction
            | DataConstructor::IoFail
            | DataConstructor::Clause,
        ) => 0,
        Some(constructor) => constructor.arity(),
        None => cx.dict_size(value).unwrap_or(0),
    }
}

/// Evaluate all the parts of the evaluated value in the slot `value`, which is
/// used up, and all the parts of those, first to last. Each is written back
/// where it came from, so its next reader has it. (A dict holds a value that is
/// not evaluated as a cell that keeps its own result.)
///
/// The values begun but not finished are kept on a list here, not on the Rust
/// stack, so the depth of the data does not matter. Nor does the length of a
/// list: a cell is let go once its last part, the rest of the list, is begun.
fn evaluate_fully<'f>(cx: &mut Cx<'f, '_>, value: Handle<'f>) -> Result<(), ExecutionError> {
    let mut begun = vec![(value, 0)];
    let mut spare = Vec::new();
    while let Some((whole, next)) = begun.pop() {
        let count = part_count(cx, whole);
        if next >= count {
            spare.push(whole);
            continue;
        }
        let part = spare.pop().unwrap_or_else(|| cx.copy(whole));
        if cx.dict_value_into(part, whole, next) {
            cx.force_any_into(part)?;
        } else {
            cx.force_field_any_into(part, whole, next)?;
        }
        if next + 1 < count {
            begun.push((whole, next + 1));
        } else {
            spare.push(whole);
        }
        begun.push((part, 0));
    }
    Ok(())
}
