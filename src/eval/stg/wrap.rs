//! Default STG wrapper for intrinsic implementations

use std::{convert::TryInto, rc::Rc};

use crate::{
    common::sourcemap::Smid,
    core::analyse_demand::strict_indices_for,
    eval::{
        intrinsics,
        machine::intrinsic::{CallGlobal1, StgIntrinsic},
        types::IntrinsicType,
    },
};

use super::{
    force::{SeqDictPairs, SeqKey, SeqList, SeqNumList},
    syntax::{
        dsl::{
            app_bif, data, force, lambda, let_, local, lref, unbox_num, unbox_str, unbox_sym,
            unbox_zdt, value,
        },
        LambdaForm, Ref, StgSyn,
    },
    tags::DataConstructor,
};

/// How a wrapper prepares an argument before the intrinsic runs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Prepare {
    /// Evaluate to weak head normal form.
    Whnf,
    /// Evaluate and unbox a number.
    Number,
    /// Evaluate a list of numbers in full ([`SeqNumList`]).
    NumList,
    /// Evaluate a list's spine, and each element to weak head normal form
    /// ([`SeqList`]).
    List,
    /// Evaluate a dict key or set element in full ([`SeqKey`]).
    Key,
    /// Evaluate a list of `[key, value]` pairs, but not the values
    /// ([`SeqDictPairs`]).
    DictPairs,
}

impl Prepare {
    /// How many environment frames this leaves around what follows it.
    fn frames(self) -> usize {
        match self {
            // the box's content, then its value
            Prepare::Number => 2,
            _ => 1,
        }
    }

    /// Prepare the argument at `arg`, then continue with `then`, which finds
    /// the prepared value at local 0.
    fn wrap(self, arg: usize, then: Rc<StgSyn>) -> Rc<StgSyn> {
        match self {
            Prepare::Whnf => force(local(arg), then),
            Prepare::Number => unbox_num(local(arg), force(local(0), then)),
            Prepare::NumList => force(SeqNumList.global(lref(arg)), then),
            Prepare::List => force(SeqList.global(lref(arg)), then),
            Prepare::Key => force(SeqKey.global(lref(arg)), then),
            Prepare::DictPairs => force(SeqDictPairs.global(lref(arg)), then),
        }
    }
}

/// A wrapper that prepares arguments in the order `steps` gives, then runs
/// what `body` makes of the references to all `arity` of them. An argument
/// that `steps` leaves out is passed as it came, unevaluated.
///
/// The references hold where `body` starts. Each frame `body` adds itself
/// moves them up by one.
pub fn prepare_args(
    arity: usize,
    steps: &[(usize, Prepare)],
    body: impl FnOnce(Vec<Ref>) -> Rc<StgSyn>,
) -> LambdaForm {
    // `depths[k]` is the number of frames around step `k`.
    let mut depth = 0;
    let depths: Vec<usize> = steps
        .iter()
        .map(|(_, prepare)| {
            let before = depth;
            depth += prepare.frames();
            before
        })
        .collect();

    let mut args: Vec<usize> = (0..arity).map(|i| depth + i).collect();
    for ((arg, prepare), before) in steps.iter().zip(&depths) {
        // A prepared value is in the last frame its step adds.
        args[*arg] = depth - (before + prepare.frames());
    }

    let body = body(args.into_iter().map(lref).collect());
    let syntax = steps
        .iter()
        .zip(&depths)
        .rev()
        .fold(body, |then, ((arg, prepare), before)| {
            prepare.wrap(before + arg, then)
        });
    lambda(
        arity.try_into().expect("an intrinsic has few arguments"),
        syntax,
    )
}

/// The wrapper of an intrinsic that is called with its arguments, prepared
/// in the order `steps` gives.
pub fn wrap_prepared(intrinsic: &dyn StgIntrinsic, steps: &[(usize, Prepare)]) -> LambdaForm {
    prepare_args(intrinsic.info().arity(), steps, |args| {
        app_bif(intrinsic.bif_index(), args)
    })
}

/// Basic intrinsic wrapper that evals and unboxes strict arguments
///
/// Strict argument indices are derived from the demand signature table
/// (via `strict_indices_for`), which is the single canonical source of
/// intrinsic demand information per the W11 design.
pub fn wrap(index: usize, info: &intrinsics::Intrinsic, annotation: Smid) -> LambdaForm {
    let arity = info.arity();

    // nullaries can go direct to the intrinsic
    if arity == 0 {
        return value(app_bif(intrinsics::bif_index(index), vec![]));
    }

    // Derive strict argument indices from the demand signature table.
    // This is the single canonical source, replacing `info.strict_args()`.
    let strict: Vec<usize> = strict_indices_for(info.name());

    let return_type = info.ty().ret(arity - 1);

    // Precalculate the offsets we'll need to access the evaluated
    // arguments.
    //
    // Unbox / force uses two envs, force just one.
    // We eval left to right, the later arguments will be accessible
    // at shallower depths.
    let mut offset = 0;
    let mut offsets = vec![0];
    for i in &strict {
        match info.ty().arg(*i) {
            Some(IntrinsicType::Number)
            | Some(IntrinsicType::Unknown)
            | Some(IntrinsicType::String)
            | Some(IntrinsicType::Symbol)
            | Some(IntrinsicType::ZonedDateTime) => {
                offset += 2;
            }
            _ => {
                offset += 1;
            }
        }
        offsets.push(offset);
    }

    // if lambda args are [x y z], by evaling x first, then y, then z,
    // we end up with the unboxed x deeper in the environment than y
    // and z, e.g.:
    //
    // [eval-z] [eval-unbox-y] [unbox-y] [eval-unbox-x] [unbox-x] [x y z]
    //
    // so strict arg indexes are reversed, non-strict args reach deep
    // into the lambda bound var environment
    let mut args: Vec<usize> = vec![0; arity];
    let strict_depth = offsets[offsets.len() - 1];
    let mut counter = 1;
    for (i, arg) in args.iter_mut().enumerate().take(arity) {
        if strict.contains(&i) {
            *arg = strict_depth - offsets[counter];
            counter += 1;
        } else {
            *arg = strict_depth + i;
        }
    }

    let mut syntax = app_bif(
        intrinsics::bif_index(index),
        args.iter().map(|i| lref(*i)).collect(),
    );

    // using let_ for boxing leaves indexes undisturbed
    match return_type {
        Some(IntrinsicType::Number) => {
            syntax = let_(
                vec![value(syntax)],
                data(DataConstructor::BoxedNumber.tag(), vec![lref(0)]),
            );
        }
        Some(IntrinsicType::String) => {
            syntax = let_(
                vec![value(syntax)],
                data(DataConstructor::BoxedString.tag(), vec![lref(0)]),
            );
        }
        Some(IntrinsicType::Symbol) => {
            syntax = let_(
                vec![value(syntax)],
                data(DataConstructor::BoxedSymbol.tag(), vec![lref(0)]),
            );
        }
        Some(IntrinsicType::ZonedDateTime) => {
            syntax = let_(
                vec![value(syntax)],
                data(DataConstructor::BoxedZdt.tag(), vec![lref(0)]),
            );
        }
        _ => {}
    }

    // At present our boxes are non-strict data structures which can
    // hold thunks (e.g suspended bif calls) - therefore unboxes in
    // itself is not enough to satisfy a strict intrinisc, we must
    // unbox then force. So our environments proliferate rather...

    // each wrapping case / unbox adds one environment layer. there
    // are strict_len of them so the innermost has a reference that
    // traverses all of them plus the index into the lambda args
    //
    // by the time we're in the heart of the innermost CASE, the envs
    // look like (assume z does not need unboxing)
    // [eval-z] [eval-unbox-y] [unbox-y] [eval-unbox-x] [unbox-x] [x y z]
    //                                   ^                        ^
    //                                   |                        |
    //                                   |             (first unbox sees x y z as 0 1 2)
    //           (2nd unbox sees eval-unbox-x as 0, x y z as 2 3 4)
    //
    // In this scenario, offsets contains [0, 2, 4, 5]
    // etc.
    let mut offset_iter = offsets.iter().rev();
    let _ = offset_iter.next(); // discard total offset
    for i in strict.iter().rev() {
        let arg_offset = offset_iter.next().unwrap();
        match info.ty().arg(*i) {
            // An `unk` argument may be a number (the array arithmetic
            // operands are an array or a scalar), so it is unboxed as a
            // declared number is. Otherwise a literal, which arrives as its
            // `BoxedNumber` constructor, would reach the intrinsic boxed
            // while a computed number arrives native (eu-z6kvh).
            // `unbox_num` passes any other value through unchanged.
            Some(IntrinsicType::Number) | Some(IntrinsicType::Unknown) => {
                syntax = unbox_num(local(arg_offset + *i), force(local(0), syntax));
            }
            Some(IntrinsicType::String) => {
                syntax = unbox_str(local(arg_offset + *i), force(local(0), syntax));
            }
            Some(IntrinsicType::Symbol) => {
                syntax = unbox_sym(local(arg_offset + *i), force(local(0), syntax));
            }
            Some(IntrinsicType::ZonedDateTime) => {
                syntax = unbox_zdt(local(arg_offset + *i), force(local(0), syntax));
            }
            _ => {
                syntax = force(local(arg_offset + *i), syntax);
            }
        }
    }

    // Use plain lambda (no annotation) so that the call-site annotation
    // set by the Ann node emitted by the compiler at application sites
    // is not overwritten when the intrinsic wrapper is entered.
    // This allows TypeMismatch and similar errors raised by type-checking
    // helpers (str_arg, num_arg, etc.) to carry the user's source location
    // via machine.annotation() rather than the synthetic intrinsic label.
    let _ = annotation;
    lambda(arity.try_into().unwrap(), syntax)
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::{common::sourcemap::Smid, eval::intrinsics};

    #[test]
    pub fn test_wrapper() {
        // Use the real ADD intrinsic (num × num → num, both args strict).
        // Strict arg indices now come from the demand signature table, not
        // from a synthetic `strict: vec![0, 1]` field.
        let add_index = intrinsics::index("ADD").expect("ADD must be registered");
        let add_info = intrinsics::intrinsic(add_index);
        let wrapper = wrap(add_index, add_info, Smid::fake(0));
        let idx = intrinsics::bif_index(add_index);
        let syntax = lambda(
            2,
            unbox_num(
                local(0),
                force(
                    local(0),
                    unbox_num(
                        local(3),
                        force(
                            local(0),
                            let_(
                                vec![value(app_bif(idx, vec![lref(2), lref(0)]))],
                                data(DataConstructor::BoxedNumber.tag(), vec![lref(0)]),
                            ),
                        ),
                    ),
                ),
            ),
        );

        assert_eq!(wrapper, syntax);
    }

    #[test]
    pub fn test_wrapper_unboxes_unk_strict_args() {
        // ARRAY.MUL's operands are typed `unk` (an array or a scalar). Each
        // is unboxed as a number before it is forced, so a literal scalar,
        // which arrives boxed, reaches the intrinsic native (eu-z6kvh). The
        // result is `unk`, so it is not reboxed.
        let index = intrinsics::index("ARRAY.MUL").expect("ARRAY.MUL must be registered");
        let info = intrinsics::intrinsic(index);
        let wrapper = wrap(index, info, Smid::fake(0));
        let idx = intrinsics::bif_index(index);
        let syntax = lambda(
            2,
            unbox_num(
                local(0),
                force(
                    local(0),
                    unbox_num(
                        local(3),
                        force(local(0), app_bif(idx, vec![lref(2), lref(0)])),
                    ),
                ),
            ),
        );

        assert_eq!(wrapper, syntax);
    }

    /// Every way to prepare an argument, in an order that is not the order
    /// of the arguments, with one left alone.
    #[test]
    fn prepared_arguments_are_found_through_the_frames() {
        use Prepare::*;
        let steps = [(4, Whnf), (0, Number), (2, NumList), (1, Key)];
        let wrapper = prepare_args(5, &steps, |args| data(0, args));
        assert_eq!(
            wrapper,
            lambda(
                5, // [a b c d e]
                force(
                    local(4),
                    // [e'] [a b c d e]
                    unbox_num(
                        local(1),
                        force(
                            local(0),
                            // [a'] [box] [e'] [a b c d e]
                            force(
                                SeqNumList.global(lref(5)),
                                // [c'] [a'] [box] [e'] [a b c d e]
                                force(
                                    SeqKey.global(lref(5)),
                                    // [b'] [c'] [a'] [box] [e'] [a b c d e]
                                    data(0, vec![lref(2), lref(0), lref(1), lref(8), lref(4)]),
                                ),
                            ),
                        ),
                    ),
                ),
            )
        );
        let list = prepare_args(1, &[(0, List)], |args| data(0, args));
        let pairs = prepare_args(1, &[(0, DictPairs)], |args| data(0, args));
        let whole = |forced| lambda(1, force(forced, data(0, vec![lref(0)])));
        assert_eq!(list, whole(SeqList.global(lref(0))));
        assert_eq!(pairs, whole(SeqDictPairs.global(lref(0))));
    }
}
