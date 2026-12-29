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
    /// Evaluate and unbox a number. A value that is not a boxed number
    /// passes through.
    Number,
    /// Evaluate and unbox a string.
    String,
    /// Evaluate and unbox a symbol.
    Symbol,
    /// Evaluate and unbox a date and time.
    DateTime,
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
            // The box's content, then its value. A box is not strict: its
            // content may be a thunk, so it is evaluated in its turn.
            Prepare::Number | Prepare::String | Prepare::Symbol | Prepare::DateTime => 2,
            Prepare::Whnf
            | Prepare::NumList
            | Prepare::List
            | Prepare::Key
            | Prepare::DictPairs => 1,
        }
    }

    /// Prepare the argument at `arg`, then continue with `then`, which finds
    /// the prepared value at local 0.
    fn wrap(self, arg: usize, then: Rc<StgSyn>) -> Rc<StgSyn> {
        match self {
            Prepare::Whnf => force(local(arg), then),
            Prepare::Number => unbox_num(local(arg), force(local(0), then)),
            Prepare::String => unbox_str(local(arg), force(local(0), then)),
            Prepare::Symbol => unbox_sym(local(arg), force(local(0), then)),
            Prepare::DateTime => unbox_zdt(local(arg), force(local(0), then)),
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

    let ty = info.ty();
    let steps: Vec<(usize, Prepare)> = strict_indices_for(info.name())
        .into_iter()
        .map(|i| {
            let prepare = match ty.arg(i) {
                // An `unk` argument may be a number (the array arithmetic
                // operands are an array or a scalar), so it is unboxed as a
                // declared number is. Otherwise a literal, which arrives as
                // its `BoxedNumber` constructor, would reach the intrinsic
                // boxed while a computed number arrives native (eu-z6kvh).
                Some(IntrinsicType::Number) | Some(IntrinsicType::Unknown) => Prepare::Number,
                Some(IntrinsicType::String) => Prepare::String,
                Some(IntrinsicType::Symbol) => Prepare::Symbol,
                Some(IntrinsicType::ZonedDateTime) => Prepare::DateTime,
                _ => Prepare::Whnf,
            };
            (i, prepare)
        })
        .collect();

    let result_box = match ty.ret(arity - 1) {
        Some(IntrinsicType::Number) => Some(DataConstructor::BoxedNumber),
        Some(IntrinsicType::String) => Some(DataConstructor::BoxedString),
        Some(IntrinsicType::Symbol) => Some(DataConstructor::BoxedSymbol),
        Some(IntrinsicType::ZonedDateTime) => Some(DataConstructor::BoxedZdt),
        _ => None,
    };

    // Use plain lambda (no annotation) so that the call-site annotation
    // set by the Ann node emitted by the compiler at application sites
    // is not overwritten when the intrinsic wrapper is entered.
    // This allows TypeMismatch and similar errors raised by type-checking
    // helpers (str_arg, num_arg, etc.) to carry the user's source location
    // via machine.annotation() rather than the synthetic intrinsic label.
    let _ = annotation;
    prepare_args(arity, &steps, |args| {
        let call = app_bif(intrinsics::bif_index(index), args);
        match result_box {
            Some(boxed) => let_(vec![value(call)], data(boxed.tag(), vec![lref(0)])),
            None => call,
        }
    })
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
        let boxed = |unbox: fn(Rc<StgSyn>, Rc<StgSyn>) -> Rc<StgSyn>| {
            // [b'] [a'] [box] [a b]
            let body = data(0, vec![lref(1), lref(0)]);
            lambda(2, unbox(local(0), force(local(0), force(local(3), body))))
        };
        for (prepare, unbox) in [
            (String, unbox_str as fn(_, _) -> _),
            (Symbol, unbox_sym),
            (DateTime, unbox_zdt),
        ] {
            let wrapper = prepare_args(2, &[(0, prepare), (1, Whnf)], |args| data(0, args));
            assert_eq!(wrapper, boxed(unbox));
        }
    }
}
