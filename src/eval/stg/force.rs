//! Utility globals for forcing / evaluating / sequencing

use crate::{
    common::sourcemap::Smid,
    eval::machine::intrinsic::{CallGlobal1, CallGlobal2, StgIntrinsic},
};

#[cfg(test)]
use crate::eval::{
    emit::Emitter,
    error::ExecutionError,
    machine::intrinsic::IntrinsicMachine,
    memory::{mutator::MutatorHeapView, syntax::Ref},
};

#[cfg(test)]
use super::syntax::dsl::app_bif;
use super::{
    syntax::{
        dsl::{case, data, force, lambda, let_, local, lref, switch, unbox_num, unbox_str, value},
        LambdaForm,
    },
    tags::DataConstructor,
};

/// `SEQ(a, b)` — force `a` to weak head normal form, then return `b`.
///
/// `b` is entered as a tail call after `a` has been evaluated, so a
/// recursion through `b` runs in constant stack.
pub struct Seq;

impl StgIntrinsic for Seq {
    fn name(&self) -> &str {
        "SEQ"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // args: a = local(0), b = local(1); after the force the forced
        // value is local(0), so a = local(1), b = local(2).
        lambda(2, force(local(0), local(2)))
    }
}

impl CallGlobal2 for Seq {}

/// `seqListThen(xs, r)` — force each element of the list `xs` to weak head
/// normal form, in order, then return `r`.
///
/// Each step forces the head and enters the next step as a tail call, so
/// the stack stays constant however long `xs` is. Used by
/// `DICT.MERGE_WITH_STRICT` to evaluate the combined values it stored.
pub struct SeqListThen;

impl StgIntrinsic for SeqListThen {
    fn name(&self) -> &str {
        "seqListThen"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            2, // [xs r]
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(1)),
                    (
                        DataConstructor::ListCons.tag(), // [h t] [xs r]
                        force(
                            local(0),
                            // [fh] [h t] [xs r]
                            SeqListThen.global(lref(2), lref(4)),
                        ),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal2 for SeqListThen {}

/// seqStrList to evaluate and unbox lists of strings
pub struct SeqStrList;

impl StgIntrinsic for SeqStrList {
    fn name(&self) -> &str {
        "seqStrList"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            1,
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(0)),
                    (
                        DataConstructor::ListCons.tag(), // [h t]
                        unbox_str(
                            local(0),
                            // [unboxed] [h t]
                            force(
                                local(0),
                                // [eval] [unbox] [h t]
                                force(
                                    SeqStrList.global(lref(3)),
                                    // [stail] [evaled] [unboxed] h t]
                                    data(DataConstructor::ListCons.tag(), vec![lref(1), lref(0)]),
                                ),
                            ),
                        ),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal1 for SeqStrList {}

/// seqNumList to evaluate and unbox lists of numbers
pub struct SeqNumList;

impl StgIntrinsic for SeqNumList {
    fn name(&self) -> &str {
        "seqNumList"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            1,
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(0)),
                    (
                        DataConstructor::ListCons.tag(), // [h t]
                        unbox_num(
                            local(0),
                            // [unboxed] [h t]
                            force(
                                local(0),
                                // [eval] [unbox] [h t]
                                force(
                                    SeqNumList.global(lref(3)),
                                    // [stail] [evaled] [unboxed] [h t]
                                    data(DataConstructor::ListCons.tag(), vec![lref(1), lref(0)]),
                                ),
                            ),
                        ),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal1 for SeqNumList {}

/// SeqList — deep-force a list of primitives, evaluating each element
/// to WHNF (and boxed inner values too).
///
/// Unlike `SeqNumList` / `SeqStrList`, this accepts all primitive
/// types (numbers, strings, symbols).  Used by `VecOf` and
/// `SetOf` which need fully-evaluated elements before their
/// `execute()` methods navigate heap closures.
///
/// Uses the same pattern as `SeqNumList`: force head, force inner
/// (via unbox), recurse on tail, rebuild list.  The only difference
/// is that it handles all three box types via separate branches
/// rather than just one.
pub struct SeqList;

impl StgIntrinsic for SeqList {
    fn name(&self) -> &str {
        "seqList"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // Exactly mirrors SeqNumList/SeqStrList but handles all box types.
        //
        // For each cons cell [h, t]:
        //   1. Force h to WHNF (switch on list, force on head)
        //   2. If boxed (BoxedNumber/String/Symbol): unbox to get [inner],
        //      force inner, recurse on tail, rebuild ListCons(forced_inner, seq_t)
        //   3. If raw atom: just recurse on tail, rebuild ListCons(forced_h, seq_t)

        // case already destructured BoxedX([inner]) → local(0) = inner
        // Force inner, recurse on tail, rebuild
        //
        // Entry: [inner] [h t]  (inner = local(0), h = lref(1), t = lref(2))
        // force(local(0)) → [forced] [inner] [h t]
        // SeqList(lref(3)) = SeqList(t) → [seq_t] [forced] [inner] [h t]
        // rebuild: ListCons(lref(1), lref(0)) = ListCons(forced, seq_t)
        let force_inner_then_tail = force(
            local(0),
            force(
                SeqList.global(lref(3)),
                data(DataConstructor::ListCons.tag(), vec![lref(1), lref(0)]),
            ),
        );

        lambda(
            1,
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(0)),
                    (
                        DataConstructor::ListCons.tag(), // [h t]
                        // Force head to WHNF then try each box type
                        // If none match, fall through to raw atom path
                        case(
                            local(0),
                            vec![
                                (
                                    DataConstructor::BoxedNumber.tag(),
                                    force_inner_then_tail.clone(),
                                ),
                                (
                                    DataConstructor::BoxedString.tag(),
                                    force_inner_then_tail.clone(),
                                ),
                                (
                                    DataConstructor::BoxedSymbol.tag(),
                                    force_inner_then_tail.clone(),
                                ),
                            ],
                            // Fallback: raw atom, already at WHNF
                            // [forced_h] [h t]
                            force(
                                SeqList.global(lref(2)),
                                // [seq_t] [forced_h] [h t]
                                data(DataConstructor::ListCons.tag(), vec![lref(1), lref(0)]),
                            ),
                        ),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal1 for SeqList {}

/// SeqKey — deep-force a dict key (eu-oaz72.21).
///
/// A boxed scalar (number, string, symbol) is forced and returned unboxed;
/// a list is rebuilt with every element deep-forced the same way, at any
/// nesting depth; anything else is returned at WHNF unchanged, for the dict
/// intrinsic to reject with a `BadDictKey` error naming its type. Never
/// forces anything but the key.
pub struct SeqKey;

impl StgIntrinsic for SeqKey {
    fn name(&self) -> &str {
        "seqKey"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // In a box branch: [inner] [x] → force inner → [forced] [inner] [x].
        let force_inner = force(local(0), local(0));
        lambda(
            1, // [x]
            case(
                local(0),
                vec![
                    (DataConstructor::BoxedNumber.tag(), force_inner.clone()),
                    (DataConstructor::BoxedString.tag(), force_inner.clone()),
                    (DataConstructor::BoxedSymbol.tag(), force_inner),
                    (
                        DataConstructor::ListCons.tag(), // [h t] [x]
                        force(
                            SeqKey.global(lref(0)),
                            // [sh] [h t] [x]
                            force(
                                SeqKey.global(lref(2)),
                                // [st] [sh] [h t] [x]
                                data(DataConstructor::ListCons.tag(), vec![lref(1), lref(0)]),
                            ),
                        ),
                    ),
                ],
                // ListNil or any other value, at WHNF: [forced] [x]
                local(0),
            ),
        )
    }
}

impl CallGlobal1 for SeqKey {}

/// SeqDictPairs — prepare `dict.of`'s list of `[key, value]` pairs
/// (eu-oaz72.21).
///
/// Forces the list spine, each pair's two cons cells and the end of the
/// pair, and deep-forces each key with [`SeqKey`]; values are never touched.
/// Each well-formed pair becomes `BlockPair(forced_key, value)` in the
/// rebuilt list, so the intrinsic reads keys without forcing; any other
/// element (not a two-element list) is passed through as it is, at WHNF, for
/// the intrinsic to reject with a `BadDictPair` error describing it.
pub struct SeqDictPairs;

impl StgIntrinsic for SeqDictPairs {
    fn name(&self) -> &str {
        "seqDictPairs"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        // A malformed element: rebuild `ListCons(element, rest)` where the
        // element is at `p` and the original tail at `t` (both env indices
        // before the recursive force pushes its result).
        let pass_through = |p: usize, t: usize| {
            force(
                SeqDictPairs.global(lref(t)),
                // [st] ... — every index shifts by one
                data(DataConstructor::ListCons.tag(), vec![lref(p + 1), lref(0)]),
            )
        };

        // The well-formed path, once `rest` (the cell after the value) is
        // known to be `ListNil` (no fields bound):
        //   [v rest] [fk] [k r] [fp] [p t] [xs]
        //    0  1     2    3 4   5    6 7   8
        let well_formed = force(
            SeqDictPairs.global(lref(7)),
            // [st] [v rest] [fk] [k r] [fp] [p t] [xs]
            //  0    1  2     3    4 5   6    7 8   9
            let_(
                vec![value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![lref(3), lref(1)],
                ))],
                // [pair] [st] ...
                data(DataConstructor::ListCons.tag(), vec![lref(0), lref(1)]),
            ),
        );

        lambda(
            1, // [xs]
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(0)),
                    (
                        DataConstructor::ListCons.tag(), // [p t] [xs]
                        // Force the element and keep it bound, so a malformed
                        // one is passed on evaluated: the error then describes
                        // the value, not the alias it arrived as.
                        force(
                            local(0),
                            // [fp] [p t] [xs]
                            case(
                                local(0),
                                vec![(
                                    DataConstructor::ListCons.tag(), // [k r] [fp] [p t] [xs]
                                    force(
                                        SeqKey.global(lref(0)),
                                        // [fk] [k r] [fp] [p t] [xs]
                                        //  0    1 2   3    4 5   6
                                        case(
                                            local(2),
                                            vec![(
                                                DataConstructor::ListCons.tag(),
                                                // [v rest] [fk] [k r] [fp] [p t] [xs]
                                                case(
                                                    local(1),
                                                    vec![(
                                                        DataConstructor::ListNil.tag(),
                                                        well_formed,
                                                    )],
                                                    // [frest] [v rest] [fk] [k r] [fp] [p t] [xs]
                                                    //  0       1 2      3    4 5   6    7 8   9
                                                    // Pass `fk : v : frest`, the
                                                    // cells already forced, so the
                                                    // error counts them.
                                                    force(
                                                        SeqDictPairs.global(lref(8)),
                                                        // [st] [frest] [v rest] [fk] ...
                                                        let_(
                                                            vec![value(data(
                                                                DataConstructor::ListCons.tag(),
                                                                vec![lref(2), lref(1)],
                                                            ))],
                                                            // [c2] [st] [frest] [v rest] [fk] ...
                                                            let_(
                                                                vec![value(data(
                                                                    DataConstructor::ListCons.tag(),
                                                                    vec![lref(5), lref(0)],
                                                                ))],
                                                                // [c1] [c2] [st] ...
                                                                data(
                                                                    DataConstructor::ListCons.tag(),
                                                                    vec![lref(0), lref(2)],
                                                                ),
                                                            ),
                                                        ),
                                                    ),
                                                ),
                                            )],
                                            // [fr] [fk] [k r] [fp] [p t] [xs]
                                            //  0    1    2 3   4    5 6   7
                                            pass_through(4, 6),
                                        ),
                                    ),
                                )],
                                // [ffp] [fp] [p t] [xs]
                                pass_through(0, 3),
                            ),
                        ),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal1 for SeqDictPairs {}

/// SeqSpine — force the SPINE of a list to its end (every `ListCons` cell's
/// tail, down to `ListNil`), WITHOUT forcing/unboxing head elements and
/// WITHOUT rebuilding the list.
///
/// This exists so `par-map` can walk `xs`'s length via the compile-time
/// `force` DSL, woven into a wrapper lambda, rather than by forcing each
/// cell at runtime from inside an intrinsic (`IntrinsicMachine::force`).
/// The two are not interchangeable: `force`/`case` compiles into the same
/// Update-continuation machinery ordinary lazy variable forcing uses
/// everywhere, so it memoises the ORIGINAL binding (a single-pass streaming
/// import forced this way is truly consumed, once, for every later reader);
/// `IntrinsicMachine::force` runs a throwaway sub-evaluation that does not
/// wire an Update back to the caller's binding, so forcing a producer that
/// way would leave it looking untouched to anyone else holding the same
/// reference.
///
/// Unlike `SeqNumList`/`SeqStrList`/`SeqList`, this does not need to
/// rebuild the list: the recursive call's own return value is never used
/// by the caller (`force(SeqSpine.global(...), <continue with the ORIGINAL
/// xs reference>)` — the wrapper discards what `SeqSpine` returns and
/// carries on with the argument it already had). Forcing to WHNF is the
/// entire point; each cell's tail is left updated in place, in the same
/// heap object every other reference to `xs` shares. So the ListCons
/// branch below just propagates the recursive result outward unchanged —
/// there is nothing to reconstruct.
pub struct SeqSpine;

impl StgIntrinsic for SeqSpine {
    fn name(&self) -> &str {
        "seqSpine"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            1,
            switch(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), local(0)),
                    (
                        DataConstructor::ListCons.tag(), // [h t]
                        // Force the tail's spine (recursing), then just
                        // propagate that already-WHNF result — nothing
                        // further needs building.
                        force(SeqSpine.global(lref(1)), local(0)),
                    ),
                ],
            ),
        )
    }
}

impl CallGlobal1 for SeqSpine {}

/// Force a thunk to weak head normal form from within an intrinsic.
///
/// Unlike the STG-level `force` DSL combinator (which is woven into the
/// static wrapper lambdas and only available at compile time), this BIF
/// calls back into the machine at runtime via `IntrinsicMachine::force`.
///
/// This is a test-only intrinsic, so it has no catalogue entry of its own: it
/// takes the slot of `SATURATED`, which the runtimes that use it do not
/// otherwise contain, and brings its own wrapper, which leaves the argument
/// unevaluated.
#[cfg(test)]
pub struct ForceWhnf;

#[cfg(test)]
impl StgIntrinsic for ForceWhnf {
    fn name(&self) -> &str {
        "SATURATED"
    }

    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(1, app_bif(self.bif_index(), vec![lref(0)]))
    }

    fn execute(
        &self,
        machine: &mut dyn IntrinsicMachine,
        view: MutatorHeapView<'_>,
        _emitter: &mut dyn Emitter,
        args: &[Ref],
    ) -> Result<(), ExecutionError> {
        let closure = machine.resolve_closure(view, &args[0])?;
        let forced = machine.force(closure)?;
        machine.set_result(forced)
    }
}

#[cfg(test)]
impl CallGlobal1 for ForceWhnf {}

#[cfg(test)]
mod tests {
    use crate::eval::{
        intrinsics,
        machine::intrinsic::StgIntrinsic,
        memory::syntax::Native,
        stg::{
            syntax::dsl::{
                app, app_bif, box_num, let_, letrec_, local, lref, num, unbox_num, value,
            },
            testing,
        },
    };

    use super::ForceWhnf;

    /// Verify that `FORCE_WHNF` can force a thunk inside an intrinsic execution.
    ///
    /// The test wraps a boxed number in a let-bound thunk (a lazy allocation
    /// that is not pre-evaluated by the wrapper's strict-arg mechanism).
    /// `FORCE_WHNF` receives that thunk, forces it via `evaluate_to_whnf`,
    /// and the result is a `BoxedNumber`.  We then unbox it and confirm the
    /// numeric value.
    #[test]
    fn test_force_whnf_forces_thunk() {
        // Build the runtime with only FORCE_WHNF
        let rt = testing::runtime(vec![Box::new(ForceWhnf)]);

        // Syntax:
        //   letrec [
        //     thunk = box_num(42)           -- a closure that yields BoxedNumber(42)
        //   ] in
        //   let [
        //     forced = FORCE_WHNF(lref(0))  -- force the thunk via the BIF
        //   ] in
        //   unbox_num(local(0), local(0))   -- unbox the result to get Num(42)
        let syntax = letrec_(
            vec![value(box_num(42))],
            let_(
                vec![value(app(ForceWhnf.gref(), vec![lref(0)]))],
                unbox_num(local(0), local(0)),
            ),
        );

        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(200)).unwrap();
        assert_eq!(m.native_return(), Some(Native::Num(42.into())));
    }

    /// Verify that `FORCE_WHNF` forces an arithmetic thunk.
    ///
    /// Uses ADD (via gref) wrapped in a thunk to produce a computed value.
    /// `FORCE_WHNF` forces the thunk; we then confirm the result terminated.
    #[test]
    fn test_force_whnf_forces_arithmetic_thunk() {
        use crate::eval::stg::arith::Add;
        let rt = testing::runtime(vec![Box::new(ForceWhnf), Box::new(Add)]);

        // letrec [
        //   add_thunk = ADD(num(3), num(4))  -- unevaluated arithmetic
        // ] in
        //   FORCE_WHNF(lref(0))             -- force it
        let syntax = letrec_(
            vec![value(app_bif(
                intrinsics::bif_index_of("ADD"),
                vec![num(3), num(4)],
            ))],
            app_bif(ForceWhnf.bif_index(), vec![lref(0)]),
        );

        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(200)).unwrap();
        assert!(m.terminated());
    }
}
