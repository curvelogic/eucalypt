//! Boolean constants and functions

use crate::eval::intrinsics::{CustomWrapper, TableRow};
use crate::eval::machine::intrinsic::{CallGlobal1, CallGlobal2, CallGlobal3, Const, StgIntrinsic};

use super::{
    syntax::{dsl, dsl::*, LambdaForm},
    tags::DataConstructor,
};

/// A constant for TRUE
pub struct True;

impl CustomWrapper for True {
    fn custom_wrapper(&self) -> LambdaForm {
        value(t())
    }
}

impl StgIntrinsic for True {}

impl Const for True {}

/// A constant for FALSE
pub struct False;

impl CustomWrapper for False {
    fn custom_wrapper(&self) -> LambdaForm {
        value(f())
    }
}

impl StgIntrinsic for False {}

impl Const for False {}

/// A constant for NOT
pub struct Not;

impl CustomWrapper for Not {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            1,
            switch(
                local(0),
                vec![
                    (DataConstructor::BoolFalse.tag(), t()),
                    (DataConstructor::BoolTrue.tag(), f()),
                ],
            ),
        )
    }
}

impl StgIntrinsic for Not {}

impl CallGlobal1 for Not {}

/// Boolean AND
pub struct And;

impl CustomWrapper for And {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2,
            switch(
                local(0),
                vec![
                    (
                        DataConstructor::BoolTrue.tag(),
                        switch(
                            local(1),
                            vec![
                                (DataConstructor::BoolTrue.tag(), t()),
                                (DataConstructor::BoolFalse.tag(), f()),
                            ],
                        ),
                    ),
                    (DataConstructor::BoolFalse.tag(), f()),
                ],
            ),
        )
    }
}

impl StgIntrinsic for And {}

impl CallGlobal2 for And {}

/// Boolean OR
pub struct Or;

impl CustomWrapper for Or {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2,
            switch(
                local(0),
                vec![
                    (
                        DataConstructor::BoolFalse.tag(),
                        switch(
                            local(1),
                            vec![
                                (DataConstructor::BoolTrue.tag(), t()),
                                (DataConstructor::BoolFalse.tag(), f()),
                            ],
                        ),
                    ),
                    (DataConstructor::BoolTrue.tag(), t()),
                ],
            ),
        )
    }
}

impl StgIntrinsic for Or {}

impl CallGlobal2 for Or {}

/// Boolean IF
pub struct If;

impl CustomWrapper for If {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            3,
            dsl::switch(
                local(0),
                vec![
                    (DataConstructor::BoolTrue.tag(), local(1)),
                    (DataConstructor::BoolFalse.tag(), local(2)),
                ],
            ),
        )
    }
}

impl StgIntrinsic for If {}

impl CallGlobal3 for If {}

/// `CLAUSE(c, r)` — build a cond clause (condition, result) pair.
pub struct Clause;

impl CustomWrapper for Clause {
    fn custom_wrapper(&self) -> LambdaForm {
        lambda(
            2,
            data(DataConstructor::Clause.tag(), vec![lref(0), lref(1)]),
        )
    }
}

impl StgIntrinsic for Clause {}

impl CallGlobal2 for Clause {}

/// `COND(clauses)` — multi-way conditional over a list of `CLAUSE` pairs.
///
/// Walks the list evaluating each clause's condition in turn.  Returns the
/// result of the first clause whose condition is `true`, or — if no clause
/// matches — the last element of the list treated as a default value.
///
/// Local-variable layout (de Bruijn, innermost first):
/// ```text
/// lambda(1):  local(0) = clauses
///   case(clauses):
///     ListNil  → null
///     ListCons → local(0)=head, local(1)=tail
///       case(head):
///         Clause → local(0)=c, local(1)=r, local(2)=head*, local(3)=tail
///           case(c):
///             BoolTrue  → local(1)  [= r]
///             BoolFalse → COND(local(3))  [= recurse on tail]
///         fallback (non-Clause default) → local(0)  [= head]
///     fallback (non-list) → null
/// ```
pub struct Cond;

impl CustomWrapper for Cond {
    fn custom_wrapper(&self) -> LambdaForm {
        let self_idx = self.index();
        lambda(
            1,
            // Outer case: match on the clauses list.
            case(
                local(0),
                vec![
                    (DataConstructor::ListNil.tag(), unit()),
                    (
                        DataConstructor::ListCons.tag(),
                        // After ListCons match:
                        //   local(0) = head, local(1) = tail
                        // Inner case: check if head is a Clause pair.
                        case(
                            local(0),
                            vec![(
                                DataConstructor::Clause.tag(),
                                // After Clause match:
                                //   local(0)=c, local(1)=r, local(2)=head*, local(3)=tail
                                // Evaluate the condition c.
                                switch(
                                    local(0),
                                    vec![
                                        (DataConstructor::BoolTrue.tag(), local(1)),
                                        (
                                            DataConstructor::BoolFalse.tag(),
                                            app(gref(self_idx), vec![lref(3)]),
                                        ),
                                    ],
                                ),
                            )],
                            // Fallback: head is not a Clause — treat as default.
                            // At this point local(0)=head, local(1)=tail (from ListCons).
                            local(0),
                        ),
                    ),
                ],
                unit(),
            ),
        )
    }
}

impl StgIntrinsic for Cond {}

impl CallGlobal1 for Cond {}
