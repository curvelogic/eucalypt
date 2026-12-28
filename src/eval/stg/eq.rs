//! EQ intrinsic

use std::rc::Rc;

use serde_json::Number;

use crate::{
    common::sourcemap::Smid,
    eval::{
        emit::Emitter,
        error::ExecutionError,
        machine::intrinsic::{
            AbiClosure, CallGlobal1, CallGlobal2, IntrinsicMachine, StgIntrinsic,
        },
        memory::{
            dict::{Dict, Tree},
            mutator::MutatorHeapView,
            number::ExactNum,
            string::HeapString,
            syntax::{Native, Ref, RefPtr},
        },
    },
};

use super::{
    block::{ExtractKey, ExtractValue},
    boolean::And,
    support::{list_value, machine_return_bool},
    syntax::StgSyn,
    tags::DataConstructor,
};
use super::{
    syntax::{dsl::*, LambdaForm},
    tags::Tag,
};

/// Equality recurses through data structures lazily and calls the
/// intrinsic only for natives.
pub struct Eq;

fn nullary_branch(tag: Tag) -> (Tag, Rc<StgSyn>) {
    (tag, case(local(1), vec![(tag, t())], f()))
}

fn unary_branch(tag: Tag) -> (Tag, Rc<StgSyn>) {
    (
        tag, // [x-content] [x y]
        case(
            local(2),
            vec![(
                tag, // [y-content] [x-content] [x y]
                Eq.global(lref(1), lref(0)),
            )],
            // native y fallback — env: [y_native] [x-content] [x] [y]
            // Force x-content then compare natively.
            force(
                local(1), // x-content
                // env: [x_native] [y_native] [x-content] [x] [y]
                app_bif(Eq.bif_index(), vec![lref(0), lref(1)]),
            ),
        ),
    )
}

fn binary_branch(tag: Tag) -> (Tag, Rc<StgSyn>) {
    (
        tag, // [xh xt] [x y]
        case(
            local(3),
            vec![(
                tag, // [yh yt] [xh xt] [x y]
                let_(
                    vec![
                        value(Eq.global(lref(2), lref(0))),
                        value(Eq.global(lref(3), lref(1))),
                    ],
                    And.global(lref(0), lref(1)),
                ),
            )],
            f(),
        ),
    )
}

/// Compare two numbers for equality by exact value, agreeing with
/// set, vec and dict key equality ([`ExactNum`]): integers above 2^53
/// stay distinct from nearby floats, and `1 = 1.0` holds.
/// NaN needs no guard: a `Number` cannot hold one.
fn num_eq(x: &Number, y: &Number) -> bool {
    ExactNum::from_number(x) == ExactNum::from_number(y)
}

/// Compare two heap strings for equality
fn str_eq(view: MutatorHeapView, x: RefPtr<HeapString>, y: RefPtr<HeapString>) -> bool {
    let sx = view.scoped(x);
    let sy = view.scoped(y);
    (*sx).as_str() == (*sy).as_str()
}

/// The comparison `=` still has to make of two dicts, or `None` when their
/// keys already differ.
///
/// The values may be unevaluated, so they are not compared here: the result
/// is the lazy `EQ(xs, ys)` over the two lists of values, both in key order,
/// which stops at the first pair that differs.
fn dict_values_eq(
    machine: &dyn IntrinsicMachine,
    view: MutatorHeapView<'_>,
    x: Tree,
    y: Tree,
) -> Result<Option<AbiClosure>, ExecutionError> {
    let d = Dict::new(view, machine.symbol_pool());
    if !d.same_keys(x, y) {
        return Ok(None);
    }
    let values = |t| {
        let values = d.nodes(t).map(|n| AbiClosure::Byte(n.value().clone()));
        list_value(machine, view, values.collect())
    };
    let eq = machine.resolve_closure(view, &Ref::G(Eq.index()))?;
    machine
        .apply2_thunk(view, eq, values(x)?, values(y)?)
        .map(Some)
}

impl StgIntrinsic for Eq {
    fn name(&self) -> &str {
        "EQ"
    }

    /// Switch on data type and recur or fallback to intrinsic for
    /// natives.
    fn wrapper(&self, _annotation: Smid) -> LambdaForm {
        lambda(
            2,
            case(
                local(0), // [x y]
                vec![
                    nullary_branch(DataConstructor::Unit.tag()),
                    nullary_branch(DataConstructor::BoolTrue.tag()),
                    nullary_branch(DataConstructor::BoolFalse.tag()),
                    nullary_branch(DataConstructor::ListNil.tag()),
                    // block: compare list fields only, ignore index
                    (
                        DataConstructor::Block.tag(),
                        // [x-list x-index] [x y]
                        case(
                            local(3),
                            vec![(
                                DataConstructor::Block.tag(),
                                // [y-list y-index] [x-list x-index] [x y]
                                Eq.global(lref(2), lref(0)),
                            )],
                            f(),
                        ),
                    ),
                    unary_branch(DataConstructor::BoxedNumber.tag()),
                    unary_branch(DataConstructor::BoxedString.tag()),
                    unary_branch(DataConstructor::BoxedSymbol.tag()),
                    unary_branch(DataConstructor::BoxedZdt.tag()),
                    unary_branch(DataConstructor::BoxedTypeData.tag()),
                    // binary
                    binary_branch(DataConstructor::ListCons.tag()),
                    // block pair can be eq to block kv_list
                    (
                        DataConstructor::BlockPair.tag(),
                        // [xk xv] [x y]
                        switch(
                            local(3),
                            vec![
                                (
                                    DataConstructor::BlockPair.tag(),
                                    // [yk yv] [xk xv] [x y]
                                    let_(
                                        vec![
                                            value(Eq.global(lref(2), lref(0))),
                                            value(Eq.global(lref(3), lref(1))),
                                        ],
                                        And.global(lref(0), lref(1)),
                                    ),
                                ),
                                (
                                    DataConstructor::BlockKvList.tag(),
                                    // [. . . .] [_ycons] [xk xv] [x y]
                                    letrec_(
                                        vec![
                                            value(ExtractKey.global(lref(8))),
                                            value(ExtractValue.global(lref(8))),
                                            value(Eq.global(lref(0), lref(5))),
                                            value(Eq.global(lref(1), lref(6))),
                                        ],
                                        And.global(lref(2), lref(3)),
                                    ),
                                ),
                            ],
                        ),
                    ),
                    (
                        DataConstructor::BlockKvList.tag(),
                        // [xlcons] [x y]
                        switch(
                            local(2),
                            vec![
                                (
                                    DataConstructor::BlockPair.tag(),
                                    // [. . . .] [yk yv] [_xcons] [x y]
                                    letrec_(
                                        vec![
                                            value(ExtractKey.global(lref(7))),
                                            value(ExtractValue.global(lref(7))),
                                            value(Eq.global(lref(0), lref(4))),
                                            value(Eq.global(lref(1), lref(5))),
                                        ],
                                        And.global(lref(2), lref(3)),
                                    ),
                                ),
                                (
                                    DataConstructor::BlockKvList.tag(),
                                    // [ycons] [xcons] [x y]
                                    Eq.global(lref(1), lref(0)),
                                ),
                            ],
                        ),
                    ),
                ],
                // native and unknown tags — env: [x-eval] [x] [y]
                // x is a native atom; unbox y if it is a boxed primitive, then
                // compare natively via the EQ intrinsic.
                case(
                    local(2), // y
                    vec![
                        (
                            DataConstructor::BoxedNumber.tag(),
                            // [num_field] [x-eval] [x] [y]
                            force(
                                local(0), // num_field
                                // [y-native] [num_field] [x-eval] [x] [y]
                                app_bif(self.bif_index(), vec![lref(2), lref(0)]),
                            ),
                        ),
                        (
                            DataConstructor::BoxedString.tag(),
                            // [str_field] [x-eval] [x] [y]
                            force(
                                local(0), // str_field
                                // [y-native] [str_field] [x-eval] [x] [y]
                                app_bif(self.bif_index(), vec![lref(2), lref(0)]),
                            ),
                        ),
                        (
                            DataConstructor::BoxedSymbol.tag(),
                            // [sym_field] [x-eval] [x] [y]
                            force(
                                local(0), // sym_field
                                // [y-native] [sym_field] [x-eval] [x] [y]
                                app_bif(self.bif_index(), vec![lref(2), lref(0)]),
                            ),
                        ),
                        (
                            DataConstructor::BoxedZdt.tag(),
                            // [zdt_field] [x-eval] [x] [y]
                            force(
                                local(0), // zdt_field
                                // [y-native] [zdt_field] [x-eval] [x] [y]
                                app_bif(self.bif_index(), vec![lref(2), lref(0)]),
                            ),
                        ),
                        (
                            DataConstructor::BoxedTypeData.tag(),
                            // [str_field] [x-eval] [x] [y]
                            force(
                                local(0), // str_field
                                // [y-native] [str_field] [x-eval] [x] [y]
                                app_bif(self.bif_index(), vec![lref(2), lref(0)]),
                            ),
                        ),
                    ],
                    // native y fallback: case puts y-native at local(0)
                    // [y-native] [x-eval] [x] [y]
                    app_bif(self.bif_index(), vec![lref(1), lref(0)]),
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
        // The wrapper always unboxes before calling the BIF; if a non-native
        // arg slips through (e.g. a cross-type comparison in the native-x
        // fallback), it cannot be equal to a primitive — return false.
        let x = match machine.resolve_native(view, &args[0]) {
            Ok(v) => v,
            Err(_) => return machine_return_bool(machine, view, false),
        };
        let y = match machine.resolve_native(view, &args[1]) {
            Ok(v) => v,
            Err(_) => return machine_return_bool(machine, view, false),
        };
        let eq = match (x, y) {
            (Native::Num(ref nx), Native::Num(ref ny)) => num_eq(nx, ny),
            (Native::Str(sx), Native::Str(sy)) => str_eq(view, sx, sy),
            (Native::Sym(id_x), Native::Sym(id_y)) => id_x == id_y,
            (Native::Set(sx), Native::Set(sy)) => {
                let (rx, ry) = (view.scoped(sx).root(), view.scoped(sy).root());
                Dict::new(view, machine.symbol_pool()).same_keys(rx, ry)
            }
            // One tree is equal to itself without reading its values.
            (Native::Dict(dx), Native::Dict(dy)) if dx != dy => {
                let Some(comparison) = dict_values_eq(machine, view, dx, dy)? else {
                    return machine_return_bool(machine, view, false);
                };
                return machine.set_result(comparison);
            }
            (l, r) => l == r,
        };
        machine_return_bool(machine, view, eq)
    }
}

impl CallGlobal2 for Eq {}

#[cfg(test)]
pub mod tests {

    use serde_json::Number;

    use super::*;
    use crate::eval::stg::{
        boolean::{And, False, True},
        eq::Eq,
        panic::Panic,
        runtime::Runtime,
        testing,
    };

    pub fn runtime() -> Box<dyn Runtime> {
        testing::runtime(vec![
            Box::new(Eq),
            Box::new(And),
            Box::new(Panic),
            Box::new(True),
            Box::new(False),
        ])
    }

    #[test]
    pub fn test_box_syms() {
        let syntax = letrec_(
            vec![value(box_sym("foo")), value(box_sym("foo"))],
            Eq.global(lref(0), lref(1)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(true));
    }

    #[test]
    pub fn test_box_strs() {
        let syntax = letrec_(
            vec![value(box_str("foo")), value(box_str("foo"))],
            Eq.global(lref(0), lref(1)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(true));
    }

    #[test]
    pub fn test_box_nums() {
        let syntax = letrec_(
            vec![
                value(box_num(Number::from_f64(std::f64::consts::PI).unwrap())),
                value(box_num(Number::from_f64(std::f64::consts::PI).unwrap())),
            ],
            Eq.global(lref(0), lref(1)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(true));
    }

    #[test]
    pub fn test_block_pair() {
        let syntax = letrec_(
            vec![
                value(box_str("value")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("key"), lref(0)],
                )),
                value(box_str("value")),
                value(data(
                    DataConstructor::BlockPair.tag(),
                    vec![sym("key"), lref(2)],
                )),
            ],
            Eq.global(lref(1), lref(3)),
        );

        let rt = runtime();
        let mut m = testing::machine(rt.as_ref(), syntax);
        m.run(Some(100)).unwrap();
        assert_eq!(m.bool_return(), Some(true));
    }
}
