//! Re-flatten nested Let/LetRec scopes after demand analysis.
//!
//! SCC splitting decomposes large `LetRec` scopes into chains of
//! nested `Let` + `LetRec` scopes for precise demand analysis.  Each
//! nested scope becomes a separate `EnvFrame` at runtime, causing
//! O(depth) variable lookup regressions.
//!
//! This pass runs **after** demand analysis and **before** STG
//! compilation.  It merges chains of directly nested `Let`/`LetRec`
//! scopes back into a single scope while preserving the per-binding
//! `Demand` annotations that the analysis pass populated.
//!
//! `DefaultBlockLet` scopes are never merged — they represent block
//! values, not function bindings.

use crate::core::binding::{CoreBinding, Scope};
use crate::core::expr::{renumber_bound_vars, Expr, LetScope, LetType, RcExpr};

/// Run the re-flatten pass over an entire expression tree.
pub fn reflatten(expr: &RcExpr) -> RcExpr {
    walk(expr)
}

/// Recursive walk: a chain of mergeable Let scopes becomes one scope, and
/// everything within it is walked in turn.
fn walk(expr: &RcExpr) -> RcExpr {
    match &*expr.inner {
        Expr::Let(s, scope, LetType::OtherLet) => {
            RcExpr::from(Expr::Let(*s, merge_chain(scope), LetType::OtherLet))
        }
        Expr::Let(s, scope, let_type) => {
            let new_scope = Scope {
                pattern: scope
                    .pattern
                    .iter()
                    .map(|b| b.with_expr(walk(&b.expr)))
                    .collect(),
                body: walk(&scope.body),
            };
            RcExpr::from(Expr::Let(*s, new_scope, *let_type))
        }
        Expr::Lam(s, inl, scope) => {
            let new_body = walk(&scope.body);
            RcExpr::from(Expr::Lam(
                *s,
                *inl,
                Scope {
                    pattern: scope.pattern.clone(),
                    body: new_body,
                },
            ))
        }
        Expr::App(s, f, args) => {
            let new_f = walk(f);
            let new_args: Vec<RcExpr> = args.iter().map(walk).collect();
            RcExpr::from(Expr::App(*s, new_f, new_args))
        }
        Expr::Lookup(s, obj, key, fb) => {
            let new_obj = walk(obj);
            let new_fb = fb.as_ref().map(walk);
            RcExpr::from(Expr::Lookup(*s, new_obj, key.clone(), new_fb))
        }
        Expr::List(s, xs) => {
            let new_xs: Vec<RcExpr> = xs.iter().map(walk).collect();
            RcExpr::from(Expr::List(*s, new_xs))
        }
        Expr::Block(s, bm) => {
            let new_bm = bm.map_values(|v| Ok::<_, ()>(walk(&v))).unwrap();
            RcExpr::from(Expr::Block(*s, new_bm))
        }
        Expr::Meta(s, e, m) => {
            let new_e = walk(e);
            let new_m = walk(m);
            RcExpr::from(Expr::Meta(*s, new_e, new_m))
        }
        Expr::ArgTuple(s, xs) => {
            let new_xs: Vec<RcExpr> = xs.iter().map(walk).collect();
            RcExpr::from(Expr::ArgTuple(*s, new_xs))
        }
        Expr::Soup(s, xs, b) => {
            let new_xs: Vec<RcExpr> = xs.iter().map(walk).collect();
            RcExpr::from(Expr::Soup(*s, new_xs, *b))
        }
        Expr::Operator(s, f, p, e) => {
            let new_e = walk(e);
            RcExpr::from(Expr::Operator(*s, *f, *p, new_e))
        }
        // Leaf nodes — no recursion needed.
        _ => expr.clone(),
    }
}

/// Merge the chain of directly nested `OtherLet` scopes that `head` begins
/// into a single scope, keeping each binding's demand annotation and
/// signature. The merged scope is recursive as `head` was: the STG compiler
/// determines recursiveness from the binding graph, not the `LetType`.
///
/// Scopes in the chain may bind the same name, so a reference is carried over
/// by position, never by name: the binding it means keeps its own slot, and
/// the shadowed one stays reachable from the scopes that saw it.
fn merge_chain(head: &LetScope<RcExpr>) -> LetScope<RcExpr> {
    let mut chain = vec![head];
    let mut body = &head.body;
    while let Expr::Let(_, inner, LetType::OtherLet) = &*body.inner {
        chain.push(inner);
        body = &inner.body;
    }

    // Where each scope's bindings start in the merged scope.
    let offsets: Vec<u32> = chain
        .iter()
        .scan(0, |next, scope| {
            let offset = *next;
            *next += scope.pattern.len() as u32;
            Some(offset)
        })
        .collect();

    // An expression directly within `chain[level]` sees that scope as 0, and
    // the head of the chain as `level`.
    let merge = |level: usize, expr: &RcExpr| -> RcExpr {
        let renumber = |scope: u32, binder: u32| match level.checked_sub(scope as usize) {
            Some(target) => (0, offsets[target] + binder),
            None => (scope - level as u32, binder),
        };
        renumber_bound_vars(&renumber, 0, &walk(expr))
    };

    Scope {
        pattern: chain
            .iter()
            .enumerate()
            .flat_map(|(level, scope)| {
                let merge = &merge;
                scope
                    .pattern
                    .iter()
                    .map(move |b| b.with_expr(merge(level, &b.expr)))
            })
            .collect::<Vec<CoreBinding<RcExpr>>>(),
        body: merge(chain.len() - 1, body),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::sourcemap::Smid;
    use crate::core::binding::Var;
    use crate::core::demand::{Cardinality, Demand, Strictness};
    use crate::core::expr::{close_let_scope, Expr, LetType, Primitive, RcExpr};

    fn var(name: &str) -> RcExpr {
        RcExpr::from(Expr::Var(Smid::default(), Var::Free(name.to_string())))
    }

    fn lit_num(n: i64) -> RcExpr {
        RcExpr::from(Expr::Literal(
            Smid::default(),
            Primitive::Num(serde_json::Number::from(n)),
        ))
    }

    fn make_let_with_demand(bindings: Vec<(&str, RcExpr, Demand)>, body: RcExpr) -> RcExpr {
        let demands: Vec<Demand> = bindings.iter().map(|(_, _, d)| *d).collect();
        let pairs: Vec<(String, RcExpr)> = bindings
            .into_iter()
            .map(|(n, e, _)| (n.to_string(), e))
            .collect();
        let mut scope = close_let_scope(pairs, body);
        // Set demands on the bindings.
        for (b, d) in scope.pattern.iter_mut().zip(demands) {
            b.demand = d;
        }
        RcExpr::from(Expr::Let(Smid::default(), scope, LetType::OtherLet))
    }

    /// Count the number of nested Let scopes (depth of Let nesting).
    fn count_lets(expr: &RcExpr) -> usize {
        match &*expr.inner {
            Expr::Let(_, scope, _) => 1 + count_lets(&scope.body),
            _ => 0,
        }
    }

    /// Count bindings in the outermost Let scope.
    fn outer_let_bindings(expr: &RcExpr) -> usize {
        match &*expr.inner {
            Expr::Let(_, scope, _) => scope.pattern.len(),
            _ => 0,
        }
    }

    /// Get demand of the nth binding in the outermost Let scope.
    fn binding_demand(expr: &RcExpr, n: usize) -> Demand {
        match &*expr.inner {
            Expr::Let(_, scope, _) => scope.pattern[n].demand,
            _ => panic!("not a Let"),
        }
    }

    #[test]
    fn test_nested_lets_flattened() {
        // Let { a = 1 } in Let { b = 2 } in body
        // Should become Let { a = 1, b = 2 } in body
        let inner = make_let_with_demand(vec![("b", lit_num(2), Demand::default())], var("x"));
        let outer = make_let_with_demand(vec![("a", lit_num(1), Demand::default())], inner);

        let result = reflatten(&outer);
        assert_eq!(count_lets(&result), 1);
        assert_eq!(outer_let_bindings(&result), 2);
    }

    #[test]
    fn test_demand_preserved() {
        let strict_once = Demand {
            strictness: Strictness::Strict,
            cardinality: Cardinality::AtMostOnce,
            whnf: false,
            recursive: false,
        };
        let lazy_multi = Demand {
            strictness: Strictness::Lazy,
            cardinality: Cardinality::Multi,
            whnf: false,
            recursive: false,
        };

        let inner = make_let_with_demand(vec![("b", lit_num(2), lazy_multi)], var("x"));
        let outer = make_let_with_demand(vec![("a", lit_num(1), strict_once)], inner);

        let result = reflatten(&outer);
        assert_eq!(count_lets(&result), 1);
        assert_eq!(binding_demand(&result, 0), strict_once);
        assert_eq!(binding_demand(&result, 1), lazy_multi);
    }

    #[test]
    fn test_default_block_let_not_flattened() {
        // DefaultBlockLet should not be merged.
        let pairs: Vec<(String, RcExpr)> = vec![("b".to_string(), lit_num(2))];
        let inner_scope = close_let_scope(pairs, var("x"));
        let inner = RcExpr::from(Expr::Let(
            Smid::default(),
            inner_scope,
            LetType::DefaultBlockLet,
        ));

        let outer = make_let_with_demand(vec![("a", lit_num(1), Demand::default())], inner);

        let result = reflatten(&outer);
        // Should be 2 lets — the inner DefaultBlockLet is NOT merged.
        assert_eq!(count_lets(&result), 2);
    }

    #[test]
    fn test_single_let_unchanged() {
        let expr = make_let_with_demand(vec![("a", lit_num(1), Demand::default())], var("x"));

        let result = reflatten(&expr);
        assert_eq!(count_lets(&result), 1);
        assert_eq!(outer_let_bindings(&result), 1);
    }

    #[test]
    fn test_three_deep_chain_flattened() {
        // Let { a = 1 } in Let { b = a } in Let { c = b } in body
        let c = make_let_with_demand(vec![("c", var("b"), Demand::default())], var("x"));
        let b = make_let_with_demand(vec![("b", var("a"), Demand::default())], c);
        let a = make_let_with_demand(vec![("a", lit_num(1), Demand::default())], b);

        let result = reflatten(&a);
        assert_eq!(count_lets(&result), 1);
        assert_eq!(outer_let_bindings(&result), 3);
    }

    #[test]
    fn test_cross_scope_references_correct() {
        // Let { a = 1 } in Let { b = a + 1 } in b
        // After flattening: Let { a = 1, b = a + 1 } in b
        // The reference from b to a should be Bound(scope=0, binder=0)
        let inner = make_let_with_demand(vec![("b", var("a"), Demand::default())], var("b"));
        let outer = make_let_with_demand(vec![("a", lit_num(1), Demand::default())], inner);

        let result = reflatten(&outer);
        assert_eq!(count_lets(&result), 1);
        assert_eq!(outer_let_bindings(&result), 2);

        // Verify b's RHS references a as Bound(scope=0, binder=0)
        if let Expr::Let(_, scope, _) = &*result.inner {
            let b_rhs = &scope.pattern[1].expr;
            if let Expr::Var(_, Var::Bound(bv)) = &*b_rhs.inner {
                assert_eq!(bv.scope, 0);
                assert_eq!(bv.binder, 0);
            } else {
                panic!("expected bound var in b's RHS, got: {:?}", b_rhs.inner);
            }

            // Verify body references b as Bound(scope=0, binder=1)
            if let Expr::Var(_, Var::Bound(bv)) = &*scope.body.inner {
                assert_eq!(bv.scope, 0);
                assert_eq!(bv.binder, 1);
            } else {
                panic!("expected bound var in body, got: {:?}", scope.body.inner);
            }
        } else {
            panic!("expected Let");
        }
    }
}
