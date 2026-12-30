//! Compress a pruned tree to remove all eliminated bindings
use crate::core::binding::{BoundVar, Scope, Var};
use crate::core::expr::*;
use crate::core::transform::succ;
use std::collections::VecDeque;

pub fn compress(expr: &RcExpr) -> RcExpr {
    ScopeCompressor::default().compress(expr)
}

pub type Permutation = Vec<Option<usize>>;

#[derive(Default)]
pub struct ScopeCompressor {
    /// How to permute bindings for nested scopes
    perms: VecDeque<Permutation>,
}

impl ScopeCompressor {
    /// Enter a let or lambda scope and store a permutation of binder indexes
    fn enter(&mut self, perm: Permutation) {
        self.perms.push_front(perm);
    }

    /// Pop a permutation
    fn exit(&mut self) {
        self.perms.pop_front();
    }

    /// Update a bound var according to the relevant permutation
    fn encounter(&mut self, bound_var: &BoundVar) -> Option<BoundVar> {
        let perm = &self.perms[bound_var.scope as usize];
        let reindex = perm.get(bound_var.binder as usize).cloned().flatten();
        reindex.map(|i| BoundVar {
            scope: bound_var.scope,
            binder: i as u32,
            name: bound_var.name.clone(),
        })
    }

    pub fn compress(&mut self, expr: &RcExpr) -> RcExpr {
        match &*expr.inner {
            Expr::Let(s, scope, t) => {
                self.enter(permutation_from_let_scope(scope));

                let new_bindings: Vec<CoreBinding<RcExpr>> = scope
                    .pattern
                    .iter()
                    .filter(|b| !matches!(*b.expr.inner, Expr::ErrEliminated))
                    .map(|b| b.with_expr(self.compress(&b.expr)))
                    .collect();
                let new_body = self.compress(&scope.body);

                self.exit();

                if !new_bindings.is_empty() {
                    RcExpr::from(Expr::Let(
                        *s,
                        Scope {
                            pattern: new_bindings,
                            body: new_body,
                        },
                        *t,
                    ))
                } else {
                    // optimise away the let entirely
                    succ::pred(&new_body)
                }
            }
            Expr::Lam(_, _, scope) => {
                self.enter(permutation_from_lam_scope(scope));
                let ret = expr.walk(|e| self.compress(e));
                self.exit();
                ret
            }
            Expr::Var(s, Var::Bound(bound_var)) => {
                match self.encounter(bound_var) {
                    Some(bv) => RcExpr::from(Expr::Var(*s, Var::Bound(bv))),
                    // The binding's value is `ErrEliminated`. Pruning
                    // only eliminates bindings nothing references, so a
                    // referenced one holds the sentinel that desugaring
                    // puts in place of a soup with nothing but parse
                    // errors in it (the empty body of `x:`). The
                    // reference stands for that value, so it becomes
                    // the sentinel too: `eu check` and the language
                    // server can type-check the rest of a partial tree,
                    // and compiling a sentinel that survives to STG is
                    // still an error.
                    None => RcExpr::from(Expr::ErrEliminated),
                }
            }
            _ => expr.walk(|e| self.compress(e)),
        }
    }
}

fn permutation_from_let_scope(scope: &LetScope<RcExpr>) -> Permutation {
    let mut perm = Vec::new();
    let mut i = 0;
    for b in &scope.pattern {
        if matches!(*b.expr.inner, Expr::ErrEliminated) {
            perm.push(None);
        } else {
            perm.push(Some(i));
            i += 1;
        }
    }

    perm
}

fn permutation_from_lam_scope(scope: &LamScope<RcExpr>) -> Permutation {
    let mut perm = Vec::new();
    for (i, _) in scope.pattern.iter().enumerate() {
        perm.push(Some(i));
    }

    perm
}

#[cfg(test)]
pub mod tests {

    use super::*;
    use crate::core::expr::acore::*;

    #[test]
    pub fn test_simple() {
        let a = free("a");
        let b = free("b");
        let d = free("d");
        let e = free("e");

        let sample = let_(
            vec![
                (
                    a.clone(),
                    let_(
                        vec![(d, RcExpr::from(Expr::ErrEliminated)), (e.clone(), num(2))],
                        var(e.clone()),
                    ),
                ),
                (b, RcExpr::from(Expr::ErrEliminated)),
            ],
            var(a.clone()),
        );

        let expected = let_(
            vec![(a.clone(), let_(vec![(e.clone(), num(2))], var(e)))],
            var(a),
        );

        assert_eq!(compress(&sample), expected);
    }
}
