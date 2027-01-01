//! Compress a pruned tree to remove all eliminated bindings
use crate::core::binding::{BoundVar, Scope, Var};
use crate::core::expr::*;

pub fn compress(expr: &RcExpr) -> RcExpr {
    ScopeCompressor::default().compress(expr)
}

pub type Permutation = Vec<Option<usize>>;

#[derive(Default)]
pub struct ScopeCompressor {
    /// The scopes around the current expression, innermost last
    scopes: Vec<CompressedScope>,
}

/// A scope, and what becomes of it.
struct CompressedScope {
    /// How to permute its bindings
    perm: Permutation,
    /// How many of the scopes from the outermost to this one go, having no
    /// bindings left
    gone_to_here: u32,
}

impl ScopeCompressor {
    /// How many of the scopes around the current expression go
    fn gone(&self) -> u32 {
        self.scopes.last().map_or(0, |s| s.gone_to_here)
    }

    /// Enter a let or lambda scope, saying what becomes of its binder indexes
    /// and whether the scope itself goes
    fn enter(&mut self, perm: Permutation, goes: bool) {
        let gone_to_here = self.gone() + u32::from(goes);
        self.scopes.push(CompressedScope { perm, gone_to_here });
    }

    /// Leave a scope
    fn exit(&mut self) {
        self.scopes.pop();
    }

    /// Update a bound var according to the relevant permutation, and for the
    /// scopes between it and its binding that go
    fn encounter(&mut self, bound_var: &BoundVar) -> Option<BoundVar> {
        let scope = &self.scopes[self.scopes.len() - 1 - bound_var.scope as usize];
        let reindex = scope.perm.get(bound_var.binder as usize).cloned().flatten();
        reindex.map(|i| BoundVar {
            scope: bound_var.scope - (self.gone() - scope.gone_to_here),
            binder: i as u32,
            name: bound_var.name.clone(),
        })
    }

    pub fn compress(&mut self, expr: &RcExpr) -> RcExpr {
        match &*expr.inner {
            Expr::Let(s, scope, t) => {
                let perm = permutation_from_let_scope(scope);
                // optimise away a let with no bindings left entirely
                let goes = perm.iter().all(Option::is_none);
                self.enter(perm, goes);

                let new_bindings: Vec<CoreBinding<RcExpr>> = scope
                    .pattern
                    .iter()
                    .filter(|b| !matches!(*b.expr.inner, Expr::ErrEliminated))
                    .map(|b| b.with_expr(self.compress(&b.expr)))
                    .collect();
                let new_body = self.compress(&scope.body);

                self.exit();

                if goes {
                    new_body
                } else {
                    RcExpr::from(Expr::Let(
                        *s,
                        Scope {
                            pattern: new_bindings,
                            body: new_body,
                        },
                        *t,
                    ))
                }
            }
            Expr::Lam(_, _, scope) => {
                self.enter(permutation_from_lam_scope(scope), false);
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

    /// A variable loses a scope for each let between it and its binding that
    /// goes, and no other.
    #[test]
    pub fn lets_that_go_are_allowed_for() {
        let gone =
            |name: &str, body| let_(vec![(free(name), RcExpr::from(Expr::ErrEliminated))], body);
        let uses = || {
            app(
                bif("ADD"),
                vec![var(free("x")), var(free("y")), var(free("z"))],
            )
        };

        let sample = gone(
            "a",
            let_(
                vec![(free("x"), num(1))],
                gone(
                    "b",
                    lam(
                        vec![free("y")],
                        gone("c", gone("d", let_(vec![(free("z"), num(2))], uses()))),
                    ),
                ),
            ),
        );
        let expected = let_(
            vec![(free("x"), num(1))],
            lam(vec![free("y")], let_(vec![(free("z"), num(2))], uses())),
        );

        assert_eq!(compress(&sample), expected);
    }
}
