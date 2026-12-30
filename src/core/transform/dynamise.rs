//! Turn an expression into a genearalised lookup expression
use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::binding::Var;
use crate::core::expr::*;
use crate::core::transform::succ;
use crate::syntax::rowan::lex as lexer;

/// Transform an expression into a dynamic generalised lookup
///
/// All free variables become (fallible) lookups against an implicit
/// parameter with fallbacks to possibly in scope vars (which will be
/// pruned later) if they are not in scope
pub fn dynamise(expr: &RcExpr) -> RcExpr {
    Dynamiser::new(expr.smid()).dynamise(expr.smid(), expr)
}

pub struct Dynamiser {
    depth: u32,
    param: String,
    wrap_lambda: bool,
}

impl Dynamiser {
    fn new(smid: Smid) -> Self {
        Dynamiser {
            depth: 0,
            param: free(format!("__g{smid}").as_ref()),
            wrap_lambda: false,
        }
    }
}

fn is_normal(n: &str) -> bool {
    let mut i = n.chars();

    i.next().is_some_and(lexer::is_normal_start) && i.all(lexer::is_normal_continuation)
}

impl Dynamiser {
    /// Provide a possibly lookup-wrapped variation of the variable
    /// suitable for use in a lambda.
    fn wrap(&mut self, s: &Smid, var: &Var) -> RcExpr {
        match var {
            Var::Free(name) => {
                // ignore operator names
                if is_normal(name) {
                    self.wrap_lambda = true;
                    RcExpr::from(Expr::Lookup(
                        *s,
                        core::var(*s, self.param.clone()),
                        name.clone(),
                        Some(core::var(*s, name.clone())),
                    ))
                } else {
                    core::var(*s, name.clone())
                }
            }
            Var::Bound(bv) => {
                // if the binder is outside the scope of the dynamic
                // expression then we insert a lookup (but not for
                // operator names, which should not become lookups)
                if bv.scope >= self.depth && bv.name.as_ref().is_some_and(|n| is_normal(n)) {
                    self.wrap_lambda = true;
                    RcExpr::from(Expr::Lookup(
                        *s,
                        core::var(*s, self.param.clone()),
                        bv.name.clone().unwrap(),
                        Some(RcExpr::from(Expr::Var(*s, Var::Bound(bv.clone())))),
                    ))
                } else {
                    RcExpr::from(Expr::Var(*s, Var::Bound(bv.clone())))
                }
            }
        }
    }

    pub fn dynamise(&mut self, smid: Smid, expr: &RcExpr) -> RcExpr {
        let expr = self.process(expr);

        if self.wrap_lambda {
            core::lam(smid, vec![self.param.clone()], succ::succ(&expr))
        } else {
            expr
        }
    }

    pub fn process(&mut self, expr: &RcExpr) -> RcExpr {
        if let Expr::Var(s, v) = &*expr.inner {
            return self.wrap(s, v);
        }
        let outside = self.depth;
        self.depth = expr.inner.depth_inside(outside);
        let ret = expr.walk(|e| self.process(e));
        self.depth = outside;
        ret
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::core::expr::acore::*;
    use crate::core::expr::bound;
    use crate::core::expr::tests::alpha_norm;

    #[test]
    pub fn test_simple_dynamise() {
        let x = free("x");
        let implicit = free("implicit");

        let original = var(x.clone());
        let expected = lam(
            vec![implicit.clone()],
            lookup(var(implicit), "x", Some(var(x))),
        );

        assert_eq!(
            alpha_norm(bound(dynamise(&original))),
            alpha_norm(bound(expected))
        );
    }

    #[test]
    pub fn test_leaves_internal_bindings_intact() {
        let x = free("x");
        let y = free("y");
        let z = free("z");
        let implicit = free("implicit");

        let original = let_(
            vec![(x.clone(), num(22)), (y, num(23))],
            let_(vec![(z.clone(), num(24))], var(x)),
        );

        assert_eq!(dynamise(&original), original);

        if let Expr::Let(_, scope, _) = &*original.inner {
            let sublet = scope.body.clone();
            // The body of sublet is the x reference (a bound var into the outer let).
            // Extract it to use as the expected fallback value in the lookup.
            let x_fallback = if let Expr::Let(_, inner_scope, _) = &*sublet.inner {
                inner_scope.body.clone()
            } else {
                panic!("expected inner let");
            };
            let expected = lam(
                vec![implicit.clone()],
                let_(
                    vec![(z, num(24))],
                    lookup(var(implicit), "x", Some(x_fallback)),
                ),
            );
            assert_eq!(
                alpha_norm(bound(dynamise(&sublet))),
                alpha_norm(bound(expected))
            );
        }
    }
}
