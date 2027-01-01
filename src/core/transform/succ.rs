//! Move an expression into a scope, adjusting its bound variables
use crate::core::expr::*;

/// `expr` as it is written one scope further in: each variable that it does not
/// bind itself is bound one scope further out than it was.
pub fn succ(expr: &RcExpr) -> RcExpr {
    renumber_bound_vars(&|scope, binder| (scope + 1, binder), 0, expr)
}
