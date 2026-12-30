//! Move an expression into or out of a scope, adjusting its bound variables
use crate::core::expr::*;

/// `expr` as it is written one scope further in: each variable that it does not
/// bind itself is bound one scope further out than it was.
pub fn succ(expr: &RcExpr) -> RcExpr {
    renumber_bound_vars(&|scope, binder| (scope + 1, binder), 0, expr)
}

/// `expr` as it is written one scope further out. It must use nothing that the
/// scope it leaves binds.
pub fn pred(expr: &RcExpr) -> RcExpr {
    renumber_bound_vars(&|scope, binder| (scope - 1, binder), 0, expr)
}
