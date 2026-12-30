//! Check that every bound variable still refers to the binding it names, which
//! a pass that moves expressions between scopes can get wrong
use crate::common::sourcemap::Smid;
use crate::core::binding::{BoundVar, Var};
use crate::core::error::CoreError;
use crate::core::expr::*;

/// Return an error for the first bound variable in `expr` that is not bound
/// there by a let or a lambda with that many scopes, that many bindings and
/// that name.
pub fn verify(expr: &RcExpr) -> Result<(), CoreError> {
    verify_in(expr, &mut vec![])
}

/// Check `expr`, inside the lets and lambdas `scopes`, innermost last.
fn verify_in<'a>(expr: &'a RcExpr, scopes: &mut Vec<&'a RcExpr>) -> Result<(), CoreError> {
    if let Expr::Var(smid, Var::Bound(bound_var)) = &*expr.inner {
        return verify_var(*smid, bound_var, scopes);
    }
    let around = scopes.len();
    if matches!(&*expr.inner, Expr::Let(..) | Expr::Lam(..)) {
        scopes.push(expr);
    }
    expr.inner.try_each_child(|e| verify_in(e, scopes))?;
    scopes.truncate(around);
    Ok(())
}

fn verify_var(smid: Smid, bound_var: &BoundVar, scopes: &[&RcExpr]) -> Result<(), CoreError> {
    let BoundVar {
        scope,
        binder,
        name,
    } = bound_var;
    let position = *binder as usize;
    let binds = scopes
        .iter()
        .rev()
        .nth(*scope as usize)
        .and_then(|e| match &*e.inner {
            Expr::Let(_, scope, _) => scope.pattern.get(position).map(|b| &b.name),
            Expr::Lam(_, _, scope) => scope.pattern.get(position),
            _ => None,
        });
    if binds.is_some() && binds == name.as_ref() {
        return Ok(());
    }
    let found = match binds {
        Some(other) => format!("is '{other}'"),
        None => "does not exist".to_string(),
    };
    let name = name.as_deref().unwrap_or("_");
    Err(CoreError::InternalCompilerError(
        smid,
        format!("'{name}' refers to binding {binder} of scope {scope}, which {found}"),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::acore::*;

    /// A let of `x` and `y` around a lambda with the parameter `p`, whose body
    /// is a variable of this scope, binder and name.
    fn with_var(scope: u32, binder: u32, name: &str) -> RcExpr {
        let name = Some(name.to_string());
        let bound_var = BoundVar {
            scope,
            binder,
            name,
        };
        let body = RcExpr::from(Expr::Var(Smid::fake(7), Var::Bound(bound_var)));
        let_(
            vec![(free("x"), num(1)), (free("y"), num(2))],
            lam(vec![free("p")], list(vec![var(free("here"))])),
        )
        .substs(&[(free("here"), body)])
    }

    #[test]
    fn variables_must_name_what_they_refer_to() {
        for (scope, binder, name) in [(0, 0, "p"), (1, 0, "x"), (1, 1, "y")] {
            assert_eq!(verify(&with_var(scope, binder, name)), Ok(()));
        }
        for (scope, binder, name, found) in [
            (1, 1, "x", "is 'y'"),
            (0, 0, "x", "is 'p'"),
            (1, 2, "x", "does not exist"),
            (0, 1, "p", "does not exist"),
            (2, 0, "x", "does not exist"),
        ] {
            let message =
                format!("'{name}' refers to binding {binder} of scope {scope}, which {found}");
            assert_eq!(
                verify(&with_var(scope, binder, name)),
                Err(CoreError::InternalCompilerError(Smid::fake(7), message)),
            );
        }
    }
}
