//! The arity of the function a binding denotes, read from its form.
//!
//! The STG compiler emits `DirectApp` (exact-arity dispatch to a known
//! callee) when a call supplies exactly as many arguments as its callee
//! takes. That arity is a fact about the callee's form, so it is read from
//! the form here rather than from the length of a demand signature: a
//! signature describes strictness, and dropping or deriving one must not
//! change how a call is dispatched (eu-oaz72.80).
//!
//! The VM still checks the callee's arity at run time and falls back to
//! ordinary application on a mismatch, so an arity here only selects the
//! fast path; it never decides what a call means.

use crate::core::binding::Var;
use crate::core::expr::{Expr, RcExpr};
use crate::eval::intrinsics;
use std::collections::HashMap;

/// Peel `Meta` wrappers: a documented or typed binding is
/// `Meta(Lam(..), {doc, type})`.
fn peel_meta(expr: &RcExpr) -> &RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => peel_meta(inner),
        _ => expr,
    }
}

/// The number of parameters of a lambda, under any `Meta` wrappers, or
/// `None` if the expression is not a lambda (or takes no parameters).
pub fn lambda_arity(expr: &RcExpr) -> Option<usize> {
    match &*peel_meta(expr).inner {
        Expr::Lam(_, _, scope) if !scope.pattern.is_empty() => Some(scope.pattern.len()),
        _ => None,
    }
}

/// The arity of each prelude global, in slot order, for a blob whose
/// slots hold `bindings` (the peeled top-level bindings, slot `i` holding
/// `bindings[i]`) and whose free variables resolve through
/// `name_to_slot`.
///
/// A slot's arity is that of the function its binding denotes:
///
/// - a lambda's own parameter count;
/// - an intrinsic's catalogue arity;
/// - for an alias (`zip-with: map2`), the arity of the global it names;
/// - for a partial application `f(a1, …, ak)`, `f`'s arity less `k`,
///   where that leaves parameters to supply (`zip: zip-with(pair)`).
///
/// `None` for anything else (a block, a value, an over-application). An
/// alias of an alias resolves in a later pass; the passes stop when
/// nothing changes, at most one per binding.
pub fn prelude_arities(
    bindings: &[(String, RcExpr)],
    name_to_slot: &HashMap<String, usize>,
) -> Vec<Option<usize>> {
    let mut arities: Vec<Option<usize>> = bindings.iter().map(|(_, e)| lambda_arity(e)).collect();
    let fixed: Vec<bool> = arities.iter().map(Option::is_some).collect();
    for _ in 0..=bindings.len() {
        let mut changed = false;
        for (i, (_, expr)) in bindings.iter().enumerate() {
            if fixed[i] {
                continue;
            }
            let arity = value_arity(expr, name_to_slot, &arities);
            if arities[i] != arity {
                arities[i] = arity;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    arities
}

/// The arity of the function `expr` evaluates to, where its form shows
/// it, resolving prelude names through `arities`.
fn value_arity(
    expr: &RcExpr,
    name_to_slot: &HashMap<String, usize>,
    arities: &[Option<usize>],
) -> Option<usize> {
    let expr = peel_meta(expr);
    match &*expr.inner {
        Expr::Lam(..) => lambda_arity(expr),
        Expr::Intrinsic(_, name) => {
            let arity = intrinsics::intrinsic(intrinsics::index(name)?).arity();
            (arity > 0).then_some(arity)
        }
        Expr::Var(_, Var::Free(name)) => *arities.get(*name_to_slot.get(name)?)?,
        Expr::App(_, f, args) => {
            let arity = value_arity(f, name_to_slot, arities)?;
            (arity > args.len()).then(|| arity - args.len())
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::acore::*;

    fn var_(name: &str) -> RcExpr {
        var(name.to_string())
    }

    fn slots(bindings: &[(String, RcExpr)]) -> HashMap<String, usize> {
        bindings
            .iter()
            .enumerate()
            .map(|(i, (n, _))| (n.clone(), i))
            .collect()
    }

    #[test]
    fn lambda_arity_reads_parameters_under_meta() {
        let lam = lam(vec!["x".into(), "y".into()], var("x".into()));
        assert_eq!(lambda_arity(&lam), Some(2));
        let documented = meta(lam.clone(), block([("doc".to_string(), str("d"))]));
        assert_eq!(lambda_arity(&documented), Some(2));
        assert_eq!(lambda_arity(&num(1)), None);
    }

    #[test]
    fn prelude_arities_follow_aliases_and_partial_applications() {
        let bindings = vec![
            // map2(f, xs, ys)
            (
                "map2".to_string(),
                lam(vec!["f".into(), "xs".into(), "ys".into()], var("f".into())),
            ),
            // An alias declared before the global it names.
            ("zip-with".to_string(), var_("map2")),
            // A partial application of the alias.
            ("zip".to_string(), app(var_("zip-with"), vec![var_("pair")])),
            (
                "pair".to_string(),
                lam(vec!["a".into(), "b".into()], var("a".into())),
            ),
            // Over-application and saturation denote no function.
            ("full".to_string(), app(var_("pair"), vec![num(1), num(2)])),
            ("value".to_string(), num(3)),
            // An intrinsic, and a partial application of one.
            ("plus".to_string(), bif("ADD")),
            ("inc".to_string(), app(bif("ADD"), vec![num(1)])),
            // A name outside the prelude.
            ("unknown".to_string(), var_("nowhere")),
        ];
        let arities = prelude_arities(&bindings, &slots(&bindings));
        assert_eq!(
            arities,
            vec![
                Some(3),
                Some(3),
                Some(2),
                Some(2),
                None,
                None,
                Some(2),
                Some(1),
                None
            ]
        );
    }
}
