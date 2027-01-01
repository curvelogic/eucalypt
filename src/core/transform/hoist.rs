//! Namespace lambda hoisting pass.
//!
//! Many namespaces (e.g. `str`, `cal`, `vec`) are desugared as nested
//! `DefaultBlockLet` bindings whose members are inlinable lambdas (`Lam(_, true,
//! _)`) or intrinsics.  Before this pass the inliner must distribute `str` as a
//! whole block to every call site before individual lookups like `str.upper` can
//! be simplified.  This is expensive.
//!
//! This pass hoists the individual members to top-level `Let` bindings named
//! `__<namespace>_<member>` (e.g. `__str_upper`) and rewrites
//! `Lookup(Var(Free("str")), "upper", _)` to `Var(Free("__str_upper"))`.  The
//! inliner can then work directly with the individual functions without ever
//! distributing the namespace block.
//!
//! # Algorithm
//!
//! 1. Walk the expression tree.  For every `Let` binding whose value is a
//!    `DefaultBlockLet`, treat the binding name as a namespace candidate.
//!
//! 2. Open the inner `DefaultBlockLet` scope.  For each member that is a
//!    `Lam(_, true, _)` or `Intrinsic(_, _)` **and** whose free variables do
//!    not intersect with the set of sibling member names (i.e. it is
//!    self-contained), record it as hoistable with the generated name
//!    `__<namespace>_<member>`.
//!
//! 3. Add the hoistable bindings as an `OtherLet` scope wrapping the entire
//!    expression.
//!
//! 4. Rewrite all `Lookup(Var(Free(ns)), member, _)` nodes where
//!    `__<ns>_<member>` was hoisted to `Var(Free("__<ns>_<member>"))`.  The
//!    original namespace blocks are preserved so they can still be used as
//!    values (e.g. passed to a higher-order function).

use std::collections::{HashMap, HashSet};

use crate::common::sourcemap::Smid;
use crate::core::binding::{BoundVar, CoreBinding, Var};
use crate::core::error::CoreError;
use crate::core::expr::{close_let_scope, free_vars, Expr, LetScope, LetType, RcExpr};

/// A hoistable member: namespace name, member name, and the open (free-var)
/// expression to bind at the top level.
struct Hoistable {
    ns: String,
    member: String,
    expr: RcExpr,
}

/// Strip `Meta` wrappers to get the inner expression.
///
/// Namespace members in the prelude are often wrapped in a `Meta` node that
/// carries documentation and type annotations.  We strip those to examine the
/// underlying expression kind when deciding what is hoistable.
fn strip_meta(expr: &RcExpr) -> &RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => strip_meta(inner),
        _ => expr,
    }
}

/// True iff `expr` (after stripping metadata) is an inlinable lambda or
/// an intrinsic reference — the kinds of expressions that the inline pass
/// can beta-reduce once hoisted to a top-level binding.
fn is_hoistable_kind(expr: &RcExpr) -> bool {
    matches!(
        &*strip_meta(expr).inner,
        Expr::Lam(_, true, _) | Expr::Intrinsic(_, _)
    )
}

/// Collects the hoistable members of the namespaces in an expression.
#[derive(Default)]
struct Collector<'e> {
    /// The scopes around the current expression, innermost last
    scopes: Vec<Around<'e>>,
    found: Vec<Hoistable>,
}

/// A scope around an expression.
struct Around<'e> {
    /// The block whose binding values the expression is in. What is hoisted
    /// refers to that block's bindings by name. It is `None` for a scope that
    /// what is hoisted still refers to by position.
    opened: Option<&'e LetScope<RcExpr>>,
    /// How many of the scopes from the outermost to this one are `opened`
    opened_to_here: u32,
}

impl<'e> Collector<'e> {
    fn enter(&mut self, opened: Option<&'e LetScope<RcExpr>>) {
        let before = self.scopes.last().map_or(0, |s| s.opened_to_here);
        self.scopes.push(Around {
            opened,
            opened_to_here: before + u32::from(opened.is_some()),
        });
    }

    fn exit(&mut self) {
        self.scopes.pop();
    }

    /// `expr`, `depth` scopes inside the current expression, with the bindings
    /// of the opened scopes around it as free variables.
    ///
    /// This is done to a member once it is known to be hoistable. Opening each
    /// block to look at its members would cost the size of everything in it, at
    /// every level.
    fn open(&self, depth: u32, expr: &RcExpr) -> RcExpr {
        let Expr::Var(s, Var::Bound(bv)) = &*expr.inner else {
            let depth = expr.inner.depth_inside(depth);
            return expr.walk(|e| self.open(depth, e));
        };
        let Some(scope) = bv.scope.checked_sub(depth) else {
            return expr.clone();
        };
        let all_opened = self.scopes.last().map_or(0, |s| s.opened_to_here);
        let index = self.scopes.len().checked_sub(1 + scope as usize);
        let (opened, opened_to_there) = index.map_or((None, 0), |i| {
            (self.scopes[i].opened, self.scopes[i].opened_to_here)
        });
        let var = match opened {
            Some(block) => Var::Free(block.pattern[bv.binder as usize].name.clone()),
            None => Var::Bound(BoundVar {
                scope: bv.scope - (all_opened - opened_to_there),
                ..bv.clone()
            }),
        };
        RcExpr::from(Expr::Var(*s, var))
    }

    /// Collect hoistable members from a single `DefaultBlockLet` binding value.
    ///
    /// `ns_name` is the name of the binding (e.g. `"str"`).  `ns_expr` is the
    /// binding's value, which may be a `DefaultBlockLet` optionally wrapped in
    /// one or more `Meta` nodes (the desugarer adds metadata wrappers for doc
    /// and type annotations). Any other value has none.
    fn collect_members(&mut self, ns_name: &str, ns_expr: &'e RcExpr) {
        // Namespace bindings in the prelude are often
        // `Meta(smid, Let(..., DefaultBlockLet), doc_block)`.
        let Expr::Let(_, scope, LetType::DefaultBlockLet) = &*strip_meta(ns_expr).inner else {
            return;
        };
        // Only hoist inlinable lambdas and intrinsics (stripping any metadata
        // wrappers that the desugarer adds for doc/type annotations).
        let mut members = scope
            .pattern
            .iter()
            .filter(|b| is_hoistable_kind(&b.expr))
            .peekable();
        if members.peek().is_none() {
            return;
        }

        let sibling_names: HashSet<&str> = scope.pattern.iter().map(|b| b.name.as_str()).collect();

        self.enter(Some(scope));
        for member in members {
            let expr = self.open(0, &member.expr);

            // Skip members whose free variables include any sibling name —
            // these are self-referential and cannot be lifted without also
            // rewriting their bodies.
            let fvs = free_vars(&expr);
            if fvs.iter().any(|fv| sibling_names.contains(fv.as_str())) {
                continue;
            }

            // Strip metadata wrappers from the hoisted expression: the hoisted
            // binding should be the raw lambda or intrinsic so that the inliner's
            // `inlinable()` check recognises it and distributes it to call sites.
            self.found.push(Hoistable {
                ns: ns_name.to_string(),
                member: member.name.clone(),
                expr: strip_meta(&expr).clone(),
            });
        }
        self.exit();
    }

    /// Collect the hoistable members of every namespace in `expr`.
    fn collect(&mut self, expr: &'e RcExpr) {
        match &*expr.inner {
            Expr::Let(_, scope, LetType::DefaultBlockLet) => {
                self.enter(Some(scope));
                for b in &scope.pattern {
                    self.collect_members(&b.name, &b.expr);
                    // Recurse into the binding value (handles nesting).
                    self.collect(&b.expr);
                }
                self.exit();

                // Recurse into the body too.
                self.enter(None);
                self.collect(&scope.body);
                self.exit();
            }
            Expr::Let(..) | Expr::Lam(..) => {
                self.enter(None);
                expr.inner.each_child(|e| self.collect(e));
                self.exit();
            }
            // Namespace bindings in the prelude are wrapped in metadata, which
            // this goes through as through anything else.
            _ => expr.inner.each_child(|e| self.collect(e)),
        }
    }
}

/// Collect all hoistable namespace members in `expr`.
fn collect_all_hoistable(expr: &RcExpr) -> Vec<Hoistable> {
    let mut collector = Collector::default();
    collector.collect(expr);
    collector.found
}

/// The generated name for a hoisted namespace member.
fn hoisted_name(ns: &str, member: &str) -> String {
    format!("__{ns}_{member}")
}

/// Rewrite `Lookup(Var(Free(ns)), member, fallback)` to
/// `Var(Free("__<ns>_<member>"))` where the hoisted name is known.
///
/// Also rewrites `Var(Free(ns))` in positions where the namespace is used
/// purely for its member lookups — but the dispatch says to preserve
/// the original block so we only rewrite the Lookup nodes.
fn rewrite_lookups(
    expr: &RcExpr,
    hoisted: &HashMap<(String, String), String>,
) -> Result<RcExpr, CoreError> {
    match &*expr.inner {
        Expr::Lookup(s, target, member, _fallback) => {
            // Check if target is Var(Free(ns)) and (ns, member) is hoisted.
            if let Expr::Var(_, Var::Free(ns_name)) = &*target.inner {
                let key = (ns_name.clone(), member.clone());
                if let Some(generated) = hoisted.get(&key) {
                    return Ok(RcExpr::from(Expr::Var(*s, Var::Free(generated.clone()))));
                }
            }
            // Recurse — target may itself be a complex expression.
            expr.try_walk(|e| rewrite_lookups(e, hoisted))
        }
        _ => expr.try_walk(|e| rewrite_lookups(e, hoisted)),
    }
}

/// Run the namespace lambda hoisting pass.
///
/// Returns the expression with hoisted namespace members added as top-level
/// `OtherLet` bindings and all eligible `Lookup` nodes rewritten to
/// direct `Var` references.
pub fn hoist(expr: &RcExpr) -> Result<RcExpr, CoreError> {
    let hoistable = collect_all_hoistable(expr);

    if hoistable.is_empty() {
        return Ok(expr.clone());
    }

    // Build lookup map: (ns, member) → generated name.
    let mut hoisted_map: HashMap<(String, String), String> = HashMap::new();
    let mut bindings: Vec<CoreBinding<RcExpr>> = Vec::new();

    for h in hoistable {
        let gen_name = hoisted_name(&h.ns, &h.member);
        hoisted_map.entry((h.ns, h.member)).or_insert_with(|| {
            bindings.push(CoreBinding::new(gen_name.clone(), h.expr));
            gen_name.clone()
        });
    }

    // Rewrite Lookup nodes in the expression.
    let rewritten = rewrite_lookups(expr, &hoisted_map)?;

    // Wrap with an OtherLet binding all hoisted members.
    //
    // We use OtherLet (not DefaultBlockLet) so the prune pass treats these
    // as regular definitions and the inliner distributes them normally.
    //
    // IMPORTANT: We must close the scope via `close_let_scope` so that
    // `Var::Free("__str_to-upper")` references in the body become
    // `Var::Bound(scope=0, binder=k)`.  The prune pass only follows
    // `Var::Bound` references, so without closing the free references
    // would be invisible and the bindings would be pruned as dead code.
    let binding_pairs: Vec<(String, RcExpr)> =
        bindings.into_iter().map(|b| (b.name, b.expr)).collect();
    Ok(RcExpr::from(Expr::Let(
        Smid::default(),
        close_let_scope(binding_pairs, rewritten),
        LetType::OtherLet,
    )))
}

/// Run the namespace lambda hoisting pass with awareness of prelude blob globals.
///
/// Extends `hoist` for the blob-prelude path: when the blob is active the
/// user-code core expression contains no namespace `DefaultBlockLet` blocks
/// (they live in the blob as precompiled globals).  However user code may
/// still contain `Lookup(Var(Free("str")), "upper")` nodes that need to be
/// rewritten to `Var(Free("__str_upper"))` so the compiler's
/// `resolve_free_var` can emit `Ref::G` for them.
///
/// This function:
/// 1. Collects hoistable members from the user expression (may be empty).
/// 2. Scans `prelude_globals` for names matching `__<ns>_<member>` and seeds
///    the rewrite map from them — without adding new bindings (the blob already
///    has them as globals).
/// 3. Rewrites matching `Lookup` nodes to direct `Var(Free(...))` references.
/// 4. Wraps any locally-hoisted members (from user code) in an `OtherLet`,
///    as `hoist` does.
///
/// When `prelude_globals` is empty this behaves identically to `hoist`.
pub fn hoist_with_blob_globals(
    expr: &RcExpr,
    prelude_globals: &HashMap<String, usize>,
) -> Result<RcExpr, CoreError> {
    let hoistable = collect_all_hoistable(expr);

    // Build lookup map: (ns, member) → generated name.
    let mut hoisted_map: HashMap<(String, String), String> = HashMap::new();
    let mut bindings: Vec<CoreBinding<RcExpr>> = Vec::new();

    // Register locally hoistable members (from user code, e.g. when EU_SOURCE_PRELUDE=1).
    for h in hoistable {
        let gen_name = hoisted_name(&h.ns, &h.member);
        hoisted_map.entry((h.ns, h.member)).or_insert_with(|| {
            bindings.push(CoreBinding::new(gen_name.clone(), h.expr));
            gen_name.clone()
        });
    }

    // Seed the rewrite map from blob globals that match `__<ns>_<member>`.
    // These already exist as prelude globals, so no new bindings are needed.
    // Splitting on the first `_` after `__` extracts (ns, member).  Eucalypt
    // namespace names and member names use hyphens, not underscores, so the
    // first `_` in the remainder is reliably the separator.
    for name in prelude_globals.keys() {
        if let Some(rest) = name.strip_prefix("__") {
            if let Some(sep) = rest.find('_') {
                let ns = &rest[..sep];
                let member = &rest[sep + 1..];
                if !ns.is_empty() && !member.is_empty() {
                    let key = (ns.to_string(), member.to_string());
                    hoisted_map.entry(key).or_insert_with(|| name.clone());
                }
            }
        }
    }

    if hoisted_map.is_empty() {
        return Ok(expr.clone());
    }

    // Rewrite Lookup nodes in the expression.
    let rewritten = rewrite_lookups(expr, &hoisted_map)?;

    if bindings.is_empty() {
        // All rewrites point to blob globals; no new local bindings needed.
        return Ok(rewritten);
    }

    // Wrap locally hoisted members in an OtherLet scope (same as `hoist`).
    let binding_pairs: Vec<(String, RcExpr)> =
        bindings.into_iter().map(|b| (b.name, b.expr)).collect();
    Ok(RcExpr::from(Expr::Let(
        Smid::default(),
        close_let_scope(binding_pairs, rewritten),
        LetType::OtherLet,
    )))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::acore;
    use crate::core::expr::{close_lam_scope, Primitive};

    fn make_inline_lam(params: Vec<String>, body: RcExpr) -> RcExpr {
        RcExpr::from(Expr::Lam(
            Smid::default(),
            true, // inlinable
            close_lam_scope(params, body),
        ))
    }

    /// What is hoisted from `namespace`, bound in a block.
    fn members_of(namespace: RcExpr) -> Vec<Hoistable> {
        collect_all_hoistable(&acore::default_let(vec![("ns".to_string(), namespace)]))
    }

    fn make_identity_lam() -> RcExpr {
        make_inline_lam(
            vec!["x".to_string()],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string()))),
        )
    }

    #[test]
    fn test_hoist_simple_namespace() {
        // Build: let str = DefaultBlockLet { upper: Lam } in Block { str: str }
        let ns_expr = acore::default_let(vec![("upper".to_string(), make_identity_lam())]);
        let outer = acore::default_let(vec![("str".to_string(), ns_expr)]);

        let result = hoist(&outer).expect("hoist failed");

        // The result should be an OtherLet with a binding named __str_upper.
        match &*result.inner {
            Expr::Let(_, scope, LetType::OtherLet) => {
                let has_hoisted = scope.pattern.iter().any(|b| b.name == "__str_upper");
                assert!(has_hoisted, "expected __str_upper binding");
            }
            other => panic!("expected OtherLet, got: {other:?}"),
        }
    }

    #[test]
    fn test_rewrite_lookup_to_var() {
        // Build a Lookup node: str.upper
        let lookup = RcExpr::from(Expr::Lookup(
            Smid::default(),
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("str".to_string()))),
            "upper".to_string(),
            None,
        ));

        let mut hoisted_map = HashMap::new();
        hoisted_map.insert(
            ("str".to_string(), "upper".to_string()),
            "__str_upper".to_string(),
        );

        let result = rewrite_lookups(&lookup, &hoisted_map).expect("rewrite failed");
        match &*result.inner {
            Expr::Var(_, Var::Free(name)) => {
                assert_eq!(name, "__str_upper");
            }
            other => panic!("expected Var(Free(__str_upper)), got: {other:?}"),
        }
    }

    #[test]
    fn test_skip_self_referential_member() {
        // A member that references a sibling should not be hoisted.
        // "upper" body contains Var(Free("lower")) — a sibling ref.
        let upper_body = RcExpr::from(Expr::Var(Smid::default(), Var::Free("lower".to_string())));
        let upper_lam = make_inline_lam(vec![], upper_body);
        // "lower" is a plain identity lambda — no sibling refs.
        let lower_lam = make_identity_lam();

        let inner = acore::default_let(vec![
            ("upper".to_string(), upper_lam),
            ("lower".to_string(), lower_lam),
        ]);
        let ns_members = members_of(inner);
        // "upper" references "lower" (sibling) → skip.
        // "lower" references only "x" (its own param) → hoist.
        let names: Vec<&str> = ns_members.iter().map(|h| h.member.as_str()).collect();
        assert!(
            !names.contains(&"upper"),
            "self-referential upper should be skipped"
        );
        assert!(names.contains(&"lower"), "plain lower should be hoisted");
    }

    #[test]
    fn test_idempotent_on_no_namespace() {
        // An expression with no DefaultBlockLet namespaces should be returned unchanged.
        let expr = RcExpr::from(Expr::Literal(Smid::default(), Primitive::Num(42.into())));
        let result = hoist(&expr).expect("hoist failed");
        // With no hoistable members, the result is a clone of the input.
        assert_eq!(result, expr);
    }

    #[test]
    fn test_no_hoist_non_inlinable_member() {
        // A member that is not Lam(_, true, _) or Intrinsic should not be hoisted.
        let non_inline = RcExpr::from(Expr::Lam(
            Smid::default(),
            false, // NOT inlinable
            close_lam_scope(
                vec!["x".to_string()],
                RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string()))),
            ),
        ));
        let inner = acore::default_let(vec![("apply".to_string(), non_inline)]);
        let ns_members = members_of(inner);
        assert!(
            ns_members.is_empty(),
            "non-inlinable member should not be hoisted"
        );
    }

    /// What is hoisted from inside other blocks refers to their bindings by
    /// name, and to those of any other scope by position.
    #[test]
    fn a_hoisted_member_keeps_what_it_refers_to() {
        let member = |outer: RcExpr, other: RcExpr| {
            make_inline_lam(
                vec!["x".to_string()],
                acore::app(acore::var("x".to_string()), vec![outer, other]),
            )
        };
        let named = |name: &str| acore::var(name.to_string());
        let ns = acore::default_let(vec![("m".to_string(), member(named("k"), named("p")))]);
        let blocks = acore::default_let(vec![
            ("k".to_string(), acore::num(1)),
            ("ns".to_string(), ns),
        ]);
        let program = acore::lam(vec!["p".to_string()], blocks);

        let hoisted = collect_all_hoistable(&program);
        let [only] = hoisted.as_slice() else {
            panic!("expected one member, got {}", hoisted.len());
        };
        assert_eq!((only.ns.as_str(), only.member.as_str()), ("ns", "m"));

        // `p` is the lambda's, which is not opened, and is one scope out from
        // the member once the two blocks between them are.
        let p = RcExpr::from(Expr::Var(
            Smid::default(),
            Var::Bound(BoundVar {
                scope: 0,
                binder: 0,
                name: Some("p".to_string()),
            }),
        ));
        assert_eq!(only.expr, member(named("k"), p));
    }
}
