//! Distribute and beta reduce inline functions
use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::binding::{Scope, Var};
use crate::core::error::CoreError;
use crate::core::expr::*;
use crate::core::transform::succ;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// A substitution target for [`substs_depth`], with the facts about its
/// replacement that every occurrence needs, computed once.
struct Subst<'a> {
    name: &'a str,
    replacement: &'a RcExpr,
    /// The replacement has bound variables that refer outside itself, so it
    /// must be shifted when moved under binders.
    open: bool,
    /// The names of the replacement's own `Var::Free` references.
    free: Rc<HashSet<String>>,
}

/// How `substs_depth` treats a nested let that binds a name the replacement
/// refers to.
#[derive(Clone, Copy, PartialEq)]
enum Capture {
    /// Leave the occurrence unsubstituted: sound only when the target is
    /// still bound by an enclosing open let (`distribute`).
    Avoid,
    /// Substitute regardless: the target is a lambda parameter, which must
    /// not be left dangling (`beta_reduce`).  This cannot capture: the
    /// lets in a callee's body are closed (de Bruijn) and `beta_reduce`
    /// never re-closes them by name, so a replacement's free name stays
    /// free beneath them.  The one let `beta_reduce` does close by name, the
    /// `__shared` let round a reduced body, binds only names `fresh_name`
    /// chose to avoid every free name of that body and of the arguments,
    /// so it captures nothing either.  The by-name hazard in `beta_reduce`
    /// is in opening a callee, which `open_lam_for_reduction` handles.
    Ignore,
}

/// Depth-aware, capture-avoiding substitution for the inline pass.
///
/// Unlike `RcExpr::substs`, this function correctly handles the case
/// where a replacement expression contains scope-relative bound
/// variables (`BV(scope=k, binder=j)`) that are placed inside nested
/// scope boundaries (Let or Lam).  Each time we descend into a new
/// scope boundary, we increment the scope indices in the replacement
/// by one to keep them pointing at the same binding in the outer
/// context.
///
/// This is necessary when beta-reducing a destructuring lambda such as
/// `([a, b]) -> body` where the body contains a `DestructureListLet`,
/// and when `distribute` copies a non-closed inlinable lambda under the
/// scopes of a sibling binding or the let body.
///
/// It also avoids **name capture**.  During `distribute` the let being
/// processed is open: its binders are `Var::Free` names, and an inlinable
/// replacement may itself refer to a non-inlinable sibling by such a name.
/// If the copy lands under a nested let that binds the same name,
/// re-closing the nested let (the recursive `distribute`) would bind the
/// copied reference to the *nested* binder.  A replacement whose free
/// names collide with a crossed let's binders is therefore not substituted
/// below that let: the occurrence stays a reference to the outer binding,
/// which is kept, so only an optimisation is lost.
///
/// When nothing is substituted the original `RcExpr` is returned
/// (`ptr_eq`-shared), so callers such as `pre_expand_inlines` can detect a
/// fixed point cheaply.
fn substs_depth(
    expr: &RcExpr,
    mappings: &[(String, RcExpr)],
    capture: Capture,
) -> Result<RcExpr, CoreError> {
    let substs: Vec<Subst> = mappings
        .iter()
        .map(|(name, replacement)| Subst {
            name,
            replacement,
            open: escapes_bound_vars(replacement, 0),
            free: Rc::new(free_vars(replacement)),
        })
        .collect();
    substs_depth_in(expr, &substs, 0, capture)
}

fn substs_depth_in(
    expr: &RcExpr,
    substs: &[Subst],
    depth: u32,
    capture: Capture,
) -> Result<RcExpr, CoreError> {
    match &*expr.inner {
        Expr::Var(s, Var::Free(name)) => match substs.iter().find(|m| m.name == name) {
            // An intrinsic substituted for a name takes the name's own
            // location: the replacement's Smid is the prelude definition
            // (`num: __NUMPARSE`), but the place to blame when an unapplied
            // reference later fails is the user's use site (eu-oaz72.119).
            // Only a let substitution (`distribute`) retags: in a beta
            // reduction the occurrence is a parameter inside the inlined
            // body, and the argument already carries the caller's site.
            Some(m) => {
                if let (true, true, Expr::Intrinsic(_, n)) = (
                    capture == Capture::Avoid,
                    s.is_valid(),
                    &*m.replacement.inner,
                ) {
                    return Ok(RcExpr::from(Expr::Intrinsic(*s, n.clone())));
                }
                // Replacement is from the call site (depth == 0).
                // If we are now inside `depth` additional scope
                // boundaries, we must increment all outer BVs in the
                // replacement by `depth`.
                //
                // A replacement with no escaping bound variable (a
                // closed combinator) needs no adjustment, and is shared
                // rather than copied.
                let mut adjusted = m.replacement.clone();
                if depth > 0 && m.open {
                    for _ in 0..depth {
                        adjusted = succ::succ(&adjusted)?;
                    }
                }
                Ok(adjusted)
            }
            None => Ok(expr.clone()),
        },
        Expr::Var(_, Var::Bound(_)) => Ok(expr.clone()),
        // Descend into Let: the binding values are inside the new scope
        // boundary, so depth increases by 1.
        Expr::Let(s, scope, t) => {
            // Drop any substitution whose replacement refers to a name
            // this let binds: it would be captured (see above).
            let safe: Vec<Subst>;
            let substs = if capture == Capture::Avoid
                && substs
                    .iter()
                    .any(|m| scope.pattern.iter().any(|b| m.free.contains(&b.name)))
            {
                safe = substs
                    .iter()
                    .filter(|m| !scope.pattern.iter().any(|b| m.free.contains(&b.name)))
                    .map(|m| Subst {
                        name: m.name,
                        replacement: m.replacement,
                        open: m.open,
                        free: Rc::clone(&m.free),
                    })
                    .collect();
                &safe[..]
            } else {
                substs
            };
            let new_bindings: Result<Vec<CoreBinding<RcExpr>>, CoreError> = scope
                .pattern
                .iter()
                .map(|b| {
                    substs_depth_in(&b.expr, substs, depth + 1, capture).map(|v| b.with_expr(v))
                })
                .collect();
            let new_bindings = new_bindings?;
            let new_body = substs_depth_in(&scope.body, substs, depth + 1, capture)?;
            // Preserve sharing when nothing was substituted, so callers
            // can detect a fixed point with `ptr_eq`.
            if new_body.ptr_eq(&scope.body)
                && new_bindings
                    .iter()
                    .zip(scope.pattern.iter())
                    .all(|(n, o)| n.expr.ptr_eq(&o.expr))
            {
                return Ok(expr.clone());
            }
            Ok(RcExpr::from(Expr::Let(
                *s,
                Scope {
                    pattern: new_bindings,
                    body: new_body,
                },
                *t,
            )))
        }
        // Descend into Lam body: also a new scope boundary.
        Expr::Lam(s, inl, scope) => {
            let new_body = substs_depth_in(&scope.body, substs, depth + 1, capture)?;
            if new_body.ptr_eq(&scope.body) {
                return Ok(expr.clone());
            }
            Ok(RcExpr::from(Expr::Lam(
                *s,
                *inl,
                Scope {
                    pattern: scope.pattern.clone(),
                    body: new_body,
                },
            )))
        }
        // A field that names a lambda and says where that is written stays a
        // name. There is no call to reduce, and a copy of the lambda has the
        // location of its definition, not of the field's value.
        Expr::Block(..) if capture == Capture::Avoid => expr.try_walk_safe(&mut |e| {
            let names_lambda = matches!(&*e.inner, Expr::Var(s, Var::Free(name))
            if s.is_valid()
                && substs.iter().any(|m| {
                    m.name == name && matches!(&*m.replacement.inner, Expr::Lam(..))
                }));
            if names_lambda {
                Ok(e.clone())
            } else {
                substs_depth_in(e, substs, depth, capture)
            }
        }),
        _ => {
            // Non-binding nodes: walk children at the same depth.
            expr.try_walk_safe(&mut |e| substs_depth_in(e, substs, depth, capture))
        }
    }
}

/// True iff `expr` contains a bound variable that refers to a scope
/// outside `expr` itself (one that `succ` would shift), `depth` being the
/// number of scopes already entered within `expr`.
///
/// A read-only predicate with the same boundary rule as
/// `succ::BoundVarNudger` (`scope >= depth`, Let and Lam as boundaries);
/// not a duplicate of it, since the nudger rewrites rather than reports,
/// but the two must agree.
fn escapes_bound_vars(expr: &RcExpr, depth: u32) -> bool {
    match &*expr.inner {
        Expr::Var(_, Var::Bound(bv)) => bv.scope >= depth,
        Expr::Var(_, _) => false,
        Expr::Let(..) | Expr::Lam(..) => {
            let mut found = false;
            let _ = expr.try_walk_safe::<CoreError, _>(&mut |e| {
                found = found || escapes_bound_vars(e, depth + 1);
                Ok(e.clone())
            });
            found
        }
        _ => {
            let mut found = false;
            let _ = expr.try_walk_safe::<CoreError, _>(&mut |e| {
                found = found || escapes_bound_vars(e, depth);
                Ok(e.clone())
            });
            found
        }
    }
}

pub fn inline_pass(expr: &RcExpr) -> Result<RcExpr, CoreError> {
    distribute(expr).and_then(|ref e| beta_reduce(e))
}

/// True iff `expr` is an inlinable lambda
fn inlinable(expr: &RcExpr) -> bool {
    matches!(&*expr.inner, Expr::Lam(_, true, _) | Expr::Intrinsic(_, _))
}

/// Peel `Meta` wrappers from an expression, returning the innermost non-Meta
/// node (cloned — cheap, `RcExpr` is `Rc`-backed).
///
/// Source-path prelude combinators are `Meta(Lam(_, true, _), {doc, type})` —
/// `tag_combinators_named` already tags the inner `Lam` inlinable through the
/// `Meta` wrapper (it threads `self_name` through `Expr::Meta`), but
/// `inlinable()` above only recognises a *bare* `Lam(_, true, _)` /
/// `Intrinsic`, so a documented/annotated combinator's `Meta` wrapper hides it
/// from `distribute`'s inline-collection step entirely (eu-rb5n sub-problem
/// 1 — this is the actual mechanism of the source-vs-blob fusion divergence:
/// the blob path never hits this because the blob build peels `Meta` before storing
/// `inlinable_bindings`). Peeling here is safe: the pre-inline type check
/// (eu-rb5n Q1, `prepare.rs`) has already run and captured any
/// type-annotation warnings on the *unpeeled* core before this pass ever
/// runs, so peeling here affects only the inline/fusion machinery, never
/// diagnostics — harness 104 (`104_suppress_type_warnings_ok.eu`) is the
/// type-safety tripwire for this claim.
fn peel_meta(expr: &RcExpr) -> RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => peel_meta(inner),
        _ => expr.clone(),
    }
}

/// Pre-expand a Let scope's inlinable bindings against each other, to a
/// fixed point, before they are substituted into call sites.
///
/// Without this, a self-recursive combinator's *recursive* branch stays
/// under-resolved even after localisation: `distribute`'s single-pass
/// substitution replaces a combinator's own self-reference with its
/// **pre-substitution** value (substitution never re-enters the value it
/// just inserted — see `substs_depth`), so the embedded recursive
/// continuation still calls through wrapper-function siblings (e.g.
/// `foldl`'s `if(nil?(...))`/`head(...)`/`tail(...)`) instead of their
/// resolved (here, raw-intrinsic) bodies. Demand analysis can then only
/// see an opaque, un-specialised recursive body, and the source path stays
/// quadratic even though the copy is correctly localised (eu-rb5n
/// sub-problem 2 — pre-expansion parity with the blob's baked
/// `inlinable_bindings`, which are pre-expanded the same way, just once at
/// blob-gen time instead of here on every compile).
///
/// Each entry is repeatedly substituted against its **siblings**
/// (excluding itself, so a binding's own self-reference is never touched —
/// recursion must still resolve to itself, not unroll) until a round makes
/// no further change. `substs_depth` returns the very same `RcExpr` when
/// nothing was substituted (its Let and Lam arms preserve `ptr_eq` sharing), so
/// convergence is checked cheaply.
/// Bounded to `inlines.len()` rounds: monotonic (each round can only
/// resolve more references, never fewer), so this is enough for any DAG of
/// dependencies among the scope's own inlinable members.
fn pre_expand_inlines(
    mut inlines: Vec<(String, RcExpr)>,
) -> Result<Vec<(String, RcExpr)>, CoreError> {
    for _ in 0..inlines.len() {
        let mut changed = false;
        let next: Vec<(String, RcExpr)> = inlines
            .iter()
            .map(|(name, v)| {
                let siblings: Vec<(String, RcExpr)> =
                    inlines.iter().filter(|(n, _)| n != name).cloned().collect();
                let expanded = substs_depth(v, &siblings, Capture::Avoid)?;
                if !expanded.ptr_eq(v) {
                    changed = true;
                }
                Ok((name.clone(), expanded))
            })
            .collect::<Result<_, CoreError>>()?;
        inlines = next;
        if !changed {
            break;
        }
    }
    Ok(inlines)
}

/// Pre-expand the prelude blob's inlinable bindings into one another
/// (`cargo xtask prelude-compile`), so the blob carries them already
/// resolved.
///
/// `bindings` come in dependency order (the fixed point that collects them
/// adds a binding only once everything it refers to is in), so one forward
/// pass suffices: each binding has every earlier one substituted into it.
///
/// It substitutes with the same capture-avoiding [`substs_depth`] as the
/// source path's `pre_expand_inlines`. A scope-blind substitution would
/// differ from the source path in one corner: a self-recursive inlinable
/// `N` keeps a `Var::Free(N)` reference to itself, so a copy of it (or of
/// any inlinable it was expanded into) is not closed; placed under an inner
/// let of a later binding that binds the name `N`, re-closing that let
/// would capture the reference. Here, as in the source path, the copy is
/// withheld below such a let and the reference by name is kept.
pub fn pre_expand_blob_inlines(
    bindings: Vec<(String, RcExpr)>,
) -> Result<Vec<(String, RcExpr)>, CoreError> {
    let mut resolved: Vec<(String, RcExpr)> = Vec::with_capacity(bindings.len());
    for (name, body) in bindings {
        let expanded = if resolved.is_empty() {
            body
        } else {
            substs_depth(&body, &resolved, Capture::Avoid)?
        };
        resolved.push((name, expanded));
    }
    Ok(resolved)
}

/// Distribute inline lambdas to call site
fn distribute(expr: &RcExpr) -> Result<RcExpr, CoreError> {
    match &*expr.inner {
        Expr::Let(s, scope, _) => {
            let (open_bindings, body) = open_let_scope_full(scope);

            // Peel `Meta` wrappers before the `inlinable` check so a
            // documented/annotated combinator (the source path's shape for
            // every prelude binding) is recognised the same way the blob
            // path's pre-peeled `inlinable_bindings` already are. The
            // *peeled* value is what gets substituted into call sites below
            // — substituting the original `Meta`-wrapped value would leave
            // `beta_reduce`'s `Expr::Lam(_, true, scope)` match unable to see
            // through the wrapper at the call site.
            let inlines: Vec<(String, RcExpr)> = open_bindings
                .iter()
                .filter_map(|(name, v)| {
                    let peeled = peel_meta(v);
                    inlinable(&peeled).then(|| (name.clone(), peeled))
                })
                .collect();

            let inlines = pre_expand_inlines(inlines)?;

            if inlines.is_empty() {
                Ok(expr.clone())
            } else {
                let bindings = open_bindings
                    .iter()
                    .map(|(name, v)| {
                        // A binding's own self-reference must stay a
                        // reference: substituting the binding's value into
                        // itself unrolls a self-recursive combinator once
                        // and leaves the copy's inline combinators
                        // unreduced in the recursive tail, which hides the
                        // recursive call from demand analysis (eu-oaz72.147).
                        let others: Vec<(String, RcExpr)> =
                            inlines.iter().filter(|(n, _)| n != name).cloned().collect();
                        let substituted = substs_depth(v, &others, Capture::Avoid)?;
                        match distribute(&substituted) {
                            Ok(e) => Ok((name.clone(), e)),
                            Err(e) => Err(e),
                        }
                    })
                    .collect::<Result<Vec<(String, RcExpr)>, CoreError>>()?;

                let new_body = distribute(&substs_depth(&body, &inlines, Capture::Avoid)?)?;

                Ok(RcExpr::from(Expr::Let(
                    *s,
                    close_let_scope(bindings, new_body),
                    LetType::OtherLet,
                )))
            }
        }
        // Use optimized try_walk_safe to avoid unnecessary allocations
        _ => expr.try_walk_safe(&mut |e| distribute(e)),
    }
}

/// True iff copying `expr` to every occurrence of a binder duplicates no
/// work.
///
/// A variable already names a single shared thunk, and a literal or an
/// intrinsic reference costs nothing to re-evaluate, so any number of
/// copies is free.  Everything else — an application in particular — is a
/// fresh thunk per copy, sharing nothing with its siblings, so it is
/// substituted only where [`substitutable`] finds that duplicates no work,
/// and is otherwise let-bound (see `beta_reduce`).
fn duplicable(expr: &RcExpr) -> bool {
    matches!(
        &*expr.inner,
        Expr::Var(_, _) | Expr::Literal(_, _) | Expr::Intrinsic(_, _)
    )
}

/// A lambda value: copying it costs a closure per copy but no evaluation
/// work, since it is already in weak head normal form.
///
/// An `Operator` wrapper (cooking residue around an operator's lambda) is
/// looked through.
fn lambda_value(expr: &RcExpr) -> bool {
    match &*expr.inner {
        Expr::Lam(..) => true,
        Expr::Operator(_, _, _, e) => lambda_value(e),
        _ => false,
    }
}

/// How a binder occurs in a callee body.
#[derive(Clone, Copy, Default, Debug, PartialEq)]
struct Occ {
    /// Number of syntactic occurrences.
    count: usize,
    /// Some occurrence lies under a lambda within the body, and so is
    /// entered once per application of that lambda (GHC's `occ_in_lam`).
    in_lam: bool,
}

impl Occ {
    /// Substituting an argument for this binder evaluates the argument at
    /// most once, so it duplicates no work whatever the argument is.
    fn at_most_once(self) -> bool {
        self.count == 0 || (self.count == 1 && !self.in_lam)
    }

    /// The binder occurs exactly once, under a lambda.
    fn once_in_lam(self) -> bool {
        self.count == 1 && self.in_lam
    }
}

/// Count how many times each free variable occurs in `expr`, and whether
/// any occurrence lies under a lambda inside it.
fn free_var_occurrences(expr: &RcExpr) -> HashMap<String, Occ> {
    let mut occs: HashMap<String, Occ> = HashMap::new();
    visit_free_var_occurrences_in_lam(expr, false, &mut |_, name, in_lam| {
        let occ = occs.entry(name.to_string()).or_default();
        occ.count += 1;
        occ.in_lam |= in_lam;
    });
    occs
}

/// True iff `arg` may be substituted for a binder occurring `occ` in the
/// callee body without duplicating work.
///
/// A duplicable argument (see [`duplicable`]) always may, as may any
/// argument whose binder is evaluated at most once.  A binder occurring
/// once *under a lambda* is evaluated once per application of that lambda,
/// so substituting an arbitrary expression there recomputes it on every
/// application (eu-w2oi8); only a lambda value, which costs no evaluation,
/// may go there (GHC's `canInlineInLam`).
fn substitutable(arg: &RcExpr, occ: Occ) -> bool {
    duplicable(arg) || occ.at_most_once() || (occ.once_in_lam() && lambda_value(arg))
}

/// Derive a binding name from `base` that collides with nothing in `avoid`.
///
/// The chosen name is added to `avoid`, so repeated calls stay distinct
/// from each other as well as from the names already in play.
fn fresh_name(prefix: &str, base: &str, avoid: &mut HashSet<String>) -> String {
    let mut candidate = format!("{prefix}_{base}");
    let mut n = 0;
    while avoid.contains(&candidate) {
        n += 1;
        candidate = format!("{prefix}{n}_{base}");
    }
    avoid.insert(candidate.clone());
    candidate
}

/// Re-tag a beta-reduced application with the call site's Smid.
///
/// After beta reduction the outermost expression carries the *callee's*
/// Smid (typically a prelude location) rather than the user's call site,
/// which is what a diagnostic should blame.  Re-tag so that later passes
/// (the STG compiler in particular) annotate the code with the user's
/// location.
///
/// Only an application written in the callee's `body` is re-tagged. When
/// the body is a bare parameter (`f(a): a`) the reduced expression is the
/// argument itself, already at the user's own location, and re-tagging it
/// would move an error raised there to the call (eu-oaz72.133).
fn retag_call_site(body: &RcExpr, reduced: RcExpr, call_smid: Smid) -> RcExpr {
    if call_smid.is_valid() && matches!(&*body.inner, Expr::App(..)) {
        if let Expr::App(_, rf, rargs) = &*reduced.inner {
            return RcExpr::from(Expr::App(call_smid, rf.clone(), rargs.clone()));
        }
    }
    reduced
}

/// Merge a curried application of a closed inlinable lambda into one saturated
/// application when, together, the nested argument lists exactly saturate it.
///
/// Catenation produces this shape: `c then(t, f)` is `then(t, f)(c)`, i.e.
/// `App(App(λ(t, f, c). …, [t, f]), [c])`. Neither application alone matches
/// the lambda's arity, so without merging the combinator is never reduced
/// and every pipeline call through it allocates a partial application, and
/// its branches as thunks (eu-oaz72.34). Arguments are unevaluated in both
/// forms, so merging changes no value or evaluation order.
fn saturate_curried_inline(expr: &RcExpr) -> Option<RcExpr> {
    let Expr::App(call_smid, f, xs) = &*expr.inner else {
        return None;
    };
    let mut head = f;
    let mut groups = vec![xs];
    while let Expr::App(_, g, ys) = &*head.inner {
        groups.push(ys);
        head = g;
    }
    if groups.len() < 2 {
        return None;
    }
    let Expr::Lam(_, true, scope) = &*head.inner else {
        return None;
    };
    // Only closed-bodied combinators (`then`, `when`, operator sections…):
    // a recursive combinator is copy-specialised only at saturated call
    // sites, and extending that to every pipeline is a separate decision.
    if !crate::core::inline::tag::closed_body(&scope.body) {
        return None;
    }
    let total: usize = groups.iter().map(|g| g.len()).sum();
    if total != scope.pattern.len() {
        return None;
    }
    let args: Vec<RcExpr> = groups.into_iter().rev().flatten().cloned().collect();
    Some(RcExpr::from(Expr::App(*call_smid, head.clone(), args)))
}

/// Open an inlinable lambda's scope for beta reduction, returning the names
/// its parameters were opened under and the opened body.
///
/// `beta_reduce` reduces the redexes in a callee's opened body before it
/// substitutes the arguments, so a nested callee is opened while every
/// enclosing callee's parameters are already `Var::Free` names inside it.
/// Opening by name is only sound if the nested parameter's name is not one
/// of those: `distribute` can copy a lambda that refers to an enclosing
/// parameter `x` into the body of a nested lambda whose own parameter is
/// also called `x` (correct in de Bruijn terms), and opening both as
/// `Var::Free("x")` would let the nested argument replace the enclosing
/// parameter (eu-oaz72.205).  A parameter whose name is already free in the
/// body is therefore opened under a fresh name; the names are only keys for
/// the substitution that follows, so nothing else sees the change.
fn open_lam_for_reduction(scope: &LamScope<RcExpr>) -> (Vec<String>, RcExpr) {
    let free = free_vars(&scope.body);
    if !scope.pattern.iter().any(|p| free.contains(p)) {
        return (scope.pattern.clone(), open_lam_scope(scope));
    }
    let mut avoid: HashSet<String> = free.iter().cloned().collect();
    avoid.extend(scope.pattern.iter().cloned());
    let names: Vec<String> = scope
        .pattern
        .iter()
        .map(|p| {
            if free.contains(p) {
                fresh_name("__beta", p, &mut avoid)
            } else {
                p.clone()
            }
        })
        .collect();
    let refs: Vec<Option<&str>> = names.iter().map(|n| Some(n.as_str())).collect();
    let body = open_expr_vars(&refs, 0, &scope.body);
    (names, body)
}

/// Apply lambdas which have been distribute to function positions
fn beta_reduce(expr: &RcExpr) -> Result<RcExpr, CoreError> {
    if let Some(saturated) = saturate_curried_inline(expr) {
        return beta_reduce(&saturated);
    }
    match &*expr.inner {
        Expr::App(call_smid, f, xs) => {
            match &*f.inner {
                // only inlinable lambdas are reduced here; a call
                // through any other head is left alone
                Expr::Lam(_, true, scope) => {
                    if scope.pattern.len() != xs.len() {
                        // cannot inline partial application or extra
                        // args for now
                        // Use optimized try_walk_safe
                        expr.try_walk_safe(&mut |e| beta_reduce(e))
                    } else {
                        let (binders, body) = open_lam_for_reduction(scope);
                        let args = xs
                            .iter()
                            .map(beta_reduce)
                            .collect::<Result<Vec<RcExpr>, CoreError>>()?;

                        // Substituting an argument at every occurrence of
                        // its binder copies the argument *expression*, and
                        // separate copies become separate thunks that share
                        // nothing.  For a callee that mentions a parameter
                        // more than once that turns one evaluation into
                        // several, and when the argument is the caller's own
                        // recursive call it turns linear work into 2^n
                        // (eu-gua64).  So an argument is substituted directly
                        // only when that is free — when it is duplicable, or
                        // when its binder is evaluated at most once (one
                        // occurrence, not under a lambda: an occurrence
                        // under a lambda is evaluated once per application,
                        // eu-w2oi8) — and is otherwise bound once in a Let
                        // wrapped round the reduced body, leaving the
                        // occurrences to share that single thunk.
                        //
                        // The opened body is reduced first (eu-oaz72.175): a
                        // callee copied into a call site (e.g. a recursive
                        // combinator copy-specialised at a saturated call)
                        // can carry redexes of its own, such as an inlined
                        // `then` spliced in as a lambda but never applied.
                        // Left unreduced they cost a closure and a branch
                        // thunk allocated in the enclosing frame, which pins
                        // that frame.  A self-reference stays a variable, so
                        // this does not unroll recursion.
                        let body = beta_reduce(&body)?;
                        let occurrences = free_var_occurrences(&body);
                        // The occurrence map's keys are exactly the body's
                        // free names (same traversal), so reuse them rather
                        // than walking the body a second time.
                        let mut avoid: HashSet<String> = occurrences.keys().cloned().collect();
                        for arg in &args {
                            avoid.extend(free_vars(arg));
                        }

                        let mut mappings: Vec<(String, RcExpr)> = Vec::with_capacity(binders.len());
                        let mut shared: Vec<(String, RcExpr)> = Vec::new();

                        for (binder, arg) in binders.into_iter().zip(args) {
                            let occ = occurrences.get(&binder).copied().unwrap_or_default();
                            if !substitutable(&arg, occ) {
                                let name = fresh_name("__shared", &binder, &mut avoid);
                                let reference =
                                    RcExpr::from(Expr::Var(arg.smid(), Var::Free(name.clone())));
                                mappings.push((binder, reference));
                                shared.push((name, arg));
                            } else {
                                mappings.push((binder, arg));
                            }
                        }

                        let reduced = retag_call_site(
                            &body,
                            substs_depth(&body, &mappings, Capture::Ignore)?,
                            *call_smid,
                        );

                        if shared.is_empty() {
                            Ok(reduced)
                        } else {
                            // `close_let_scope` binds the fresh names in the
                            // body and increments the de Bruijn scope indices
                            // of both the body and the bound argument
                            // expressions to account for the scope boundary
                            // they have just moved inside.
                            Ok(RcExpr::from(Expr::Let(
                                *call_smid,
                                close_let_scope(shared, reduced),
                                LetType::OtherLet,
                            )))
                        }
                    }
                }
                // Use optimized try_walk_safe
                _ => expr.try_walk_safe(&mut |e| beta_reduce(e)),
            }
        }
        // Use optimized try_walk_safe
        _ => expr.try_walk_safe(&mut |e| beta_reduce(e)),
    }
}

#[cfg(test)]
pub mod tests {

    use super::*;
    use crate::common::sourcemap::Smid;
    use crate::core::expr::acore::*;
    use crate::core::expr::tests::alpha_norm;
    use crate::core::verify::binding;
    use std::iter;

    #[test]
    pub fn test_simple() {
        let f = free("f");
        let x = free("x");
        let y = free("y");

        let original = let_(
            vec![(
                f.clone(),
                inline(vec![x.clone(), y.clone()], var(y.clone())),
            )],
            app(var(f.clone()), vec![num(22), num(23)]),
        );

        let expected = let_(vec![(f, inline(vec![x, y.clone()], var(y)))], num(23));

        assert_eq!(inline_pass(&original).unwrap(), expected);
    }

    /// A nested callee whose parameter shares its name with an enclosing
    /// callee's, and whose body refers to the enclosing parameter (the shape
    /// `distribute` leaves when it copies a lambda under a shadowing binder),
    /// must keep the two apart when both are opened (eu-oaz72.205).
    ///
    /// `(λx. (λx. ADD(x₁, x₀))(100))(7)` must reduce to `ADD(7, 100)`;
    /// opening both parameters as the name `x` gave `ADD(100, 100)`.
    #[test]
    pub fn test_beta_reduce_keeps_shadowed_parameter_apart() {
        let bound = |scope: u32| {
            RcExpr::from(Expr::Var(
                Smid::default(),
                Var::Bound(crate::core::binding::BoundVar {
                    scope,
                    binder: 0,
                    name: Some("x".to_string()),
                }),
            ))
        };
        let lam = |body: RcExpr| {
            RcExpr::from(Expr::Lam(
                Smid::default(),
                true,
                Scope {
                    pattern: vec!["x".to_string()],
                    body,
                },
            ))
        };
        let inner = lam(app(bif("ADD"), vec![bound(1), bound(0)]));
        let outer = lam(app(inner, vec![num(100)]));
        let redex = app(outer, vec![num(7)]);

        assert_eq!(
            beta_reduce(&redex).unwrap(),
            app(bif("ADD"), vec![num(7), num(100)])
        );
    }

    /// A saturated inlinable whose own body holds an unreduced redex (as
    /// arrives when a pre-expanded combinator is copied into a call site)
    /// must come out fully reduced (eu-oaz72.175).
    #[test]
    pub fn test_beta_reduce_reduces_redex_inside_callee_body() {
        let x = free("x");
        let a = free("a");

        let redex = app(
            inline(vec![a.clone()], var(a.clone())),
            vec![var(x.clone())],
        );
        let call = app(inline(vec![x.clone()], redex), vec![num(22)]);

        assert_eq!(beta_reduce(&call).unwrap(), num(22));
    }

    #[test]
    pub fn test_with_partially_closed_term() {
        let z = free("z");
        let r = free("∘");
        let f = free("f");
        let g = free("g");
        let j = free("j");
        let k = free("k");
        let x = free("x");
        let n = free("n");
        let m = free("m");
        let compose = free("compose");

        let original = let_(
            vec![
                (
                    z.clone(),
                    app(var(r.clone()), vec![var(n.clone()), var(m.clone())]),
                ),
                (
                    compose.clone(),
                    inline(
                        vec![f.clone(), g.clone(), x.clone()],
                        app(
                            var(f.clone()),
                            vec![app(var(g.clone()), vec![var(x.clone())])],
                        ),
                    ),
                ),
                (
                    r.clone(),
                    inline(
                        vec![f.clone(), g.clone()],
                        app(var(compose.clone()), vec![var(f.clone()), var(g.clone())]),
                    ),
                ),
            ],
            var(z.clone()),
        );
        // `z`'s value is now `compose`'s own Lam value applied directly to
        // `[n, m]` — a valid partial application (`compose` takes 3
        // parameters, `∘` only forwards 2) rather than a bare call to
        // `compose` by name. `pre_expand_inlines` (eu-rb5n sub-problem 2)
        // pre-expands `∘`'s own stored `inlines` entry against its sibling
        // `compose` *before* `∘` is substituted into `z`'s call site, so the
        // embedded `compose` Lam arrives already-expanded, not a reference.
        // `beta_reduce` deliberately never reduces an under-saturated
        // application (`binders.len() != xs.len()`, see its own comment) —
        // exactly the same shape as a genuine curried call (e.g.
        // `range(...) foldl(op, i)`), which the compiler already handles
        // correctly downstream (proven by the 022 benchmark). `∘`'s own
        // stored binding is unaffected: its reconstruction substitutes the
        // *original* (not pre-expanded) `∘` value, unchanged from before.
        let expected = let_(
            vec![
                (
                    z.clone(),
                    app(
                        inline(
                            vec![f.clone(), g.clone(), x.clone()],
                            app(
                                var(f.clone()),
                                vec![app(var(g.clone()), vec![var(x.clone())])],
                            ),
                        ),
                        vec![var(n), var(m)],
                    ),
                ),
                (
                    compose,
                    inline(
                        vec![f.clone(), g.clone(), x.clone()],
                        app(
                            var(f.clone()),
                            vec![app(var(g.clone()), vec![var(x.clone())])],
                        ),
                    ),
                ),
                (
                    r,
                    inline(
                        vec![j.clone(), k.clone()],
                        app(
                            inline(
                                vec![f.clone(), g.clone(), x.clone()],
                                app(var(f), vec![app(var(g), vec![var(x)])]),
                            ),
                            vec![var(j), var(k)],
                        ),
                    ),
                ),
            ],
            var(z),
        );

        assert_eq!(
            alpha_norm(inline_pass(&original).unwrap()),
            alpha_norm(expected)
        );
    }

    #[test]
    pub fn test_with_partially_closed_term_deep() {
        let a = free("a");
        let b = free("b");
        let c = free("c");
        let d = free("c");
        let r = free("∘");
        let f = free("f");
        let g = free("g");
        let j = free("j");
        let k = free("k");
        let x = free("x");
        let n = free("n");
        let m = free("m");
        let compose = free("compose");

        let original = let_(
            vec![
                (
                    a.clone(),
                    let_(
                        vec![(
                            b.clone(),
                            let_(
                                vec![(
                                    c.clone(),
                                    let_(
                                        vec![(
                                            d.clone(),
                                            app(
                                                var(r.clone()),
                                                vec![var(n.clone()), var(m.clone())],
                                            ),
                                        )],
                                        block(iter::once(("d".to_string(), var(d.clone())))),
                                    ),
                                )],
                                block(iter::once(("c".to_string(), var(c.clone())))),
                            ),
                        )],
                        block(iter::once(("b".to_string(), var(b.clone())))),
                    ),
                ),
                (
                    compose.clone(),
                    inline(
                        vec![f.clone(), g.clone(), x.clone()],
                        app(
                            var(f.clone()),
                            vec![app(var(g.clone()), vec![var(x.clone())])],
                        ),
                    ),
                ),
                (
                    r.clone(),
                    inline(
                        vec![f.clone(), g.clone()],
                        app(var(compose.clone()), vec![var(f.clone()), var(g.clone())]),
                    ),
                ),
            ],
            var(a.clone()),
        );

        // See `test_with_partially_closed_term`'s comment: `d`'s value is
        // now `compose`'s Lam value applied directly to `[n, m]` (a valid
        // partial application), not a bare call to `compose` by name.
        let expected = let_(
            vec![
                (
                    a.clone(),
                    let_(
                        vec![(
                            b.clone(),
                            let_(
                                vec![(
                                    c.clone(),
                                    let_(
                                        vec![(
                                            d.clone(),
                                            app(
                                                inline(
                                                    vec![f.clone(), g.clone(), x.clone()],
                                                    app(
                                                        var(f.clone()),
                                                        vec![app(
                                                            var(g.clone()),
                                                            vec![var(x.clone())],
                                                        )],
                                                    ),
                                                ),
                                                vec![var(n), var(m)],
                                            ),
                                        )],
                                        block(iter::once(("d".to_string(), var(d)))),
                                    ),
                                )],
                                block(iter::once(("c".to_string(), var(c)))),
                            ),
                        )],
                        block(iter::once(("b".to_string(), var(b)))),
                    ),
                ),
                (
                    compose,
                    inline(
                        vec![f.clone(), g.clone(), x.clone()],
                        app(
                            var(f.clone()),
                            vec![app(var(g.clone()), vec![var(x.clone())])],
                        ),
                    ),
                ),
                (
                    r,
                    inline(
                        vec![j.clone(), k.clone()],
                        app(
                            inline(
                                vec![f.clone(), g.clone(), x.clone()],
                                app(var(f), vec![app(var(g), vec![var(x)])]),
                            ),
                            vec![var(j), var(k)],
                        ),
                    ),
                ),
            ],
            var(a),
        );

        let inlined = inline_pass(&original).unwrap();
        binding::verify(&inlined).unwrap();
        assert_eq!(alpha_norm(inlined), alpha_norm(expected));
    }

    /// Regression test for eu-oaz72.179: a block-local destructuring
    /// lambda is tagged inlinable but is *not* closed — it refers to the
    /// enclosing function's parameter `x`.  Distributing it into the
    /// right-hand side of a sibling `let` places it one scope deeper, so
    /// its escaping bound variables must be shifted; before the fix `x`
    /// resolved to `r` itself ("infinite loop detected: binding refers to
    /// itself" when the prelude is compiled from source).
    #[test]
    pub fn test_distribute_open_destructuring_lambda_shifts_scope() {
        let x = free("x");
        let hit = free("hit?");
        let r = free("r");
        let p0 = free("__p'0");
        let y = free("y");

        let hit_def = || {
            let destr_let = RcExpr::from(Expr::Let(
                Smid::default(),
                close_let_scope(
                    vec![(
                        y.clone(),
                        app(bif("HEAD"), vec![app(bif("TAIL"), vec![var(p0.clone())])]),
                    )],
                    app(bif("EQ"), vec![var(y.clone()), var(x.clone())]),
                ),
                LetType::DestructureListLet,
            ));
            inline(vec![p0.clone()], destr_let)
        };

        // λ(x). let hit? = <def> in let r = MAP(hit?) in r
        let original = lam(
            vec![x.clone()],
            let_(
                vec![(hit.clone(), hit_def())],
                let_(
                    vec![(r.clone(), app(bif("MAP"), vec![var(hit.clone())]))],
                    var(r.clone()),
                ),
            ),
        );
        // The definition is copied into `r`'s right-hand side, one scope
        // deeper, with `x` still naming the parameter.
        let expected = lam(
            vec![x.clone()],
            let_(
                vec![(hit.clone(), hit_def())],
                let_(
                    vec![(r.clone(), app(bif("MAP"), vec![hit_def()]))],
                    var(r.clone()),
                ),
            ),
        );

        let inlined = inline_pass(&original).unwrap();
        binding::verify(&inlined).unwrap();
        assert_eq!(alpha_norm(inlined), alpha_norm(expected));
    }

    /// The open destructuring lambda used by the eu-oaz72.179 tests: it
    /// refers to the enclosing function's parameter `x` (and so is not
    /// closed).
    fn open_hit_def(x: &str) -> RcExpr {
        let y = free("y");
        let p0 = free("__p'0");
        let destr_let = RcExpr::from(Expr::Let(
            Smid::default(),
            close_let_scope(
                vec![(
                    y.clone(),
                    app(bif("HEAD"), vec![app(bif("TAIL"), vec![var(p0.clone())])]),
                )],
                app(bif("EQ"), vec![var(y.clone()), var(free(x))]),
            ),
            LetType::DestructureListLet,
        ));
        inline(vec![p0], destr_let)
    }

    /// eu-oaz72.179: the open lambda is also copied into a *sibling
    /// binding's* value (not just the let body), one scope deeper.
    #[test]
    pub fn test_distribute_open_lambda_into_sibling_binding_shifts_scope() {
        let (x, hit, b, r) = (free("x"), free("hit?"), free("b"), free("r"));
        let build = |use_hit: &dyn Fn() -> RcExpr| {
            lam(
                vec![x.clone()],
                let_(
                    vec![
                        (hit.clone(), open_hit_def("x")),
                        (
                            b.clone(),
                            let_(
                                vec![(r.clone(), app(bif("MAP"), vec![use_hit()]))],
                                var(r.clone()),
                            ),
                        ),
                    ],
                    app(bif("MAP"), vec![var(b.clone())]),
                ),
            )
        };
        let original = build(&|| var(hit.clone()));
        let expected = build(&|| open_hit_def("x"));

        let inlined = inline_pass(&original).unwrap();
        binding::verify(&inlined).unwrap();
        assert_eq!(alpha_norm(inlined), alpha_norm(expected));
    }

    /// eu-oaz72.182: an inlinable that refers to a non-inlinable sibling
    /// `k` must not be copied under a nested let that rebinds `k`, or
    /// re-closing the nested let would bind the copy's `k` to the inner one.
    #[test]
    pub fn test_distribute_does_not_capture_sibling_name() {
        let (hit, k, r, q) = (free("hit?"), free("k"), free("r"), free("q"));
        let hit_def = || {
            inline(
                vec![q.clone()],
                app(bif("EQ"), vec![var(q.clone()), var(k.clone())]),
            )
        };
        let build = |h: RcExpr| {
            let_(
                vec![
                    (k.clone(), num(3)),
                    (hit.clone(), hit_def()),
                    (
                        r.clone(),
                        let_(
                            // The nested let holds an inlinable of its own, so
                            // `distribute` re-opens and re-closes it: that is
                            // what would capture a copied `k`.
                            vec![
                                (k.clone(), num(5)),
                                (free("h"), inline(vec![free("z")], var(free("z")))),
                            ],
                            app(bif("MAP"), vec![h, var(k.clone())]),
                        ),
                    ),
                ],
                var(r.clone()),
            )
        };
        let original = build(var(hit.clone()));
        let inlined = inline_pass(&original).unwrap();
        binding::verify(&inlined).unwrap();
        // The copy is withheld under the nested `k`: still a reference.
        assert_eq!(alpha_norm(inlined), alpha_norm(original));
    }

    /// eu-oaz72.189: blob pre-expansion must not place a copy of a
    /// self-recursive inlinable `n` (whose body still refers to `n` by name)
    /// under a later binding's inner let that binds `n`, as the source path
    /// does not.
    #[test]
    pub fn test_pre_expand_blob_inlines_avoids_capture() {
        let (n, m, b, x, y) = (free("n"), free("m"), free("b"), free("x"), free("y"));
        // n(x): n(x) — self-recursive, so its body keeps `Var::Free(n)`.
        let n_def = inline(vec![x.clone()], app(var(n.clone()), vec![var(x.clone())]));
        // b(y): { n: 5 }.(n(y)) — the inner let binds the name `n`.
        let b_def = |call: RcExpr| {
            inline(
                vec![y.clone()],
                let_(vec![(n.clone(), num(5))], app(call, vec![var(y.clone())])),
            )
        };
        // m(y): n(y) — not under any let, so `n` is expanded into it.
        let m_def = inline(vec![y.clone()], app(var(n.clone()), vec![var(y.clone())]));
        let out = pre_expand_blob_inlines(vec![
            (n.clone(), n_def),
            (m.clone(), m_def.clone()),
            (b.clone(), b_def(var(m.clone()))),
        ])
        .unwrap();
        // `m` is expanded: the reference to `n` becomes `n`'s body.
        assert_ne!(alpha_norm(out[1].1.clone()), alpha_norm(m_def));
        // Under `b`'s inner `n`, the expansion of `m` (which refers to `n`
        // by name) is withheld: `b` is unchanged.
        assert_eq!(
            alpha_norm(out[2].1.clone()),
            alpha_norm(b_def(var(m.clone())))
        );
    }

    /// eu-oaz72.179: pre-expansion copies one open inlinable sibling into
    /// another's body (here under the second lambda's own scope).
    #[test]
    pub fn test_pre_expand_open_inlinable_sibling_shifts_scope() {
        let (x, hit, c, q) = (free("x"), free("hit?"), free("c"), free("q"));
        let c_def = |h: RcExpr| inline(vec![q.clone()], app(bif("MAP"), vec![h, var(q.clone())]));
        let build = |h: &dyn Fn() -> RcExpr| {
            lam(
                vec![x.clone()],
                let_(
                    vec![(hit.clone(), open_hit_def("x")), (c.clone(), c_def(h()))],
                    app(bif("MAP"), vec![var(c.clone())]),
                ),
            )
        };
        let original = build(&|| var(hit.clone()));
        // Both `c`'s binding and the use in the body get the expanded `c`.
        let expected = lam(
            vec![x.clone()],
            let_(
                vec![
                    (hit.clone(), open_hit_def("x")),
                    (c.clone(), c_def(open_hit_def("x"))),
                ],
                app(bif("MAP"), vec![c_def(open_hit_def("x"))]),
            ),
        );

        let inlined = inline_pass(&original).unwrap();
        binding::verify(&inlined).unwrap();
        assert_eq!(alpha_norm(inlined), alpha_norm(expected));
    }

    /// Regression test for eu-5pe9: beta-reducing a destructuring
    /// lambda (one whose body is a `DestructureListLet`) must
    /// correctly adjust scope indices in the replacement when it is
    /// placed inside the nested scope boundary of the Let.
    #[test]
    pub fn test_beta_reduce_destructuring_lambda_with_bound_arg() {
        let f = free("f");
        let p0 = free("__p'0");
        let a = free("a");
        let b = free("b");
        let x = free("x");

        // Destructuring let body: a + b  (simplified as app for test purposes)
        let add_a_b = app(bif("ADD"), vec![var(a.clone()), var(b.clone())]);

        // DestructureListLet: a = HEAD(__p'0), b = HEAD(TAIL(__p'0))
        let destr_let = RcExpr::from(Expr::Let(
            Smid::default(),
            close_let_scope(
                vec![
                    (a.clone(), app(bif("HEAD"), vec![var(p0.clone())])),
                    (
                        b.clone(),
                        app(bif("HEAD"), vec![app(bif("TAIL"), vec![var(p0.clone())])]),
                    ),
                ],
                add_a_b,
            ),
            LetType::DestructureListLet,
        ));

        // f is an inlinable lambda with single param __p'0
        let f_def = inline(vec![p0.clone()], destr_let);

        // x = 99
        let x_val = num(99);

        // f([x, 42]) — note x is a free var that will become a BV
        // after the outer let is closed
        let call = app(var(f.clone()), vec![list(vec![var(x.clone()), num(42)])]);

        // Inner let: let f = ..., x = 99 in f([x, 42])
        let inner = let_(vec![(f.clone(), f_def), (x.clone(), x_val)], call);

        // Verify inline_pass does not panic and produces a
        // binding-valid result
        let result = inline_pass(&inner).expect("inline_pass should not panic");
        binding::verify(&result).expect("result should have valid bindings");
        let _ = (p0, a, b, f, x);
    }

    /// Count `App` nodes anywhere in `expr`.
    fn app_count(expr: &RcExpr) -> usize {
        let mut n = 0;
        count_apps(expr, &mut n);
        n
    }

    fn count_apps(expr: &RcExpr, n: &mut usize) {
        if matches!(&*expr.inner, Expr::App(_, _, _)) {
            *n += 1;
        }
        match &*expr.inner {
            Expr::Let(_, scope, _) => {
                for b in &scope.pattern {
                    count_apps(&b.expr, n);
                }
                count_apps(&scope.body, n);
            }
            Expr::Lam(_, _, scope) => count_apps(&scope.body, n),
            Expr::App(_, f, xs) => {
                count_apps(f, n);
                for x in xs {
                    count_apps(x, n);
                }
            }
            Expr::List(_, xs) | Expr::ArgTuple(_, xs) => {
                for x in xs {
                    count_apps(x, n);
                }
            }
            Expr::Meta(_, e, m) => {
                count_apps(e, n);
                count_apps(m, n);
            }
            _ => {}
        }
    }

    /// Regression test for eu-gua64: an argument that is not trivially
    /// duplicable must be bound once, not copied to every occurrence of
    /// its binder.
    ///
    /// `pick = λ(a, b). GT(a, b)` uses both binders twice over; calling it
    /// with two applications used to substitute each application twice,
    /// so a recursive caller passing its own recursive call cost 2^n.
    /// After the fix the reduced body holds exactly one copy of each
    /// argument, in a `Let` that the two uses share.
    #[test]
    pub fn test_beta_reduce_shares_duplicated_non_atomic_argument() {
        let pick = free("pick");
        let a = free("a");
        let b = free("b");
        let xs = free("xs");

        // λ(a, b). ADD(GT(a, b), GT(b, a)) — each binder used twice.
        let body = app(
            bif("ADD"),
            vec![
                app(bif("GT"), vec![var(a.clone()), var(b.clone())]),
                app(bif("GT"), vec![var(b.clone()), var(a.clone())]),
            ],
        );
        let pick_def = inline(vec![a.clone(), b.clone()], body);

        // pick(HEAD(xs), TAIL(xs)) — two non-atomic arguments.
        let call = app(
            var(pick.clone()),
            vec![
                app(bif("HEAD"), vec![var(xs.clone())]),
                app(bif("TAIL"), vec![var(xs.clone())]),
            ],
        );

        let original = let_(
            vec![(pick.clone(), pick_def), (xs.clone(), list(vec![num(1)]))],
            call,
        );

        let result = inline_pass(&original).expect("inline_pass should not panic");
        binding::verify(&result).expect("result should have valid bindings");

        // Locate the reduced call site: the body of the outer Let.
        let (_, reduced) = open_let_scope_full(match &*result.inner {
            Expr::Let(_, scope, _) => scope,
            other => panic!("expected a Let, got {other:?}"),
        });

        // It must be a Let sharing the arguments, not a bare App.
        let (bindings, inner_body) = match &*reduced.inner {
            Expr::Let(_, scope, _) => open_let_scope_full(scope),
            other => panic!(
                "expected the reduced call site to be wrapped in a sharing Let, got {other:?}"
            ),
        };
        assert_eq!(
            bindings.len(),
            2,
            "both duplicated arguments should be bound once each"
        );

        // The shared bindings hold the two argument applications (HEAD,
        // TAIL); the body holds ADD plus the two GTs. Five `App` nodes in
        // total — seven would mean both arguments were copied.
        assert_eq!(
            app_count(&reduced),
            5,
            "arguments were copied rather than shared: {reduced:?}"
        );
        assert_eq!(app_count(&inner_body), 3);
    }

    /// eu-gua64 boundary: an argument that *is* trivially duplicable, or
    /// whose binder is used at most once, must still be substituted
    /// directly — the sharing `Let` is a cost, not a default.
    #[test]
    pub fn test_beta_reduce_does_not_share_duplicable_or_single_use_arguments() {
        let f = free("f");
        let g = free("g");
        let a = free("a");
        let b = free("b");
        let xs = free("xs");

        // λ(a). ADD(a, a) applied to a *variable* — duplicable, no Let.
        let dup_atomic = let_(
            vec![
                (
                    f.clone(),
                    inline(
                        vec![a.clone()],
                        app(bif("ADD"), vec![var(a.clone()), var(a.clone())]),
                    ),
                ),
                (xs.clone(), num(3)),
            ],
            app(var(f.clone()), vec![var(xs.clone())]),
        );
        let reduced = inline_pass(&dup_atomic).expect("inline_pass should not panic");
        binding::verify(&reduced).expect("result should have valid bindings");
        let (_, site) = open_let_scope_full(match &*reduced.inner {
            Expr::Let(_, scope, _) => scope,
            other => panic!("expected a Let, got {other:?}"),
        });
        assert!(
            matches!(&*site.inner, Expr::App(_, _, _)),
            "a duplicable (variable) argument must not be let-bound: {site:?}"
        );

        // λ(b). NOT(b) applied to an application — used once, no Let.
        let single_use = let_(
            vec![
                (
                    g.clone(),
                    inline(vec![b.clone()], app(bif("NOT"), vec![var(b.clone())])),
                ),
                (xs.clone(), list(vec![num(1)])),
            ],
            app(
                var(g.clone()),
                vec![app(bif("HEAD"), vec![var(xs.clone())])],
            ),
        );
        let reduced = inline_pass(&single_use).expect("inline_pass should not panic");
        binding::verify(&reduced).expect("result should have valid bindings");
        let (_, site) = open_let_scope_full(match &*reduced.inner {
            Expr::Let(_, scope, _) => scope,
            other => panic!("expected a Let, got {other:?}"),
        });
        assert!(
            matches!(&*site.inner, Expr::App(_, _, _)),
            "a single-use argument must not be let-bound: {site:?}"
        );
    }

    /// Inline-pass `let k = λ(a). λ(y). ADD(a, y) in k(arg)` and return the
    /// reduced call site (the body of the outer let).
    fn reduce_once_under_lambda(arg: RcExpr) -> RcExpr {
        let k = free("k");
        let a = free("a");
        let y = free("y");
        let xs = free("xs");

        // `a` occurs once, but under the inner lambda: it is entered once
        // per application of `λ(y)`.
        let k_def = inline(
            vec![a.clone()],
            lam(
                vec![y.clone()],
                app(bif("ADD"), vec![var(a.clone()), var(y.clone())]),
            ),
        );
        let original = let_(
            vec![(k.clone(), k_def), (xs.clone(), list(vec![num(1)]))],
            app(var(k.clone()), vec![arg]),
        );
        let result = inline_pass(&original).expect("inline_pass should not panic");
        binding::verify(&result).expect("result should have valid bindings");
        let (_, site) = open_let_scope_full(match &*result.inner {
            Expr::Let(_, scope, _) => scope,
            other => panic!("expected a Let, got {other:?}"),
        });
        site
    }

    /// eu-w2oi8: a binder occurring once *under a lambda* is evaluated once
    /// per application of that lambda, so a non-duplicable argument must be
    /// bound once outside it rather than substituted into it.
    #[test]
    pub fn test_beta_reduce_shares_argument_used_once_under_lambda() {
        let xs = free("xs");
        let site = reduce_once_under_lambda(app(bif("HEAD"), vec![var(xs)]));
        let (bindings, body) = match &*site.inner {
            Expr::Let(_, scope, _) => open_let_scope_full(scope),
            other => {
                panic!("an argument used once under a lambda must be let-bound, got {other:?}")
            }
        };
        assert_eq!(bindings.len(), 1, "the argument should be bound once");
        assert!(
            matches!(&*body.inner, Expr::Lam(..)),
            "the sharing let should wrap the inner lambda: {body:?}"
        );
        assert_eq!(
            app_count(&body),
            1,
            "the argument was copied into the lambda: {body:?}"
        );
    }

    /// eu-w2oi8 boundary: under a lambda, a variable (duplicable) or a
    /// lambda value (no evaluation work) is still substituted directly.
    #[test]
    pub fn test_beta_reduce_substitutes_cheap_argument_used_once_under_lambda() {
        let xs = free("xs");
        let z = free("z");

        let site = reduce_once_under_lambda(var(xs));
        assert!(
            matches!(&*site.inner, Expr::Lam(..)),
            "a variable argument must not be let-bound: {site:?}"
        );

        let site = reduce_once_under_lambda(lam(vec![z.clone()], var(z)));
        assert!(
            matches!(&*site.inner, Expr::Lam(..)),
            "a lambda argument must not be let-bound: {site:?}"
        );
    }

    /// The occurrence analysis reports a lambda-nested occurrence, and
    /// does not count a let binding as a lambda.
    #[test]
    pub fn test_free_var_occurrences_in_lam() {
        let a = free("a");
        let b = free("b");
        let c = free("c");
        let y = free("y");
        let t = free("t");

        let expr = app(
            bif("ADD"),
            vec![
                lam(vec![y.clone()], var(a.clone())),
                let_(vec![(t.clone(), var(b.clone()))], var(t.clone())),
                var(c.clone()),
                var(c.clone()),
            ],
        );
        let occs = free_var_occurrences(&expr);
        assert_eq!(
            occs["a"],
            Occ {
                count: 1,
                in_lam: true
            }
        );
        assert_eq!(
            occs["b"],
            Occ {
                count: 1,
                in_lam: false
            }
        );
        assert_eq!(
            occs["c"],
            Occ {
                count: 2,
                in_lam: false
            }
        );
    }

    /// eu-gua64: the sharing `Let` must preserve the call-site Smid on the
    /// reduced application, so a diagnostic still blames the user's call
    /// site rather than the callee's body (eu-1tkk.7 / eu-og3u6).
    #[test]
    pub fn test_beta_reduce_sharing_let_keeps_call_site_smid() {
        let h = free("h");
        let a = free("a");
        let xs = free("xs");

        let call_smid = Smid::fake(4242);

        let h_def = inline(
            vec![a.clone()],
            app(bif("ADD"), vec![var(a.clone()), var(a.clone())]),
        );

        let call = RcExpr::from(Expr::App(
            call_smid,
            var(h.clone()),
            vec![app(bif("HEAD"), vec![var(xs.clone())])],
        ));

        let original = let_(
            vec![(h.clone(), h_def), (xs.clone(), list(vec![num(1)]))],
            call,
        );

        let result = inline_pass(&original).expect("inline_pass should not panic");
        binding::verify(&result).expect("result should have valid bindings");

        let (_, site) = open_let_scope_full(match &*result.inner {
            Expr::Let(_, scope, _) => scope,
            other => panic!("expected a Let, got {other:?}"),
        });

        // The sharing Let carries the call site...
        let (_, inner_body) = match &*site.inner {
            Expr::Let(s, scope, _) => {
                assert_eq!(*s, call_smid, "sharing Let lost the call-site Smid");
                open_let_scope_full(scope)
            }
            other => panic!("expected a sharing Let, got {other:?}"),
        };

        // ...and so does the application it wraps, which is what the STG
        // compiler turns into the `Ann` a diagnostic reads.
        match &*inner_body.inner {
            Expr::App(s, _, _) => {
                assert_eq!(*s, call_smid, "reduced application lost the call-site Smid")
            }
            other => panic!("expected an App under the sharing Let, got {other:?}"),
        }
    }

    /// eu-oaz72.34: the curried shape catenation produces,
    /// `f(22)(23)` for a closed two-parameter combinator, is reduced as if
    /// it were the saturated `f(22, 23)`.
    #[test]
    pub fn test_curried_closed_combinator_is_reduced() {
        let f = free("f");
        let x = free("x");
        let y = free("y");
        let combinator = inline(vec![x.clone(), y.clone()], var(y.clone()));

        let original = let_(
            vec![(f.clone(), combinator.clone())],
            app(app(var(f.clone()), vec![num(22)]), vec![num(23)]),
        );
        let expected = let_(vec![(f, combinator)], num(23));

        assert_eq!(inline_pass(&original).unwrap(), expected);
    }

    /// Too few arguments overall, or a combinator whose body is not closed
    /// (here it calls a free `g`, as a recursive combinator calls itself),
    /// leave the curried application alone.
    #[test]
    pub fn test_curried_application_left_when_unsaturated_or_not_closed() {
        let g = free("g");
        let x = free("x");
        let y = free("y");
        let z = free("z");

        let closed = inline(vec![x.clone(), y.clone(), z.clone()], var(y.clone()));
        let unsaturated = app(app(closed, vec![num(1)]), vec![num(2)]);
        assert!(saturate_curried_inline(&unsaturated).is_none());

        let open = inline(
            vec![x.clone(), y.clone()],
            app(var(g), vec![var(x), var(y)]),
        );
        let curried = app(app(open, vec![num(1)]), vec![num(2)]);
        assert!(saturate_curried_inline(&curried).is_none());
    }
}
