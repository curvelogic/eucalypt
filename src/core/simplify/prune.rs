//! Dead code elimination by a mark and sweep process tracing
//! references around the expression.
//!
//! Includes block-level DCE: for `DefaultBlockLet` bindings that are
//! only accessed via static `Lookup` patterns (`ns.member`), inner
//! members that are never looked up are eliminated from the Block body.
use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::binding::{BoundVar, Scope, Var};
use crate::core::demand::{Cardinality, Demand};
use crate::core::expr::*;
use std::cell::Cell;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// Prune definitions from all let bindings that are unused.
///
/// Also performs block-level DCE: for `DefaultBlockLet` bindings that
/// are only accessed via static `Lookup` patterns, unreferenced
/// members are eliminated from the Block body.
pub fn prune(expr: &RcExpr) -> RcExpr {
    prune_keeping(expr, &|_| false)
}

/// Prune as [`prune`] does, but remove no definition whose value's location
/// `keep` accepts, whether or not anything uses it.
pub fn prune_keeping(expr: &RcExpr, keep: &dyn Fn(Smid) -> bool) -> RcExpr {
    let markable_expression = RcMarkExpr::from(expr);
    mark_kept(&markable_expression, keep);
    let mut tracker = ScopeTracker::default();
    tracker.mark_used(&markable_expression);
    tracker.blank_unseen(&markable_expression)
}

/// Mark each definition whose value's location `keep` accepts as used, and
/// each around it as holding something used. Returns whether there are any.
///
/// This is done before anything else is marked, so that whether a definition is
/// kept does not depend on what uses those around it, or when that is found.
fn mark_kept(expr: &RcMarkExpr, keep: &dyn Fn(Smid) -> bool) -> bool {
    let mut found = false;
    if let Expr::Let(_, scope, _) = &*expr.inner {
        for b in &scope.pattern {
            if keep(b.expr.inner.smid()) {
                b.expr.mark();
                found = true;
            }
        }
    }
    expr.inner.each_child(|e| found |= mark_kept(e, keep));
    if found {
        expr.mark_soft();
    }
    found
}

#[derive(Copy, Clone, PartialEq, Eq, Debug, Default)]
pub enum SeenState {
    /// A node not yet seen or explored
    #[default]
    Unseen,
    /// A node in the expression that has been traced to from a marked node
    Seen,
    /// A node which has not been seen directly but contains seen
    /// nodes (and therefore not a candidate for removal)
    SoftSeen,
    /// A node that is seen and considered fully explored so all
    /// internal propagations have been done
    Traversed,
}

/// Tracking data to keep track of which bindings are used and which
/// vars have been followed.
#[derive(Default, Debug)]
pub struct Tracker {
    seen: Cell<SeenState>,
    /// Number of times this binding has been referenced.
    ///
    /// Used by Phase 3 of W9 to annotate single-use bindings with
    /// `Cardinality::AtMostOnce`.
    use_count: Cell<u32>,
}

impl Clone for Tracker {
    fn clone(&self) -> Self {
        Tracker {
            seen: self.seen.clone(),
            use_count: self.use_count.clone(),
        }
    }
}

impl Tracker {
    pub fn seen(&self) -> SeenState {
        self.seen.get()
    }

    /// Returns the number of times this binding was referenced during traversal.
    pub fn use_count(&self) -> u32 {
        self.use_count.get()
    }

    /// Increment the use counter and return the new count.
    fn increment_use(&self) -> u32 {
        let c = self.use_count.get() + 1;
        self.use_count.set(c);
        c
    }
}

/// A fat pointer that stores a mark to record whether an expression
/// is referenced.
pub type RcMarkExpr = RcFatExpr<Tracker>;

/// The Expression type linked together with mark pointers.
pub type MarkExpr = Expr<RcMarkExpr>;

impl From<&RcExpr> for RcMarkExpr {
    fn from(expr: &RcExpr) -> RcMarkExpr {
        RcMarkExpr {
            inner: Rc::new(expr.inner.map_children(From::from)),
            data: Tracker::default(),
        }
    }
}

impl From<&RcMarkExpr> for RcExpr {
    fn from(marked_expr: &RcMarkExpr) -> RcExpr {
        RcExpr {
            inner: Rc::new(marked_expr.inner.map_children(From::from)),
        }
    }
}

impl RcMarkExpr {
    /// Mark this as used, returning whether that is news.
    pub fn mark(&self) -> bool {
        let old = self.data.seen.get();
        if matches!(old, SeenState::Unseen | SeenState::SoftSeen) {
            self.data.seen.set(SeenState::Seen);
            true
        } else {
            false
        }
    }

    pub fn mark_soft(&self) -> bool {
        let old = self.data.seen.get();
        if old == SeenState::Unseen {
            self.data.seen.set(SeenState::SoftSeen);
            true
        } else {
            false
        }
    }

    pub fn state(&self) -> SeenState {
        self.data.seen()
    }

    pub fn set_traversed(&self) {
        self.data.seen.set(SeenState::Traversed);
    }

    pub fn unseen(&self) -> bool {
        self.data.seen() == SeenState::Unseen
    }
}

/// Identity key for a binding's value node, used to track block
/// access patterns across the mark phase. Uses raw pointer from
/// `Rc::as_ptr` — valid for the lifetime of the `RcMarkExpr` tree.
type BindingId = *const Expr<RcMarkExpr>;

/// Tracks static-only access patterns for `DefaultBlockLet` bindings.
///
/// During the mark phase, identifies bindings whose value is a
/// `DefaultBlockLet` and records whether they are accessed only via
/// static `Lookup` patterns. For static-only bindings, records which
/// member names are accessed so that `blank_unseen` can filter the
/// Block body.
#[derive(Debug, Default)]
struct BlockAccessTracker {
    /// Binding values that are `DefaultBlockLet` and (so far) have
    /// only static (Lookup) access. Disqualified on bare Var reference.
    candidates: HashSet<BindingId>,
    /// Bindings that have been disqualified — prevents re-registration
    /// on subsequent traversal passes.
    disqualified: HashSet<BindingId>,
    /// For candidate bindings: which member names are accessed.
    accessed: HashMap<BindingId, HashSet<String>>,
}

impl BlockAccessTracker {
    /// Register a binding as a `DefaultBlockLet` candidate for block-level DCE.
    /// Does nothing if the binding was previously disqualified.
    fn register(&mut self, id: BindingId) {
        if !self.disqualified.contains(&id) {
            self.candidates.insert(id);
        }
    }

    /// Record a static member access (`ns.member`) for a candidate binding.
    fn record_access(&mut self, id: BindingId, member: String) {
        self.accessed.entry(id).or_default().insert(member);
    }

    /// Disqualify a binding from block-level DCE (dynamic/escape access).
    fn disqualify(&mut self, id: BindingId) {
        self.candidates.remove(&id);
        self.disqualified.insert(id);
    }

    /// Check whether a binding is eligible for block-level DCE.
    fn is_candidate(&self, id: BindingId) -> bool {
        self.candidates.contains(&id)
    }

    /// Get the set of accessed members for a candidate binding.
    fn accessed_members(&self, id: BindingId) -> Option<&HashSet<String>> {
        if self.candidates.contains(&id) {
            self.accessed.get(&id)
        } else {
            None
        }
    }
}

/// A scope the traversal is inside.
struct ScopeFrame<'expr> {
    /// The let or lambda whose scope it is
    expr: &'expr RcMarkExpr,
    /// The bindings of a let found to be used since it was entered, by
    /// position, whose values have still to be traversed
    pending: Vec<usize>,
}

/// Finds what is used in one traversal.
///
/// The value of a binding can refer only to that binding's own let and those
/// around it. So when a let's body has been traversed, and then the value of
/// each binding found to be used, until no more are found, nothing further
/// inside that let can turn out to be used, and the traversal never comes back
/// to it. A node is visited at most twice: when looking in an unused value for
/// a definition to keep, and again if that value proves to be used after all.
#[derive(Default)]
struct ScopeTracker<'expr> {
    /// The scopes around the current node, innermost last
    scopes: Vec<ScopeFrame<'expr>>,
    /// Whether the current node is in a value that is used
    reachable: bool,
    block_tracker: BlockAccessTracker,
    /// Number of nodes visited, counting again each time: the measure of the
    /// work of marking.
    visits: usize,
}

impl<'expr> ScopeTracker<'expr> {
    /// Mark what the program `expr` uses.
    pub fn mark_used(&mut self, expr: &'expr RcMarkExpr) {
        Self::mark_body(expr);
        self.traverse(expr);
    }

    fn enter(&mut self, expr: &'expr RcMarkExpr) {
        self.scopes.push(ScopeFrame {
            expr,
            pending: Vec::new(),
        });
    }

    fn exit(&mut self) {
        self.scopes.pop();
    }

    /// The scope a variable is bound in.
    fn frame_of(&mut self, bound_var: &BoundVar) -> &mut ScopeFrame<'expr> {
        let index = self.scopes.len() - 1 - bound_var.scope as usize;
        &mut self.scopes[index]
    }

    /// Mark the binding a variable refers to as used, if it is a let's,
    /// returning what identifies it.
    fn use_binding(&mut self, bound_var: &BoundVar) -> Option<BindingId> {
        let frame = self.frame_of(bound_var);
        let Expr::Let(_, scope, _) = &*frame.expr.inner else {
            return None;
        };
        let binder = bound_var.binder as usize;
        let value = &scope.pattern[binder].expr;
        value.data.increment_use();
        if value.mark() {
            frame.pending.push(binder);
        }
        Some(Rc::as_ptr(&value.inner))
    }

    /// Mark the innermost let body as Seen so we traverse from there.
    ///
    /// When descending through Meta nodes, also mark the metadata
    /// child (`m`) as Seen.  Unit-level metadata may contain anonymous
    /// block declarations whose Let bindings reference their own
    /// variables (e.g. `{ b: 2 }` desugars to `let b = 2 in { b: b }`).
    /// If the metadata is not marked, these variables are unreachable
    /// during traversal and the prune pass incorrectly eliminates them.
    fn mark_body(expr: &'expr RcMarkExpr) {
        match &*expr.inner {
            Expr::Let(_, scope, _) => Self::mark_body(&scope.body),
            Expr::Meta(_, e, m) => {
                m.mark();
                Self::mark_body(e);
            }
            _ => {
                expr.mark();
            }
        }
    }

    /// Encounter a variable via a bare reference (not through Lookup).
    ///
    /// If we are in a reachable region, mark the binding it refers to as used,
    /// and disqualify it from block-level DCE, since a bare reference means the
    /// entire block value escapes.
    fn encounter(&mut self, bound_var: &BoundVar) {
        if self.reachable {
            if let Some(id) = self.use_binding(bound_var) {
                self.block_tracker.disqualify(id);
            }
        }
    }

    /// Encounter a variable via a static Lookup (`ns.member`).
    ///
    /// Marks the binding as reachable (like `encounter`) but records
    /// the member access for block-level DCE instead of disqualifying.
    fn encounter_lookup(&mut self, bound_var: &BoundVar, member: &str) {
        if self.reachable {
            if let Some(id) = self.use_binding(bound_var) {
                if self.block_tracker.is_candidate(id) {
                    self.block_tracker.record_access(id, member.to_owned());
                }
            }
        }
    }

    /// Mark the entries an import brings into the `types:` block of the
    /// metadata `meta`.
    ///
    /// The type checker reads them as aliases wherever a type string names
    /// one, which is no reference to the binding, so they look unused here.
    /// Only strings are kept: they have nothing else to keep alive.
    fn keep_type_aliases(&mut self, meta: &RcMarkExpr) {
        fn is_string(expr: &RcMarkExpr) -> bool {
            match &*expr.inner {
                Expr::Meta(_, e, _) => is_string(e),
                Expr::Literal(_, Primitive::Str(_) | Primitive::TypeData(_)) => true,
                _ => false,
            }
        }
        let Expr::Block(_, block) = &*meta.inner else {
            return;
        };
        let mut types = block.get("types");
        while let Some(expr) = types {
            types = match &*expr.inner {
                Expr::Let(_, scope, _) => {
                    for b in &scope.pattern {
                        if is_string(&b.expr) {
                            b.expr.mark();
                        }
                    }
                    Some(&scope.body)
                }
                Expr::Meta(_, e, _) => Some(e),
                _ => None,
            };
        }
    }

    /// Mark a let as holding something used, if its `binding` is, so that it
    /// is not blanked. Nothing else in it is used on that account.
    fn soft_depend(binding: &RcMarkExpr, containing_let: &RcMarkExpr) {
        if !binding.unseen() {
            containing_let.mark_soft();
        }
    }

    /// Traverse a let in a value that is not itself known to be used.
    fn traverse_unused_let(&mut self, expr: &'expr RcMarkExpr, scope: &'expr LetScope<RcMarkExpr>) {
        self.enter(expr);
        self.traverse(&scope.body);
        self.traverse_pending(scope);
        for b in &scope.pattern {
            // This traverses a value to keep, and looks for any inside the
            // others. Those can use a binding of this let.
            self.traverse(&b.expr);
            self.traverse_pending(scope);
        }
        self.exit();
        for b in &scope.pattern {
            Self::soft_depend(&b.expr, expr);
        }
    }

    /// Traverse the values of the bindings found to be used in `scope`, the
    /// innermost, and of those that they use in turn.
    fn traverse_pending(&mut self, scope: &'expr LetScope<RcMarkExpr>) {
        while let Some(binder) = self.scopes.last_mut().and_then(|f| f.pending.pop()) {
            self.traverse(&scope.pattern[binder].expr);
        }
    }

    fn traverse(&mut self, expr: &'expr RcMarkExpr) {
        self.visits += 1;
        if expr.state() == SeenState::Traversed {
            return;
        }

        // check and record whether we're entering a reachable region
        let at_reachable_boundary = !self.reachable && expr.state() == SeenState::Seen;
        if at_reachable_boundary {
            self.reachable = true;
        }

        match &*expr.inner {
            Expr::Var(_, Var::Bound(bound_var)) => {
                self.encounter(bound_var);
            }
            Expr::Let(_, scope, _) => {
                // Register DefaultBlockLet bindings as candidates
                // for block-level DCE
                for b in &scope.pattern {
                    if b.expr.inner.is_default_let() {
                        let id: BindingId = Rc::as_ptr(&b.expr.inner);
                        self.block_tracker.register(id);
                    }
                }
                if self.reachable {
                    self.enter(expr);
                    for b in &scope.pattern {
                        Self::soft_depend(&b.expr, expr);
                        self.traverse(&b.expr);
                    }
                    self.traverse(&scope.body);
                    self.exit();
                } else {
                    self.traverse_unused_let(expr, scope);
                }
            }
            Expr::Lam(_, _, scope) => {
                self.enter(expr);
                self.traverse(&scope.body);
                self.exit();
            }
            Expr::Lookup(_, e, member, fb) => {
                // Check for static access pattern: Lookup(Var(Bound(bv)), member, ...)
                if let Expr::Var(_, Var::Bound(bound_var)) = &*e.inner {
                    self.encounter_lookup(bound_var, member);
                    // For fallbacks that reference the SAME binding as the
                    // target, treat as a static lookup rather than an escape.
                    // This handles dynamise-generated patterns:
                    //   Lookup(target, key, Some(Var(Bound(target))))
                    if let Some(fallback) = fb {
                        if let Expr::Var(_, Var::Bound(fb_var)) = &*fallback.inner {
                            if fb_var.scope == bound_var.scope && fb_var.binder == bound_var.binder
                            {
                                // Same binding — not an escape, just a lookup fallback
                                self.encounter_lookup(fb_var, member);
                            } else {
                                self.traverse(fallback);
                            }
                        } else {
                            self.traverse(fallback);
                        }
                    }
                } else {
                    self.traverse(e);
                    if let Some(fallback) = fb {
                        self.traverse(fallback);
                    }
                }
            }
            Expr::Meta(_, e, m) => {
                if self.reachable || m.state() == SeenState::Seen {
                    self.keep_type_aliases(m);
                }
                self.traverse(e);
                self.traverse(m);
            }
            _ => expr.inner.each_child(|e| self.traverse(e)),
        }

        if at_reachable_boundary {
            expr.set_traversed();
            self.reachable = false;
        }
    }

    /// Compute the demand annotation for a binding after the mark phase.
    ///
    /// All core bindings live in recursive scopes, so syntactic reference
    /// counting cannot soundly determine cardinality: a binding referenced
    /// once may be evaluated many times through recursion.  We therefore
    /// only emit `Multi` (informational) or `Unknown` (default).
    ///
    /// `AtMostOnce` is NOT emitted here — it is only set by the STG
    /// compiler for genuinely single-use synthetic bindings (IF branches,
    /// intermediate results) where the compiler has semantic knowledge
    /// that the binding is non-recursive.
    fn demand_from_use_count(use_count: u32) -> Demand {
        match use_count {
            0 => Demand::default(),
            _ => Demand {
                cardinality: Cardinality::Multi,
                ..Default::default()
            },
        }
    }

    pub fn blank_unseen(&self, expr: &RcMarkExpr) -> RcExpr {
        RcExpr::from(match &*expr.inner {
            Expr::Let(s, scope, t) => Expr::Let(
                *s,
                Scope {
                    pattern: scope
                        .pattern
                        .iter()
                        .map(|b| {
                            if b.expr.unseen() {
                                CoreBinding::new(b.name.clone(), RcExpr::from(Expr::ErrEliminated))
                            } else {
                                // Compute demand from usage count (W9 Phase 3).
                                let use_count = b.expr.data.use_count();
                                let demand = Self::demand_from_use_count(use_count);
                                let id: BindingId = Rc::as_ptr(&b.expr.inner);
                                if let Some(members) = self.block_tracker.accessed_members(id) {
                                    CoreBinding::with_demand(
                                        b.name.clone(),
                                        self.blank_default_block_let(&b.expr, members),
                                        demand,
                                    )
                                } else {
                                    CoreBinding::with_demand(
                                        b.name.clone(),
                                        self.blank_unseen(&b.expr),
                                        demand,
                                    )
                                }
                            }
                        })
                        .collect(),
                    body: self.blank_unseen(&scope.body),
                },
                *t,
            ),
            _ => expr.inner.map_children(|e| self.blank_unseen(e)),
        })
    }

    /// Blank a `DefaultBlockLet` binding, filtering its Block body to
    /// retain only the members that were accessed via static Lookup.
    ///
    /// Inner bindings are left intact — they may include values for
    /// the eliminated members but this is harmless (they become dead
    /// code that the compiler can skip or a future prune pass can
    /// eliminate).
    fn blank_default_block_let(
        &self,
        expr: &RcMarkExpr,
        accessed_members: &HashSet<String>,
    ) -> RcExpr {
        match &*expr.inner {
            Expr::Let(s, scope, LetType::DefaultBlockLet) => {
                // Convert inner bindings normally
                let new_bindings: Vec<CoreBinding<RcExpr>> = scope
                    .pattern
                    .iter()
                    .map(|b| {
                        if b.expr.unseen() {
                            CoreBinding::new(b.name.clone(), RcExpr::from(Expr::ErrEliminated))
                        } else {
                            let use_count = b.expr.data.use_count();
                            let demand = Self::demand_from_use_count(use_count);
                            CoreBinding::with_demand(
                                b.name.clone(),
                                self.blank_unseen(&b.expr),
                                demand,
                            )
                        }
                    })
                    .collect();

                // Filter the Block body to retain only accessed members
                let new_body = match &*scope.body.inner {
                    Expr::Block(bs, block_map) => {
                        let filtered: BlockMap<RcExpr> = block_map
                            .iter()
                            .filter(|(k, _)| accessed_members.contains(k.as_str()))
                            .map(|(k, v)| (k.clone(), self.blank_unseen(v)))
                            .collect();
                        RcExpr::from(Expr::Block(*bs, filtered))
                    }
                    _ => self.blank_unseen(&scope.body),
                };

                RcExpr::from(Expr::Let(
                    *s,
                    Scope {
                        pattern: new_bindings,
                        body: new_body,
                    },
                    LetType::DefaultBlockLet,
                ))
            }
            // If wrapped in Meta, look through it
            Expr::Meta(s, e, m) => {
                let new_e = self.blank_default_block_let(e, accessed_members);
                let new_m = self.blank_unseen(m);
                RcExpr::from(Expr::Meta(*s, new_e, new_m))
            }
            _ => self.blank_unseen(expr),
        }
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::core::expr::acore::*;
    use crate::core::expr::RcExpr;

    /// Reset all `CoreBinding::demand` fields in `expr` to `Demand::default()`.
    ///
    /// Used in structural-equality tests that only care about which bindings
    /// are pruned (ErrEliminated), not about the demand annotations that the
    /// prune pass now computes.  Demand correctness is validated separately.
    fn strip_demands(expr: &RcExpr) -> RcExpr {
        match &*expr.inner {
            Expr::Let(s, scope, t) => {
                let new_pattern = scope
                    .pattern
                    .iter()
                    .map(|b| CoreBinding {
                        name: b.name.clone(),
                        expr: strip_demands(&b.expr),
                        demand: Demand::default(),
                        signature: None,
                    })
                    .collect();
                let new_body = strip_demands(&scope.body);
                RcExpr::from(Expr::Let(
                    *s,
                    Scope {
                        pattern: new_pattern,
                        body: new_body,
                    },
                    *t,
                ))
            }
            Expr::Meta(s, inner, meta) => {
                RcExpr::from(Expr::Meta(*s, strip_demands(inner), strip_demands(meta)))
            }
            // All other variants: no bindings to strip
            _ => expr.clone(),
        }
    }

    #[test]
    pub fn test_simple() {
        let x = free("x");
        let y = free("y");

        let simple = let_(
            vec![(x.clone(), num(1)), (y.clone(), num(2))],
            var(x.clone()),
        );

        let expected = let_(
            vec![(x.clone(), num(1)), (y, RcExpr::from(Expr::ErrEliminated))],
            var(x),
        );

        assert_eq!(strip_demands(&prune(&simple)), expected)
    }

    #[test]
    pub fn test_nested() {
        let x = free("x");
        let y = free("y");
        let z = free("z");
        let v = free("v");

        let nested = let_(
            vec![(x.clone(), num(1)), (y.clone(), num(2))],
            let_(
                vec![(z.clone(), num(3)), (v.clone(), num(4))],
                var(x.clone()),
            ),
        );

        let expected = let_(
            vec![(x.clone(), num(1)), (y, RcExpr::from(Expr::ErrEliminated))],
            let_(
                vec![
                    (z, RcExpr::from(Expr::ErrEliminated)),
                    (v, RcExpr::from(Expr::ErrEliminated)),
                ],
                var(x),
            ),
        );

        assert_eq!(strip_demands(&prune(&nested)), expected)
    }

    #[test]
    pub fn test_use_in_expr() {
        let a = free("a");
        let b = free("b");
        let c = free("c");

        let expr = let_(
            vec![
                (a.clone(), num(1)),
                (b.clone(), num(2)),
                (c.clone(), sym("BOMB")),
            ],
            app(bif("BLAH"), vec![var(a.clone()), var(b.clone())]),
        );

        let expected = let_(
            vec![
                (a.clone(), num(1)),
                (b.clone(), num(2)),
                (c, RcExpr::from(Expr::ErrEliminated)),
            ],
            app(bif("BLAH"), vec![var(a), var(b)]),
        );

        assert_eq!(strip_demands(&prune(&expr)), expected)
    }

    #[test]
    pub fn test_prune_in_nested() {
        let a = free("a");
        let b = free("b");
        let d = free("d");
        let e = free("e");

        let expr = let_(
            vec![
                (
                    a.clone(),
                    let_(
                        vec![(d.clone(), sym("BOMB")), (e.clone(), num(2))],
                        var(e.clone()),
                    ),
                ),
                (b.clone(), sym("BOMB")),
            ],
            var(a.clone()),
        );

        let expected = let_(
            vec![
                (
                    a.clone(),
                    let_(
                        vec![(d, RcExpr::from(Expr::ErrEliminated)), (e.clone(), num(2))],
                        var(e),
                    ),
                ),
                (b, RcExpr::from(Expr::ErrEliminated)),
            ],
            var(a),
        );

        assert_eq!(strip_demands(&prune(&expr)), expected)
    }

    // Block-level DCE tests

    #[test]
    pub fn test_static_only_access_filters_block_body() {
        // ns is only accessed via ns.used — block body should be
        // filtered to remove "unused" entry. Inner bindings are left
        // intact (a subsequent compress pass handles cleanup).
        let used = free("used");
        let unused = free("unused");
        let ns = free("ns");
        let result = free("result");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(used.clone(), num(42)), (unused.clone(), num(99))]),
                ),
                (result.clone(), lookup(var(ns.clone()), "used", None)),
            ],
            var(result.clone()),
        );

        let pruned = prune(&expr);

        // Verify the block body is filtered (only "used" member)
        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let ns_val = &scope.pattern[0].expr;
                match &*ns_val.inner {
                    Expr::Let(_, inner_scope, LetType::DefaultBlockLet) => {
                        // Block body should only contain "used"
                        match &*inner_scope.body.inner {
                            Expr::Block(_, block_map) => {
                                assert_eq!(block_map.len(), 1);
                                assert!(block_map.get("used").is_some());
                                assert!(block_map.get("unused").is_none());
                            }
                            other => panic!("expected Block body, got: {other:?}"),
                        }
                    }
                    other => panic!("expected DefaultBlockLet, got: {other:?}"),
                }
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    #[test]
    pub fn test_dynamic_access_preserves_all_members() {
        // ns escapes via application — all members must be preserved
        let a = free("a");
        let b = free("b");
        let ns = free("ns");
        let result = free("result");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(a.clone(), num(1)), (b.clone(), num(2))]),
                ),
                (result.clone(), app(bif("F"), vec![var(ns.clone())])),
            ],
            var(result.clone()),
        );

        let pruned = prune(&expr);
        // All members preserved (dynamic access), result used
        assert_eq!(strip_demands(&pruned), strip_demands(&expr));
    }

    #[test]
    pub fn test_mixed_access_preserves_all_members() {
        // ns is accessed both via lookup AND bare var — must preserve all
        let a = free("a");
        let b = free("b");
        let ns = free("ns");
        let x = free("x");
        let y = free("y");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(a.clone(), num(1)), (b.clone(), num(2))]),
                ),
                (x.clone(), lookup(var(ns.clone()), "a", None)),
                (y.clone(), var(ns.clone())),
            ],
            app(bif("ADD"), vec![var(x.clone()), var(y.clone())]),
        );

        let pruned = prune(&expr);
        assert_eq!(strip_demands(&pruned), strip_demands(&expr));
    }

    #[test]
    pub fn test_multiple_lookups_keep_accessed_members() {
        // Only "a" and "c" are looked up — "b" entry removed from
        // Block body. Inner bindings are left intact.
        let a = free("a");
        let b = free("b");
        let c = free("c");
        let ns = free("ns");
        let x = free("x");
        let y = free("y");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![
                        (a.clone(), num(1)),
                        (b.clone(), num(2)),
                        (c.clone(), num(3)),
                    ]),
                ),
                (x.clone(), lookup(var(ns.clone()), "a", None)),
                (y.clone(), lookup(var(ns.clone()), "c", None)),
            ],
            app(bif("ADD"), vec![var(x.clone()), var(y.clone())]),
        );

        let pruned = prune(&expr);

        // Verify block body has only "a" and "c"
        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let ns_val = &scope.pattern[0].expr;
                match &*ns_val.inner {
                    Expr::Let(_, inner_scope, LetType::DefaultBlockLet) => {
                        // Block body should contain "a" and "c" only
                        match &*inner_scope.body.inner {
                            Expr::Block(_, block_map) => {
                                assert_eq!(block_map.len(), 2);
                                assert!(block_map.get("a").is_some());
                                assert!(block_map.get("c").is_some());
                                assert!(block_map.get("b").is_none());
                            }
                            other => panic!("expected Block body, got: {other:?}"),
                        }
                    }
                    other => panic!("expected DefaultBlockLet, got: {other:?}"),
                }
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    #[test]
    pub fn test_dynamise_fallback_allows_block_dce() {
        // Simulates the dynamise pattern:
        //   ns = DefaultBlockLet { used: 42, unused: 99 }
        //   result = Lookup(Var(ns), "used", Some(Var(ns)))
        //
        // The fallback Var(ns) should NOT prevent block-level DCE
        // because it refers to the same binding as the lookup target.
        let used = free("used");
        let unused = free("unused");
        let ns = free("ns");
        let result = free("result");

        let ns_var = || var(ns.clone());

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(used.clone(), num(42)), (unused.clone(), num(99))]),
                ),
                (result.clone(), lookup(ns_var(), "used", Some(ns_var()))),
            ],
            var(result.clone()),
        );

        let pruned = prune(&expr);

        // Verify the block body is filtered (only "used" member)
        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let ns_val = &scope.pattern[0].expr;
                match &*ns_val.inner {
                    Expr::Let(_, inner_scope, LetType::DefaultBlockLet) => {
                        match &*inner_scope.body.inner {
                            Expr::Block(_, block_map) => {
                                assert_eq!(block_map.len(), 1);
                                assert!(block_map.get("used").is_some());
                                assert!(block_map.get("unused").is_none());
                            }
                            other => panic!("expected Block body, got: {other:?}"),
                        }
                    }
                    other => panic!("expected DefaultBlockLet, got: {other:?}"),
                }
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    #[test]
    pub fn test_different_binding_fallback_does_not_prevent_dce() {
        // Lookup(Var(ns), "used", Some(Var(other)))
        // Different fallback binding should NOT cause ns to escape
        // because the fallback is just another variable
        let used = free("used");
        let unused = free("unused");
        let ns = free("ns");
        let other = free("other");
        let result = free("result");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(used.clone(), num(42)), (unused.clone(), num(99))]),
                ),
                (other.clone(), num(0)),
                (
                    result.clone(),
                    lookup(var(ns.clone()), "used", Some(var(other.clone()))),
                ),
            ],
            var(result.clone()),
        );

        let pruned = prune(&expr);

        // ns should still have block-level DCE applied since only
        // "used" is accessed — the fallback references "other", not "ns"
        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let ns_val = &scope.pattern[0].expr;
                match &*ns_val.inner {
                    Expr::Let(_, inner_scope, LetType::DefaultBlockLet) => {
                        match &*inner_scope.body.inner {
                            Expr::Block(_, block_map) => {
                                assert_eq!(block_map.len(), 1);
                                assert!(block_map.get("used").is_some());
                            }
                            other => panic!("expected Block body, got: {other:?}"),
                        }
                    }
                    other => panic!("expected DefaultBlockLet, got: {other:?}"),
                }
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    #[test]
    pub fn test_dynamic_access_via_body_preserves_all() {
        // ns escapes via bare Var reference in body block —
        // all members must be preserved
        let used = free("used");
        let unused = free("unused");
        let ns = free("ns");
        let result = free("result");

        let expr = let_(
            vec![
                (
                    ns.clone(),
                    default_let(vec![(used.clone(), num(42)), (unused.clone(), num(99))]),
                ),
                (result.clone(), lookup(var(ns.clone()), "used", None)),
            ],
            block(vec![
                ("ns".to_string(), var(ns.clone())),
                ("result".to_string(), var(result.clone())),
            ]),
        );

        let pruned = prune(&expr);
        // ns escapes bare in body block, so all members preserved
        assert_eq!(strip_demands(&pruned), strip_demands(&expr));
    }

    /// A single-use binding receives `Cardinality::AtMostOnce` after pruning.
    ///
    /// The prune pass counts references but does not emit `AtMostOnce`
    /// because core scopes are recursive — syntactic single-use does not
    /// guarantee runtime single-use.  Both used and unused bindings get
    /// conservative cardinality (`Multi` or `Unknown`).
    #[test]
    pub fn test_prune_does_not_emit_at_most_once() {
        use crate::core::demand::Cardinality;

        let x = free("x");
        let y = free("y");

        // `x` is used exactly once (in the body); `y` is unused.
        let expr = let_(vec![(x.clone(), num(42)), (y.clone(), num(0))], var(x));

        let pruned = prune(&expr);

        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let x_binding = &scope.pattern[0];
                assert_eq!(
                    x_binding.demand.cardinality,
                    Cardinality::Multi,
                    "used binding should have Multi cardinality (conservative)"
                );

                // The unused binding keeps the default demand.
                let y_binding = &scope.pattern[1];
                assert_eq!(
                    y_binding.demand.cardinality,
                    Cardinality::Unknown,
                    "unused binding should keep Unknown cardinality"
                );
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    /// A binding used more than once receives `Cardinality::Multi` after pruning.
    #[test]
    pub fn test_multi_use_binding_gets_multi_cardinality() {
        use crate::core::demand::Cardinality;

        let x = free("x");

        // `x` appears in both argument positions — used twice.
        let expr = let_(
            vec![(x.clone(), num(5))],
            app(bif("ADD"), vec![var(x.clone()), var(x)]),
        );

        let pruned = prune(&expr);

        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let x_binding = &scope.pattern[0];
                assert_eq!(
                    x_binding.demand.cardinality,
                    Cardinality::Multi,
                    "multi-use binding should have Multi cardinality after pruning"
                );
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    /// `demand_from_use_count` maps zero uses to Unknown (eliminated binding)
    /// and any positive count to Multi (conservative).
    #[test]
    pub fn test_demand_from_use_count_zero() {
        let d = ScopeTracker::demand_from_use_count(0);
        assert_eq!(
            d.cardinality,
            Cardinality::Unknown,
            "zero-use binding should have Unknown cardinality"
        );
    }

    #[test]
    pub fn test_demand_from_use_count_one() {
        let d = ScopeTracker::demand_from_use_count(1);
        assert_eq!(
            d.cardinality,
            Cardinality::Multi,
            "single-use binding should get Multi (conservative from prune)"
        );
    }

    #[test]
    pub fn test_demand_from_use_count_many() {
        let d = ScopeTracker::demand_from_use_count(5);
        assert_eq!(
            d.cardinality,
            Cardinality::Multi,
            "multi-use binding should get Multi"
        );
    }

    /// Demand annotations survive through nested let scopes.
    #[test]
    pub fn test_demand_propagation_in_nested_lets() {
        use crate::core::demand::Cardinality;

        let x = free("x");
        let y = free("y");

        // Inner let: `y` used once in body.  Outer let: `x` used twice.
        let inner = let_(vec![(y.clone(), num(7))], var(y));
        let expr = let_(
            vec![(x.clone(), num(1))],
            app(
                bif("ADD"),
                vec![var(x.clone()), app(bif("ADD"), vec![var(x), inner])],
            ),
        );

        let pruned = prune(&expr);

        match &*pruned.inner {
            Expr::Let(_, scope, _) => {
                let x_binding = &scope.pattern[0];
                assert_eq!(
                    x_binding.demand.cardinality,
                    Cardinality::Multi,
                    "x (used twice across nested lets) should have Multi"
                );
            }
            other => panic!("expected outer Let, got: {other:?}"),
        }
    }

    /// How many nodes `expr` has, and how many pruning visits to mark them.
    fn nodes_and_visits(expr: &RcExpr) -> (usize, usize) {
        let mut nodes = 0;
        expr.any_node(|_| {
            nodes += 1;
            false
        });
        let marked = RcMarkExpr::from(expr);
        let mut tracker = ScopeTracker::default();
        tracker.mark_used(&marked);
        (nodes, tracker.visits)
    }

    /// However long a chain of definitions is, and whichever way round it is
    /// written, pruning visits each node at most twice (eu-92f0m.9).
    #[test]
    fn a_chain_of_definitions_is_pruned_in_one_traversal() {
        let name = |i: usize| format!("a{i}");
        let n = 300;
        let value = |i: usize| match i {
            0 => num(1),
            _ => app(bif("ADD"), vec![var(name(i - 1)), num(1)]),
        };
        let forwards: Vec<_> = (0..n).map(|i| (name(i), value(i))).collect();
        let backwards: Vec<_> = forwards.iter().rev().cloned().collect();
        let nested = forwards
            .iter()
            .rev()
            .fold(var(name(n - 1)), |body, b| let_(vec![b.clone()], body));

        for expr in [
            let_(forwards, var(name(n - 1))),
            let_(backwards, var(name(n - 1))),
            nested,
        ] {
            let (nodes, visits) = nodes_and_visits(&expr);
            assert!(visits <= 2 * nodes, "{visits} visits to {nodes} nodes");
            // Each is used, so each stays.
            assert_eq!(strip_demands(&prune(&expr)), expr);
        }
    }

    /// A definition to keep is kept however deep it is, whatever is around it,
    /// and whether or not that is used.
    #[test]
    fn a_kept_definition_is_kept_at_any_depth() {
        let at = Smid::from(7);
        let kept = || RcExpr::from(Expr::List(at, vec![]));
        let within = |name: &str, value| let_(vec![(free(name), value)], num(1));
        let deep = within("v2", within("v3", within("v4", kept())));
        let documented = lam(
            vec![free("x")],
            within("v2", meta(within("v3", kept()), num(2))),
        );

        for value in [deep, documented] {
            for body in [var(free("v1")), num(3)] {
                let program = let_(vec![(free("v1"), value.clone())], body);
                let pruned = prune_keeping(&program, &|smid| smid == at);
                assert_eq!(strip_demands(&pruned), program);
            }
        }
    }

    /// A block that holds a definition to keep is kept with it, and keeps what
    /// that uses; if the block is itself used later, so is all it uses.
    #[test]
    fn a_kept_definition_keeps_what_it_uses() {
        let at = Smid::from(7);
        let kept = || RcExpr::from(Expr::List(at, vec![var(free("used"))]));
        let program = |other: RcExpr, unused: RcExpr, body: RcExpr| {
            let_(
                vec![
                    (free("used"), num(1)),
                    (free("other"), other),
                    (free("unused"), unused),
                    (
                        free("holder"),
                        let_(vec![(free("kept"), kept())], var(free("other"))),
                    ),
                ],
                body,
            )
        };
        let gone = || RcExpr::from(Expr::ErrEliminated);
        let keep = |smid| smid == at;
        let prune = |expr| strip_demands(&prune_keeping(&expr, &keep));

        assert_eq!(
            prune(program(num(2), num(3), num(4))),
            program(gone(), gone(), num(4))
        );
        assert_eq!(
            prune(program(num(2), num(3), var(free("holder")))),
            program(num(2), gone(), var(free("holder")))
        );

        // Here what uses the block is a definition to keep that comes after it,
        // when the block has already been found to hold one.
        let kept_list = |items| RcExpr::from(Expr::List(at, items));
        let program = let_(
            vec![
                (free("other"), num(2)),
                (
                    free("holder"),
                    let_(vec![(free("kept"), kept_list(vec![]))], var(free("other"))),
                ),
                (
                    free("user"),
                    let_(
                        vec![(free("kept"), kept_list(vec![var(free("holder"))]))],
                        num(5),
                    ),
                ),
            ],
            num(4),
        );
        assert_eq!(prune(program.clone()), program);
    }
}
