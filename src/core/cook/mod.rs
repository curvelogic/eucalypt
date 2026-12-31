//! Cooking is the process of resolving operator fixities and
//! precedence to turn operator soup into hierarchical expressions.
use crate::common::depth::MAX_EXPRESSION_DEPTH;
use crate::common::sourcemap::{HasSmid, Smid, SourceMap};
use crate::core::anaphora;
use crate::core::binding::{Scope, Var};
use crate::core::error::CoreError;
use crate::core::expr::*;
use std::collections::{HashMap, HashSet};

pub mod fill;
pub mod fixity;
mod height;
pub mod shunt;

/// Cook an expression, minting whole-construct spans in `source_map`.
///
/// `source_map` must be the map whose `Smid`s the expression carries: cook
/// widens an application's `Smid` to span its callee *and* its argument
/// tuple (eu-1tkk.7.38), which means resolving both halves' spans and
/// minting a new entry for the union. Passing an unrelated (or empty) map
/// is safe — nothing resolves, so every `Smid` is left exactly as it was —
/// which is what [`Cooker`]'s unit tests rely on.
pub fn cook(expr: RcExpr, source_map: &mut SourceMap) -> Result<RcExpr, CoreError> {
    Cooker::new(source_map).cook(expr)
}

/// Cook an expression, seeding fixity distribution with prelude operator metadata.
///
/// Used on the blob path: the prelude source is not present in `expr`, but its
/// operator definitions must be visible so that infix uses (e.g. `a + b`) cook
/// correctly without the prelude Let-nest.
pub fn cook_with_prelude(
    expr: RcExpr,
    prelude_operators: &std::collections::HashMap<
        String,
        crate::driver::unit_interface::OperatorInfo,
    >,
    source_map: &mut SourceMap,
) -> Result<RcExpr, CoreError> {
    height::check(&expr)?;
    let prepped = fixity::distribute_with_prelude(expr, prelude_operators)?;
    Cooker::new(source_map).cook_(prepped)
}

/// The block anaphora in one block: the first of its own, and the first in a
/// block inside it. It is an error to have both.
#[derive(Default)]
struct BlockAnaphora {
    own: Option<Smid>,
    nested: Option<Smid>,
}

/// Cook state
///
/// Needs to track whether we are within the scope of an
/// expression-anaphoric lambda.
///
/// ## Anaphor Scoping Model
///
/// Four rules govern expression anaphor scope:
///
/// 1. **Parens are opaque by default** — anaphors inside parens create
///    a lambda scoped to that paren group.
///
/// 2. **Subsumption** — if the enclosing scope already has direct
///    *explicit* anaphors (`_`, `_0`), inner paren groups become
///    transparent (their explicit anaphors join the outer scope).
///
/// 3. **ArgTuples follow the same rules** — opaque unless subsumed.
///
/// 4. **Sections are always closed** — implicit section anaphora (the
///    gap in `(+ 1)` or `xs ‖`) never subsume and are never subsumed:
///    a section is a lambda over its own gaps at the soup that implied
///    them, wherever it sits, and paren groups inside it are opaque
///    (eu-cd6vm, see `cook_section_soup`).
///
/// Anonymous `_` and numbered `_0`/`_1` follow identical scoping
/// rules. Both are opaque at parens, both participate in subsumption.
/// The only difference is that each `_` introduces a new parameter
/// while `_0`/`_1` can reference the same parameter.
///
/// Subsumption works naturally in the implementation: when `wrap_lambda`
/// is true for an outer soup (it has direct explicit anaphora),
/// `in_expr_anaphor_scope` is set to `true`.
/// Inner soups then see this flag and do NOT create their own lambda,
/// allowing their anaphors to propagate to the outer scope.
pub struct Cooker<'smap> {
    /// True when we have traversed into the scope of expression anaphora
    in_expr_anaphor_scope: bool,
    /// While in the scope of anaphoric lambda, collect all the
    /// anaphora for processing at the boundary of the scope
    pending_expr_anaphora: HashMap<Anaphor<Smid, i32>, String>,
    /// While in the scope of anaphoric lambda, collect all the
    /// anaphora for processing at the boundary of the scope
    pending_block_anaphora: HashMap<Anaphor<Smid, i32>, String>,
    /// The block anaphora met so far in each block around this point
    blocks: Vec<BlockAnaphora>,
    /// The map holding the spans the expression's `Smid`s refer to.
    ///
    /// Cook is otherwise a pure tree rewrite, but the shunting yard is the
    /// only place that knows a call's callee and its argument tuple belong
    /// to one expression, so it is the only place that can mint the `Smid`
    /// spanning both (eu-1tkk.7.38).
    source_map: &'smap mut SourceMap,
    /// The height of the tallest expression cooked since this was last
    /// reset, so an expression's own is found by resetting this, cooking
    /// its children, and reading it.
    height: usize,
    /// Where to report that expression as too high: its location or, if it
    /// has none, that of the highest expression inside it that does, following
    /// the tallest child down.
    tallest_at: Smid,
    /// Whether the expression about to be cooked is on the spine: the scopes
    /// and metadata around the program, which merging its units nests, rather
    /// than anything written in it.
    on_spine: bool,
}

/// How much higher than [`MAX_EXPRESSION_DEPTH`] the whole program may be, for
/// the spine. A spine is a few levels, and how many depends on whether the
/// prelude is compiled in, so it does not count against the limit.
const SPINE_ALLOWANCE: usize = 500;

/// Where to report `expr`. A scope has no location of its own, but its body
/// is the block that made it.
fn location(expr: &RcExpr) -> Smid {
    match &*expr.inner {
        Expr::Let(_, scope, _) if !expr.smid().is_source_location() => location(&scope.body),
        _ => expr.smid(),
    }
}

/// Split a list of cooked atoms at catenation operator boundaries.
///
/// Catenation operators inserted by `fill_gaps` are
/// `Expr::Operator(_, _, _, body)` where `body` is `ErrPseudoCat`.
/// This splits the atom list at those operators, discarding the
/// catenation markers themselves.
/// Each atom travels with its extent (see `shunt::shunt`).
fn split_at_cat_operators(atoms: Vec<shunt::Atom>) -> Vec<Vec<shunt::Atom>> {
    let mut groups: Vec<Vec<shunt::Atom>> = Vec::new();
    let mut current: Vec<shunt::Atom> = Vec::new();
    for atom in atoms {
        if is_cat_operator(&atom.0) {
            if !current.is_empty() {
                groups.push(std::mem::take(&mut current));
            }
        } else {
            current.push(atom);
        }
    }
    if !current.is_empty() {
        groups.push(current);
    }
    groups
}

/// An atom as written (see `shunt::shunt`). `HasSmid` gives an anaphor no
/// location, but each anaphor carries the `Smid` of its token. `height` is
/// the height of `expr` once cooked.
fn written(expr: &RcExpr, height: usize) -> shunt::Written {
    let (smid, anaphor) = match &*expr.inner {
        Expr::ExprAnaphor(s, _) => (*s, true),
        Expr::BlockAnaphor(s, _) => (*s, false),
        _ => (expr.smid(), false),
    };
    // Only a literal, or a plain name, is taken to be data (eu-oaz72.133).
    let shape = match &*expr.inner {
        // A block can be called, so it is not taken to be data.
        Expr::Literal(..) | Expr::List(..) => shunt::Shape::Literal,
        Expr::Name(..) | Expr::Var(..) => shunt::Shape::Name,
        _ => shunt::Shape::Other,
    };
    shunt::Written {
        smid,
        anaphor,
        shape,
        height,
    }
}

/// Check whether an expression is a catenation operator wrapper.
fn is_cat_operator(expr: &RcExpr) -> bool {
    if let Expr::Operator(_, _, _, ref body) = &*expr.inner {
        body.is_pseudocat()
    } else {
        false
    }
}

impl<'smap> Cooker<'smap> {
    /// Create a cooker that mints merged spans in `source_map`.
    pub fn new(source_map: &'smap mut SourceMap) -> Self {
        Cooker {
            in_expr_anaphor_scope: false,
            pending_expr_anaphora: HashMap::new(),
            pending_block_anaphora: HashMap::new(),
            blocks: vec![],
            source_map,
            height: 0,
            tallest_at: Smid::default(),
            on_spine: true,
        }
    }

    /// Cook the expression `expr` resolving all operators and
    /// eliminating Expr::Soup in favour of hierarchical expressions.
    ///
    /// This involves handling expression anaphora (`_`, `_0`, `_1`
    /// etc.) and inferring the existence of invisible ones, as well
    /// as using the shunting yard algo to properly handle the
    /// resolved precedences.
    pub fn cook(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        height::check(&expr)?;
        let prepped = self.distribute_fixities(expr)?;
        self.cook_(prepped)
    }

    /// A preparatory pass to move operator fixity information from
    /// definition site to call site so the shunting yard algo can do
    /// its work.
    fn distribute_fixities(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        fixity::distribute(expr)
    }

    /// Infer anaphora in gaps and insert them explicitly.
    ///
    /// e.g.
    /// `(+ 10) => (_ + 10)`
    /// `(2+*5) => (2+_*5)`
    ///
    /// Also return the expression anaphora which have been added.
    fn insert_anaphora(
        &mut self,
        soup: &[RcExpr],
    ) -> Result<(Vec<RcExpr>, fill::AnaphorSet), CoreError> {
        fill::fill_gaps(soup)
    }

    /// Internal walk function for recursing down.
    ///
    /// It is an error for the cooked expression to be higher than
    /// [`MAX_EXPRESSION_DEPTH`]: every later pass recurses over it. What is
    /// passed in is within the limit (see [`height::check`]), so this can
    /// recurse over it; resolving chains of operators is what adds height.
    fn cook_(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        let siblings = std::mem::take(&mut self.height);
        let siblings_at = std::mem::take(&mut self.tallest_at);
        let on_spine = std::mem::take(&mut self.on_spine)
            && matches!(&*expr.inner, Expr::Let(..) | Expr::Meta(..));
        let cooked = match self.cook_node(&expr, on_spine) {
            // An operator with no location: report the soup it is in.
            Err(CoreError::NestedTooDeeply(s)) if !s.is_source_location() => {
                return Err(CoreError::NestedTooDeeply(location(&expr)));
            }
            result => result?,
        };
        // A soup or argument tuple leaves no node of its own.
        if !matches!(&*expr.inner, Expr::Soup(..) | Expr::ArgTuple(..)) {
            self.height += 1;
        }
        let at = location(&expr);
        if at.is_source_location() {
            self.tallest_at = at;
        }
        let allowance = if on_spine { SPINE_ALLOWANCE } else { 0 };
        if self.height > MAX_EXPRESSION_DEPTH + allowance {
            return Err(CoreError::NestedTooDeeply(self.tallest_at));
        }
        if siblings > self.height {
            self.height = siblings;
            self.tallest_at = siblings_at;
        }
        Ok(cooked)
    }

    /// Cook an atom of a soup, with its extent as written.
    fn cook_atom(&mut self, expr: &RcExpr) -> Result<shunt::Atom, CoreError> {
        self.height = 0;
        let cooked = self.cook_(expr.clone())?;
        Ok((cooked, written(expr, self.height)))
    }

    /// Cook one node, leaving in `self.height` the height of its tallest
    /// child or, for a soup, of the result.
    fn cook_node(&mut self, expr: &RcExpr, on_spine: bool) -> Result<RcExpr, CoreError> {
        match &*expr.inner {
            Expr::Let(_, _, _) => self.cook_let(expr, on_spine),
            Expr::Meta(_, inner, _) if on_spine => expr.try_walk(|e| {
                self.on_spine = std::ptr::eq(e, inner);
                self.cook_(e.clone())
            }),
            Expr::Soup(_, ref xs, bracket) => self.cook_soup(xs, *bracket),
            Expr::BlockAnaphor(s, anaphor) => Ok(self.cook_block_anaphor(*s, anaphor)),
            Expr::ExprAnaphor(s, anaphor) => Ok(self.cook_expr_anaphor(*s, anaphor)),
            _ => expr.try_walk(|e| self.cook_(e.clone())),
        }
    }

    /// Record the anaphor and substitute a Var
    fn cook_expr_anaphor(&mut self, s: Smid, anaphor: &Anaphor<Smid, i32>) -> RcExpr {
        let var = self
            .pending_expr_anaphora
            .entry(*anaphor)
            .or_insert_with(|| free(&format!("_e{anaphor}")));
        core::var(s, var.clone())
    }

    /// Record the anaphor and substitute a Var
    fn cook_block_anaphor(&mut self, s: Smid, anaphor: &Anaphor<Smid, i32>) -> RcExpr {
        if let Some(block) = self.blocks.last_mut() {
            block.own.get_or_insert(s);
        }
        let var = self
            .pending_block_anaphora
            .entry(*anaphor)
            .or_insert_with(|| free(&format!("_b{anaphor}")));
        core::var(s, var.clone())
    }

    /// Resolve precedence and handle expression anaphora.
    ///
    /// Parens are opaque by default: a soup that contains direct
    /// (non-nested) explicit anaphors wraps itself in a lambda. Inner
    /// soups that find `in_expr_anaphor_scope` already true do NOT
    /// create their own lambda for explicit anaphors — those propagate
    /// to the outer scope (subsumption). A soup with section gaps always
    /// wraps a lambda over just those gaps (`cook_section_soup`).
    fn cook_soup(&mut self, exprs: &[RcExpr], bracket: bool) -> Result<RcExpr, CoreError> {
        let (filled, naked_anaphora) = self.insert_anaphora(exprs)?;

        let has_explicit = naked_anaphora.iter().any(|a| !a.is_implicit());
        let has_section = naked_anaphora.iter().any(|a| a.is_implicit());

        // Only explicit anaphora (`_`, `_0`) open a subsuming scope.
        let wrap_lambda = !self.in_expr_anaphor_scope && has_explicit;

        // A section (`(+ 1)`, `xs ‖`) is a closed function bounded by
        // the soup whose gap implied it, wherever that soup sits — it
        // never joins an enclosing lambda, and never subsumes the paren
        // groups inside it (eu-cd6vm).
        if has_section && !wrap_lambda {
            return self.cook_section_soup(&filled, exprs, bracket);
        }

        // A new explicit-anaphor lambda starts with no pending anaphora.
        // Outside every lambda there are none, but inside a section the
        // section's own gaps may already be pending (cooked before this
        // soup, as `(+ (_ + 0))`'s left gap is): they are set aside so
        // they stay the section's, and restored afterwards (eu-cd6vm).
        let outer_pending = if wrap_lambda {
            std::mem::take(&mut self.pending_expr_anaphora)
        } else {
            HashMap::new()
        };

        if wrap_lambda {
            self.in_expr_anaphor_scope = true;
            // A soup that is nothing but one anaphor (`_` in `nth(_)`)
            // becomes the identity function (eu-oaz72.132).
            if let [only] = filled.as_slice() {
                if let Expr::ExprAnaphor(s, _) = &*only.inner {
                    self.source_map.record_lone_anaphor(*s);
                }
            }
        }

        // Each atom is cooked with its extent, its `Smid` as written
        // before cooking (eu-oaz72.29): see `shunt::shunt`.
        let atoms: Result<Vec<shunt::Atom>, CoreError> = {
            let old_in_expr_anaphor_scope = self.in_expr_anaphor_scope;
            let subcooked = filled
                .iter()
                .map(|e| self.cook_atom(e))
                .collect::<Result<Vec<shunt::Atom>, CoreError>>();
            self.in_expr_anaphor_scope = old_in_expr_anaphor_scope;
            subcooked
        };

        let result = (|| {
            let cooked = self.shunt_atoms(atoms?, exprs, bracket)?;
            if wrap_lambda {
                self.process_expr_anaphora(cooked)
            } else {
                Ok(cooked)
            }
        })();

        if wrap_lambda {
            self.in_expr_anaphor_scope = false;
            self.pending_expr_anaphora = outer_pending;
        }
        result
    }

    /// Shunt cooked atoms into a single expression, or, for a list
    /// literal (`bracket`), into a list of the catenation-separated
    /// items.
    fn shunt_atoms(
        &mut self,
        atoms: Vec<shunt::Atom>,
        exprs: &[RcExpr],
        bracket: bool,
    ) -> Result<RcExpr, CoreError> {
        if bracket {
            // Split at catenation operators, shunt each group, collect as List
            let groups = split_at_cat_operators(atoms);
            let mut items = Vec::new();
            let mut tallest = 0;
            for group in groups {
                let (item, height) = shunt::shunt(group, self.source_map)?;
                tallest = tallest.max(height);
                items.push(item);
            }
            self.height = tallest + 1;
            let smid = exprs.first().map(|e| e.smid()).unwrap_or_default();
            Ok(RcExpr::from(Expr::List(smid, items)))
        } else {
            let (cooked, height) = shunt::shunt(atoms, self.source_map)?;
            self.height = height;
            Ok(cooked)
        }
    }

    /// Cook a soup whose gaps imply section anaphora into a closed
    /// lambda over exactly those anaphora (eu-cd6vm).
    ///
    /// The section is scoped as if it stood at top level: any anaphora
    /// pending for an enclosing explicit-anaphor lambda are set aside,
    /// and the subsumption flag is cleared so that paren groups,
    /// argument tuples and blocks inside the section form their own
    /// lambdas rather than adding parameters to this one. Both are
    /// restored afterwards. An explicit anaphor written directly in the
    /// section's own soup still lands in this lambda's pattern, where
    /// it is reported as mixed anaphora.
    fn cook_section_soup(
        &mut self,
        filled: &[RcExpr],
        exprs: &[RcExpr],
        bracket: bool,
    ) -> Result<RcExpr, CoreError> {
        let outer_pending = std::mem::take(&mut self.pending_expr_anaphora);
        let outer_scope = std::mem::replace(&mut self.in_expr_anaphor_scope, false);

        let result = (|| {
            let atoms = filled
                .iter()
                .map(|e| self.cook_atom(e))
                .collect::<Result<Vec<shunt::Atom>, CoreError>>()?;
            let cooked = self.shunt_atoms(atoms, exprs, bracket)?;
            self.process_expr_anaphora(cooked)
        })();

        self.pending_expr_anaphora = outer_pending;
        self.in_expr_anaphor_scope = outer_scope;
        result
    }

    /// Handle block anaphora.
    fn cook_let(&mut self, expr: &RcExpr, on_spine: bool) -> Result<RcExpr, CoreError> {
        let inside_anaphoric_block = !self.pending_block_anaphora.is_empty();
        // The let made for a pattern is no block, so what is in it, block
        // anaphora included, belongs to the block around it.
        let is_pattern = matches!(
            &*expr.inner,
            Expr::Let(
                _,
                _,
                LetType::DestructureBlockLet | LetType::DestructureListLet
            )
        );
        let is_block = matches!(
            &*expr.inner,
            Expr::Let(_, _, LetType::DefaultBlockLet | LetType::OtherLet)
        );
        if is_block {
            self.blocks.push(BlockAnaphora::default());
        }

        let let_ = expr.try_walk(|e| {
            self.on_spine = on_spine
                && matches!(&*expr.inner, Expr::Let(_, scope, _) if std::ptr::eq(e, &scope.body));
            self.cook_(e.clone())
        })?;

        if is_block {
            let block = self.blocks.pop().unwrap_or_default();
            if let (Some(own), Some(nested)) = (block.own, block.nested) {
                return Err(CoreError::NestedBlockAnaphora(nested, own));
            }
            if let Some(outer) = self.blocks.last_mut() {
                outer.nested = outer.nested.or(block.own).or(block.nested);
            }
        }

        let is_anaphoric_block = !self.pending_block_anaphora.is_empty();

        if is_anaphoric_block && !inside_anaphoric_block && !is_pattern {
            self.process_block_anaphora(let_)
        } else {
            Ok(let_)
        }
    }

    /// Wrap a lambda around an expr-anaphoric expression
    fn process_expr_anaphora(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        let binders = anaphora::to_binding_pattern(&self.pending_expr_anaphora)?;
        self.pending_expr_anaphora.clear();
        self.height += 1;
        // Do NOT call succ: close_lam_scope (inside core::lam) uses close_expr_vars
        // which already increments outer BV scope indices to account for the new lambda
        // scope. Calling succ first would double-increment them.
        Ok(core::lam(expr.smid(), binders, expr))
    }

    /// Wrap a lambda around a block-anaphoric expression, collapsing
    /// redundant inner lets where possible.
    ///
    /// When a single block anaphor like `{k: •}` is used with a dot
    /// lookup, desugaring produces `let k = • in body`. After cooking,
    /// this becomes `let k = _b_a in body`. Wrapping naively gives
    /// `lam(_b_a, succ(let k = _b_a in body))` which has a redundant
    /// let scope that confuses STG compilation of outer-scope variable
    /// references. We collapse to `lam(_b_a, body)` when the single
    /// let binding is a simple alias of the anaphor var.
    fn process_block_anaphora(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        let binders = anaphora::to_binding_pattern(&self.pending_block_anaphora)?;
        let anaphora_vars: HashSet<String> =
            self.pending_block_anaphora.values().cloned().collect();
        self.pending_block_anaphora.clear();
        self.height += 1;

        // Try to collapse: if the expression is a Let with a single
        // binding whose value is our anaphor var, eliminate the let
        // and bind directly as a lambda parameter.
        if let Expr::Let(_, scope, _) = &*expr.inner {
            let bindings = &scope.pattern;
            let body = &scope.body;

            let all_alias = bindings.iter().all(|b| {
                if let Expr::Var(_, Var::Free(name)) = &*b.expr.inner {
                    anaphora_vars.contains(name)
                } else {
                    false
                }
            });

            if all_alias && bindings.len() == 1 && binders.len() == 1 {
                // Single binding: the lambda directly replaces the let
                // scope, so the body's BV(0,0) already points at the right
                // slot. We do NOT go via core::lam / close_lam_scope because
                // close_expr_vars would increment BV(0,0) → BV(1,0).
                //
                // Use the let binding's name (e.g. "it") rather than the
                // anaphor var name (e.g. "_b_a[…]") so that the BoundVar
                // name field in the body agrees with the lambda pattern,
                // keeping the binding verifier happy.
                let let_name = bindings[0].name.clone();
                return Ok(RcExpr::from(Expr::Lam(
                    expr.smid(),
                    false,
                    Scope {
                        pattern: vec![let_name],
                        body: body.clone(),
                    },
                )));
            }
        }

        // Do NOT call succ::succ before core::lam: close_lam_scope (inside
        // core::lam) uses close_expr_vars which already increments outer BV
        // scope indices to account for the new lambda scope. Calling succ
        // first would double-increment them.
        Ok(core::lam(expr.smid(), binders, expr))
    }
}

#[cfg(test)]
pub mod tests {

    use super::*;
    use crate::core::expr::acore::*;
    use crate::core::expr::core;
    use crate::core::expr::tests::alpha_norm;
    use crate::core::expr::RcExpr;

    fn cook_soup(exprs: &[RcExpr]) -> RcExpr {
        alpha_norm(cook(soup(exprs.to_vec()), &mut SourceMap::new()).unwrap())
    }

    fn expected(expr: RcExpr) -> RcExpr {
        alpha_norm(expr)
    }

    #[test]
    pub fn test_cook() {
        let l50 = core::infixl(Smid::fake(1), 50, bif("L50"));
        let r50 = core::infixr(Smid::fake(2), 50, bif("R50"));
        let l60 = core::infixl(Smid::fake(3), 60, bif("L60"));
        let r60 = core::infixr(Smid::fake(4), 60, bif("R60"));
        let l40 = core::infixl(Smid::fake(5), 40, bif("L40"));
        let r40 = core::infixr(Smid::fake(6), 40, bif("R40"));
        let pre100 = core::prefix(Smid::fake(7), 100, bif("PRE100"));
        let post100 = core::postfix(Smid::fake(8), 100, bif("POST100"));
        let pre10 = core::prefix(Smid::fake(9), 10, bif("PRE10"));
        let post10 = core::postfix(Smid::fake(10), 10, bif("POST10"));
        let ana0 = free("_0");
        let ana1 = free("_1");

        assert_eq!(
            cook_soup(&[num(5), l50.clone(), num(7)]),
            app(bif("L50"), vec![num(5), num(7)])
        );

        let x = free("x");
        let f = free("f");

        assert_eq!(
            cook_soup(&[var(x.clone()), var(f.clone())]),
            app(var(f), vec![var(x)])
        );

        // associates left
        assert_eq!(
            cook_soup(&[num(1), l50.clone(), num(2), l50.clone(), num(3)]),
            app(
                bif("L50"),
                vec![app(bif("L50"), vec![num(1), num(2)]), num(3)]
            )
        );

        // associates right
        assert_eq!(
            cook_soup(&[num(1), r50.clone(), num(2), r50.clone(), num(3)]),
            app(
                bif("R50"),
                vec![num(1), app(bif("R50"), vec![num(2), num(3)])]
            )
        );

        // respects precedence in left
        assert_eq!(
            cook_soup(&[num(1), l40, num(2), l50.clone(), num(3), l60, num(4)]),
            app(
                bif("L40"),
                vec![
                    num(1),
                    app(
                        bif("L50"),
                        vec![num(2), app(bif("L60"), vec![num(3), num(4)])]
                    )
                ]
            )
        );

        // respects precedence in right
        assert_eq!(
            cook_soup(&[num(1), r60, num(2), r50, num(3), r40, num(4)]),
            app(
                bif("R40"),
                vec![
                    app(
                        bif("R50"),
                        vec![app(bif("R60"), vec![num(1), num(2)]), num(3)]
                    ),
                    num(4)
                ]
            )
        );

        // handles unary prefix
        assert_eq!(
            cook_soup(&[pre100.clone(), num(10)]),
            app(bif("PRE100"), vec![num(10)])
        );

        // handles unary postfix
        assert_eq!(
            cook_soup(&[num(10), post100.clone()]),
            app(bif("POST100"), vec![num(10)])
        );

        // handles mixed high precedence unary & binary
        assert_eq!(
            cook_soup(&[
                pre100.clone(),
                num(20),
                l50.clone(),
                num(30),
                post100.clone()
            ]),
            app(
                bif("L50"),
                vec![
                    app(bif("PRE100"), vec![num(20)]),
                    app(bif("POST100"), vec![num(30)])
                ]
            )
        );

        // handles mixed high precedence unary & binary
        assert_eq!(
            cook_soup(&[
                num(30),
                post100.clone(),
                l50.clone(),
                pre100.clone(),
                num(20)
            ]),
            app(
                bif("L50"),
                vec![
                    app(bif("POST100"), vec![num(30)]),
                    app(bif("PRE100"), vec![num(20)])
                ]
            )
        );

        // handles mixed low precedence unary & binary
        assert_eq!(
            cook_soup(&[pre10.clone(), num(20), l50.clone(), num(30), post10.clone()]),
            app(
                bif("PRE10"),
                vec![app(
                    bif("POST10"),
                    vec![app(bif("L50"), vec![num(20), num(30)])]
                )]
            )
        );

        // fills section (`l50` 20) with anaphoric var and abstracts
        assert_eq!(
            cook_soup(&[l50.clone(), num(20)]),
            expected(lam(
                vec![ana0.clone()],
                app(bif("L50"), vec![var(ana0.clone()), num(20)])
            ))
        );

        // fills section (20 `l50`) with anaphoric var and abstracts
        assert_eq!(
            cook_soup(&[num(20), l50.clone()]),
            expected(lam(
                vec![ana0.clone()],
                app(bif("L50"), vec![num(20), var(ana0.clone())])
            ))
        );

        // fills ... (unary pre) (binary)... and abstracts
        assert_eq!(
            cook_soup(&[pre10.clone(), l50.clone(), num(30), post10.clone()]),
            expected(lam(
                vec![ana0.clone()],
                app(
                    bif("PRE10"),
                    vec![app(
                        bif("POST10"),
                        vec![app(bif("L50"), vec![var(ana0.clone()), num(30)])]
                    )]
                )
            ))
        );

        // fills ... (binary) (unary post) ... with anaphor and
        // abstracts
        assert_eq!(
            cook_soup(&[num(30), l50.clone(), post100, pre100, num(20)]),
            expected(lam(
                vec![ana0.clone()],
                app(
                    app(bif("PRE100"), vec![num(20)]),
                    vec![app(
                        bif("L50"),
                        vec![num(30), app(bif("POST100"), vec![var(ana0.clone())])]
                    )]
                )
            ))
        );

        // corrects pre10 pre10 pre10 pre10 with anaphor and abstracts
        assert_eq!(
            cook_soup(&[pre10.clone(), pre10.clone(), pre10.clone(), pre10.clone()]),
            expected(lam(
                vec![ana0.clone()],
                app(
                    bif("PRE10"),
                    vec![app(
                        bif("PRE10"),
                        vec![app(
                            bif("PRE10"),
                            vec![app(bif("PRE10"), vec![var(ana0.clone())])]
                        )]
                    )]
                )
            ))
        );

        // fills pre10 l50 post10
        assert_eq!(
            cook_soup(&[pre10, l50, post10]),
            expected(lam(
                vec![ana0.clone(), ana1.clone()],
                app(
                    bif("PRE10"),
                    vec![app(
                        bif("POST10"),
                        vec![app(
                            bif("L50"),
                            vec![
                                core::var(Smid::fake(11), ana0),
                                core::var(Smid::fake(12), ana1)
                            ]
                        )]
                    )]
                )
            ))
        );
    }

    #[test]
    pub fn test_nested_sample() {
        assert_eq!(
            cook_soup(&[
                bif("HEAD"),
                call(),
                arg_tuple(vec![soup(vec![
                    bif("CONS"),
                    call(),
                    arg_tuple(vec![
                        soup(vec![list(vec![num(1), num(2), num(3)]), bif("HEAD")]),
                        soup(vec![list(vec![num(1), num(2), num(3)]), bif("TAIL")])
                    ])
                ])])
            ]),
            app(
                bif("HEAD"),
                vec![app(
                    bif("CONS"),
                    vec![
                        app(bif("HEAD"), vec![list(vec![num(1), num(2), num(3)])]),
                        app(bif("TAIL"), vec![list(vec![num(1), num(2), num(3)])])
                    ]
                )]
            )
        );
    }

    #[test]
    pub fn test_anaphoric_operation() {
        let l50 = core::infixl(Smid::fake(1), 50, bif("MUL"));
        let ana0 = free("_e_n0");

        assert_eq!(
            cook_soup(&[
                core::expr_anaphor(Smid::fake(2), Some(0)),
                l50,
                core::expr_anaphor(Smid::fake(2), Some(0))
            ]),
            expected(lam(
                vec![ana0.clone()],
                app(bif("MUL"), vec![var(ana0.clone()), var(ana0)])
            ))
        );
    }

    #[test]
    pub fn test_anon_anaphora_opaque_in_parens() {
        // Simulates (_ + _) / 2 — anonymous anaphora are opaque in their
        // paren group. The paren group `(_ + _)` forms its own 2-arg
        // lambda, and the outer soup sees `lam / 2` (applying DIV to a
        // function, not a lambda spanning the whole expression).
        //
        // This preserves patterns like `(_ = :quux) ∘ tag` where the paren
        // group is a complete predicate being composed with another function.
        let l50 = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let l60 = core::infixl(Smid::fake(2), 60, bif("DIV"));

        // Inner soup: _ + _ (two anonymous anaphora)
        let inner = soup(vec![
            core::expr_anaphor(Smid::fake(3), None),
            l50.clone(),
            core::expr_anaphor(Smid::fake(4), None),
        ]);

        // Outer soup: (inner) / 2 — no outer anaphora, so inner stays opaque
        let outer = soup(vec![inner, l60, num(2)]);

        // The outer expression should NOT be a lambda — the inner paren group
        // is opaque (no subsumption).
        let result = cook(outer, &mut SourceMap::new()).unwrap();
        assert!(
            !matches!(&*result.inner, Expr::Lam(_, _, _)),
            "expected NOT a lambda (anon anaphora are opaque in parens without subsumption), got: {result:?}"
        );
    }

    #[test]
    pub fn test_numbered_anaphora_opaque_in_parens() {
        // Simulates (_0 + _1) / 2 — numbered anaphora are also opaque in
        // their paren group under the new model. Parens are opaque by
        // default for BOTH anonymous and numbered anaphora.
        //
        // The paren group `(_0 + _1)` forms its own 2-arg lambda; the
        // outer expression DIV(lambda, 2) is NOT itself a lambda.
        let l50 = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let l60 = core::infixl(Smid::fake(2), 60, bif("DIV"));

        let inner = soup(vec![
            core::expr_anaphor(Smid::fake(3), Some(0)),
            l50.clone(),
            core::expr_anaphor(Smid::fake(4), Some(1)),
        ]);

        let outer = soup(vec![inner, l60, num(2)]);

        // Outer should NOT be a lambda — numbered anaphora in parens are
        // opaque just like anonymous ones.
        let result = cook(outer, &mut SourceMap::new()).unwrap();
        assert!(
            !matches!(&*result.inner, Expr::Lam(_, _, _)),
            "expected NOT a lambda (numbered anaphora opaque in parens), got: {result:?}"
        );
    }

    #[test]
    pub fn test_section_contained_by_parens() {
        // Simulates (+ 1) / 2 — section should stay inside parens
        let l50 = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let l60 = core::infixl(Smid::fake(2), 60, bif("DIV"));
        let ana0 = free("_e_i_l0");

        // Inner soup: + 1 (section — fill_gaps adds implicit anaphor)
        let inner = soup(vec![l50, num(1)]);

        // Outer soup: (inner) / 2
        let outer = soup(vec![inner, l60, num(2)]);

        // Should produce: DIV(lam([_0], ADD(_0, 1)), 2)
        // The section lambda stays inside — NOT lam([_0], DIV(ADD(_0, 1), 2))
        let result = alpha_norm(cook(outer, &mut SourceMap::new()).unwrap());
        assert_eq!(
            result,
            expected(app(
                bif("DIV"),
                vec![
                    lam(vec![ana0.clone()], app(bif("ADD"), vec![var(ana0), num(1)])),
                    num(2)
                ]
            ))
        );
    }

    #[test]
    pub fn test_section_in_section_operand_is_closed() {
        // Simulates `[1, (+ 1)] ‖` — the outer section's lambda binds
        // only its own gap; the inner `(+ 1)` stays a closed one-param
        // lambda inside the list (eu-cd6vm).
        let add = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let cons = core::infixr(Smid::fake(2), 40, bif("CONS"));

        let inner = soup(vec![add, num(1)]);
        let outer = soup(vec![list(vec![num(1), inner]), cons]);

        let result = cook(outer, &mut SourceMap::new()).unwrap();
        let Expr::Lam(_, _, scope) = &*result.inner else {
            panic!("expected outer section lambda, got: {result:?}");
        };
        assert_eq!(scope.pattern.len(), 1, "outer section has one gap");
        let Expr::App(_, _, args) = &*scope.body.inner else {
            panic!("expected CONS application, got: {:?}", scope.body);
        };
        let Expr::List(_, items) = &*args[0].inner else {
            panic!("expected list operand, got: {:?}", args[0]);
        };
        let Expr::Lam(_, _, inner_scope) = &*items[1].inner else {
            panic!("expected inner section lambda, got: {:?}", items[1]);
        };
        assert_eq!(inner_scope.pattern.len(), 1, "inner section has one gap");
    }

    #[test]
    pub fn test_section_in_explicit_scope_is_closed() {
        // Simulates `_ (+ 1)` — an explicit-anaphor lambda does not
        // subsume a section inside it, so this is not mixed anaphora.
        let add = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let inner = soup(vec![add, num(1)]);
        let outer = soup(vec![core::expr_anaphor(Smid::fake(3), None), inner]);

        let result = cook(outer, &mut SourceMap::new()).unwrap();
        let Expr::Lam(_, _, scope) = &*result.inner else {
            panic!("expected explicit-anaphor lambda, got: {result:?}");
        };
        assert_eq!(scope.pattern.len(), 1, "only the explicit `_` is a param");
    }

    #[test]
    pub fn test_explicit_lambda_in_left_gap_section() {
        // Simulates `(+ (_ * 2))` — the section's left gap is cooked
        // before the inner `_` lambda, which must not bind it too
        // (eu-cd6vm).
        let add = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let mul = core::infixl(Smid::fake(2), 60, bif("MUL"));
        let inner = soup(vec![core::expr_anaphor(Smid::fake(3), None), mul, num(2)]);
        let outer = soup(vec![add, inner]);

        let result = cook(outer, &mut SourceMap::new()).unwrap();
        let Expr::Lam(_, _, scope) = &*result.inner else {
            panic!("expected section lambda, got: {result:?}");
        };
        assert_eq!(scope.pattern.len(), 1, "section has one gap");
        let Expr::App(_, _, args) = &*scope.body.inner else {
            panic!("expected ADD application, got: {:?}", scope.body);
        };
        let Expr::Lam(_, _, inner_scope) = &*args[1].inner else {
            panic!("expected inner `_` lambda, got: {:?}", args[1]);
        };
        assert_eq!(inner_scope.pattern.len(), 1, "inner lambda binds only `_`");
    }

    /// A juxtaposed call's `App` node carries a location spanning the
    /// callee *and* the argument tuple, not the callee alone
    /// (eu-1tkk.7.38). This is what lets a diagnostic blaming an
    /// under-applied call underline the whole call.
    #[test]
    fn call_application_spans_callee_and_arguments() {
        use codespan::Span;

        let mut source_map = SourceMap::new();
        // `f(1, 2)`: callee at 0..1, argument tuple at 1..7.
        let callee_smid = source_map.add(0, Span::new(0u32, 1u32));
        let tuple_smid = source_map.add(0, Span::new(1u32, 7u32));

        let cooked = cook(
            soup(vec![
                core::var(callee_smid, free("f")),
                core::call(),
                core::arg_tuple(tuple_smid, vec![num(1), num(2)]),
            ]),
            &mut source_map,
        )
        .unwrap();

        let app_smid = match &*cooked.inner {
            Expr::App(smid, _, _) => *smid,
            other => panic!("expected an App, got {other:?}"),
        };
        assert_ne!(
            app_smid, callee_smid,
            "App must not reuse the callee's Smid"
        );
        assert_eq!(
            source_map.source_info_for_smid(app_smid).unwrap().span,
            Some(Span::new(0u32, 7u32))
        );
    }

    /// A chained call `f(1)(2)` widens twice: the inner `App` spans
    /// `f(1)` and the outer spans the whole of `f(1)(2)`.
    #[test]
    fn chained_call_applications_widen_cumulatively() {
        use codespan::Span;

        let mut source_map = SourceMap::new();
        // `f(1)(2)`: callee 0..1, first tuple 1..4, second tuple 4..7.
        let callee_smid = source_map.add(0, Span::new(0u32, 1u32));
        let first_tuple = source_map.add(0, Span::new(1u32, 4u32));
        let second_tuple = source_map.add(0, Span::new(4u32, 7u32));

        let cooked = cook(
            soup(vec![
                core::var(callee_smid, free("f")),
                core::call(),
                core::arg_tuple(first_tuple, vec![num(1)]),
                core::call(),
                core::arg_tuple(second_tuple, vec![num(2)]),
            ]),
            &mut source_map,
        )
        .unwrap();

        let (outer_smid, inner) = match &*cooked.inner {
            Expr::App(smid, f, _) => (*smid, f.clone()),
            other => panic!("expected an App, got {other:?}"),
        };
        let inner_smid = match &*inner.inner {
            Expr::App(smid, _, _) => *smid,
            other => panic!("expected a nested App, got {other:?}"),
        };

        assert_eq!(
            source_map.source_info_for_smid(inner_smid).unwrap().span,
            Some(Span::new(0u32, 4u32))
        );
        assert_eq!(
            source_map.source_info_for_smid(outer_smid).unwrap().span,
            Some(Span::new(0u32, 7u32))
        );
    }

    /// Run `test` on a stack as large as `eu` has: a tree as high as the
    /// limit is dropped recursively, which overflows a debug build's 2 MiB
    /// test thread.
    fn on_large_stack(test: fn()) {
        std::thread::Builder::new()
            .stack_size(crate::common::depth::STACK_SIZE)
            .spawn(test)
            .unwrap()
            .join()
            .unwrap();
    }

    /// `1 + 1 + … + 1`, with `terms` terms: `terms` levels high.
    fn sum(terms: usize) -> RcExpr {
        let plus = core::infixl(Smid::fake(1), 50, bif("ADD"));
        let mut xs = vec![num(1)];
        for _ in 1..terms {
            xs.extend([plus.clone(), num(1)]);
        }
        soup(xs)
    }

    fn cooks(expr: RcExpr) -> bool {
        match cook(expr, &mut SourceMap::new()) {
            Ok(_) => true,
            Err(CoreError::NestedTooDeeply(_)) => false,
            Err(e) => panic!("unexpected error {e}"),
        }
    }

    /// eu-92f0m.7: the limit on the height of the cooked tree is exact for
    /// chains of left- and right-associative operators and of prefixes.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    pub fn test_operator_chain_depth_limit() {
        on_large_stack(|| {
            assert!(cooks(sum(MAX_EXPRESSION_DEPTH)));
            assert!(!cooks(sum(MAX_EXPRESSION_DEPTH + 1)));

            let right = |terms: usize| {
                let cons = core::infixr(Smid::fake(1), 50, bif("CONS"));
                let mut xs = vec![num(1)];
                for _ in 1..terms {
                    xs.extend([cons.clone(), num(1)]);
                }
                soup(xs)
            };
            assert!(cooks(right(MAX_EXPRESSION_DEPTH)));
            assert!(!cooks(right(MAX_EXPRESSION_DEPTH + 1)));

            let prefixes = |n: usize| {
                let neg = core::prefix(Smid::fake(1), 88, bif("NEG"));
                let mut xs = vec![neg; n];
                xs.push(num(1));
                soup(xs)
            };
            assert!(cooks(prefixes(MAX_EXPRESSION_DEPTH - 1)));
            assert!(!cooks(prefixes(MAX_EXPRESSION_DEPTH)));
        });
    }

    /// eu-92f0m.7: height adds up through nesting, but not across siblings.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    pub fn test_depth_limit_counts_nesting_not_size() {
        on_large_stack(|| {
            let half = MAX_EXPRESSION_DEPTH / 2 + 1;
            let list = core::list(Smid::fake(1), vec![sum(half), sum(half), sum(half)]);
            assert!(cooks(list.clone()));

            // Lists nested directly in each other, with no operators.
            let nested =
                |levels| (1..levels).fold(num(1), |e, _| core::list(Smid::fake(1), vec![e]));
            assert!(cooks(nested(MAX_EXPRESSION_DEPTH)));
            assert!(!cooks(nested(MAX_EXPRESSION_DEPTH + 1)));

            // The parenthesised list is the first term of another chain.
            let plus = core::infixl(Smid::fake(1), 50, bif("ADD"));
            let mut xs = vec![soup(vec![list])];
            for _ in 1..half {
                xs.extend([plus.clone(), num(1)]);
            }
            assert!(!cooks(soup(xs)));
        });
    }

    /// eu-92f0m.7: the scopes and metadata that merging units puts around a
    /// program do not count, so the limit is the same whether or not the
    /// prelude is compiled in, and never reported at one of them.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    pub fn test_depth_limit_ignores_what_wraps_the_program() {
        fn program(value: RcExpr, wrappers: usize) -> RcExpr {
            let unit = let_(vec![("r".to_string(), value)], var(free("r")));
            (0..wrappers).fold(unit, |e, _| {
                let scope = let_(vec![("p".to_string(), num(1))], e);
                core::meta(Smid::fake(9), scope, num(2))
            })
        }
        fn refused_at(expr: RcExpr) -> Smid {
            match cook(expr, &mut SourceMap::new()) {
                Err(CoreError::NestedTooDeeply(s)) => s,
                _ => panic!("expected it to be nested too deeply"),
            }
        }
        on_large_stack(|| {
            let nested =
                |levels| (1..levels).fold(num(1), |e, _| core::list(Smid::fake(3), vec![e]));
            for wrappers in [0, 1, 20] {
                assert!(cooks(program(sum(MAX_EXPRESSION_DEPTH), wrappers)));
                assert!(cooks(program(nested(MAX_EXPRESSION_DEPTH), wrappers)));
                let too_deep = program(nested(MAX_EXPRESSION_DEPTH + 1), wrappers);
                assert_eq!(refused_at(too_deep), Smid::fake(3));
            }

            // Collected inputs are in a list with no location, so the error is
            // at the highest expression in it that has one.
            let collected = list(vec![num(1), nested(MAX_EXPRESSION_DEPTH), num(2)]);
            assert_eq!(refused_at(program(collected, 1)), Smid::fake(3));
        });
    }
}
