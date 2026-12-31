//! Type unification for eucalypt's gradual type system.
//!
//! Provides first-order unification with occurs check, substitution application,
//! and polymorphic scheme instantiation (freshening).
//!
//! Used by the bidirectional type checker to handle polymorphic functions such
//! as `map : (a -> b) -> [a] -> [b]`.
//!
//! ## Higher-kinded types (B1)
//!
//! `Con`/`App` decomposition: `unify(App(f1, x1), App(f2, x2))` recurses on
//! both the head and the argument.  This allows `unify(App(Var(m), a),
//! App(Con("List"), number))` to bind `m = Con("List")` and `a = number`.
//!
//! Kind-aware variable binding: when binding `Var(id, kind)` to a type, the
//! type must have the same kind.  A kind mismatch produces a `KindMismatch`
//! error rather than silently binding to an ill-kinded type.
//!
//! `Forall` nodes are instantiated (freshened) before unification.

use std::collections::{HashMap, HashSet};

use crate::core::typecheck::subtype::{is_arg_subtype, is_subtype};
use crate::core::typecheck::types::{
    kind_of, unfold_mu, variants_of, Constraint, FieldPresence, Kind, ListShape, Type, TypeScheme,
    TypeVarId,
};

// ── Beta reduction ────────────────────────────────────────────────────────────

/// Perform one step of beta reduction on `App(Lam(x, body), arg)`.
///
/// Returns the reduced type if `ty` is a beta-redex, otherwise returns
/// `ty.clone()`.  Does not recurse — callers must apply this after
/// substitution for full normalisation.
pub fn beta_reduce(ty: &Type) -> Type {
    if let Type::App(f, arg) = ty {
        if let Type::Lam(x, body) = f.as_ref() {
            return structural_subst(body, x, arg);
        }
    }
    ty.clone()
}

/// Single-pass structural substitution: replace every free occurrence of `var`
/// in `pattern` with `concrete`, WITHOUT re-applying to `concrete`.
///
/// Unlike `apply_subst`, this does not recurse into `concrete` after placing it.
/// This is required for beta reduction of `Lam` bodies where `concrete` may
/// itself contain `var` (e.g. `m [a]` when `var = a`).
pub fn structural_subst(pattern: &Type, var: &TypeVarId, concrete: &Type) -> Type {
    match pattern {
        Type::Var(id, _) if id == var => concrete.clone(),
        Type::Var(_, _) => pattern.clone(),
        Type::App(f, x) => {
            let new_f = structural_subst(f, var, concrete);
            let new_x = structural_subst(x, var, concrete);
            // After substitution, check for a new beta-redex.
            beta_reduce(&Type::App(Box::new(new_f), Box::new(new_x)))
        }
        Type::Con(_) => pattern.clone(),
        Type::Function(a, b) => Type::Function(
            Box::new(structural_subst(a, var, concrete)),
            Box::new(structural_subst(b, var, concrete)),
        ),
        Type::Record { fields, open, rows } => Type::Record {
            fields: fields
                .iter()
                .map(|(k, fp)| {
                    (
                        k.clone(),
                        fp.clone().map_type(|v| structural_subst(&v, var, concrete)),
                    )
                })
                .collect(),
            open: *open,
            rows: rows.clone(),
        },
        Type::Union(vs) => Type::Union(
            vs.iter()
                .map(|v| structural_subst(v, var, concrete))
                .collect(),
        ),
        Type::Tuple(elems) => Type::Tuple(
            elems
                .iter()
                .map(|e| structural_subst(e, var, concrete))
                .collect(),
        ),
        Type::PrefixList { prefix, tail } => Type::prefix_list(
            prefix
                .iter()
                .map(|p| structural_subst(p, var, concrete))
                .collect(),
            structural_subst(tail, var, concrete),
        ),
        Type::Forall(binders, body) => {
            if binders.iter().any(|(id, _)| id == var) {
                // `var` is bound here — do not substitute inside.
                pattern.clone()
            } else {
                Type::Forall(
                    binders.clone(),
                    Box::new(structural_subst(body, var, concrete)),
                )
            }
        }
        Type::Mu(x, body) => {
            if x == var {
                pattern.clone()
            } else {
                Type::Mu(x.clone(), Box::new(structural_subst(body, var, concrete)))
            }
        }
        Type::Lam(x, body) => {
            if x == var {
                // `var` is bound by this Lam — do not substitute inside.
                pattern.clone()
            } else {
                Type::Lam(x.clone(), Box::new(structural_subst(body, var, concrete)))
            }
        }
        other => other.clone(),
    }
}

/// A mapping from type variable identifiers to their concrete types.
#[derive(Debug, Clone, Default)]
pub struct Substitution {
    types: HashMap<TypeVarId, Type>,
    /// The variables that stand only for what has been found so far, such as
    /// the `a` of an `a → a → a` given its first argument. One may still be
    /// widened to take in another list (see [`widen_to_take`]). A variable that
    /// a function argument has to be given as it is, such as the `a` of
    /// `(a → b) → [a] → [b]`, is not among them: widening it would pass a triple
    /// to a function of pairs.
    found: HashSet<TypeVarId>,
    /// The variables that a function argument has to be given, which never join
    /// `found`: the function may come before any value is found for one.
    given: HashSet<TypeVarId>,
    /// How many types of the argument the types being unified are within.
    depth: usize,
    /// The variables left unsolved in the argument being unified, for the items
    /// of a tuple within it that has a string or symbol (see [`unify_lists`]).
    left: HashSet<TypeVarId>,
    /// The type, narrower than its own, of each variable that has met only lists
    /// of the same literals: `types` has a `[symbol]` for `[:asc]` twice, and this
    /// has the `[:asc]`. Only the result of a finished call is given it (see
    /// [`Substitution::narrowed`]): what comes next in the call may be `[:desc]`.
    narrow: HashMap<TypeVarId, Type>,
}

impl Substitution {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn get(&self, id: &TypeVarId) -> Option<&Type> {
        self.types.get(id)
    }

    pub fn contains_key(&self, id: &TypeVarId) -> bool {
        self.types.contains_key(id)
    }

    pub fn is_empty(&self) -> bool {
        self.types.is_empty()
    }

    /// Take the narrower types that variables have, to give them back with
    /// [`Substitution::set_narrow`] once an argument is known to suit them.
    pub fn take_narrow(&mut self) -> HashMap<TypeVarId, Type> {
        std::mem::take(&mut self.narrow)
    }

    pub fn set_narrow(&mut self, narrow: HashMap<TypeVarId, Type>) {
        self.narrow = narrow;
    }

    /// `result`, the type of a finished call, with each variable replaced by the
    /// narrowest type known for it. The type of a function is given the types that
    /// variables stand for: it may take more than has been found so far.
    pub fn narrowed(&self, result: &Type) -> Type {
        let result_type = apply_subst(result, self);
        if self.narrow.is_empty() || has_function(&result_type) {
            return result_type;
        }
        let mut subst = self.clone();
        subst.types.extend(self.narrow.clone());
        apply_subst(result, &subst)
    }

    /// Bind `id` to `ty` for good.
    pub fn insert(&mut self, id: TypeVarId, ty: Type) {
        self.found.remove(&id);
        if let Type::Var(other, _) = &ty {
            if self.given.contains(&id) {
                self.keep_as_bound(other);
            }
        }
        self.types.insert(id, ty);
    }

    /// Bind `id` to the type `ty` of a value found for it.
    fn insert_found(&mut self, id: TypeVarId, ty: Type) {
        self.insert(id.clone(), ty);
        if !self.given.contains(&id) {
            self.found.insert(id);
        }
    }

    fn remove(&mut self, id: &TypeVarId) {
        self.found.remove(id);
        self.types.remove(id);
    }

    /// The variable, at the end of those bound to one another from `id`, that is
    /// bound to a type, if there is one.
    fn bound_variable<'a>(&'a self, id: &'a TypeVarId) -> Option<&'a TypeVarId> {
        let mut id = id;
        loop {
            match self.types.get(id)? {
                Type::Var(next, _) => id = next,
                _ => return Some(id),
            }
        }
    }

    /// Never widen `id`, or the variable at the end of those that it stands for.
    fn keep_as_bound(&mut self, id: &TypeVarId) {
        let mut id = id;
        while let Some(Type::Var(next, _)) = self.types.get(id) {
            id = next;
        }
        let id = id.clone();
        self.found.remove(&id);
        self.given.insert(id);
    }

    /// Never widen the variables of a parameter's type `param` that stand for
    /// what a function in the argument is given, such as the `a` of `a → b`,
    /// `[a → b]` or `(a → b) | null`.
    pub fn keep_what_functions_take(&mut self, param: &Type) {
        fn visit(ty: &Type, is_taken: bool, subst: &mut Substitution) {
            match ty {
                Type::Function(taken, result) => {
                    visit(taken, !is_taken, subst);
                    visit(result, is_taken, subst);
                }
                Type::Var(id, _) if is_taken => subst.keep_as_bound(id),
                _ => ty.for_each_child(&mut |child| visit(child, is_taken, subst)),
            }
        }
        visit(param, false, self);
    }
}

impl FromIterator<(TypeVarId, Type)> for Substitution {
    fn from_iter<I: IntoIterator<Item = (TypeVarId, Type)>>(bindings: I) -> Self {
        Substitution {
            types: bindings.into_iter().collect(),
            ..Substitution::default()
        }
    }
}

impl<const N: usize> From<[(TypeVarId, Type); N]> for Substitution {
    fn from(bindings: [(TypeVarId, Type); N]) -> Self {
        bindings.into_iter().collect()
    }
}

/// Errors that can arise during unification.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnifyError {
    /// The two types cannot be unified (structural mismatch).
    Mismatch(Type, Type),
    /// A type variable occurs in the type being unified with it (infinite type).
    OccursCheck(TypeVarId, Type),
    /// A kind mismatch prevented unification.
    KindMismatch(Kind, Kind),
}

impl std::fmt::Display for UnifyError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            UnifyError::Mismatch(t1, t2) => write!(f, "cannot unify {t1} with {t2}"),
            UnifyError::OccursCheck(v, t) => {
                write!(f, "type variable {v} occurs in {t} (infinite type)")
            }
            UnifyError::KindMismatch(k1, k2) => {
                write!(f, "kind mismatch: expected {k1}, got {k2}")
            }
        }
    }
}

/// Attempt to unify `t1`, the type wanted, with `t2`, the type found, updating
/// `subst` in place.
///
/// The order matters for lists: a list is a tuple if its items suit, whatever its
/// length, but a tuple is not one of another length.
pub fn unify(t1: &Type, t2: &Type, subst: &mut Substitution) -> Result<(), UnifyError> {
    let result = unify_co(t1, t2, subst, &mut Vec::new());
    subst.left.clear();
    result
}

/// [`unify`], given the pairs with a recursive type that are assumed to unify
/// because they are being, or have been, unified.
fn unify_co(
    t1: &Type,
    t2: &Type,
    subst: &mut Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> Result<(), UnifyError> {
    subst.depth += 1;
    let result = unify_types(t1, t2, subst, assumed);
    subst.depth -= 1;
    result
}

/// [`unify_co`], once [`Substitution::depth`] counts these types.
fn unify_types(
    t1: &Type,
    t2: &Type,
    subst: &mut Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> Result<(), UnifyError> {
    if let Type::Var(id, _) = t1 {
        let narrow = narrow_to_take(id, t2, subst, assumed);
        let widened = widen_to_take(id, t2, subst, assumed);
        if let Some(bound) = subst.bound_variable(id).cloned() {
            match narrow {
                Some(ty) if ty != subst.types[&bound] => subst.narrow.insert(bound, ty),
                _ => subst.narrow.remove(&bound),
            };
        }
        if widened {
            return Ok(());
        }
    }
    let t1 = resolve(t1, subst);
    let t2 = resolve(t2, subst);

    match (&t1, &t2) {
        // Gradual boundary: `any` unifies with everything.
        (Type::Any, _) | (_, Type::Any) => Ok(()),

        // Identical types.
        (t1, t2) if t1 == t2 => Ok(()),

        // ── Higher-order pattern unification ────────────────────────────────
        //
        // When one side is `App(Var(m, * → *), Var(x, *))` and `m` is unsolved,
        // and the other side is a CONCRETE structural type (Function, Record,
        // Con, Tuple, Union — NOT a plain Var or App), construct `Lam(x, rhs)`
        // and bind `m = Lam(x, rhs)`.
        //
        // We specifically exclude `Var` from the rhs because an uninstantiated
        // variable on the rhs may later unify with a concrete type that would
        // give us better information.  Binding eagerly against a Var would fix
        // the functor as a constant (λ_. a) which is almost always wrong.
        //
        // This is the Miller pattern fragment: the argument must be a Var
        // (guarantees decidability and most-general unifiers).
        (Type::App(lhs_f, lhs_x), rhs)
            if !matches!(rhs, Type::App(_, _) | Type::Var(_, _))
                && matches!(lhs_f.as_ref(), Type::Var(_, Kind::Arrow(_, _)))
                && matches!(lhs_x.as_ref(), Type::Var(_, Kind::Star))
                && matches!(lhs_f.as_ref(), Type::Var(m, _) if !subst.contains_key(m)) =>
        {
            let (m, x) = match (lhs_f.as_ref(), lhs_x.as_ref()) {
                (Type::Var(m, _), Type::Var(x, _)) => (m.clone(), x.clone()),
                _ => unreachable!(),
            };
            let rhs = apply_subst(rhs, subst);
            if occurs(&m, &rhs) {
                return Err(UnifyError::OccursCheck(m, rhs));
            }
            let lam = Type::Lam(x, Box::new(rhs));
            subst.insert(m, lam);
            Ok(())
        }
        // Symmetric: rhs is App(Var(m, * → *), Var(x, *)) and lhs is a concrete structural type.
        (lhs, Type::App(rhs_f, rhs_x))
            if !matches!(lhs, Type::App(_, _) | Type::Var(_, _))
                && matches!(rhs_f.as_ref(), Type::Var(_, Kind::Arrow(_, _)))
                && matches!(rhs_x.as_ref(), Type::Var(_, Kind::Star))
                && matches!(rhs_f.as_ref(), Type::Var(m, _) if !subst.contains_key(m)) =>
        {
            let (m, x) = match (rhs_f.as_ref(), rhs_x.as_ref()) {
                (Type::Var(m, _), Type::Var(x, _)) => (m.clone(), x.clone()),
                _ => unreachable!(),
            };
            let lhs = apply_subst(lhs, subst);
            if occurs(&m, &lhs) {
                return Err(UnifyError::OccursCheck(m, lhs));
            }
            let lam = Type::Lam(x, Box::new(lhs));
            subst.insert(m, lam);
            Ok(())
        }

        // An alias whose type is still being inferred may be anything.
        (Type::Var(id, _), rhs)
            if id.is_for_alias()
                && !matches!(rhs, Type::Var(other, _) if !other.is_for_alias()) =>
        {
            Ok(())
        }
        (lhs, Type::Var(id, _)) if id.is_for_alias() && !matches!(lhs, Type::Var(..)) => Ok(()),

        (Type::Var(id, _), _) if subst.left.contains(id) => Ok(()),

        // Type variable on the left — bind it (kind-aware).
        (Type::Var(id, kind), rhs) if !id.is_for_alias() => {
            let id = id.clone();
            let kind = kind.clone();
            let rhs = apply_subst(rhs, subst);
            bind_var(id.clone(), kind, rhs, subst)?;
            if let Some(ty) = subst.get(&id).cloned() {
                subst.insert_found(id, ty);
            }
            Ok(())
        }

        // Type variable on the right — bind it (kind-aware).
        (lhs, Type::Var(id, kind)) => {
            let id = id.clone();
            let kind = kind.clone();
            let lhs = apply_subst(lhs, subst);
            bind_var(id, kind, lhs, subst)
        }

        // Literal ↔ base widening.
        (Type::LiteralSymbol(_), Type::Symbol) | (Type::Symbol, Type::LiteralSymbol(_)) => Ok(()),
        (Type::LiteralString(_), Type::String) | (Type::String, Type::LiteralString(_)) => Ok(()),

        // Constructor name — must match exactly (handled by `t1 == t2` above for same name;
        // different names are a mismatch).
        (Type::Con(a), Type::Con(b)) if a != b => Err(UnifyError::Mismatch(t1.clone(), t2.clone())),

        // Lists: tuples, prefix lists, `NonEmpty` and `[T]`.
        _ if ListShape::of(&t1).is_some() && ListShape::of(&t2).is_some() => {
            let (wanted, found) = (ListShape::of(&t1).unwrap(), ListShape::of(&t2).unwrap());
            let mut trial = subst.clone();
            if !unify_lists(wanted, found, &mut trial, assumed)? {
                return Err(UnifyError::Mismatch(
                    apply_subst(&t1, subst),
                    apply_subst(&t2, subst),
                ));
            }
            *subst = trial;
            Ok(())
        }

        // Constructor application — decompose.
        (Type::App(f1, x1), Type::App(f2, x2)) => {
            let (f1, x1, f2, x2) = (f1.clone(), x1.clone(), f2.clone(), x2.clone());
            unify_co(&f1, &f2, subst, assumed)?;
            unify_co(&x1, &x2, subst, assumed)
        }

        // Forall: instantiate (freshen) both and unify the bodies.
        (Type::Forall(binders, body), other) => {
            let freshened = freshen_forall(binders, body, &mut 0);
            unify_co(&freshened, other, subst, assumed)
        }
        (other, Type::Forall(binders, body)) => {
            let freshened = freshen_forall(binders, body, &mut 0);
            unify_co(other, &freshened, subst, assumed)
        }

        // Structural: function types.
        (Type::Function(a1, b1), Type::Function(a2, b2)) => {
            let (a1, b1, a2, b2) = (a1.clone(), b1.clone(), a2.clone(), b2.clone());
            // Parameters are contravariant: swap, so the union rule below
            // (which fires only for a union on the right, the argument side)
            // sees the callback's expected parameter on the right.
            unify_co(&a2, &a1, subst, assumed)?;
            unify_co(&b1, &b2, subst, assumed)
        }

        // Structural: record types.
        (
            Type::Record {
                fields: f1,
                open: open1,
                rows: rows1,
            },
            Type::Record {
                fields: f2,
                open: open2,
                rows: rows2,
            },
        ) => {
            let (f1, open1, rows1) = (f1.clone(), *open1, rows1.clone());
            let (f2, open2, rows2) = (f2.clone(), *open2, rows2.clone());

            // Unify common fields.
            let common_keys: Vec<String> =
                f1.keys().filter(|k| f2.contains_key(*k)).cloned().collect();
            for k in &common_keys {
                unify_co(f1[k].ty(), f2[k].ty(), subst, assumed)?;
            }

            let f1_only: Vec<&String> = f1.keys().filter(|k| !f2.contains_key(*k)).collect();
            if !f1_only.is_empty() && rows2.is_empty() {
                return Err(UnifyError::Mismatch(
                    Type::Record {
                        fields: f1.clone(),
                        open: open1,
                        rows: rows1.clone(),
                    },
                    Type::Record {
                        fields: f2.clone(),
                        open: open2,
                        rows: rows2.clone(),
                    },
                ));
            }
            let f2_only: Vec<&String> = f2.keys().filter(|k| !f1.contains_key(*k)).collect();
            if !f2_only.is_empty() && !open1 && rows1.is_empty() {
                return Err(UnifyError::Mismatch(
                    Type::Record {
                        fields: f1.clone(),
                        open: open1,
                        rows: rows1.clone(),
                    },
                    Type::Record {
                        fields: f2.clone(),
                        open: open2,
                        rows: rows2.clone(),
                    },
                ));
            }

            // Greedy row variable absorption.
            //
            // When both sides have no extra fields and one side has a single
            // bare row variable, bind that variable directly to the other side's
            // row variable (as a plain `Var`) rather than wrapping it in a
            // `Record`.  This prevents circular substitutions of the form
            // `{..r2} ↦ {..r1}` and `{..r1} ↦ {..r2}` which would cause
            // `apply_subst` to loop indefinitely.
            for r1 in &rows1 {
                let r1_resolved = apply_subst(&Type::var(r1.clone()), subst);
                if matches!(r1_resolved, Type::Var(_, _)) {
                    let extra: std::collections::BTreeMap<String, FieldPresence> = f2
                        .iter()
                        .filter(|(k, _)| !f1.contains_key(*k))
                        .map(|(k, fp)| (k.clone(), fp.clone().map_type(|v| apply_subst(&v, subst))))
                        .collect();
                    // When the extra fields are empty and the other side has
                    // exactly one bare row variable, alias directly to avoid
                    // circular Record substitutions.
                    let extra_ty = if extra.is_empty() && rows2.len() == 1 {
                        Type::var(rows2[0].clone())
                    } else {
                        Type::Record {
                            // Preserve the source record's open flag only when
                            // there are extra fields or row variables to carry.
                            // When extra is empty and rows2 is empty, the row
                            // variable binds to a closed empty record — this
                            // prevents synthesised open literals (open: true,
                            // rows: []) from propagating spurious openness into
                            // the result type of a row-polymorphic function call.
                            open: (!extra.is_empty() && open2) || !rows2.is_empty(),
                            fields: extra,
                            rows: rows2.clone(),
                        }
                    };
                    if !occurs(r1, &extra_ty) {
                        subst.insert(r1.clone(), extra_ty);
                    }
                }
            }
            for r2 in &rows2 {
                // Skip if this row variable is already covered by a direct
                // alias added in the rows1 loop — binding it again would
                // create a cycle (e.g. `_t2 ↦ Var(r1)` then `r1 ↦ Var(_t2)`).
                let covered = rows1.iter().any(|r| {
                    subst
                        .get(r)
                        .map(|t| *t == Type::var(r2.clone()))
                        .unwrap_or(false)
                });
                if covered {
                    continue;
                }

                let r2_resolved = apply_subst(&Type::var(r2.clone()), subst);
                if matches!(r2_resolved, Type::Var(_, _)) {
                    let extra: std::collections::BTreeMap<String, FieldPresence> = f1
                        .iter()
                        .filter(|(k, _)| !f2.contains_key(*k))
                        .map(|(k, fp)| (k.clone(), fp.clone().map_type(|v| apply_subst(&v, subst))))
                        .collect();
                    let extra_ty = if extra.is_empty() && rows1.len() == 1 {
                        Type::var(rows1[0].clone())
                    } else {
                        Type::Record {
                            // Symmetric with r1 loop: only propagate openness
                            // when there are actual extra fields or row variables.
                            open: (!extra.is_empty() && open1) || !rows1.is_empty(),
                            fields: extra,
                            rows: rows1.clone(),
                        }
                    };
                    if !occurs(r2, &extra_ty) {
                        subst.insert(r2.clone(), extra_ty);
                    }
                }
            }

            Ok(())
        }

        // block unified with a closed record: bind the block's value type to the
        // union of the record's field types.
        (
            Type::App(block_head, t),
            Type::Record {
                fields,
                open: false,
                rows,
            },
        ) if matches!(block_head.as_ref(), Type::Con(n) if n == "block") && rows.is_empty() => {
            let t = t.clone();
            let fields = fields.clone();
            let value_union = Type::union(fields.values().map(|fp| apply_subst(fp.ty(), subst)));
            unify_co(&t, &value_union, subst, assumed)
        }
        (
            Type::Record {
                fields,
                open: false,
                rows,
            },
            Type::App(block_head, t),
        ) if matches!(block_head.as_ref(), Type::Con(n) if n == "block") && rows.is_empty() => {
            let t = t.clone();
            let fields = fields.clone();
            let value_union = Type::union(fields.values().map(|fp| apply_subst(fp.ty(), subst)));
            unify_co(&value_union, &t, subst, assumed)
        }
        // block unified with an open/row-variable record: bind to `any`.
        (Type::App(block_head, t), Type::Record { .. }) if matches!(block_head.as_ref(), Type::Con(n) if n == "block") =>
        {
            let t = t.clone();
            unify_co(&t, &Type::Any, subst, assumed)
        }
        (Type::Record { .. }, Type::App(block_head, t)) if matches!(block_head.as_ref(), Type::Con(n) if n == "block") =>
        {
            let t = t.clone();
            unify_co(&Type::Any, &t, subst, assumed)
        }

        // A union on the argument (right) side against a concrete non-union
        // type: every variant must unify with it, under one trial
        // substitution committed only on success.  This lets a list of
        // records with differing fields, whose element type is a union of
        // record types, satisfy `block(a)` (eu-oaz72.169).  Deliberately
        // one-sided: a union *parameter* such as `:asc | :desc` must not
        // accept an argument merely because each variant widens to it.
        (other, Type::Union(variants)) if !matches!(other, Type::Union(_) | Type::Var(..)) => {
            let mut trial = subst.clone();
            variants
                .iter()
                .try_for_each(|v| unify_co(other, v, &mut trial, assumed))?;
            *subst = trial;
            Ok(())
        }

        // Recursive type (Mu): unfold once and unify, assuming that this pair
        // unifies. Two recursive types unfold for ever, so a pair met again
        // holds. A pair that fails takes back what was assumed beneath it.
        (Type::Mu(..), _) | (_, Type::Mu(..)) => {
            let (t1, t2) = (apply_subst(&t1, subst), apply_subst(&t2, subst));
            let pair = (t1.clone(), t2.clone());
            if assumed.contains(&pair) {
                return Ok(());
            }
            // With no variable to solve, two ways of writing one type unify,
            // which subtyping finds without writing the unfolded type out.
            if t1.is_closed() && t2.is_closed() && is_subtype(&t1, &t2) && is_subtype(&t2, &t1) {
                return Ok(());
            }
            let mark = assumed.len();
            assumed.push(pair);
            let result = match (&t1, &t2) {
                (Type::Mu(x, body), _) => unify_co(&unfold_mu(x, body, &t1), &t2, subst, assumed),
                (_, Type::Mu(x, body)) => unify_co(&t1, &unfold_mu(x, body, &t2), subst, assumed),
                _ => unreachable!(),
            };
            if result.is_err() {
                assumed.truncate(mark);
            }
            result
        }

        // Everything else is a structural mismatch.
        (lhs, rhs) => Err(UnifyError::Mismatch(lhs.clone(), rhs.clone())),
    }
}

/// Turn round each variable of `given` that `subst` has made stand for another
/// variable, so that the other stands for it.
///
/// A variable that the caller of a function chooses is then still seen as one,
/// not as a variable that a call in its body has yet to solve.
pub fn keep_given(given: &[TypeVarId], subst: &mut Substitution) {
    for var in given {
        let Some(bound) = subst.get(var) else {
            continue;
        };
        if let Type::Var(other, kind) = apply_subst(bound, subst) {
            if other != *var && !given.contains(&other) {
                subst.remove(var);
                subst.insert(other, Type::Var(var.clone(), kind));
            }
        }
    }
}

/// `ty` with what its head stands for in place of a variable, and with the
/// variables beneath left as they are where [`unify_co`] goes on to its parts, so
/// that it sees which part is a variable.
fn resolve(ty: &Type, subst: &Substitution) -> Type {
    fn has_known_constructor(ty: &Type) -> bool {
        match ty {
            Type::App(head, _) => has_known_constructor(head),
            _ => matches!(ty, Type::Con(_)),
        }
    }
    match ty {
        Type::Var(id, _) => match subst.get(id) {
            Some(bound) => resolve(bound, subst),
            None => ty.clone(),
        },
        Type::Function(..) | Type::Tuple(_) | Type::PrefixList { .. } => ty.clone(),
        Type::App(..) if has_known_constructor(ty) => ty.clone(),
        Type::Record { rows, .. } if rows.is_empty() => ty.clone(),
        _ => apply_subst(ty, subst),
    }
}

/// Unify a list wanted with a list found, or say that the one found does not suit:
/// the rule is that of [`is_arg_subtype`], with variables to solve.
fn unify_lists(
    wanted: ListShape,
    found: ListShape,
    subst: &mut Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> Result<bool, UnifyError> {
    let (known, needed) = (found.prefix.len(), wanted.prefix.len());
    let is_length_wrong = match (found.tail, wanted.tail) {
        (None, None) => known != needed,
        (None, Some(_)) => known < needed,
        (Some(_), None) => known > needed,
        (Some(_), Some(_)) => false,
    };
    if is_length_wrong {
        return Ok(false);
    }
    for (place, item) in wanted.prefix.iter().zip(found.prefix) {
        unify_co(place, item, subst, assumed)?;
    }
    if known >= needed {
        let Some(place) = wanted.tail else {
            return Ok(true);
        };
        let unsolved = match resolve(place, subst) {
            Type::Var(id, _) => Some(id),
            _ => None,
        };
        let named = &found.prefix[needed..];
        let rest = named.iter().chain(found.tail);
        let rest = Type::union(rest.map(|item| apply_subst(item, subst)));
        // Any items will do in a list that has no more.
        if rest == Type::Never && unsolved.is_none() {
            return Ok(true);
        }
        // The items of `[[:asc]] concat` may be wanted as `:asc | :desc` or as
        // `symbol`, so the variable for them is left unsolved. A tuple that a
        // variable stands for has lost its literals, so `symbol` is no surer.
        if let Some(id) = unsolved {
            if subst.depth > 1 && !named.is_empty() && has_text(&rest) {
                subst.left.insert(id);
                return Ok(true);
            }
        }
        return unify_co(place, &rest, subst, assumed).map(|()| true);
    }
    let Some(rest) = found.tail else {
        return Ok(true);
    };

    // The list found does not say whether it is long enough. It is taken to be
    // if each place left takes a type that its items may have, and each of those
    // suits a place.
    let rest = apply_subst(rest, subst);
    let mut members = Vec::new();
    variants_of(&rest, MAX_UNFOLDINGS, &mut members);
    let places: Vec<&Type> = wanted.prefix[known..].iter().chain(wanted.tail).collect();
    for place in &places {
        let is_taken = std::iter::once(&rest).chain(&members).any(|item| {
            let mut trial = subst.clone();
            let unified = unify_co(place, item, &mut trial, assumed).is_ok();
            if unified {
                *subst = trial;
            }
            unified || is_arg_subtype(item, &apply_subst(place, subst))
        });
        if !is_taken {
            return Ok(false);
        }
    }
    let places: Vec<Type> = places.iter().map(|p| apply_subst(p, subst)).collect();
    Ok(members
        .iter()
        .all(|m| places.iter().any(|place| is_arg_subtype(m, place))))
}

/// How many recursive types [`unify_lists`] unfolds, one in another, to find the
/// types that an item may have.
const MAX_UNFOLDINGS: usize = 4;

/// Widen what the variable `id` stands for so that it takes in `found` too, if
/// both are lists and nothing needs the variable as it is. Says whether it did.
///
/// `same([1, 2], [1, 2, 3])`, where `same` is an `a → a → a`, is correct, and
/// gives a list of two numbers and maybe more: an `a` of `(number, number)`
/// becomes `[number, number, number…]`.
fn widen_to_take(
    id: &TypeVarId,
    found: &Type,
    subst: &mut Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> bool {
    let Some(id) = subst.bound_variable(id).cloned() else {
        return false;
    };
    if !subst.found.contains(&id)
        || matches!(found, Type::Var(other, _) if subst.bound_variable(other) == Some(&id))
    {
        return false;
    }
    let bound = apply_subst(&subst.types[&id], subst);
    let found = apply_subst(found, subst);
    // A list of `:asc | :desc` is one of the types that its items may have.
    let has_choice = as_one_list(&bound)
        .and_then(|list| ListShape::of(&list).map(|shape| shape.item()))
        .is_some_and(|item| matches!(item, Type::Union(_)));
    let found = match has_choice {
        true => widen_to_join(found, &bound),
        false => widen_bound(found),
    };
    if bound == found || occurs(&id, &found) {
        return false;
    }
    let mut trial = subst.clone();
    let joined = match join_lists(&bound, &found, &mut trial, assumed) {
        Some(joined) => {
            *subst = trial;
            joined
        }
        None => match join_items_in_any_order(&bound, &found) {
            Some(joined) => joined,
            None => return false,
        },
    };
    subst.insert_found(id, joined);
    true
}

/// The list type that takes in `found` and what the variable `id` has met so far,
/// with the literals that both have, if both are lists.
fn narrow_to_take(
    id: &TypeVarId,
    found: &Type,
    subst: &Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> Option<Type> {
    let id = subst.bound_variable(id)?;
    let bound = match subst.narrow.get(id) {
        Some(narrow) => narrow,
        None if subst.found.contains(id) => &subst.types[id],
        None => return None,
    };
    let bound = apply_subst(bound, subst);
    let found = widen_to_join(apply_subst(found, subst), &bound);
    join_lists(&bound, &found, &mut subst.clone(), assumed)
}

/// [`widen_bound`], except that an item of the list `found` stays as it is if the
/// list `bound` takes it only like that: `[:asc]` joins a list that may hold only
/// `:asc` as that, not as a list of symbols.
fn widen_to_join(found: Type, bound: &Type) -> Type {
    let list = as_one_list(bound);
    let Some(shape) = list.as_ref().and_then(ListShape::of) else {
        return widen_bound(found);
    };
    let item = shape.item();
    match found {
        Type::Tuple(types) => Type::Tuple(
            types
                .into_iter()
                .map(|ty| {
                    let widened = widen_bound(ty.clone());
                    let stays = is_arg_subtype(&ty, &item) && !is_arg_subtype(&widened, &item);
                    if stays {
                        ty
                    } else {
                        widened
                    }
                })
                .collect(),
        ),
        other => widen_bound(other),
    }
}

/// Whether a function is part of `ty`.
fn has_function(ty: &Type) -> bool {
    let mut found = matches!(ty, Type::Function(..));
    ty.for_each_child(&mut |child| found |= has_function(child));
    found
}

/// Whether a string or symbol, or the type of a literal one, is part of `ty`.
fn has_text(ty: &Type) -> bool {
    let mut found = matches!(
        ty,
        Type::String | Type::Symbol | Type::LiteralString(_) | Type::LiteralSymbol(_)
    );
    ty.for_each_child(&mut |child| found |= has_text(child));
    found
}

/// The narrowest list type that takes in the lists `a` and `b`, which is the
/// items they both name and then a tail, if the types of their items agree. An
/// item that one names and the other does not is a new one, of any type.
fn join_lists(
    a: &Type,
    b: &Type,
    subst: &mut Substitution,
    assumed: &mut Vec<(Type, Type)>,
) -> Option<Type> {
    match (a, b) {
        // The items of `[]`.
        (Type::Never, ty) | (ty, Type::Never) => return Some(ty.clone()),
        _ => {}
    }
    let (a, b) = (as_one_list(a)?, as_one_list(b)?);
    let (a, b) = (ListShape::of(&a)?, ListShape::of(&b)?);
    let mut join_items = |a: &Type, b: &Type| {
        if let Some(joined) = join_lists(a, b, subst, assumed) {
            return Some(joined);
        }
        if is_arg_subtype(b, a) {
            let _ = unify_co(a, b, subst, assumed);
            return Some(a.clone());
        }
        // `:asc` and `symbol` agree, but only as a `symbol`.
        if unify_co(a, b, subst, assumed).is_ok() {
            return Some(if is_arg_subtype(a, b) { b } else { a }.clone());
        }
        // `:asc` and `:desc` are a choice of the two.
        if text_type(a)? != text_type(b)? {
            return None;
        }
        Some(match is_arg_subtype(a, b) {
            true => b.clone(),
            false => Type::union([a.clone(), b.clone()]),
        })
    };
    let shared = a.prefix.len().min(b.prefix.len());
    let mut prefix = Vec::with_capacity(shared);
    for (x, y) in a.prefix.iter().zip(b.prefix) {
        prefix.push(join_items(x, y)?);
    }
    let mut rest = Vec::new();
    for item in &a.prefix[shared..] {
        rest.push(match b.tail {
            Some(tail) => join_items(item, tail)?,
            None => item.clone(),
        });
    }
    for item in &b.prefix[shared..] {
        rest.push(match a.tail {
            Some(tail) => join_items(tail, item)?,
            None => item.clone(),
        });
    }
    match (a.tail, b.tail) {
        (Some(x), Some(y)) => rest.push(join_items(x, y)?),
        (x, y) => rest.extend(x.or(y).cloned()),
    }
    Some(list_of(prefix, Type::union(rest)))
}

/// `string` or `symbol`, if `ty` is that, or a literal one, or a choice of them.
fn text_type(ty: &Type) -> Option<Type> {
    match ty {
        Type::String | Type::Symbol | Type::LiteralString(_) | Type::LiteralSymbol(_) => {
            Some(widen_bound(ty.clone()))
        }
        Type::Union(types) => {
            let first = text_type(types.first()?)?;
            let is_one = types
                .iter()
                .all(|ty| text_type(ty).as_ref() == Some(&first));
            is_one.then_some(first)
        }
        _ => None,
    }
}

/// The list type that takes in the lists `a` and `b` if their items are of the
/// same types, though not in the same places: `["s", 1]` and `[1, "s"]` are both
/// lists of numbers and strings.
fn join_items_in_any_order(a: &Type, b: &Type) -> Option<Type> {
    let (a, b) = (as_one_list(a)?, as_one_list(b)?);
    let (a, b) = (ListShape::of(&a)?, ListShape::of(&b)?);
    let (x, y) = (a.item(), b.item());
    let is_same = is_subtype(&x, &y) && is_subtype(&y, &x);
    let is_empty = a.prefix.is_empty() || b.prefix.is_empty();
    is_same.then(|| match is_empty {
        true => Type::list(x),
        false => Type::non_empty(x),
    })
}

/// The list type of `prefix` and then any number of `tail`.
fn list_of(prefix: Vec<Type>, tail: Type) -> Type {
    match prefix.as_slice() {
        _ if tail == Type::Never && !prefix.is_empty() => Type::Tuple(prefix),
        [first] if *first == tail => Type::non_empty(tail),
        _ => Type::prefix_list(prefix, tail),
    }
}

/// `ty` as one list type: itself, or the list type that takes in every variant of
/// a union of them.
fn as_one_list(ty: &Type) -> Option<Type> {
    let Type::Union(variants) = ty else {
        return ListShape::of(ty).map(|_| ty.clone());
    };
    let shapes: Vec<ListShape> = variants.iter().map(ListShape::of).collect::<Option<_>>()?;
    let shared = shapes.iter().map(|s| s.prefix.len()).min()?;
    let place = |i: usize| Type::union(shapes.iter().map(|s| s.prefix[i].clone()));
    let rest = shapes
        .iter()
        .flat_map(|s| s.prefix[shared..].iter().chain(s.tail))
        .cloned();
    Some(list_of((0..shared).map(place).collect(), Type::union(rest)))
}

/// Widen literal types to their base type before binding a type variable.
/// This prevents false positives for polymorphic functions applied to two
/// different literal values of the same base type — e.g. `min("a", "b")`
/// would otherwise bind the type variable to `"a"` and then fail to
/// unify the second argument `"b"` against it.
/// Tuples are widened component-wise, so `cons([2, :d], [[3, :c]])` does
/// not bind the variable to `(number, :d)` (eu-oaz72.127).
fn widen_bound(t: Type) -> Type {
    match t {
        Type::LiteralString(_) => Type::String,
        Type::LiteralSymbol(_) => Type::Symbol,
        Type::Tuple(ts) => Type::Tuple(ts.into_iter().map(widen_bound).collect()),
        // Two long lists need not have the same first items to be of one type.
        Type::PrefixList { .. } => match ListShape::of(&t) {
            Some(list) => Type::non_empty(widen_bound(list.item())),
            None => t,
        },
        other => other,
    }
}

/// Bind `id` (with expected kind `kind`) to `rhs`, after an occurs check and
/// kind check.
fn bind_var(
    id: TypeVarId,
    kind: Kind,
    rhs: Type,
    subst: &mut Substitution,
) -> Result<(), UnifyError> {
    if occurs(&id, &rhs) {
        return Err(UnifyError::OccursCheck(id, rhs));
    }
    let rhs = widen_bound(rhs);
    // Kind check: the rhs must have the same kind as the variable.
    let rhs_kind = kind_of(&rhs);
    if rhs_kind != kind {
        return Err(UnifyError::KindMismatch(kind, rhs_kind));
    }
    subst.insert(id, rhs);
    Ok(())
}

/// Apply a substitution to a type, replacing all bound type variables.
pub fn apply_subst(ty: &Type, subst: &Substitution) -> Type {
    if subst.is_empty() {
        return ty.clone();
    }
    match ty {
        Type::Var(id, _) => {
            if let Some(replacement) = subst.get(id) {
                apply_subst(replacement, subst)
            } else {
                ty.clone()
            }
        }
        Type::App(f, inner) => {
            let new_f = apply_subst(f, subst);
            let new_inner = apply_subst(inner, subst);
            // After applying substitution, check for a beta-redex.
            beta_reduce(&Type::App(Box::new(new_f), Box::new(new_inner)))
        }
        Type::Con(_) => ty.clone(),
        Type::Tuple(elems) => Type::Tuple(elems.iter().map(|e| apply_subst(e, subst)).collect()),
        Type::PrefixList { prefix, tail } => Type::prefix_list(
            prefix.iter().map(|p| apply_subst(p, subst)).collect(),
            apply_subst(tail, subst),
        ),
        Type::Function(a, b) => Type::Function(
            Box::new(apply_subst(a, subst)),
            Box::new(apply_subst(b, subst)),
        ),
        Type::Record { fields, open, rows } => {
            let mut merged_fields: std::collections::BTreeMap<String, FieldPresence> = fields
                .iter()
                .map(|(k, fp)| (k.clone(), fp.clone().map_type(|v| apply_subst(&v, subst))))
                .collect();

            let mut new_rows: Vec<TypeVarId> = Vec::new();
            let mut result_open = *open;
            let mut result_rows_extra: Vec<TypeVarId> = Vec::new();

            for r in rows {
                if let Some(bound) = subst.get(r).cloned() {
                    let bound = apply_subst(&bound, subst);
                    match bound {
                        Type::Record {
                            fields: extra_fields,
                            open: extra_open,
                            rows: extra_rows,
                        } => {
                            for (k, fp) in extra_fields {
                                merged_fields.entry(k).or_insert(fp);
                            }
                            if extra_open {
                                result_open = true;
                            }
                            result_rows_extra.extend(extra_rows);
                        }
                        Type::Var(new_id, _) => {
                            new_rows.push(new_id);
                        }
                        Type::Any => {
                            result_open = true;
                        }
                        _ => {
                            result_open = true;
                        }
                    }
                } else {
                    match apply_subst(&Type::var(r.clone()), subst) {
                        Type::Var(new_r, _) => new_rows.push(new_r),
                        _ => result_open = true,
                    }
                }
            }

            new_rows.extend(result_rows_extra);

            Type::Record {
                fields: merged_fields,
                open: result_open,
                rows: new_rows,
            }
        }
        Type::Union(variants) => {
            Type::Union(variants.iter().map(|v| apply_subst(v, subst)).collect())
        }
        Type::Mu(x, body) => {
            let mut inner_subst = subst.clone();
            inner_subst.remove(x);
            Type::Mu(x.clone(), Box::new(apply_subst(body, &inner_subst)))
        }
        Type::Forall(binders, body) => {
            // Binders shadow the outer subst for their own ids.
            let mut inner_subst = subst.clone();
            for (id, _) in binders {
                inner_subst.remove(id);
            }
            Type::Forall(binders.clone(), Box::new(apply_subst(body, &inner_subst)))
        }
        Type::Lam(x, body) => {
            // The parameter `x` is bound inside the Lam body — remove it
            // from the substitution when recursing into the body.
            let mut inner_subst = subst.clone();
            inner_subst.remove(x);
            Type::Lam(x.clone(), Box::new(apply_subst(body, &inner_subst)))
        }
        other => other.clone(),
    }
}

/// Instantiate a polymorphic type scheme by replacing each quantified variable
/// with a fresh type variable.
///
/// The fresh variables preserve the kind of the original variable by scanning
/// the scheme body for the first occurrence of each variable.  This ensures
/// that higher-kinded variables (`m :: * → *`) are freshened as `* → *` rather
/// than defaulting to `*`.
pub fn freshen(scheme: &TypeScheme, counter: &mut u32) -> Type {
    if scheme.vars.is_empty() {
        return scheme.body.clone();
    }

    let mut rename = Substitution::new();
    for var in &scheme.vars {
        let kind = var_kind_in_type(var, &scheme.body);
        let fresh = fresh_var_id(counter);
        rename.insert(var.clone(), Type::hk_var(fresh, kind));
    }

    apply_subst(&scheme.body, &rename)
}

/// A fresh type-variable name (`_t{n}`) from `counter`, which advances.
/// Every fresh variable the checker makes is named here, so names from
/// different sources cannot collide.
pub fn fresh_var_id(counter: &mut u32) -> TypeVarId {
    let fresh = TypeVarId(format!("_t{counter}"));
    *counter += 1;
    fresh
}

/// Instantiate a polymorphic scheme, renaming type variables to fresh names
/// throughout both the body type **and** any constraints.
///
/// The same rename map is applied to both, so that constraint variables
/// (`a` in `<(a, a) => a -> a -> a`) refer to the same fresh variables as
/// the body parameters.  This is the entry point for schemes that carry
/// operator constraints (B2).
pub fn freshen_with_constraints(scheme: &TypeScheme, counter: &mut u32) -> (Type, Vec<Constraint>) {
    if scheme.vars.is_empty() {
        let body = scheme.body.clone();
        let constraints = scheme.constraints.clone();
        return (body, constraints);
    }

    let mut rename = Substitution::new();
    for var in &scheme.vars {
        let kind = var_kind_in_type(var, &scheme.body);
        let fresh = fresh_var_id(counter);
        rename.insert(var.clone(), Type::hk_var(fresh, kind));
    }

    let body = apply_subst(&scheme.body, &rename);
    let constraints = scheme
        .constraints
        .iter()
        .map(|c| Constraint {
            function: c.function.clone(),
            args: c.args.iter().map(|a| apply_subst(a, &rename)).collect(),
        })
        .collect();

    (body, constraints)
}

/// Instantiate a `Forall` node by replacing its binders with fresh variables.
///
/// The fresh variables inherit the kind from the binder.  `counter` is used to
/// generate unique names.
pub fn freshen_forall(binders: &[(TypeVarId, Kind)], body: &Type, counter: &mut u32) -> Type {
    let mut rename = Substitution::new();
    for (id, kind) in binders {
        let fresh = fresh_var_id(counter);
        rename.insert(id.clone(), Type::hk_var(fresh, kind.clone()));
    }
    apply_subst(body, &rename)
}

/// Look up the kind of a free type variable by scanning the type body.
///
/// Returns the kind of the first occurrence of `var` found in `ty`.
/// Falls back to `Kind::Star` if the variable is not found (should not happen
/// when `var` is known to be free in `ty`).
pub fn var_kind_in_type(var: &TypeVarId, ty: &Type) -> Kind {
    match ty {
        Type::Var(id, kind) if id == var => kind.clone(),
        Type::App(f, x) => {
            let k = var_kind_in_type(var, f);
            if k != Kind::Star {
                return k;
            }
            var_kind_in_type(var, x)
        }
        Type::Function(a, b) => {
            let k = var_kind_in_type(var, a);
            if k != Kind::Star {
                return k;
            }
            var_kind_in_type(var, b)
        }
        Type::Record { fields, .. } => {
            for fp in fields.values() {
                let k = var_kind_in_type(var, fp.ty());
                if k != Kind::Star {
                    return k;
                }
            }
            Kind::Star
        }
        Type::Tuple(elems) => {
            for e in elems {
                let k = var_kind_in_type(var, e);
                if k != Kind::Star {
                    return k;
                }
            }
            Kind::Star
        }
        Type::PrefixList { prefix, tail } => {
            for e in prefix.iter().chain(std::iter::once(tail.as_ref())) {
                let k = var_kind_in_type(var, e);
                if k != Kind::Star {
                    return k;
                }
            }
            Kind::Star
        }
        Type::Union(variants) => {
            for v in variants {
                let k = var_kind_in_type(var, v);
                if k != Kind::Star {
                    return k;
                }
            }
            Kind::Star
        }
        Type::Forall(binders, body) => {
            if binders.iter().any(|(b, _)| b == var) {
                // var is bound — not free here.
                Kind::Star
            } else {
                var_kind_in_type(var, body)
            }
        }
        Type::Mu(x, body) => {
            if x == var {
                Kind::Star
            } else {
                var_kind_in_type(var, body)
            }
        }
        Type::Lam(x, body) => {
            if x == var {
                Kind::Star
            } else {
                var_kind_in_type(var, body)
            }
        }
        _ => Kind::Star,
    }
}

/// Lift a `Type` into a `TypeScheme` by collecting all free type variables.
pub fn infer_scheme(ty: Type) -> TypeScheme {
    let mut vars: Vec<TypeVarId> = Vec::new();
    let mut seen: HashSet<TypeVarId> = HashSet::new();
    collect_free_vars(&ty, &mut vars, &mut seen);
    if vars.is_empty() {
        TypeScheme::mono(ty)
    } else {
        TypeScheme::poly(vars, ty)
    }
}

/// The free type variables of `ty` whose kind is not `*` (higher-kinded
/// variables such as `m :: * → *`), each with its kind, in order of first
/// appearance.
pub fn free_higher_kinded_vars(ty: &Type) -> Vec<(TypeVarId, Kind)> {
    let mut vars: Vec<TypeVarId> = Vec::new();
    let mut seen: HashSet<TypeVarId> = HashSet::new();
    collect_free_vars(ty, &mut vars, &mut seen);
    // `collect_free_vars` scopes `seen` per binder, so a variable free under
    // several `forall`s is listed once per occurrence there.
    let mut unique: HashSet<TypeVarId> = HashSet::new();
    vars.retain(|v| unique.insert(v.clone()));
    vars.into_iter()
        .filter_map(|v| {
            let kind = var_kind_in_type(&v, ty);
            (kind != Kind::Star).then_some((v, kind))
        })
        .collect()
}

// ── Internal helpers ─────────────────────────────────────────────────────────

/// Collect all free type variables from `ty` in order of first appearance. A
/// reference to an alias is not a variable (see [`TypeVarId::for_alias`]).
fn collect_free_vars(ty: &Type, vars: &mut Vec<TypeVarId>, seen: &mut HashSet<TypeVarId>) {
    match ty {
        Type::Var(id, _) if !seen.contains(id) && !id.is_for_alias() => {
            seen.insert(id.clone());
            vars.push(id.clone());
        }
        Type::Var(_, _) => {}
        Type::App(f, inner) => {
            collect_free_vars(f, vars, seen);
            collect_free_vars(inner, vars, seen);
        }
        Type::Con(_) => {}
        Type::Function(a, b) => {
            collect_free_vars(a, vars, seen);
            collect_free_vars(b, vars, seen);
        }
        Type::Tuple(elems) => {
            for e in elems {
                collect_free_vars(e, vars, seen);
            }
        }
        Type::PrefixList { prefix, tail } => {
            for e in prefix {
                collect_free_vars(e, vars, seen);
            }
            collect_free_vars(tail, vars, seen);
        }
        Type::Record { fields, rows, .. } => {
            for fp in fields.values() {
                collect_free_vars(fp.ty(), vars, seen);
            }
            for r in rows {
                if !seen.contains(r) {
                    seen.insert(r.clone());
                    vars.push(r.clone());
                }
            }
        }
        Type::Union(variants) => {
            for v in variants {
                collect_free_vars(v, vars, seen);
            }
        }
        Type::Mu(x, body) => {
            seen.insert(x.clone());
            collect_free_vars(body, vars, seen);
        }
        Type::Forall(binders, body) => {
            // Binder vars are bound, not free.
            let mut inner_seen = seen.clone();
            for (id, _) in binders {
                inner_seen.insert(id.clone());
            }
            collect_free_vars(body, vars, &mut inner_seen);
        }
        Type::Lam(x, body) => {
            // The parameter `x` is bound in the body.
            let mut inner_seen = seen.clone();
            inner_seen.insert(x.clone());
            collect_free_vars(body, vars, &mut inner_seen);
        }
        _ => {}
    }
}

/// Returns `true` if `id` appears free in `ty` (for the occurs check).
fn occurs(id: &TypeVarId, ty: &Type) -> bool {
    match ty {
        Type::Var(other, _) => other == id,
        Type::App(f, inner) => occurs(id, f) || occurs(id, inner),
        Type::Con(_) => false,
        Type::Function(a, b) => occurs(id, a) || occurs(id, b),
        Type::Tuple(elems) => elems.iter().any(|e| occurs(id, e)),
        Type::PrefixList { prefix, tail } => {
            prefix.iter().any(|e| occurs(id, e)) || occurs(id, tail)
        }
        Type::Record { fields, rows, .. } => {
            fields.values().any(|fp| occurs(id, fp.ty())) || rows.iter().any(|r| r == id)
        }
        Type::Union(variants) => variants.iter().any(|v| occurs(id, v)),
        Type::Mu(x, body) => x != id && occurs(id, body),
        Type::Forall(binders, body) => {
            // id is shadowed if it appears as a binder.
            if binders.iter().any(|(b, _)| b == id) {
                false
            } else {
                occurs(id, body)
            }
        }
        Type::Lam(x, body) => {
            // x is bound — if id == x it doesn't occur free.
            x != id && occurs(id, body)
        }
        _ => false,
    }
}

// ── Tests ─────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::typecheck::types::Kind;

    fn var(name: &str) -> Type {
        Type::var(TypeVarId(name.to_string()))
    }

    fn vid(name: &str) -> TypeVarId {
        TypeVarId(name.to_string())
    }

    fn hk_var(name: &str) -> Type {
        Type::hk_var(TypeVarId(name.to_string()), Kind::star_to_star())
    }

    // ── unify ────────────────────────────────────────────────────────────────

    #[test]
    fn unify_identical_concrete_types() {
        let mut s = Substitution::new();
        assert!(unify(&Type::Number, &Type::Number, &mut s).is_ok());
        assert!(s.is_empty());
    }

    #[test]
    fn unify_any_with_anything() {
        let mut s = Substitution::new();
        assert!(unify(&Type::Any, &Type::Number, &mut s).is_ok());
        assert!(unify(&Type::String, &Type::Any, &mut s).is_ok());
    }

    #[test]
    fn unify_var_with_concrete() {
        let mut s = Substitution::new();
        assert!(unify(&var("a"), &Type::Number, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
    }

    #[test]
    fn unify_concrete_with_var() {
        let mut s = Substitution::new();
        assert!(unify(&Type::String, &var("b"), &mut s).is_ok());
        assert_eq!(s.get(&vid("b")), Some(&Type::String));
    }

    #[test]
    fn unify_mismatch() {
        let mut s = Substitution::new();
        let err = unify(&Type::Number, &Type::String, &mut s).unwrap_err();
        assert!(matches!(err, UnifyError::Mismatch(_, _)));
    }

    #[test]
    fn unify_function_types_binds_vars() {
        let mut s = Substitution::new();
        let f1 = Type::Function(Box::new(var("a")), Box::new(var("b")));
        let f2 = Type::Function(Box::new(Type::Number), Box::new(Type::String));
        assert!(unify(&f1, &f2, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
        assert_eq!(s.get(&vid("b")), Some(&Type::String));
    }

    #[test]
    fn occurs_check_prevents_infinite_type() {
        let mut s = Substitution::new();
        let infinite = Type::list(var("a"));
        let err = unify(&var("a"), &infinite, &mut s).unwrap_err();
        assert!(matches!(err, UnifyError::OccursCheck(_, _)));
    }

    #[test]
    fn unify_list_types() {
        let mut s = Substitution::new();
        let l1 = Type::list(var("a"));
        let l2 = Type::list(Type::Number);
        assert!(unify(&l1, &l2, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
    }

    #[test]
    fn unify_literal_symbol_with_symbol() {
        let mut s = Substitution::new();
        let ls = Type::LiteralSymbol("active".to_string());
        assert!(unify(&ls, &Type::Symbol, &mut s).is_ok());
        assert!(s.is_empty());
    }

    #[test]
    fn unify_symbol_with_literal_symbol() {
        let mut s = Substitution::new();
        let ls = Type::LiteralSymbol("active".to_string());
        assert!(unify(&Type::Symbol, &ls, &mut s).is_ok());
        assert!(s.is_empty());
    }

    #[test]
    fn unify_literal_symbol_same() {
        let mut s = Substitution::new();
        let a = Type::LiteralSymbol("x".to_string());
        let b = Type::LiteralSymbol("x".to_string());
        assert!(unify(&a, &b, &mut s).is_ok());
    }

    #[test]
    fn unify_literal_symbol_different_fails() {
        let mut s = Substitution::new();
        let a = Type::LiteralSymbol("x".to_string());
        let b = Type::LiteralSymbol("y".to_string());
        assert!(unify(&a, &b, &mut s).is_err());
    }

    #[test]
    fn unify_var_with_literal_symbol() {
        // Binding a type variable to a literal symbol widens to the base type
        // (Symbol) so that polymorphic functions don't over-constrain their
        // type variable to a single literal value.
        let mut s = Substitution::new();
        let ls = Type::LiteralSymbol("active".to_string());
        assert!(unify(&var("a"), &ls, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Symbol));
    }

    // ── apply_subst ──────────────────────────────────────────────────────────

    #[test]
    fn apply_empty_subst_is_identity() {
        let s = Substitution::new();
        let ty = Type::Function(Box::new(var("a")), Box::new(Type::Number));
        assert_eq!(apply_subst(&ty, &s), ty);
    }

    #[test]
    fn apply_subst_replaces_var() {
        let mut s = Substitution::new();
        s.insert(vid("a"), Type::String);
        let ty = Type::Function(Box::new(var("a")), Box::new(Type::Number));
        assert_eq!(
            apply_subst(&ty, &s),
            Type::Function(Box::new(Type::String), Box::new(Type::Number))
        );
    }

    #[test]
    fn apply_subst_transitive() {
        let mut s = Substitution::new();
        s.insert(vid("a"), Type::var(TypeVarId("b".to_string())));
        s.insert(vid("b"), Type::Number);
        assert_eq!(apply_subst(&var("a"), &s), Type::Number);
    }

    // ── freshen ──────────────────────────────────────────────────────────────

    #[test]
    fn freshen_mono_scheme_returns_body_unchanged() {
        let scheme = TypeScheme::mono(Type::Number);
        let mut counter = 0u32;
        assert_eq!(freshen(&scheme, &mut counter), Type::Number);
        assert_eq!(counter, 0);
    }

    #[test]
    fn freshen_poly_scheme_creates_fresh_vars() {
        let scheme = TypeScheme::poly(
            vec![vid("a"), vid("b")],
            Type::Function(Box::new(var("a")), Box::new(var("b"))),
        );
        let mut counter = 0u32;
        let ty = freshen(&scheme, &mut counter);
        assert_eq!(counter, 2);
        assert_eq!(
            ty,
            Type::Function(
                Box::new(Type::var(TypeVarId("_t0".to_string()))),
                Box::new(Type::var(TypeVarId("_t1".to_string()))),
            )
        );
    }

    #[test]
    fn freshen_twice_produces_distinct_vars() {
        let scheme = TypeScheme::poly(vec![vid("a")], Type::list(var("a")));
        let mut counter = 0u32;
        let ty1 = freshen(&scheme, &mut counter);
        let ty2 = freshen(&scheme, &mut counter);
        assert_ne!(ty1, ty2);
    }

    // ── infer_scheme ─────────────────────────────────────────────────────────

    #[test]
    fn infer_scheme_from_mono_type_is_mono() {
        let ty = Type::Function(Box::new(Type::Number), Box::new(Type::Number));
        let scheme = infer_scheme(ty.clone());
        assert!(scheme.vars.is_empty());
        assert_eq!(scheme.body, ty);
    }

    #[test]
    fn infer_scheme_from_poly_type_collects_vars() {
        let ty = Type::Function(
            Box::new(Type::Function(Box::new(var("a")), Box::new(var("b")))),
            Box::new(Type::Function(
                Box::new(Type::list(var("a"))),
                Box::new(Type::list(var("b"))),
            )),
        );
        let scheme = infer_scheme(ty);
        assert_eq!(scheme.vars, vec![vid("a"), vid("b")]);
    }

    #[test]
    fn infer_scheme_vars_in_order_of_first_appearance() {
        let ty = Type::Function(Box::new(var("b")), Box::new(var("a")));
        let scheme = infer_scheme(ty);
        assert_eq!(scheme.vars, vec![vid("b"), vid("a")]);
    }

    // ── Row variable greedy absorption ───────────────────────────────────────

    fn rec(fields: &[(&str, Type)], open: bool, rows: &[&str]) -> Type {
        Type::Record {
            fields: fields
                .iter()
                .map(|(k, v)| (k.to_string(), FieldPresence::Required(v.clone())))
                .collect(),
            open,
            rows: rows.iter().map(|r| TypeVarId(r.to_string())).collect(),
        }
    }

    #[test]
    fn row_var_absorbs_extra_fields() {
        let lhs = rec(&[("x", Type::Number)], false, &["r"]);
        let rhs = rec(&[("x", Type::Number), ("y", Type::String)], false, &[]);
        let mut s = Substitution::new();
        assert!(unify(&lhs, &rhs, &mut s).is_ok());
        let r_bound = s.get(&vid("r")).expect("r should be bound");
        assert_eq!(r_bound, &rec(&[("y", Type::String)], false, &[]));
    }

    #[test]
    fn row_var_absorbs_empty_when_no_extra_fields() {
        let lhs = rec(&[("x", Type::Number)], false, &["r"]);
        let rhs = rec(&[("x", Type::Number)], false, &[]);
        let mut s = Substitution::new();
        assert!(unify(&lhs, &rhs, &mut s).is_ok());
        let r_bound = s.get(&vid("r")).expect("r should be bound");
        assert_eq!(r_bound, &rec(&[], false, &[]));
    }

    #[test]
    fn apply_subst_expands_row_var() {
        let mut s = Substitution::new();
        s.insert(vid("r"), rec(&[("y", Type::String)], false, &[]));
        let ty = rec(&[("x", Type::Number)], false, &["r"]);
        let result = apply_subst(&ty, &s);
        let expected = rec(&[("x", Type::Number), ("y", Type::String)], false, &[]);
        assert_eq!(result, expected);
    }

    #[test]
    fn occurs_includes_row_var() {
        let ty = rec(&[("x", Type::Number)], false, &["r"]);
        assert!(occurs(&vid("r"), &ty));
        assert!(!occurs(&vid("q"), &ty));
    }

    #[test]
    fn block_unifies_with_block() {
        let mut s = Substitution::new();
        assert!(unify(
            &Type::block(Type::Number),
            &Type::block(Type::Number),
            &mut s
        )
        .is_ok());
    }

    #[test]
    fn block_unifies_value_types() {
        let mut s = Substitution::new();
        let lhs = Type::block(var("a"));
        let rhs = Type::block(Type::Number);
        assert!(unify(&lhs, &rhs, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
    }

    #[test]
    fn closed_record_unifies_with_block() {
        let mut s = Substitution::new();
        let record = rec(&[("x", Type::Number), ("y", Type::Number)], false, &[]);
        let block = Type::block(Type::Number);
        assert!(unify(&record, &block, &mut s).is_ok());
    }

    #[test]
    fn closed_record_unifies_with_block_binds_var() {
        let mut s = Substitution::new();
        let record = rec(&[("x", Type::Number)], false, &[]);
        let block = Type::block(var("a"));
        assert!(unify(&record, &block, &mut s).is_ok());
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
    }

    #[test]
    fn two_row_vars_absorb_fields() {
        let lhs = rec(&[("x", Type::Number)], false, &["r", "s"]);
        let rhs = rec(
            &[("x", Type::Number), ("y", Type::String), ("z", Type::Bool)],
            false,
            &[],
        );
        let mut s = Substitution::new();
        assert!(unify(&lhs, &rhs, &mut s).is_ok());
        let mut absorbed_fields: std::collections::BTreeMap<String, FieldPresence> =
            Default::default();
        if let Some(Type::Record { fields, .. }) = s.get(&vid("r")) {
            absorbed_fields.extend(fields.clone());
        }
        if let Some(Type::Record { fields, .. }) = s.get(&vid("s")) {
            absorbed_fields.extend(fields.clone());
        }
        assert!(absorbed_fields.contains_key("y"));
        assert!(absorbed_fields.contains_key("z"));
    }

    // ── Higher-kinded type unification (B1) ───────────────────────────────────

    #[test]
    fn hk_var_binds_to_con() {
        // Var(m, * → *) unified with Con("List") should bind m = Con("List")
        let mut s = Substitution::new();
        let m = hk_var("m");
        let list_con = Type::Con("List".into());
        assert!(unify(&m, &list_con, &mut s).is_ok());
        assert_eq!(s.get(&vid("m")), Some(&list_con));
    }

    #[test]
    fn app_decomposes() {
        // App(Var(m), a) unified with App(Con("List"), number)
        // → m = Con("List"), a = number
        let mut s = Substitution::new();
        let lhs = Type::App(Box::new(hk_var("m")), Box::new(var("a")));
        let rhs = Type::list(Type::Number);
        assert!(unify(&lhs, &rhs, &mut s).is_ok());
        assert_eq!(s.get(&vid("m")), Some(&Type::Con("List".into())));
        assert_eq!(s.get(&vid("a")), Some(&Type::Number));
    }

    #[test]
    fn kind_mismatch_fails() {
        // Trying to bind Var(m, * → *) to Type::Number (kind *) should fail
        let mut s = Substitution::new();
        let m = hk_var("m");
        let err = unify(&m, &Type::Number, &mut s).unwrap_err();
        assert!(matches!(err, UnifyError::KindMismatch(_, _)));
    }

    #[test]
    fn star_var_cannot_bind_to_constructor() {
        // Var(a, *) unified with Con("List") (kind * → *) should fail
        let mut s = Substitution::new();
        let a = var("a"); // kind *
        let list_con = Type::Con("List".into()); // kind * → *
        let err = unify(&a, &list_con, &mut s).unwrap_err();
        assert!(matches!(err, UnifyError::KindMismatch(_, _)));
    }

    #[test]
    fn forall_instantiates_on_unify() {
        // Forall([(a, *)], [a]) unified with [number] should succeed after instantiation
        let mut s = Substitution::new();
        let forall = Type::Forall(vec![(vid("a"), Kind::Star)], Box::new(Type::list(var("a"))));
        let rhs = Type::list(Type::Number);
        // The forall is instantiated to [_t0], then unified with [number]
        assert!(unify(&forall, &rhs, &mut s).is_ok());
    }

    // ── Higher-order pattern unification ─────────────────────────────────────

    #[test]
    fn ho_rule_fires_app_hk_var_vs_con() {
        // App(Var(m, * → *), Var(a, *)) unified with Type::Number
        // The HO rule should fire and bind m = Lam(a, number).
        let m = TypeVarId("m".to_string());
        let a = TypeVarId("a".to_string());
        let lhs = Type::App(
            Box::new(Type::hk_var(m.clone(), Kind::star_to_star())),
            Box::new(Type::var(a.clone())),
        );
        let rhs = Type::Number;
        let mut s = Substitution::new();
        assert!(unify(&lhs, &rhs, &mut s).is_ok(), "HO rule should succeed");
        let bound = s.get(&m).expect("m should be bound");
        assert!(
            matches!(bound, Type::Lam(x, _) if x == &a),
            "m should be Lam(a, ...), got {bound:?}"
        );
        // beta reduce: (Lam(a, number)) applied to anything should give number
        let result = apply_subst(&lhs, &s);
        assert_eq!(
            result,
            Type::Number,
            "App after substitution should beta-reduce to number"
        );
    }

    #[test]
    fn freshen_preserves_hk_kind() {
        // Scheme: poly([m], App(Var(m, * → *), Var(a, *)))
        // The body is `m a` where m :: * → *.
        // After freshen, the fresh var should have kind * → *.
        let m = TypeVarId("m".to_string());
        let a = TypeVarId("a".to_string());
        let m_ty = Type::hk_var(m.clone(), Kind::star_to_star());
        let a_ty = Type::var(a.clone());
        let body = Type::App(Box::new(m_ty), Box::new(a_ty));
        let scheme = TypeScheme::poly(vec![m.clone()], body);
        let mut counter = 10u32;
        let freshened = freshen(&scheme, &mut counter);
        // The freshened type should be App(Var(_t10, * → *), Var(a, *))
        if let Type::App(f, _) = &freshened {
            assert!(
                matches!(f.as_ref(), Type::Var(_, Kind::Arrow(_, _))),
                "freshened HK var should have kind * → *, got {f:?}"
            );
        } else {
            panic!("expected App after freshen, got {freshened:?}");
        }
    }

    #[test]
    fn ho_rule_does_not_fire_for_var_rhs() {
        // App(Var(m, * → *), Var(a, *)) unified with Var(b, *)
        // HO rule should NOT fire — rhs is a Var.
        // Instead, the normal App decomposition should fire, binding m = Var(m_fresh) ...
        // Actually this case goes to App vs Var which doesn't match. Let's just check
        // that unification produces SOME result (binding m and a to b's constructor info).
        // The key is no panic and m is NOT bound to a Lam.
        let m = TypeVarId("m".to_string());
        let a = TypeVarId("a".to_string());
        let b = TypeVarId("b".to_string());
        let lhs = Type::App(
            Box::new(Type::hk_var(m.clone(), Kind::star_to_star())),
            Box::new(Type::var(a.clone())),
        );
        let rhs = Type::var(b.clone());
        let mut s = Substitution::new();
        // This should succeed (bind b = App(m, a) or bind m = Var(b_con))
        // What matters: m is NOT bound to a Lam.
        let _ = unify(&lhs, &rhs, &mut s);
        let m_bound = s.get(&m);
        assert!(
            !matches!(m_bound, Some(Type::Lam(_, _))),
            "m should NOT be bound to a Lam when rhs is a Var, got {m_bound:?}"
        );
    }

    #[test]
    fn free_higher_kinded_vars_lists_each_once() {
        // `{p: forall a. m a, q: forall b. m b → n b}`: `m` is free under two
        // binders but listed once; `a`, `b` are bound and `*`-kinded.
        let m = Type::hk_var(vid("m"), Kind::star_to_star());
        let n = Type::hk_var(vid("n"), Kind::star_to_star());
        let app = |h: &Type, x: &str| Type::App(Box::new(h.clone()), Box::new(var(x)));
        let mut fields = std::collections::BTreeMap::new();
        fields.insert(
            "p".to_string(),
            FieldPresence::Required(Type::Forall(
                vec![(vid("a"), Kind::Star)],
                Box::new(app(&m, "a")),
            )),
        );
        fields.insert(
            "q".to_string(),
            FieldPresence::Required(Type::Forall(
                vec![(vid("b"), Kind::Star)],
                Box::new(Type::Function(
                    Box::new(app(&m, "b")),
                    Box::new(app(&n, "b")),
                )),
            )),
        );
        let record = Type::Record {
            fields,
            open: false,
            rows: vec![],
        };
        assert_eq!(
            free_higher_kinded_vars(&record),
            vec![
                (vid("m"), Kind::star_to_star()),
                (vid("n"), Kind::star_to_star())
            ]
        );
    }

    /// `Mu(x, [x])`, or with `element`, `Mu(x, (element, x))`.
    fn recursive(name: &str, element: Option<Type>) -> Type {
        let var = Type::var(TypeVarId(name.to_string()));
        let body = match element {
            None => Type::list(var),
            Some(element) => Type::Tuple(vec![element, var]),
        };
        Type::Mu(TypeVarId(name.to_string()), Box::new(body))
    }

    #[test]
    fn unify_recursive_types_of_one_shape() {
        let mut s = Substitution::new();
        assert!(unify(&recursive("A", None), &recursive("B", None), &mut s).is_ok());
    }

    #[test]
    fn unify_recursive_types_of_different_shapes() {
        let numbers = recursive("A", Some(Type::Number));
        let strings = recursive("B", Some(Type::String));
        assert!(unify(&numbers, &strings, &mut Substitution::new()).is_err());
        let mut s = Substitution::new();
        assert!(unify(&recursive("A", Some(var("a"))), &strings, &mut s).is_ok());
        assert_eq!(s.get(&TypeVarId("a".to_string())), Some(&Type::String));
    }
}
