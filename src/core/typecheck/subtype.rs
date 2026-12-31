//! Subtyping and consistency relations for eucalypt's gradual type system.
//!
//! ## Subtyping (`<:`)
//!
//! `is_subtype(S, T)` returns `true` when a value of type `S` can be used
//! wherever a value of type `T` is expected.  The relation is reflexive and
//! transitive.
//!
//! Key rules:
//!
//! - `never <: T <: top` for all `T`
//! - Primitives are flat — no subtyping between `number`, `string`, etc.
//! - Lists are covariant: `[A] <: [B]` iff `A <: B`
//! - `(A, A) <: [A, A…] <: NonEmpty([A]) <: [A]`: a tuple is a list whose length
//!   is known, and all four list types are covariant in each item (see
//!   [`ListShape`]). `[A]` is not a subtype of `(A, A)`: a triple would then be
//!   one of a pair
//! - Records: width + depth subtyping (more fields <: fewer fields, covariant values)
//! - Functions: contravariant input, covariant output
//! - Unions: `A <: A | B`; `A | B <: C` iff `A <: C` and `B <: C`
//! - `Lens(A, B) <: Traversal(A, B)`; both covariant in `A` and `B`
//! - `IO(A) <: IO(B)` iff `A <: B`
//! - `set`, `vec`, `array` are opaque — no cross-kind subtyping
//!
//! ## Constructor application (B1)
//!
//! For known built-in constructors (`List`, `IO`, `block`, `NonEmpty`) the
//! argument is **covariant**.  `Lens`/`Traversal` follow the same rules as
//! before.  For an abstract head — `App(Var(m), a)` — variance is unknown
//! so **invariance** is required.
//!
//! ## Consistency (`~`)
//!
//! `is_consistent(S, T)` is the gradual-typing relation.  `any` is consistent
//! with every type in both directions.  A list whose length is not known is
//! consistent with a tuple if its items suit (see [`list_fits`]); this does not
//! chain, so a triple is still not consistent with a pair.  For other types the
//! relation falls through to subtyping.

use std::collections::HashMap;

use super::types::{unfold_mu, FieldPresence, ListShape, Type, TypeVarId};
use super::unify::beta_reduce;

/// Return `true` if type `s` is a subtype of type `t` (`s <: t`).
///
/// Type variables are treated as `any` (consistent with everything) because
/// at the point of subtyping they have not been instantiated.
pub fn is_subtype(s: &Type, t: &Type) -> bool {
    is_subtype_co(s, t, &mut SubCtx::default())
}

/// Subtyping for a call argument against its parameter type, the relation
/// the checker falls back to when unification of the two fails.
///
/// It is [`is_subtype`] except in three respects.  A list whose length is not
/// known is accepted where a tuple or a longer list is wanted, if its items suit
/// (see [`list_fits`]).  And an open record without row
/// variables on the source side — the row a block literal synthesises, which
/// is open only because the checker cannot rule out members it does not see
/// — is accepted against a closed record when it has no field the closed
/// record lacks.  That is the width rule unification already applies to the
/// same argument, so the two agree on width and differ only in depth:
/// `{f: S, ..}` is accepted against `{f: T}` when `S <: T`, where
/// unification would demand `S = T` (eu-lrybm).  The leniency applies in
/// covariant positions (record fields, tuple and list elements, union
/// variants) and not in a function type's parameters.
///
/// Last, the source `A` of a `Lens(A, B)` or `Traversal(A, B)` may be a subtype or
/// a supertype of the one wanted.  A lens both takes its source and gives it
/// back, so neither direction is safer, and a lens into `{x: number, ..}` works
/// on the `{x: number, y: number}` that another lens focuses on.
pub fn is_arg_subtype(s: &Type, t: &Type) -> bool {
    is_subtype_co(
        s,
        t,
        &mut SubCtx {
            literal_rows: true,
            trust_length: true,
            either_source: true,
            ..SubCtx::default()
        },
    )
}

/// State threaded through the subtyping relation.
#[derive(Default)]
struct SubCtx {
    /// Assumed pairs for coinductive (equirecursive) subtyping, each with
    /// the `literal_rows` setting it was assumed under, so a pair assumed
    /// leniently never discharges a strict goal.
    ///
    /// A pair found to hold stays, for as long as those it was found under do:
    /// aliases that refer to each other reach the same pair by many paths, and
    /// working it out on each takes exponential time.
    pairs: Vec<(Type, Type, bool)>,
    /// Accept a source's open, row-variable-free record against a closed
    /// target with the same or more fields (see [`is_arg_subtype`]).
    literal_rows: bool,
    /// Take a list whose length is not known to have the length wanted (see
    /// [`list_fits`]).
    trust_length: bool,
    /// Compare the sources of lenses and traversals either way round (see
    /// [`is_arg_subtype`]).
    either_source: bool,
    /// Whether consistency is asking if the type wanted is a subtype of the type
    /// found, not the type found of the type wanted.
    reversed: bool,
    recursive: RecursiveAliases,
    /// The work that [`SubCtx::gives_up`] has counted.
    work: usize,
}

/// The most work a comparison does on pairs of recursive types that it can only
/// compare part by part, counted in the size of the types.
const MAX_COMPARISON_WORK: usize = 300_000;

impl SubCtx {
    /// Whether to take `s` and `t`, one of which is recursive, to agree without
    /// comparing them, because pairs like this one have taken too much work.
    ///
    /// Recursive types that refer to each other and have a type variable in them
    /// are written out in each other, and there are exponentially many pairs of
    /// their parts. Those of aliases without one are compared by name, and a
    /// type that is not recursive bounds the work by its size, so a mistake in
    /// a large value is still found. Neither counts here.
    fn gives_up(&mut self, s: &Type, t: &Type) -> bool {
        let is_written_out = |ty: &Type| matches!(ty, Type::Mu(x, _) if !x.is_for_alias());
        if !(is_written_out(s) && self.recursive.is_in(t)
            || is_written_out(t) && self.recursive.is_in(s))
        {
            return false;
        }
        self.work += s.size() + t.size();
        self.work > MAX_COMPARISON_WORK
    }

    /// Add to `members` the types that a value of type `ty` may have: those of a
    /// union, whether it is written out or is what a recursive type stands for.
    fn members_of(&mut self, ty: &Type, depth: usize, members: &mut Vec<Type>) {
        let referred = self.recursive.referred_to(ty);
        match referred.as_ref().unwrap_or(ty) {
            Type::Union(types) => {
                for ty in types {
                    self.members_of(ty, depth, members);
                }
            }
            mu @ Type::Mu(x, body) if depth > 0 => {
                let unfolded = self.recursive.unfold(mu, x, body);
                self.members_of(&unfolded, depth - 1, members);
            }
            other => members.push(other.clone()),
        }
    }
}

/// The recursive types of aliases that a comparison has unfolded, by binder.
///
/// Each unfolds to its body, whose references to it stay by name: writing the
/// type out in place of each, as [`unfold_mu`] does, multiplies the size of
/// aliases that refer to each other at every step.
#[derive(Default)]
struct RecursiveAliases(HashMap<TypeVarId, Type>);

impl RecursiveAliases {
    /// Unfold the recursive type `ty`, which binds `x` in `body`, one step.
    fn unfold(&mut self, ty: &Type, x: &TypeVarId, body: &Type) -> Type {
        if !x.is_for_alias() {
            return unfold_mu(x, body, ty);
        }
        self.0.entry(x.clone()).or_insert_with(|| ty.clone());
        body.clone()
    }

    /// Whether `ty` has a recursive type in it.
    fn is_in(&self, ty: &Type) -> bool {
        match ty {
            Type::Mu(_, _) => true,
            Type::Var(x, _) => self.0.contains_key(x),
            _ => {
                let mut found = false;
                ty.for_each_child(&mut |child| found = found || self.is_in(child));
                found
            }
        }
    }

    /// The recursive type that `ty` refers to by name, if it is a reference.
    fn referred_to(&self, ty: &Type) -> Option<Type> {
        match ty {
            Type::Var(x, _) => self.0.get(x).cloned(),
            _ => None,
        }
    }
}

/// Whether `s` and `t` are the same type, as far as can be seen without
/// unfolding either. The recursive types of one alias are the same, though they
/// may be written differently (see [`TypeVarId::for_alias`]).
fn is_same(s: &Type, t: &Type) -> bool {
    match (s, t) {
        (Type::Mu(x, _), Type::Mu(y, _)) if x == y && x.is_for_alias() => true,
        _ => s == t,
    }
}

/// Coinductive subtyping with an assumed-pairs set to handle equirecursive types.
fn is_subtype_co(s: &Type, t: &Type, assumed: &mut SubCtx) -> bool {
    // Beta-reduce App(Lam(x, body), arg) before comparing.
    let s_red;
    let t_red;
    let s = if matches!(s, Type::App(_, _)) {
        s_red = beta_reduce(s);
        &s_red
    } else {
        s
    };
    let t = if matches!(t, Type::App(_, _)) {
        t_red = beta_reduce(t);
        &t_red
    } else {
        t
    };

    let (s_def, t_def) = (
        assumed.recursive.referred_to(s),
        assumed.recursive.referred_to(t),
    );
    let (s, t) = (s_def.as_ref().unwrap_or(s), t_def.as_ref().unwrap_or(t));

    // Reflexivity.
    if is_same(s, t) {
        return true;
    }

    // Coinductive base.
    let lenient = assumed.literal_rows;
    if assumed
        .pairs
        .iter()
        .any(|(as_, at, l)| *l == lenient && is_same(as_, s) && is_same(at, t))
        || assumed.gives_up(s, t)
    {
        return true;
    }

    match (s, t) {
        // ── Mu (equirecursive) ────────────────────────────────────────────────
        (Type::Mu(x, body), _) => {
            let before = assumed.pairs.len();
            assumed
                .pairs
                .push((s.clone(), t.clone(), assumed.literal_rows));
            let unfolded = assumed.recursive.unfold(s, x, body);
            let result = is_subtype_co(&unfolded, t, assumed);
            if !result {
                assumed.pairs.truncate(before);
            }
            result
        }
        (_, Type::Mu(x, body)) => {
            let before = assumed.pairs.len();
            assumed
                .pairs
                .push((s.clone(), t.clone(), assumed.literal_rows));
            let unfolded = assumed.recursive.unfold(t, x, body);
            let result = is_subtype_co(s, &unfolded, assumed);
            if !result {
                assumed.pairs.truncate(before);
            }
            result
        }

        // ── Top and Never ─────────────────────────────────────────────────────
        (Type::Never, _) => true,
        (_, Type::Top) => true,
        (Type::Top, _) => false,
        (_, Type::Never) => false,

        // ── Any (gradual) ────────────────────────────────────────────────────
        (Type::Any, _) | (_, Type::Any) => true,

        // ── Type variables ───────────────────────────────────────────────────
        // Uninstantiated type variables are treated as `any`.
        (Type::Var(_, _), _) | (_, Type::Var(_, _)) => true,

        // ── Literal types ────────────────────────────────────────────────────
        (Type::LiteralSymbol(_), Type::Symbol) => true,
        (Type::LiteralString(_), Type::String) => true,

        // ── Primitives ────────────────────────────────────────────────────────
        (Type::Number, Type::Number) => true,
        (Type::String, Type::String) => true,
        (Type::Symbol, Type::Symbol) => true,
        (Type::Bool, Type::Bool) => true,
        (Type::Null, Type::Null) => true,
        (Type::DateTime, Type::DateTime) => true,

        // ── Opaque collection types ───────────────────────────────────────────
        (Type::Set, Type::Set) => true,
        (Type::Vec, Type::Vec) => true,
        (Type::Array, Type::Array) => true,

        // ── Lists: tuples, prefix lists, `NonEmpty` and `[T]` ────────────────
        _ if both_lists(s, t).is_some() => {
            let (found, wanted) = both_lists(s, t).unwrap();
            let trust = if assumed.trust_length {
                Trust::Length
            } else {
                Trust::Nothing
            };
            list_fits(found, wanted, trust, is_subtype_co, assumed)
        }

        // ── Constructor application (B1) ─────────────────────────────────────
        //
        // Known built-in constructors are covariant.
        // Abstract constructor heads (Var) require invariance.
        // Lens(A, B) <: Traversal(A, B).
        (Type::App(_, _), Type::App(_, _)) => is_app_subtype(s, t, assumed),

        // ── Record — width + depth subtyping ──────────────────────────────────
        (
            Type::Record {
                fields: s_fields,
                open: s_open,
                rows: s_rows,
            },
            Type::Record {
                fields: t_fields,
                open: t_open,
                rows: t_rows,
            },
        ) => {
            let s_is_open = *s_open || !s_rows.is_empty();
            // A record with row variables is effectively open: the row variable
            // can absorb any additional fields that the source record carries.
            // Without this, an open source record `{a: T, ..}` is incorrectly
            // rejected as a subtype of a row-variable record `{..r}`.
            let t_is_effectively_open = *t_open || !t_rows.is_empty();

            let fields_ok = t_fields.iter().all(|(name, t_presence)| match t_presence {
                FieldPresence::Required(t_ty) => match s_fields.get(name) {
                    Some(FieldPresence::Required(s_ty)) => is_subtype_co(s_ty, t_ty, assumed),
                    Some(FieldPresence::Optional(_)) => {
                        // Optional in source cannot satisfy required in target:
                        // the field might be absent.
                        false
                    }
                    None => false, // required field missing — not a subtype
                },
                FieldPresence::Optional(t_ty) => match s_fields.get(name) {
                    Some(s_presence) => is_subtype_co(s_presence.ty(), t_ty, assumed),
                    None => true, // optional field may be absent — still a subtype
                },
            });

            if !fields_ok {
                return false;
            }

            // A closed target has exactly the fields it names, so a source
            // that has, or may have, any other is not a subtype of it. An
            // argument with an optional extra is allowed, as an annotated
            // value is (see `is_consistent_co`).
            if !t_is_effectively_open {
                let has_extra = s_fields.iter().any(|(k, fp)| {
                    !t_fields.contains_key(k) && (fp.is_required() || !assumed.literal_rows)
                });
                if has_extra {
                    return false;
                }
                // A literal's open row is allowed (see `is_arg_subtype`).
                if s_is_open && !(assumed.literal_rows && s_rows.is_empty()) {
                    return false;
                }
            }

            true
        }

        // block(A) <: block(B) iff A <: B
        (s, t) if s_is_app_con(s, "block") && s_is_app_con(t, "block") => {
            is_subtype_co(s.as_block().unwrap(), t.as_block().unwrap(), assumed)
        }

        // Closed record <: block(B) when all field values are <: B.
        (
            Type::Record {
                fields: s_fields,
                open: false,
                rows,
            },
            _,
        ) if rows.is_empty() && s_is_app_con(t, "block") => {
            let b = t.as_block().unwrap();
            s_fields
                .values()
                .all(|fp| is_subtype_co(fp.ty(), b, assumed))
        }

        // block(T) <: {..}
        (
            s,
            Type::Record {
                fields, open: true, ..
            },
        ) if fields.is_empty() && s_is_app_con(s, "block") => true,

        // ── Function ─────────────────────────────────────────────────────────
        (Type::Function(a, b), Type::Function(c, d)) => {
            // Parameters are contravariant: the source there is the target's
            // parameter type, not a literal, so no literal-row leniency.
            let literal_rows = std::mem::replace(&mut assumed.literal_rows, false);
            let params_ok = is_subtype_co(c, a, assumed);
            assumed.literal_rows = literal_rows;
            params_ok && is_subtype_co(b, d, assumed)
        }

        // A block applied to another is merged into it, so it is a function from
        // block to block. A function where a block is wanted is a mistake, such as
        // a missing argument, so this does not hold the other way round.
        (Type::Record { .. }, Type::Function(c, d)) if !assumed.reversed => {
            let block = Type::Record {
                fields: Default::default(),
                open: true,
                rows: vec![],
            };
            is_consistent(c, &block) && is_consistent(&block, d)
        }

        // ── Union ─────────────────────────────────────────────────────────────
        (Type::Union(variants), t) => {
            let variants = variants.clone();
            variants.iter().all(|v| is_subtype_co(v, t, assumed))
        }
        (s, Type::Union(variants)) => {
            let variants = variants.clone();
            variants.iter().any(|v| is_subtype_co(s, v, assumed))
        }

        // ── Forall — treat as body for subtyping ──────────────────────────────
        (Type::Forall(_, body_s), t) => is_subtype_co(body_s, t, assumed),
        (s, Type::Forall(_, body_t)) => is_subtype_co(s, body_t, assumed),

        // ── Con — bare constructor (only equal to itself, reflexivity above) ─
        (Type::Con(_), _) | (_, Type::Con(_)) => false,

        // ── Lam — type-level lambda ───────────────────────────────────────────
        // Two lambdas: compare bodies with same parameter (alpha-equivalent check).
        (Type::Lam(x, body_s), Type::Lam(y, body_t)) if x == y => {
            is_subtype_co(body_s, body_t, assumed)
        }
        // Lam in isolation (not under App): treat as consistent with `any`.
        (Type::Lam(_, _), _) | (_, Type::Lam(_, _)) => true,

        _ => false,
    }
}

/// Helper: is `ty` an `App(Con(name), _)`?
fn s_is_app_con(ty: &Type, name: &str) -> bool {
    ty.as_applied_single().is_some_and(|(n, _)| n == name)
}

/// The shapes of `s` and `t`, if both are list types.
fn both_lists<'a>(s: &'a Type, t: &'a Type) -> Option<(ListShape<'a>, ListShape<'a>)> {
    Some((ListShape::of(s)?, ListShape::of(t)?))
}

/// What [`list_fits`] may assume of a list whose length is not known.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Trust {
    Nothing,
    /// That it has the length wanted.
    Length,
    /// That it has the length wanted, and that an item which may be of several
    /// types is of one that suits.
    LengthAndItems,
}

/// Whether a list of the shape `found` may be used where one of the shape
/// `wanted` is, `fits` being the relation between their items.
///
/// Each item that `found` names must fit what is wanted in its place, and a
/// length known to be wrong never fits: a triple is not a pair, and `[]` is not
/// either.
///
/// `[T]` does not say how long the list is, so where a pair is wanted it may or
/// may not be one. Subtyping, which must hold for every value, refuses it.
/// With [`Trust::Length`], it is taken to have the length wanted if its items
/// suit the places that `found` does not name: each place must take one of the
/// types that an item may have, and each of those types must fit one of the
/// places. So `[symbol | number]` may be a `(symbol, number)`, but
/// `[number | string]` is no more a `(number, number)` than `[string]` is.
///
/// With [`Trust::LengthAndItems`], only the first of those is asked: consistency
/// takes `[number | string]` for `[number]`, so it takes it for a
/// `(number, number)` too. That makes the answer the same either way round.
fn list_fits(
    found: ListShape,
    wanted: ListShape,
    trust: Trust,
    fits: fn(&Type, &Type, &mut SubCtx) -> bool,
    assumed: &mut SubCtx,
) -> bool {
    let (known, needed) = (found.prefix.len(), wanted.prefix.len());
    let is_length_right = match (found.tail, wanted.tail) {
        (None, None) => known == needed,
        (None, Some(_)) => known >= needed,
        (Some(_), None) => trust != Trust::Nothing && known <= needed,
        (Some(_), Some(_)) => trust != Trust::Nothing || known >= needed,
    };
    if !is_length_right {
        return false;
    }
    let mut places = wanted.prefix.iter().chain(wanted.tail.into_iter().cycle());
    if !found
        .prefix
        .iter()
        .zip(&mut places)
        .all(|(item, place)| fits(item, place, assumed))
    {
        return false;
    }
    let Some(rest) = found.tail else {
        return true;
    };
    if known >= needed {
        return wanted.tail.is_none_or(|place| fits(rest, place, assumed));
    }
    let places: Vec<&Type> = wanted.prefix[known..].iter().chain(wanted.tail).collect();
    let mut members = Vec::new();
    assumed.members_of(rest, MAX_UNFOLDINGS, &mut members);
    places
        .iter()
        .all(|place| members.iter().any(|m| fits(m, place, assumed)))
        && (trust == Trust::LengthAndItems
            || members
                .iter()
                .all(|m| places.iter().any(|place| fits(m, place, assumed))))
}

/// How many recursive types [`SubCtx::members_of`] unfolds, one in another.
const MAX_UNFOLDINGS: usize = 4;

/// Subtyping for `App` types.
fn is_app_subtype(s: &Type, t: &Type, assumed: &mut SubCtx) -> bool {
    // Two-arg: Lens/Traversal
    if let (Some((sn, sa, sb)), Some((tn, ta, tb))) = (s.as_applied_two(), t.as_applied_two()) {
        match (sn, tn) {
            // dict(K, V) is covariant in both: it is
            // persistent, so has no mutation hazard.
            ("dict", "dict") => {
                return is_subtype_co(sa, ta, assumed) && is_subtype_co(sb, tb, assumed);
            }
            // As well as Lens(A, B) <: Traversal(A', B')
            ("Lens", "Lens") | ("Traversal", "Traversal") | ("Lens", "Traversal") => {
                let is_source_right = is_subtype_co(sa, ta, assumed)
                    || (assumed.either_source && is_subtype_co(ta, sa, assumed));
                return is_source_right && is_subtype_co(sb, tb, assumed);
            }
            _ => {}
        }
    }

    // Single-arg constructors.
    if let (Some((sn, si)), Some((tn, ti))) = (s.as_applied_single(), t.as_applied_single()) {
        if sn == tn {
            return match sn {
                // Covariant built-in constructors.
                "IO" | "block" => is_subtype_co(si, ti, assumed),
                // Unknown constructor — invariant.
                _ => is_same(si, ti),
            };
        }
    }

    // App with an abstract (Var) head — require the full App types to be
    // identical (invariant).
    s == t
}

/// Return `true` if types `s` and `t` are consistent (`s ~ t`).
pub fn is_consistent(s: &Type, t: &Type) -> bool {
    is_consistent_co(s, t, &mut SubCtx::default())
}

/// Coinductive consistency with an assumed-pairs set to handle equirecursive
/// (µ) types.  When we encounter a `(s, t)` pair we have already assumed
/// consistent, we return `true` — the coinductive interpretation is that
/// recursive types are consistent unless a contradiction is found.  A pair found
/// to hold stays assumed, as in
/// [`SubCtx`].
fn is_consistent_co(s: &Type, t: &Type, assumed: &mut SubCtx) -> bool {
    // Beta-reduce App(Lam(x, body), arg) before checking.
    let s_red;
    let t_red;
    let s = if matches!(s, Type::App(_, _)) {
        s_red = beta_reduce(s);
        &s_red
    } else {
        s
    };
    let t = if matches!(t, Type::App(_, _)) {
        t_red = beta_reduce(t);
        &t_red
    } else {
        t
    };

    // `any` is consistent with everything.
    if matches!(s, Type::Any) || matches!(t, Type::Any) {
        return true;
    }

    let (s_def, t_def) = (
        assumed.recursive.referred_to(s),
        assumed.recursive.referred_to(t),
    );
    let (s, t) = (s_def.as_ref().unwrap_or(s), t_def.as_ref().unwrap_or(t));

    // Reflexivity, for a recursive type.
    if matches!(s, Type::Mu(_, _)) && is_same(s, t) {
        return true;
    }

    // Coinductive base: if we have already assumed this pair consistent,
    // no contradiction has been found so far — return true.
    if assumed
        .pairs
        .iter()
        .any(|(as_, at, _)| is_same(as_, s) && is_same(at, t))
        || assumed.gives_up(s, t)
    {
        return true;
    }

    // Literal type consistency.
    match (s, t) {
        (Type::LiteralSymbol(_), Type::Symbol)
        | (Type::Symbol, Type::LiteralSymbol(_))
        | (Type::LiteralString(_), Type::String)
        | (Type::String, Type::LiteralString(_)) => {
            return true;
        }
        _ => {}
    }

    // Structural consistency.
    match (s, t) {
        // ── Mu ─────────────────────────────────────────────────────────────
        (Type::Mu(x, body), _) => {
            let before = assumed.pairs.len();
            assumed.pairs.push((s.clone(), t.clone(), false));
            let unfolded = assumed.recursive.unfold(s, x, body);
            let result = is_consistent_co(&unfolded, t, assumed);
            if !result {
                assumed.pairs.truncate(before);
            }
            result
        }
        (_, Type::Mu(x, body)) => {
            let before = assumed.pairs.len();
            assumed.pairs.push((s.clone(), t.clone(), false));
            let unfolded = assumed.recursive.unfold(t, x, body);
            let result = is_consistent_co(s, &unfolded, assumed);
            if !result {
                assumed.pairs.truncate(before);
            }
            result
        }

        // ── Constructor application ──────────────────────────────────────────
        //
        // When both sides are Apps and the left head is an unresolved HKT
        // variable — treat as gradual.  This avoids false positives when the
        // constructor variable `m` (from `forall (m :: * -> *). m a → m b`)
        // is freshened independently across call sites and remains unbound
        // at the consistency check.  An abstract `m a` (where `m :: * → *` is
        // an unresolved higher-kinded variable) is treated as gradual: it could
        // be ANY concrete type depending on `m`, so it is consistent with
        // everything.  This is the correct gradual-typing treatment of abstract
        // HKT applications.
        (Type::App(f, _), _) if matches!(&**f, Type::Var(_, _)) => true,
        // Symmetric: right head is an unresolved HKT variable.
        (_, Type::App(f, _)) if matches!(&**f, Type::Var(_, _)) => true,

        // ── Lists: tuples, prefix lists, `NonEmpty` and `[T]` ────────────────
        _ if both_lists(s, t).is_some() => {
            let (found, wanted) = both_lists(s, t).unwrap();
            list_fits(
                found,
                wanted,
                Trust::LengthAndItems,
                is_consistent_co,
                assumed,
            )
        }

        (Type::App(_, _), Type::App(_, _)) => is_app_consistent_co(s, t, assumed),

        // ── Function ─────────────────────────────────────────────────────────
        (Type::Function(a, b), Type::Function(c, d)) => {
            is_consistent_co(c, a, assumed) && is_consistent_co(b, d, assumed)
        }

        // ── Record ─────────────────────────────────────────────────────────
        (
            Type::Record {
                fields: s_fields,
                open: s_open,
                rows: s_rows,
            },
            Type::Record {
                fields: t_fields,
                open: t_open,
                rows: t_rows,
            },
        ) => {
            let s_is_open = *s_open || !s_rows.is_empty();
            let shared_ok = t_fields.iter().all(|(name, t_presence)| match t_presence {
                FieldPresence::Required(t_ty) => match s_fields.get(name) {
                    Some(s_presence) => is_consistent_co(s_presence.ty(), t_ty, assumed),
                    None => s_is_open,
                },
                FieldPresence::Optional(t_ty) => match s_fields.get(name) {
                    Some(s_presence) => is_consistent_co(s_presence.ty(), t_ty, assumed),
                    None => true, // optional field absent — consistent
                },
            });
            if !shared_ok {
                return false;
            }
            // A closed target has exactly the fields it names, so a source
            // known to have another is inconsistent with it, whether or not
            // the source is itself open.  An optional extra may be absent,
            // and an open row's unseen fields may not exist: neither is known
            // to conflict.
            let has_known_extra = s_fields
                .iter()
                .any(|(k, fp)| !t_fields.contains_key(k) && fp.is_required());
            *t_open || !t_rows.is_empty() || !has_known_extra
        }

        // block consistency.
        (s, t) if s_is_app_con(s, "block") && s_is_app_con(t, "block") => {
            is_consistent_co(s.as_block().unwrap(), t.as_block().unwrap(), assumed)
        }
        (Type::Record { fields, .. }, t) if s_is_app_con(t, "block") => {
            let b = t.as_block().unwrap();
            fields
                .values()
                .all(|fp| is_consistent_co(fp.ty(), b, assumed))
        }
        (s, Type::Record { fields, .. }) if s_is_app_con(s, "block") => {
            let a = s.as_block().unwrap();
            fields
                .values()
                .all(|fp| is_consistent_co(a, fp.ty(), assumed))
        }

        // ── Union ──────────────────────────────────────────────────────────
        (Type::Union(vs), t) => vs.iter().any(|v| is_consistent_co(v, t, assumed)),
        (s, Type::Union(vs)) => vs.iter().any(|v| is_consistent_co(s, v, assumed)),

        // ── Forall ────────────────────────────────────────────────────────
        (Type::Forall(_, body_s), t) => is_consistent_co(body_s, t, assumed),
        (s, Type::Forall(_, body_t)) => is_consistent_co(s, body_t, assumed),

        // ── Lam — type-level lambda ───────────────────────────────────────
        // A Lam in isolation (not beta-reduced away by the App check above)
        // is treated as gradual — consistent with anything.
        (Type::Lam(_, _), _) | (_, Type::Lam(_, _)) => true,

        // Fall through to subtyping — check both directions to preserve symmetry.
        //
        // `is_subtype(s, t)` alone is not symmetric (e.g. `Never <: Top` but
        // not `Top <: Never`).  Consistency should hold whenever the types are
        // related by subtyping in *either* direction, so that, for instance,
        // `Never ~ Top` and `Top ~ Never` both return `true`.
        _ => is_subtype_either(s, t, assumed),
    }
}

/// Consistency for App types.
fn is_app_consistent_co(s: &Type, t: &Type, assumed: &mut SubCtx) -> bool {
    // Two-arg.
    if let (Some((sn, sa, sb)), Some((tn, ta, tb))) = (s.as_applied_two(), t.as_applied_two()) {
        if sn == tn {
            return is_consistent_co(sa, ta, assumed) && is_consistent_co(sb, tb, assumed);
        }
        if sn == "Lens" && tn == "Traversal" {
            return is_consistent_co(sa, ta, assumed) && is_consistent_co(sb, tb, assumed);
        }
        if sn == "Traversal" && tn == "Lens" {
            return is_consistent_co(sa, ta, assumed) && is_consistent_co(sb, tb, assumed);
        }
    }

    // Single-arg.
    if let (Some((sn, si)), Some((tn, ti))) = (s.as_applied_single(), t.as_applied_single()) {
        if sn == tn {
            return is_consistent_co(si, ti, assumed);
        }
    }

    // Abstract heads — check both directions to preserve symmetry.
    is_subtype_either(s, t, assumed)
}

/// Whether `s <: t` or `t <: s`, for two parts of types whose consistency is
/// being decided. What is assumed consistent is not assumed a subtype.
fn is_subtype_either(s: &Type, t: &Type, assumed: &mut SubCtx) -> bool {
    let consistent = std::mem::take(&mut assumed.pairs);
    let mut related = is_subtype_co(s, t, assumed);
    if !related {
        // What holds one way need not hold the other.
        assumed.pairs.clear();
        assumed.reversed = true;
        related = is_subtype_co(t, s, assumed);
        assumed.reversed = false;
    }
    assumed.pairs = consistent;
    related
}

/// True when `t` is an application whose spine head is an unresolved type
/// variable, e.g. `m a` or `m a b` with `m :: * → *` still unbound.
///
/// Such a type may denote any concrete type, so a call-site argument
/// mismatch against it cannot be trusted (see the call-site fallback in
/// `check.rs`).  Deliberately not part of `is_subtype`: subtyping and
/// type narrowing keep treating `m a` as a distinct application.
pub fn is_abstract_hkt_app(t: &Type) -> bool {
    if !matches!(t, Type::App(_, _)) {
        return false;
    }
    let mut head = t;
    while let Type::App(f, _) = head {
        head = f;
    }
    matches!(head, Type::Var(_, _))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::typecheck::types::{FieldPresence, Kind, Type, TypeVarId};
    use crate::core::typecheck::unify::{unify, Substitution};
    use std::collections::BTreeMap;

    /// A list type and the lists of numbers and strings, up to four long, that it
    /// admits, worked out from its parts and not by the code under test.
    struct ListModel {
        ty: Type,
        admits: Vec<bool>,
        /// The kinds of value that an item past the prefix may be, if any may.
        tail: Option<u8>,
        has_union: bool,
    }

    const NUMBER: u8 = 1;
    const STRING: u8 = 2;

    /// Every list type of up to three named items, of numbers, strings and either.
    fn list_models() -> Vec<ListModel> {
        let kinds = [NUMBER, STRING, NUMBER | STRING];
        let ty_of = |kind: u8| match kind {
            NUMBER => Type::Number,
            STRING => Type::String,
            _ => Type::Union(vec![Type::Number, Type::String]),
        };
        let mut words: Vec<Vec<u8>> = vec![vec![]];
        let mut from = 0;
        for _ in 0..4 {
            let to = words.len();
            for i in from..to {
                for kind in [NUMBER, STRING] {
                    words.push([words[i].as_slice(), &[kind]].concat());
                }
            }
            from = to;
        }
        let mut prefixes: Vec<Vec<u8>> = vec![vec![]];
        for length in 0..3 {
            let longer: Vec<Vec<u8>> = prefixes
                .iter()
                .filter(|p| p.len() == length)
                .flat_map(|p| kinds.map(|kind| [p.as_slice(), &[kind]].concat()))
                .collect();
            prefixes.extend(longer);
        }
        let mut models = Vec::new();
        for prefix in &prefixes {
            for tail in [None, Some(NUMBER), Some(STRING), Some(NUMBER | STRING)] {
                let items: Vec<Type> = prefix.iter().map(|k| ty_of(*k)).collect();
                let admits: Vec<bool> = words
                    .iter()
                    .map(|word| {
                        word.len() >= prefix.len()
                            && word.iter().enumerate().all(|(i, kind)| {
                                prefix.get(i).copied().or(tail).unwrap_or(0) & kind != 0
                            })
                    })
                    .collect();
                let mut written = vec![match tail {
                    Some(tail) => Type::prefix_list(items.clone(), ty_of(tail)),
                    None if items.is_empty() => Type::list(Type::Never),
                    None => Type::Tuple(items.clone()),
                }];
                if prefix.len() == 1 && tail == Some(prefix[0]) {
                    written.push(Type::non_empty(items[0].clone()));
                }
                let has_union = prefix.iter().chain(&tail).any(|k| *k == NUMBER | STRING);
                models.extend(written.into_iter().map(|ty| ListModel {
                    ty,
                    admits: admits.clone(),
                    tail,
                    has_union,
                }));
            }
        }
        models
    }

    /// One list type is a subtype of another if and only if it admits no list that
    /// the other does not.
    #[test]
    fn list_subtyping_is_inclusion_of_the_lists_admitted() {
        let models = list_models();
        assert_eq!(models.len(), 163);
        for a in &models {
            for b in &models {
                let is_included = a.admits.iter().zip(&b.admits).all(|(a, b)| !a || *b);
                assert_eq!(
                    is_subtype(&a.ty, &b.ty),
                    is_included,
                    "{} <: {}",
                    a.ty,
                    b.ty
                );
            }
        }
    }

    /// Calls and annotations take the same lists, and what they take beyond a
    /// subtype is only a list whose length is not known.
    #[test]
    fn calls_and_annotations_agree_on_lists() {
        let models = list_models();
        for found in &models {
            for wanted in &models {
                let (s, t) = (&found.ty, &wanted.ty);
                let in_call = is_arg_subtype(s, t);
                if is_subtype(s, t) {
                    assert!(in_call, "{s} is a {t}");
                } else if in_call {
                    assert!(found.tail.is_some(), "the length of {s} is not that of {t}");
                    let mut others = found.admits.iter().zip(&wanted.admits).skip(1);
                    assert!(
                        *t == Type::list(Type::Never) || others.any(|(a, b)| *a && *b),
                        "no {s} is a {t}, except []"
                    );
                }
                // An annotation takes `[number | string]` for `[number]`, as it
                // takes `number | string` for `number`, and a call does not.
                let annotated = is_consistent(s, t);
                assert_eq!(annotated, is_consistent(t, s), "{s} ~ {t}");
                assert!(annotated || !in_call, "{t} takes {s} in a call only");
                if !found.has_union {
                    assert_eq!(annotated, in_call, "{s} for {t}");
                }
                // Solving for type variables is no more lenient.
                let unified = unify(t, s, &mut Substitution::new()).is_ok();
                assert!(in_call || !unified, "{t} unifies with {s}");
            }
        }
    }

    /// A list accepted for one type is accepted for any that asks less of it, if
    /// what may follow the items named there suits.
    #[test]
    fn a_list_taken_for_a_tuple_is_taken_for_what_asks_less() {
        let models = list_models();
        for found in &models {
            for wanted in models.iter().filter(|w| is_arg_subtype(&found.ty, &w.ty)) {
                for less in models.iter().filter(|l| is_subtype(&wanted.ty, &l.ty)) {
                    let suits = match (found.tail, less.tail) {
                        (Some(a), Some(b)) => a & !b == 0,
                        _ => true,
                    };
                    assert!(
                        !suits || is_arg_subtype(&found.ty, &less.ty),
                        "{} for {} but not for {}",
                        found.ty,
                        wanted.ty,
                        less.ty
                    );
                }
            }
        }
    }

    fn var(name: &str) -> Type {
        Type::var(TypeVarId(name.to_string()))
    }

    fn list(t: Type) -> Type {
        Type::list(t)
    }

    fn func(a: Type, b: Type) -> Type {
        Type::Function(Box::new(a), Box::new(b))
    }

    fn io(t: Type) -> Type {
        Type::io(t)
    }

    fn lens(a: Type, b: Type) -> Type {
        Type::lens(a, b)
    }

    fn traversal(a: Type, b: Type) -> Type {
        Type::traversal(a, b)
    }

    fn closed(fields: &[(&str, Type)]) -> Type {
        Type::Record {
            fields: fields
                .iter()
                .map(|(k, v)| ((*k).to_string(), FieldPresence::Required(v.clone())))
                .collect(),
            open: false,
            rows: vec![],
        }
    }

    fn open(fields: &[(&str, Type)]) -> Type {
        Type::Record {
            fields: fields
                .iter()
                .map(|(k, v)| ((*k).to_string(), FieldPresence::Required(v.clone())))
                .collect(),
            open: true,
            rows: vec![],
        }
    }

    fn union(types: Vec<Type>) -> Type {
        Type::Union(types)
    }

    // ── Reflexivity ─────────────────────────────────────────────────────────

    #[test]
    fn reflexivity_primitives() {
        assert!(is_subtype(&Type::Number, &Type::Number));
        assert!(is_subtype(&Type::String, &Type::String));
        assert!(is_subtype(&Type::Symbol, &Type::Symbol));
        assert!(is_subtype(&Type::Bool, &Type::Bool));
        assert!(is_subtype(&Type::Null, &Type::Null));
        assert!(is_subtype(&Type::DateTime, &Type::DateTime));
    }

    #[test]
    fn reflexivity_special() {
        assert!(is_subtype(&Type::Any, &Type::Any));
        assert!(is_subtype(&Type::Top, &Type::Top));
        assert!(is_subtype(&Type::Never, &Type::Never));
    }

    #[test]
    fn reflexivity_collections() {
        assert!(is_subtype(&Type::Set, &Type::Set));
        assert!(is_subtype(&Type::Vec, &Type::Vec));
        assert!(is_subtype(&Type::Array, &Type::Array));
    }

    // ── Top and Never ────────────────────────────────────────────────────────

    #[test]
    fn never_is_bottom() {
        assert!(is_subtype(&Type::Never, &Type::Number));
        assert!(is_subtype(&Type::Never, &Type::Top));
        assert!(is_subtype(&Type::Never, &Type::Any));
        assert!(is_subtype(&Type::Never, &list(Type::String)));
        assert!(is_subtype(&Type::Never, &func(Type::Number, Type::Bool)));
    }

    #[test]
    fn top_is_ceiling() {
        assert!(is_subtype(&Type::Number, &Type::Top));
        assert!(is_subtype(&Type::String, &Type::Top));
        assert!(is_subtype(&list(Type::Bool), &Type::Top));
        assert!(is_subtype(&Type::Never, &Type::Top));
    }

    #[test]
    fn top_is_not_subtype_of_primitives() {
        assert!(!is_subtype(&Type::Top, &Type::Number));
        assert!(!is_subtype(&Type::Top, &Type::String));
        assert!(!is_subtype(&Type::Top, &list(Type::Number)));
    }

    #[test]
    fn primitives_not_subtypes_of_never() {
        assert!(!is_subtype(&Type::Number, &Type::Never));
        assert!(!is_subtype(&Type::String, &Type::Never));
    }

    // ── Primitives ───────────────────────────────────────────────────────────

    #[test]
    fn no_cross_primitive_subtyping() {
        assert!(!is_subtype(&Type::Number, &Type::String));
        assert!(!is_subtype(&Type::String, &Type::Number));
        assert!(!is_subtype(&Type::Bool, &Type::Null));
        assert!(!is_subtype(&Type::Symbol, &Type::String));
        assert!(!is_subtype(&Type::DateTime, &Type::Number));
    }

    // ── Lists — covariant ────────────────────────────────────────────────────

    #[test]
    fn list_covariance() {
        assert!(is_subtype(&list(Type::Never), &list(Type::Number)));
        assert!(is_subtype(&list(Type::Number), &list(Type::Top)));
        assert!(is_subtype(&list(Type::Number), &list(Type::Number)));
    }

    #[test]
    fn list_not_covariant_opposite() {
        assert!(!is_subtype(&list(Type::Number), &list(Type::String)));
        assert!(!is_subtype(&list(Type::Top), &list(Type::Number)));
    }

    #[test]
    fn no_cross_collection_subtyping() {
        assert!(!is_subtype(&Type::Set, &list(Type::Number)));
        assert!(!is_subtype(&Type::Vec, &list(Type::Number)));
        assert!(!is_subtype(&Type::Array, &list(Type::Number)));
        assert!(!is_subtype(&list(Type::Number), &Type::Set));
        assert!(!is_subtype(&Type::Set, &Type::Vec));
        assert!(!is_subtype(&Type::Vec, &Type::Array));
        assert!(!is_subtype(&Type::Array, &Type::Set));
    }

    // ── NonEmpty ─────────────────────────────────────────────────────────────

    #[test]
    fn non_empty_refines_list() {
        let ne = Type::non_empty(Type::Number);
        let l = list(Type::Number);
        assert!(is_subtype(&ne, &l));
        assert!(!is_subtype(&l, &ne));
    }

    #[test]
    fn non_empty_covariant() {
        let ne1 = Type::non_empty(Type::Never);
        let ne2 = Type::non_empty(Type::Number);
        assert!(is_subtype(&ne1, &ne2));
    }

    // ── Tuples ───────────────────────────────────────────────────────────────

    #[test]
    fn tuple_widens_to_list() {
        let t = Type::Tuple(vec![Type::Number, Type::String]);
        let l = list(union(vec![Type::Number, Type::String]));
        assert!(is_subtype(&t, &l));
    }

    #[test]
    fn tuple_widens_to_any_list() {
        let t = Type::Tuple(vec![Type::Number, Type::String]);
        assert!(is_subtype(&t, &list(Type::Any)));
    }

    #[test]
    fn unit_tuple_widens_to_list() {
        let t = Type::Tuple(vec![Type::Number]);
        assert!(is_subtype(&t, &list(Type::Number)));
    }

    #[test]
    fn tuple_covariance() {
        let s = Type::Tuple(vec![Type::Never, Type::String]);
        let t = Type::Tuple(vec![Type::Number, Type::String]);
        assert!(is_subtype(&s, &t));
    }

    #[test]
    fn tuple_length_mismatch() {
        let s = Type::Tuple(vec![Type::Number, Type::String]);
        let t = Type::Tuple(vec![Type::Number]);
        assert!(!is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
    }

    // ── Prefix-lists ─────────────────────────────────────────────────────────

    fn plist(prefix: Vec<Type>, tail: Type) -> Type {
        Type::prefix_list(prefix, tail)
    }

    #[test]
    fn tuple_subtype_of_prefix_list() {
        // §4.2 (load-bearing): a literal markup element `[:div, {}, "a", "b"]`
        // synthesises to a Tuple and must check against a prefix-list annotation.
        let elem = Type::Tuple(vec![
            Type::LiteralSymbol("div".to_string()),
            Type::Record {
                fields: BTreeMap::new(),
                open: true,
                rows: vec![],
            },
            Type::String,
            Type::String,
        ]);
        let ann = plist(
            vec![
                Type::Symbol,
                Type::Record {
                    fields: BTreeMap::new(),
                    open: true,
                    rows: vec![],
                },
            ],
            Type::String,
        );
        assert!(is_subtype(&elem, &ann));
    }

    #[test]
    fn tuple_too_short_for_prefix_not_subtype() {
        // A tuple shorter than the fixed prefix cannot satisfy it.
        let short = Type::Tuple(vec![Type::Symbol]);
        let ann = plist(
            vec![
                Type::Symbol,
                Type::Record {
                    fields: BTreeMap::new(),
                    open: true,
                    rows: vec![],
                },
            ],
            Type::String,
        );
        assert!(!is_subtype(&short, &ann));
    }

    #[test]
    fn prefix_list_prefix_widening() {
        // §4.1: a longer, more specific prefix is a subtype of a shorter one
        // whose tail absorbs the extra fixed elements.
        let s = plist(vec![Type::Symbol, Type::Number], Type::String);
        let t = plist(vec![Type::Symbol], union(vec![Type::Number, Type::String]));
        assert!(is_subtype(&s, &t));
    }

    #[test]
    fn prefix_list_tail_covariance() {
        let s = plist(vec![Type::Symbol], Type::Never);
        let t = plist(vec![Type::Symbol], Type::Number);
        assert!(is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
    }

    #[test]
    fn prefix_list_subtype_of_any_list() {
        // §4.3: homogenise — every fixed element and the tail must be <: U.
        let s = plist(vec![Type::Symbol, Type::Number], Type::String);
        assert!(is_subtype(&s, &list(Type::Any)));
        // [String, String…] <: [String]
        let s2 = plist(vec![Type::String], Type::String);
        assert!(is_subtype(&s2, &list(Type::String)));
    }

    #[test]
    fn list_not_subtype_of_prefix_list() {
        // §4.3: an arbitrary list may be empty, so it cannot guarantee the fixed
        // prefix — this is intentional, protecting the markup element shape.
        let l = list(Type::Any);
        let ann = plist(vec![Type::Symbol], Type::String);
        assert!(!is_subtype(&l, &ann));
    }

    #[test]
    fn single_element_prefix_list_equiv_to_list_both_directions() {
        // §10.1 Q3 defensive check: even though construction normalises the
        // empty-prefix form away, `[C…]` and `List(C)` must be mutual subtypes.
        // Build the degenerate PrefixList directly, bypassing the smart ctor.
        let raw = Type::PrefixList {
            prefix: vec![],
            tail: Box::new(Type::String),
        };
        assert!(is_subtype(&raw, &list(Type::String)));
        assert!(is_subtype(&list(Type::String), &raw));
    }

    #[test]
    fn prefix_list_any_consistency_both_directions() {
        // §4.4: `any` in a prefix or tail is vacuously consistent.
        let partial = plist(vec![Type::Any], Type::Any);
        let concrete = plist(vec![Type::Symbol], Type::String);
        assert!(is_consistent(&partial, &concrete));
        assert!(is_consistent(&concrete, &partial));
        assert!(is_consistent(&Type::Any, &concrete));
        assert!(is_consistent(&concrete, &Type::Any));
    }

    // ── Records ──────────────────────────────────────────────────────────────

    #[test]
    fn record_reflexivity() {
        let r = closed(&[("x", Type::Number)]);
        assert!(is_subtype(&r, &r));
    }

    #[test]
    fn record_width_subtyping() {
        let wider = closed(&[("x", Type::Number), ("y", Type::String)]);
        let narrower = closed(&[("x", Type::Number)]);
        assert!(is_subtype(&wider, &open(&[("x", Type::Number)])));
        assert!(!is_subtype(&narrower, &wider));
    }

    #[test]
    fn closed_record_rejects_known_extra_fields() {
        let two = [("x", Type::Number), ("y", Type::String)];
        let target = closed(&[("x", Type::Number)]);
        for source in [closed(&two), open(&two)] {
            assert!(!is_subtype(&source, &target));
            assert!(!is_arg_subtype(&source, &target));
            assert!(!is_consistent(&source, &target));
            assert!(!is_consistent(&list(source.clone()), &list(target.clone())));
        }
        // An open row's unseen fields are not known to conflict.
        assert!(is_consistent(&open(&[("x", Type::Number)]), &target));
        // A row variable takes in the extra fields.
        let row = Type::Record {
            fields: BTreeMap::from([("x".into(), FieldPresence::Required(Type::Number))]),
            open: false,
            rows: vec![TypeVarId("r".into())],
        };
        assert!(is_subtype(&closed(&two), &row));
        assert!(is_consistent(&closed(&two), &row));
    }

    #[test]
    fn record_depth_subtyping() {
        let s = closed(&[("x", Type::Never)]);
        let t = closed(&[("x", Type::Number)]);
        assert!(is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
    }

    #[test]
    fn open_record_subtype_of_open_with_fewer_fields() {
        let wider = open(&[("x", Type::Number), ("y", Type::String)]);
        let narrower = open(&[("x", Type::Number)]);
        assert!(is_subtype(&wider, &narrower));
    }

    #[test]
    fn open_record_not_subtype_of_closed() {
        let s = open(&[("x", Type::Number)]);
        let t = closed(&[("x", Type::Number)]);
        assert!(!is_subtype(&s, &t));
    }

    #[test]
    fn arg_subtype_accepts_literal_row_with_subtype_fields() {
        // eu-lrybm: {f: S, ..} against {f: T} when S <: T.
        let s = open(&[("edge", Type::LiteralSymbol("w".into()))]);
        let t = closed(&[(
            "edge",
            union(vec![
                Type::LiteralSymbol("n".into()),
                Type::LiteralSymbol("w".into()),
            ]),
        )]);
        assert!(!is_subtype(&s, &t));
        assert!(is_arg_subtype(&s, &t));

        let s = open(&[("index", Type::Tuple(vec![Type::Number, Type::Number]))]);
        let t = closed(&[("index", list(Type::Number))]);
        assert!(is_arg_subtype(&s, &t));
    }

    #[test]
    fn arg_subtype_literal_row_nested_and_in_list() {
        let inner_s = open(&[("x", Type::Never)]);
        let inner_t = closed(&[("x", Type::Number)]);
        let s = open(&[("inner", inner_s.clone())]);
        let t = closed(&[("inner", inner_t.clone())]);
        assert!(is_arg_subtype(&s, &t));
        assert!(is_arg_subtype(&list(inner_s), &list(inner_t)));
    }

    #[test]
    fn arg_subtype_keeps_width_and_depth_checks() {
        // A field the closed target lacks still fails.
        let s = open(&[("x", Type::Number), ("y", Type::Number)]);
        let t = closed(&[("x", Type::Number)]);
        assert!(!is_arg_subtype(&s, &t));
        // A field type that is not a subtype still fails.
        let s = open(&[("x", Type::String)]);
        assert!(!is_arg_subtype(&s, &t));
        // A required field missing from the source still fails.
        let s = open(&[]);
        assert!(!is_arg_subtype(&s, &t));
    }

    #[test]
    fn arg_subtype_no_literal_row_leniency_in_function_params() {
        // Parameters are contravariant: there the source is the target's
        // parameter type, an open record that must not pass as closed.
        let f = func(closed(&[("x", Type::Number)]), Type::Number);
        let g = func(open(&[("x", Type::Number)]), Type::Number);
        assert!(!is_arg_subtype(&f, &g));
        assert!(is_arg_subtype(&g, &f));
    }

    #[test]
    fn arg_subtype_lenient_assumption_does_not_discharge_strict_goal() {
        // S = mu X. {f: (X -> number) -> number, ..} (open) against
        // T = mu Y. {f: (Y -> number) -> number} (closed).  The pair (S, T)
        // is assumed leniently at the top; the same pair recurs strictly in
        // a parameter's parameter, where the open row must not pass as
        // closed, so the lenient assumption may not answer it.
        let body = |x: &str, open_row: bool| {
            let f = func(func(var(x), Type::Number), Type::Number);
            if open_row {
                open(&[("f", f)])
            } else {
                closed(&[("f", f)])
            }
        };
        let s = Type::Mu(TypeVarId("x".into()), Box::new(body("x", true)));
        let t = Type::Mu(TypeVarId("y".into()), Box::new(body("y", false)));
        assert!(!is_arg_subtype(&s, &t));
    }

    #[test]
    fn closed_subtype_of_open() {
        let s = closed(&[("x", Type::Number)]);
        let t = open(&[("x", Type::Number)]);
        assert!(is_subtype(&s, &t));
    }

    #[test]
    fn missing_required_field() {
        let s = closed(&[("y", Type::Number)]);
        let t = closed(&[("x", Type::Number)]);
        assert!(!is_subtype(&s, &t));
    }

    #[test]
    fn empty_open_record_is_supertype() {
        let any_block = open(&[]);
        let concrete = closed(&[("x", Type::Number)]);
        assert!(is_subtype(&concrete, &any_block));
    }

    // ── Functions ────────────────────────────────────────────────────────────

    #[test]
    fn function_contravariant_input() {
        let s = func(Type::Top, Type::Number);
        let t = func(Type::Number, Type::Number);
        assert!(is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
    }

    #[test]
    fn function_covariant_output() {
        let s = func(Type::Number, Type::Never);
        let t = func(Type::Number, Type::String);
        assert!(is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
    }

    #[test]
    fn function_full_rule() {
        let s = func(Type::Top, Type::Never);
        let t = func(Type::Number, Type::String);
        assert!(is_subtype(&s, &t));
    }

    // ── IO ───────────────────────────────────────────────────────────────────

    #[test]
    fn io_covariance() {
        assert!(is_subtype(&io(Type::Never), &io(Type::Number)));
        assert!(is_subtype(&io(Type::Number), &io(Type::Number)));
        assert!(is_subtype(&io(Type::Number), &io(Type::Top)));
    }

    #[test]
    fn io_not_subtype_of_plain() {
        assert!(!is_subtype(&io(Type::Number), &Type::Number));
        assert!(!is_subtype(&Type::Number, &io(Type::Number)));
    }

    // ── Lens / Traversal ─────────────────────────────────────────────────────

    #[test]
    fn lens_subtype_of_traversal() {
        let l = lens(Type::Number, Type::String);
        let tr = traversal(Type::Number, Type::String);
        assert!(is_subtype(&l, &tr));
        assert!(!is_subtype(&tr, &l));
    }

    #[test]
    fn lens_covariant() {
        let s = lens(Type::Never, Type::Never);
        let t = lens(Type::Number, Type::String);
        assert!(is_subtype(&s, &t));
    }

    #[test]
    fn traversal_covariant() {
        let s = traversal(Type::Never, Type::Never);
        let t = traversal(Type::Number, Type::String);
        assert!(is_subtype(&s, &t));
    }

    #[test]
    fn ordered_dict_covariant() {
        let s = Type::ordered_dict(Type::Number, Type::Never);
        let t = Type::ordered_dict(Type::Number, Type::String);
        assert!(is_subtype(&s, &t));
        assert!(!is_subtype(&t, &s));
        assert!(is_subtype(
            &Type::ordered_dict(Type::LiteralSymbol("a".into()), Type::Number),
            &Type::ordered_dict(Type::Symbol, Type::Number)
        ));
        assert!(!is_subtype(
            &Type::ordered_dict(Type::String, Type::Number),
            &Type::ordered_dict(Type::Number, Type::Number)
        ));
        // Not the block type `block(T)`, nor a set.
        assert!(!is_subtype(
            &Type::ordered_dict(Type::String, Type::Number),
            &Type::block(Type::Number)
        ));
        assert!(!is_subtype(
            &Type::ordered_dict(Type::Any, Type::Any),
            &Type::Set
        ));
    }

    #[test]
    fn lens_not_subtype_of_different_traversal() {
        let l = lens(Type::Number, Type::String);
        let tr = traversal(Type::String, Type::Number);
        assert!(!is_subtype(&l, &tr));
    }

    // ── Unions ───────────────────────────────────────────────────────────────

    #[test]
    fn type_subtype_of_union_containing_it() {
        let u = union(vec![Type::Number, Type::String]);
        assert!(is_subtype(&Type::Number, &u));
        assert!(is_subtype(&Type::String, &u));
    }

    #[test]
    fn type_not_subtype_of_union_not_containing_it() {
        let u = union(vec![Type::Number, Type::String]);
        assert!(!is_subtype(&Type::Bool, &u));
    }

    #[test]
    fn union_subtype_of_type_when_all_variants_are() {
        let u = union(vec![Type::Never, Type::Never]);
        assert!(is_subtype(&u, &Type::Number));
    }

    #[test]
    fn union_not_subtype_when_some_variant_is_not() {
        let u = union(vec![Type::Number, Type::String]);
        assert!(!is_subtype(&u, &Type::Number));
    }

    #[test]
    fn union_subtype_of_wider_union() {
        let u1 = union(vec![Type::Number, Type::String]);
        let u2 = union(vec![Type::Number, Type::String, Type::Bool]);
        assert!(is_subtype(&u1, &u2));
        assert!(!is_subtype(&u2, &u1));
    }

    // ── Transitivity ─────────────────────────────────────────────────────────

    #[test]
    fn transitivity_never_through_number_to_top() {
        assert!(is_subtype(&Type::Never, &Type::Number));
        assert!(is_subtype(&Type::Number, &Type::Top));
        assert!(is_subtype(&Type::Never, &Type::Top));
    }

    #[test]
    fn transitivity_list_covariance() {
        assert!(is_subtype(&list(Type::Never), &list(Type::Number)));
        assert!(is_subtype(&list(Type::Number), &list(Type::Top)));
        assert!(is_subtype(&list(Type::Never), &list(Type::Top)));
    }

    #[test]
    fn transitivity_function() {
        let f1 = func(Type::Top, Type::Never);
        let f2 = func(Type::Number, Type::Bool);
        let f3 = func(Type::Never, Type::Top);
        assert!(is_subtype(&f1, &f2));
        assert!(is_subtype(&f2, &f3));
        assert!(is_subtype(&f1, &f3));
    }

    // ── Any ──────────────────────────────────────────────────────────────────

    #[test]
    fn any_is_subtype_of_everything_in_subtype() {
        assert!(is_subtype(&Type::Any, &Type::Number));
        assert!(is_subtype(&Type::Any, &Type::String));
        assert!(is_subtype(&Type::Any, &Type::Top));
        assert!(is_subtype(&Type::Any, &list(Type::Number)));
    }

    #[test]
    fn everything_is_subtype_of_any_in_subtype() {
        assert!(is_subtype(&Type::Number, &Type::Any));
        assert!(is_subtype(&Type::String, &Type::Any));
        assert!(is_subtype(&list(Type::Bool), &Type::Any));
    }

    // ── Type variables ───────────────────────────────────────────────────────

    #[test]
    fn type_var_consistent_with_everything() {
        assert!(is_subtype(&var("a"), &Type::Number));
        assert!(is_subtype(&Type::Number, &var("a")));
        assert!(is_subtype(&var("a"), &var("b")));
    }

    // ── Consistency ─────────────────────────────────────────────────────────

    #[test]
    fn any_consistent_with_all_types() {
        assert!(is_consistent(&Type::Any, &Type::Number));
        assert!(is_consistent(&Type::Number, &Type::Any));
        assert!(is_consistent(&Type::Any, &Type::String));
        assert!(is_consistent(&Type::String, &Type::Any));
        assert!(is_consistent(&Type::Any, &list(Type::Bool)));
        assert!(is_consistent(&list(Type::Bool), &Type::Any));
        assert!(is_consistent(&Type::Any, &Type::Any));
    }

    #[test]
    fn consistency_not_transitive() {
        assert!(is_consistent(&Type::Number, &Type::Any));
        assert!(is_consistent(&Type::Any, &Type::String));
        assert!(!is_consistent(&Type::Number, &Type::String));
    }

    #[test]
    fn consistency_falls_through_to_subtyping() {
        assert!(is_consistent(&Type::Number, &Type::Number));
        assert!(is_consistent(&Type::Never, &Type::Number));
        assert!(!is_consistent(&Type::Number, &Type::String));
    }

    #[test]
    fn consistency_list_any() {
        assert!(is_consistent(&list(Type::Any), &list(Type::Number)));
        assert!(is_consistent(&list(Type::Number), &list(Type::Any)));
    }

    /// A tuple of open records (a list literal of blocks) is consistent with
    /// a list of closed records with the same fields, in both directions,
    /// though not a subtype of it (eu-b15bq).
    #[test]
    fn consistency_tuple_of_open_records_with_list_of_closed() {
        let lit = Type::Tuple(vec![open(&[("r", Type::Number)])]);
        let ann = list(closed(&[("r", Type::Number)]));
        assert!(is_consistent(&lit, &ann));
        assert!(is_consistent(&ann, &lit));
        assert!(!is_subtype(&lit, &ann));
    }

    /// A tuple element whose field type conflicts stays inconsistent with
    /// the list, in both directions.
    #[test]
    fn consistency_tuple_element_field_mismatch_with_list() {
        let lit = Type::Tuple(vec![
            open(&[("r", Type::Number)]),
            open(&[("r", Type::String)]),
        ]);
        let ann = list(closed(&[("r", Type::Number)]));
        assert!(!is_consistent(&lit, &ann));
        assert!(!is_consistent(&ann, &lit));
    }

    #[test]
    fn consistency_io_any() {
        assert!(is_consistent(&io(Type::Any), &io(Type::String)));
        assert!(is_consistent(&io(Type::String), &io(Type::Any)));
    }

    #[test]
    fn consistency_function_any() {
        let f_any = func(Type::Any, Type::Any);
        let f_num = func(Type::Number, Type::String);
        assert!(is_consistent(&f_any, &f_num));
        assert!(is_consistent(&f_num, &f_any));
    }

    #[test]
    fn consistency_record_any_field() {
        let s = closed(&[("x", Type::Any)]);
        let t = closed(&[("x", Type::Number)]);
        assert!(is_consistent(&s, &t));
        assert!(is_consistent(&t, &s));
    }

    #[test]
    fn consistency_union_any() {
        let u = union(vec![Type::Number, Type::Any]);
        assert!(is_consistent(&u, &Type::String));
    }

    // ── Literal symbol types ─────────────────────────────────────────────────

    #[test]
    fn literal_symbol_subtype_of_symbol() {
        let ls = Type::LiteralSymbol("x".to_string());
        assert!(is_subtype(&ls, &Type::Symbol));
    }

    #[test]
    fn symbol_not_subtype_of_literal_symbol() {
        let ls = Type::LiteralSymbol("x".to_string());
        assert!(!is_subtype(&Type::Symbol, &ls));
    }

    #[test]
    fn literal_symbol_equal_subtype() {
        let a = Type::LiteralSymbol("x".to_string());
        let b = Type::LiteralSymbol("x".to_string());
        assert!(is_subtype(&a, &b));
    }

    #[test]
    fn literal_symbol_different_not_subtype() {
        let a = Type::LiteralSymbol("x".to_string());
        let b = Type::LiteralSymbol("y".to_string());
        assert!(!is_subtype(&a, &b));
    }

    #[test]
    fn literal_symbol_consistent_with_symbol() {
        let ls = Type::LiteralSymbol("x".to_string());
        assert!(is_consistent(&ls, &Type::Symbol));
        assert!(is_consistent(&Type::Symbol, &ls));
    }

    #[test]
    fn literal_symbol_in_union_subtype() {
        let u = Type::Union(vec![
            Type::LiteralSymbol("active".to_string()),
            Type::LiteralSymbol("inactive".to_string()),
        ]);
        assert!(is_subtype(&u, &Type::Symbol));
    }

    // ── Edge cases ───────────────────────────────────────────────────────────

    #[test]
    fn empty_union_subtype_of_anything() {
        let empty = union(vec![]);
        assert!(is_subtype(&empty, &Type::Number));
        assert!(is_subtype(&empty, &Type::Top));
    }

    #[test]
    fn lens_subtype_of_matching_traversal_with_never() {
        let l = lens(Type::Never, Type::Never);
        let tr = traversal(Type::Number, Type::String);
        assert!(is_subtype(&l, &tr));
    }

    // ── block subtyping ───────────────────────────────────────────────────────

    fn block(t: Type) -> Type {
        Type::block(t)
    }

    #[test]
    fn block_covariant() {
        assert!(is_subtype(&block(Type::Never), &block(Type::Number)));
        assert!(is_subtype(&block(Type::Number), &block(Type::Number)));
        assert!(is_subtype(&block(Type::Number), &block(Type::Top)));
        assert!(!is_subtype(&block(Type::Number), &block(Type::String)));
    }

    #[test]
    fn closed_record_subtype_of_block() {
        let r = closed(&[("a", Type::Number), ("b", Type::Number)]);
        assert!(is_subtype(&r, &block(Type::Number)));
    }

    #[test]
    fn closed_record_not_subtype_of_wrong_block() {
        let r = closed(&[("a", Type::Number), ("b", Type::String)]);
        assert!(!is_subtype(&r, &block(Type::Number)));
    }

    #[test]
    fn open_record_not_subtype_of_block() {
        let r = open(&[("a", Type::Number)]);
        assert!(!is_subtype(&r, &block(Type::Number)));
    }

    #[test]
    fn block_subtype_of_empty_open_record() {
        let any_block = open(&[]);
        assert!(is_subtype(&block(Type::Number), &any_block));
        assert!(is_subtype(&block(Type::String), &any_block));
    }

    #[test]
    fn block_not_subtype_of_named_field_record() {
        let r = closed(&[("x", Type::Number)]);
        assert!(!is_subtype(&block(Type::Number), &r));
    }

    #[test]
    fn block_consistent_with_same_block() {
        assert!(is_consistent(&block(Type::Number), &block(Type::Number)));
    }

    #[test]
    fn block_consistent_with_any_block() {
        assert!(is_consistent(&block(Type::Any), &block(Type::Number)));
        assert!(is_consistent(&block(Type::Number), &block(Type::Any)));
    }

    #[test]
    fn block_consistent_with_empty_open_record() {
        let any_block = open(&[]);
        assert!(is_consistent(&block(Type::Number), &any_block));
        assert!(is_consistent(&any_block, &block(Type::Number)));
    }

    // ── Row variable subtyping ────────────────────────────────────────────────

    fn row_rec(fields: &[(&str, Type)], row_name: &str) -> Type {
        Type::Record {
            fields: fields
                .iter()
                .map(|(k, v)| ((*k).to_string(), FieldPresence::Required(v.clone())))
                .collect(),
            open: false,
            rows: vec![TypeVarId(row_name.to_string())],
        }
    }

    #[test]
    fn row_var_record_is_open_for_subtyping() {
        let with_row = row_rec(&[("x", Type::Number)], "r");
        let open_rec = open(&[("x", Type::Number)]);
        assert!(is_subtype(&with_row, &open_rec));
    }

    #[test]
    fn row_var_record_not_subtype_of_closed() {
        let with_row = row_rec(&[("x", Type::Number)], "r");
        let closed_rec = closed(&[("x", Type::Number)]);
        assert!(!is_subtype(&with_row, &closed_rec));
    }

    // ── Higher-kinded type subtyping (B1) ────────────────────────────────────

    #[test]
    fn hkt_abstract_head_invariant() {
        // App(Var(m, * → *), a) <: App(Var(m, * → *), b) only if a == b
        let m = TypeVarId("m".into());
        let a_ty = Type::Number;
        let b_ty = Type::String;
        let app_m_a = Type::App(
            Box::new(Type::Var(m.clone(), Kind::star_to_star())),
            Box::new(a_ty.clone()),
        );
        let app_m_b = Type::App(Box::new(Type::Var(m, Kind::star_to_star())), Box::new(b_ty));
        // m a <: m a (reflexivity)
        assert!(is_subtype(&app_m_a, &app_m_a));
        // m number NOT <: m string (invariant abstract head)
        assert!(!is_subtype(&app_m_a, &app_m_b));
    }

    #[test]
    fn hkt_list_covariance_via_app() {
        // [never] <: [number] via App covariance
        assert!(is_subtype(&list(Type::Never), &list(Type::Number)));
    }

    // ── Recursive (Mu) type consistency ─────────────────────────────────────

    /// Helper: build µX. {a: X}
    fn mu_record_self_ref() -> Type {
        let x = TypeVarId("X".to_string());
        Type::Mu(
            x.clone(),
            Box::new(closed(&[("a", Type::Var(x, Kind::Star))])),
        )
    }

    #[test]
    fn mu_consistent_with_itself() {
        // µX. {a: X} ~ µX. {a: X}  — must terminate
        let mu = mu_record_self_ref();
        assert!(is_consistent(&mu, &mu));
    }

    #[test]
    fn mu_consistent_with_wider_open_record() {
        // µX. {a: X, b: Num, ...} ~ µY. {a: Y, ...}
        // Open records with width subtyping — wider is subtype of narrower.
        let x = TypeVarId("X".to_string());
        let y = TypeVarId("Y".to_string());
        let mu_wide = Type::Mu(
            x.clone(),
            Box::new(open(&[
                ("a", Type::Var(x.clone(), Kind::Star)),
                ("b", Type::Number),
            ])),
        );
        let mu_narrow = Type::Mu(
            y.clone(),
            Box::new(open(&[("a", Type::Var(y, Kind::Star))])),
        );
        assert!(is_consistent(&mu_wide, &mu_narrow));
        assert!(is_consistent(&mu_narrow, &mu_wide));
    }

    #[test]
    fn mu_subtype_reflexive() {
        // µX. {a: X} <: µX. {a: X}  — must terminate
        let mu = mu_record_self_ref();
        assert!(is_subtype(&mu, &mu));
    }

    #[test]
    fn mu_consistent_with_any() {
        let mu = mu_record_self_ref();
        assert!(is_consistent(&mu, &Type::Any));
        assert!(is_consistent(&Type::Any, &mu));
    }

    #[test]
    fn mu_function_consistent_with_itself() {
        // µX. (X → Num) ~ µX. (X → Num)  — recursive function type
        let x = TypeVarId("X".to_string());
        let mu = Type::Mu(
            x.clone(),
            Box::new(func(Type::Var(x, Kind::Star), Type::Number)),
        );
        assert!(is_consistent(&mu, &mu));
    }

    #[test]
    fn mu_both_sides_recursive() {
        // µX. {a: X} ~ µY. {a: Y}  — two distinct but structurally identical µ-types
        let x = TypeVarId("X".to_string());
        let y = TypeVarId("Y".to_string());
        let mu_x = Type::Mu(
            x.clone(),
            Box::new(closed(&[("a", Type::Var(x, Kind::Star))])),
        );
        let mu_y = Type::Mu(
            y.clone(),
            Box::new(closed(&[("a", Type::Var(y, Kind::Star))])),
        );
        assert!(is_consistent(&mu_x, &mu_y));
    }

    #[test]
    fn mu_mutual_recursion() {
        // µX. {a: µY. {b: X}}  — interleaved recursive types, must terminate
        let x = TypeVarId("X".to_string());
        let y = TypeVarId("Y".to_string());
        let inner = Type::Mu(
            y.clone(),
            Box::new(closed(&[("b", Type::Var(x.clone(), Kind::Star))])),
        );
        let mu = Type::Mu(x.clone(), Box::new(closed(&[("a", inner)])));
        assert!(is_consistent(&mu, &mu));
    }

    // ── Optional field subtyping ──────────────────────────────────────────────

    fn make_record(fields: &[(&str, FieldPresence)]) -> Type {
        Type::Record {
            fields: fields
                .iter()
                .map(|(k, fp)| ((*k).to_string(), fp.clone()))
                .collect(),
            open: false,
            rows: vec![],
        }
    }

    #[test]
    fn required_field_is_subtype_of_optional() {
        // {name: string, age: number} <: {name: string, age?: number}
        let with_age = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Required(Type::Number)),
        ]);
        let age_optional = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Optional(Type::Number)),
        ]);
        assert!(
            is_subtype(&with_age, &age_optional),
            "required field should be subtype of optional"
        );
        assert!(
            !is_subtype(&age_optional, &with_age),
            "optional field should NOT be subtype of required"
        );
    }

    #[test]
    fn missing_field_is_subtype_of_optional() {
        // {name: string} <: {name: string, age?: number}
        let without_age = make_record(&[("name", FieldPresence::Required(Type::String))]);
        let age_optional = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Optional(Type::Number)),
        ]);
        assert!(
            is_subtype(&without_age, &age_optional),
            "missing optional field means the record is still a subtype"
        );
    }

    #[test]
    fn missing_required_field_is_not_subtype() {
        // {} <: {name: string} should fail
        let empty = make_record(&[]);
        let with_name = make_record(&[("name", FieldPresence::Required(Type::String))]);
        assert!(
            !is_subtype(&empty, &with_name),
            "missing required field should not be a subtype"
        );
    }

    #[test]
    fn optional_consistent_with_required() {
        // {name: string, age?: number} ~ {name: string, age: number}
        let with_required = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Required(Type::Number)),
        ]);
        let with_optional = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Optional(Type::Number)),
        ]);
        // Consistency should be symmetric
        assert!(is_consistent(&with_required, &with_optional));
        assert!(is_consistent(&with_optional, &with_required));
    }

    #[test]
    fn missing_optional_consistent_with_optional() {
        // {name: string} ~ {name: string, age?: number}
        let without_age = make_record(&[("name", FieldPresence::Required(Type::String))]);
        let age_optional = make_record(&[
            ("name", FieldPresence::Required(Type::String)),
            ("age", FieldPresence::Optional(Type::Number)),
        ]);
        assert!(is_consistent(&without_age, &age_optional));
        assert!(is_consistent(&age_optional, &without_age));
    }

    #[test]
    fn abstract_hkt_app_detection() {
        let m = Type::Var(TypeVarId("m".to_string()), Kind::star_to_star());
        let app = Type::App(Box::new(m), Box::new(Type::Number));
        assert!(is_abstract_hkt_app(&app));
        let nested = Type::App(Box::new(app), Box::new(Type::Number));
        assert!(is_abstract_hkt_app(&nested));
        assert!(!is_abstract_hkt_app(&Type::Number));
        assert!(!is_abstract_hkt_app(&Type::list(Type::Number)));
        // subtyping itself is unchanged
        assert!(!is_subtype(&Type::Number, &nested));
    }
}
