//! Type representation for eucalypt's gradual type system.
//!
//! This module defines the `Type` enum covering all type forms from the
//! gradual typing spec, plus `TypeScheme` for polymorphic types.
//!
//! ## Higher-kinded types (B1)
//!
//! Parametric type constructors (`List`, `IO`, `block`, …) are now represented
//! uniformly via `Con` + `App` rather than dedicated enum variants.  The smart
//! constructors (`Type::list`, `Type::io`, …) build the applied form; `Display`
//! re-sugars it back to the familiar notation.
//!
//! A `Kind` tracks the arity of each constructor.  Type variables carry a kind
//! (`Var(id, kind)`) so that higher-kinded variables (`m :: * → *`) can be
//! distinguished from ordinary type variables (`a :: *`).
//!
//! `Type::Forall` provides explicit, potentially rank-N quantification.

use crate::common::depth::MAX_EXPANDED_TYPE_SIZE;
use serde::{Deserialize, Serialize};
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fmt;

use crate::common::sourcemap::Smid;

/// A unique identifier for a type variable within a `TypeScheme`.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize, Deserialize)]
pub struct TypeVarId(pub String);

/// Separates the name in a binder that [`TypeVarId::for_alias`] makes from the
/// alias's declaration. No type string can hold it.
const DECLARATION: char = '#';

impl TypeVarId {
    /// The binder of the recursive type that the alias `name` declared at `smid`
    /// expands to. It displays as `name`.
    ///
    /// Two recursive types with the same such binder are one type: they come
    /// from one declaration, which their names alone do not show. Aliases that
    /// refer to each other expand to a different tree for each order in which
    /// they are reached, and there are too many of those to compare.
    ///
    /// So it is only for an alias with no type variable in it. A `Tree` of `a`
    /// is a different type for each `a`, and has its name alone as its binder.
    pub fn for_alias(name: &str, smid: Smid) -> Self {
        TypeVarId(if smid.is_valid() {
            format!("{name}{DECLARATION}{}", u32::from(smid))
        } else {
            name.to_string()
        })
    }

    /// Whether [`Self::for_alias`] made this binder.
    pub fn is_for_alias(&self) -> bool {
        self.0.contains(DECLARATION)
    }
}

// ── FieldPresence ─────────────────────────────────────────────────────────────

/// Whether a record field is required or optional.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum FieldPresence {
    /// Field must be present.
    Required(Type),
    /// Field may be absent; if present, must match the type.
    Optional(Type),
}

impl FieldPresence {
    pub fn ty(&self) -> &Type {
        match self {
            FieldPresence::Required(t) | FieldPresence::Optional(t) => t,
        }
    }

    pub fn ty_mut(&mut self) -> &mut Type {
        match self {
            FieldPresence::Required(t) | FieldPresence::Optional(t) => t,
        }
    }

    pub fn is_optional(&self) -> bool {
        matches!(self, FieldPresence::Optional(_))
    }

    pub fn is_required(&self) -> bool {
        matches!(self, FieldPresence::Required(_))
    }

    pub fn map_type(self, f: impl FnOnce(Type) -> Type) -> Self {
        match self {
            FieldPresence::Required(t) => FieldPresence::Required(f(t)),
            FieldPresence::Optional(t) => FieldPresence::Optional(f(t)),
        }
    }
}

impl fmt::Display for TypeVarId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = self.0.split(DECLARATION).next().unwrap_or_default();
        write!(f, "{name}")
    }
}

// ── Kind ─────────────────────────────────────────────────────────────────────

/// The kind of a type or type constructor.
///
/// `*` is the kind of ordinary types.
/// `k₁ → k₂` is the kind of a type constructor.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Kind {
    /// The kind of ordinary types (`*`).
    Star,
    /// The kind of a type constructor (`k₁ → k₂`).
    Arrow(Box<Kind>, Box<Kind>),
}

impl Kind {
    /// Convenience: `* → *`.
    pub fn star_to_star() -> Self {
        Kind::Arrow(Box::new(Kind::Star), Box::new(Kind::Star))
    }

    /// Convenience: `* → * → *`.
    pub fn star_to_star_to_star() -> Self {
        Kind::Arrow(Box::new(Kind::Star), Box::new(Kind::star_to_star()))
    }
}

impl fmt::Display for Kind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Kind::Star => write!(f, "*"),
            Kind::Arrow(lhs, rhs) => {
                if matches!(lhs.as_ref(), Kind::Arrow(_, _)) {
                    write!(f, "({lhs}) → {rhs}")
                } else {
                    write!(f, "{lhs} → {rhs}")
                }
            }
        }
    }
}

// ── Kind table for built-in constructors ──────────────────────────────────────

/// Return the kind of a built-in named type constructor, or `None` for unknown.
pub fn constructor_kind(name: &str) -> Option<Kind> {
    match name {
        "List" | "IO" | "block" | "NonEmpty" => Some(Kind::star_to_star()),
        "Lens" | "Traversal" | "dict" => Some(Kind::star_to_star_to_star()),
        _ => None,
    }
}

/// Compute the kind of a type expression.
pub fn kind_of(ty: &Type) -> Kind {
    match ty {
        Type::Number
        | Type::String
        | Type::Symbol
        | Type::Bool
        | Type::Null
        | Type::DateTime
        | Type::Any
        | Type::Top
        | Type::Never
        | Type::ExecutionError
        | Type::Set
        | Type::Vec
        | Type::Array
        | Type::LiteralSymbol(_)
        | Type::LiteralString(_)
        | Type::Record { .. }
        | Type::Function(_, _)
        | Type::Tuple(_)
        | Type::PrefixList { .. }
        | Type::Union(_)
        | Type::Mu(_, _) => Kind::Star,

        Type::Con(name) => constructor_kind(name).unwrap_or(Kind::Star),

        // App(f, _): if f :: k1 → k2, result is k2.
        Type::App(f, _) => match kind_of(f) {
            Kind::Arrow(_, result) => *result,
            Kind::Star => Kind::Star,
        },

        Type::Var(_, k) => k.clone(),

        Type::Forall(_, _) => Kind::Star,

        // Lam(x, body) :: kind_of(x) → kind_of(body).
        // For our usage x always has kind *, so Lam :: * → kind_of(body).
        Type::Lam(x, body) => Kind::Arrow(
            Box::new(kind_of(&Type::Var(x.clone(), Kind::Star))),
            Box::new(kind_of(body)),
        ),
    }
}

// ── Constraint ───────────────────────────────────────────────────────────────

/// A structural operator constraint on a type variable, e.g. `<(a, a)`: the
/// named `function` must accept `args`. Discharged at instantiation against the
/// operator's declared overloads (gradual — vacuously satisfied against `any`).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Constraint {
    pub function: String,
    pub args: Vec<Type>,
}

impl fmt::Display for Constraint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}(", self.function)?;
        for (i, arg) in self.args.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{arg}")?;
        }
        write!(f, ")")
    }
}

/// A polymorphic type scheme: `forall vars. body` with optional constraints.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TypeScheme {
    pub vars: Vec<TypeVarId>,
    /// Structural operator constraints carried by the scheme (e.g. `<(a, a)`),
    /// discharged when the scheme is instantiated; empty for unconstrained schemes.
    pub constraints: Vec<Constraint>,
    pub body: Type,
}

impl TypeScheme {
    /// Monomorphic scheme: no type variables.
    pub fn mono(ty: Type) -> Self {
        TypeScheme {
            vars: Vec::new(),
            constraints: Vec::new(),
            body: ty,
        }
    }

    /// Polymorphic scheme with the given type variables.
    pub fn poly(vars: Vec<TypeVarId>, ty: Type) -> Self {
        TypeScheme {
            vars,
            constraints: Vec::new(),
            body: ty,
        }
    }
}

impl fmt::Display for TypeScheme {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.vars.is_empty() {
            write!(f, "{}", self.body)
        } else {
            write!(f, "forall")?;
            for v in &self.vars {
                write!(f, " {v}")?;
            }
            write!(f, ". {}", self.body)
        }
    }
}

// ── Type ──────────────────────────────────────────────────────────────────────

/// All type forms in eucalypt's gradual type system.
///
/// Two unions are equal when they have the same variants, in any order.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum Type {
    // ── Primitives ──────────────────────────────────────────────────────────
    /// Integer and floating-point numbers.
    Number,
    /// String values.
    String,
    /// Symbolic atoms (`:name`).
    Symbol,
    /// Boolean: `true` or `false`.
    Bool,
    /// The null value.
    Null,
    /// Zoned date-time values.
    DateTime,

    // ── Special ─────────────────────────────────────────────────────────────
    /// Gradual/dynamic — consistent with every type in both directions.
    Any,
    /// Supertype of all types.
    Top,
    /// Bottom type — subtype of all types.
    Never,
    /// The type of a raised `ExecutionError` — produced by partial functions.
    ///
    /// `T!` is display sugar for `T | ExecutionError`.
    ExecutionError,

    // ── Opaque collection singletons (nullary, kind `*`) ────────────────────
    /// Ordered set of primitives.
    Set,
    /// Flat vector of primitives.
    Vec,
    /// N-dimensional array of numbers (floats).
    Array,

    // ── Constructor representation ───────────────────────────────────────────
    /// A named type constructor.
    ///
    /// Built-in constructors: `List`, `IO`, `block`, `NonEmpty`, `Lens`,
    /// `Traversal`, `dict`.  User-defined constructors may also appear here.
    Con(String),

    /// Constructor application: `App(f, x)` — the type `f` applied to `x`.
    ///
    /// `List(a)` is `App(Con("List"), a)`.
    /// `Lens(a, b)` is `App(App(Con("Lens"), a), b)`.
    App(Box<Type>, Box<Type>),

    // ── Composite ───────────────────────────────────────────────────────────
    /// Tuple: `(A, B)` or the 1-tuple `(A,)`.
    Tuple(Vec<Type>),

    /// Prefix-list: a fixed-shape prefix followed by a homogeneous variable tail.
    ///
    /// `[A, B, C…]` = `PrefixList { prefix: [A, B], tail: C }` — an `A`, then a
    /// `B`, then zero or more `C`.  The canonical hiccup/markup element shape
    /// `[Symbol, Block, (String | Element)…]` is a prefix-list.
    ///
    /// Invariant: the prefix is never empty — `Type::prefix_list` normalises an
    /// empty-prefix form to `List(tail)`, so `[C…]` and `List(C)` are the same
    /// `Type` value, never a distinct `PrefixList`.
    PrefixList { prefix: Vec<Type>, tail: Box<Type> },

    /// Record type (open or closed, with optional named row variables).
    Record {
        fields: BTreeMap<String, FieldPresence>,
        open: bool,
        /// Named row variables — the `..r` tail form.  Usually 0 or 1 entries.
        rows: Vec<TypeVarId>,
    },

    /// Function type: `A -> B`.
    Function(Box<Type>, Box<Type>),

    /// Union type: `A | B`.
    Union(Vec<Type>),

    // ── Literal types ────────────────────────────────────────────────────────
    /// Literal symbol type: a specific symbol value (e.g. `:active`).
    LiteralSymbol(String),
    /// Literal string type: a specific string value (e.g. `"read"`).
    LiteralString(String),

    // ── Variables ────────────────────────────────────────────────────────────
    /// Type variable with an explicit kind.
    ///
    /// Ordinary type variables have kind `Kind::Star`.
    /// Higher-kinded variables (e.g. `m :: * → *`) carry `Kind::Arrow`.
    Var(TypeVarId, Kind),

    // ── Recursive types ──────────────────────────────────────────────────────
    /// Equirecursive type: `Mu(x, body)` ≡ `body[x := Mu(x, body)]`.
    Mu(TypeVarId, Box<Type>),

    // ── Explicit quantification ───────────────────────────────────────────────
    /// Explicit, potentially rank-N quantification.
    ///
    /// `Forall([(m, * → *), (a, *)], m a → m a)` quantifies `m` at kind
    /// `* → *` and `a` at kind `*`.
    Forall(Vec<(TypeVarId, Kind)>, Box<Type>),

    // ── Type-level lambda ─────────────────────────────────────────────────────
    /// Type-level lambda: `λx. body`.
    ///
    /// Constructed by higher-order pattern unification when an unsolved
    /// `* → *` variable is unified against a concrete non-App type.
    /// Eliminated by beta reduction: `App(Lam(x, body), arg)` reduces to
    /// `structural_subst(body, x, arg)`.
    Lam(TypeVarId, Box<Type>),
}

// ── Smart constructors ────────────────────────────────────────────────────────

impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        use Type::*;
        match (self, other) {
            (Union(a), Union(b)) => a.len() == b.len() && same_variants(a, b),
            (Con(a), Con(b))
            | (LiteralSymbol(a), LiteralSymbol(b))
            | (LiteralString(a), LiteralString(b)) => a == b,
            (App(a, x), App(b, y)) | (Function(a, x), Function(b, y)) => a == b && x == y,
            (Tuple(a), Tuple(b)) => a == b,
            (
                PrefixList { prefix, tail },
                PrefixList {
                    prefix: prefix_b,
                    tail: tail_b,
                },
            ) => prefix == prefix_b && tail == tail_b,
            (
                Record { fields, open, rows },
                Record {
                    fields: fields_b,
                    open: open_b,
                    rows: rows_b,
                },
            ) => open == open_b && rows == rows_b && fields == fields_b,
            (Var(a, k), Var(b, l)) => a == b && k == l,
            (Mu(a, x), Mu(b, y)) | (Lam(a, x), Lam(b, y)) => a == b && x == y,
            (Forall(a, x), Forall(b, y)) => a == b && x == y,
            // Types without parts.
            (
                Number | String | Symbol | Bool | Null | DateTime | Any | Top | Never
                | ExecutionError | Set | Vec | Array,
                _,
            ) => std::mem::discriminant(self) == std::mem::discriminant(other),
            (
                Union(_)
                | Con(_)
                | LiteralSymbol(_)
                | LiteralString(_)
                | App(..)
                | Function(..)
                | Tuple(_)
                | PrefixList { .. }
                | Record { .. }
                | Var(..)
                | Mu(..)
                | Lam(..)
                | Forall(..),
                _,
            ) => false,
        }
    }
}

impl Eq for Type {}

/// Whether two unions of as many variants have the same ones.
///
/// Those in the same place are compared once and first: comparing each variant
/// with all the others takes time exponential in the depth of the type.
fn same_variants(a: &[Type], b: &[Type]) -> bool {
    let in_place: Vec<bool> = a.iter().zip(b).map(|(x, y)| x == y).collect();
    let elsewhere = |from: &[Type], to: &[Type]| {
        (0..from.len())
            .filter(|&i| !in_place[i])
            .all(|i| (0..to.len()).any(|j| i != j && from[i] == to[j]))
    };
    elsewhere(a, b) && elsewhere(b, a)
}

impl Type {
    /// Whether the type has no free type or row variables.
    pub fn is_closed(&self) -> bool {
        fn closed<'t>(ty: &'t Type, bound: &mut Vec<&'t TypeVarId>) -> bool {
            let outer = bound.len();
            match ty {
                Type::Var(id, _) if !bound.contains(&id) => return false,
                Type::Record { rows, .. } if !rows.is_empty() => return false,
                Type::Mu(id, _) | Type::Lam(id, _) => bound.push(id),
                Type::Forall(binders, _) => bound.extend(binders.iter().map(|(id, _)| id)),
                _ => {}
            }
            let mut all = true;
            ty.for_each_child(&mut |child| all = all && closed(child, bound));
            bound.truncate(outer);
            all
        }
        closed(self, &mut Vec::new())
    }

    /// How many parts the type has.
    pub(super) fn size(&self) -> usize {
        let mut size = 1;
        self.for_each_child(&mut |child| size += child.size());
        size
    }

    /// Call `f` with each name that is free in this type, whether a type
    /// variable's, a row variable's or an alias's.
    pub fn for_each_name<'t>(&'t self, f: &mut dyn FnMut(&'t TypeVarId)) {
        fn visit<'t>(
            ty: &'t Type,
            bound: &mut Vec<&'t TypeVarId>,
            f: &mut dyn FnMut(&'t TypeVarId),
        ) {
            let outer = bound.len();
            match ty {
                Type::Var(id, _) if !bound.contains(&id) => f(id),
                Type::Record { rows, .. } => {
                    for row in rows.iter().filter(|row| !bound.contains(row)) {
                        f(row);
                    }
                }
                Type::Mu(id, _) | Type::Lam(id, _) => bound.push(id),
                Type::Forall(binders, _) => bound.extend(binders.iter().map(|(id, _)| id)),
                _ => {}
            }
            ty.for_each_child(&mut |child| visit(child, bound, f));
            bound.truncate(outer);
        }
        visit(self, &mut Vec::new(), f)
    }

    /// Call `f` with each type directly inside this one.
    pub fn for_each_child<'t>(&'t self, f: &mut dyn FnMut(&'t Type)) {
        match self {
            Type::App(a, b) | Type::Function(a, b) => {
                f(a);
                f(b);
            }
            Type::Tuple(parts) | Type::Union(parts) => parts.iter().for_each(f),
            Type::PrefixList { prefix, tail } => {
                prefix.iter().for_each(&mut *f);
                f(tail);
            }
            Type::Record { fields, .. } => fields.values().for_each(|fp| f(fp.ty())),
            Type::Mu(_, body) | Type::Lam(_, body) | Type::Forall(_, body) => f(body),
            _ => {}
        }
    }

    /// [`Self::for_each_child`], to change them.
    pub fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Type)) {
        match self {
            Type::App(a, b) | Type::Function(a, b) => {
                f(a);
                f(b);
            }
            Type::Tuple(parts) | Type::Union(parts) => parts.iter_mut().for_each(f),
            Type::PrefixList { prefix, tail } => {
                prefix.iter_mut().for_each(&mut *f);
                f(tail);
            }
            Type::Record { fields, .. } => fields.values_mut().for_each(|fp| f(fp.ty_mut())),
            Type::Mu(_, body) | Type::Lam(_, body) | Type::Forall(_, body) => f(body),
            _ => {}
        }
    }
}

impl Type {
    /// How many levels deep the type nests: one for a type without parts.
    pub fn levels(&self) -> usize {
        fn kind_levels(kind: &Kind) -> usize {
            match kind {
                Kind::Star => 1,
                Kind::Arrow(a, b) => 1 + kind_levels(a).max(kind_levels(b)),
            }
        }
        let below = match self {
            Type::App(a, b) | Type::Function(a, b) => a.levels().max(b.levels()),
            Type::Tuple(parts) | Type::Union(parts) => {
                parts.iter().map(Type::levels).max().unwrap_or(0)
            }
            Type::PrefixList { prefix, tail } => prefix
                .iter()
                .map(Type::levels)
                .fold(tail.levels(), usize::max),
            Type::Record { fields, .. } => {
                fields.values().map(|f| f.ty().levels()).max().unwrap_or(0)
            }
            Type::Mu(_, body) | Type::Lam(_, body) => body.levels(),
            Type::Forall(binders, body) => binders
                .iter()
                .map(|(_, kind)| kind_levels(kind))
                .fold(body.levels(), usize::max),
            _ => 0,
        };
        1 + below
    }

    /// `[inner]` — homogeneous list.
    pub fn list(inner: Type) -> Self {
        Type::App(Box::new(Type::Con("List".into())), Box::new(inner))
    }

    /// `IO(inner)` — IO action producing `inner`.
    pub fn io(inner: Type) -> Self {
        Type::App(Box::new(Type::Con("IO".into())), Box::new(inner))
    }

    /// `block(inner)` — homogeneous block with values of type `inner`.
    pub fn block(inner: Type) -> Self {
        Type::App(Box::new(Type::Con("block".into())), Box::new(inner))
    }

    /// `dict(k, v)` — persistent dict ordered by key, with keys of type `k`
    /// and values of type `v` (the runtime dict, not the block type
    /// `block(T)`).
    pub fn ordered_dict(k: Type, v: Type) -> Self {
        Type::App(
            Box::new(Type::App(Box::new(Type::Con("dict".into())), Box::new(k))),
            Box::new(v),
        )
    }

    /// `NonEmpty([inner])` — non-empty list.
    pub fn non_empty(inner: Type) -> Self {
        Type::App(Box::new(Type::Con("NonEmpty".into())), Box::new(inner))
    }

    /// `Lens(a, b)` — a lens focusing on `b` within `a`.
    pub fn lens(a: Type, b: Type) -> Self {
        Type::App(
            Box::new(Type::App(Box::new(Type::Con("Lens".into())), Box::new(a))),
            Box::new(b),
        )
    }

    /// `Traversal(a, b)` — a traversal over `b`s within `a`.
    pub fn traversal(a: Type, b: Type) -> Self {
        Type::App(
            Box::new(Type::App(
                Box::new(Type::Con("Traversal".into())),
                Box::new(a),
            )),
            Box::new(b),
        )
    }

    /// `T?` — `T | null`.
    ///
    /// Failure stays outermost, so `T!?` is the same type as `T?!`.
    pub fn nullable(inner: Type) -> Self {
        match inner.as_fallible() {
            Some(t) => Type::fallible(Type::nullable(t.into_owned())),
            None => Type::Union(vec![inner, Type::Null]),
        }
    }

    /// `T!` — `T | ExecutionError`, the result of a function that can fail.
    ///
    /// `T!!` is `T!`, so [`Type::nullable`] never has more than one to look
    /// beneath.
    pub fn fallible(inner: Type) -> Self {
        if inner.as_fallible().is_some() {
            return inner;
        }
        Type::Union(vec![inner, Type::ExecutionError])
    }

    /// The `T` of a union `T!`: what is left without `ExecutionError`.
    pub fn as_fallible(&self) -> Option<Cow<'_, Type>> {
        let Type::Union(variants) = self else {
            return None;
        };
        let rest: Vec<&Type> = variants
            .iter()
            .filter(|t| !matches!(t, Type::ExecutionError))
            .collect();
        match rest.as_slice() {
            [] => None,
            _ if rest.len() == variants.len() => None,
            [t] => Some(Cow::Borrowed(t)),
            _ => Some(Cow::Owned(Type::Union(rest.into_iter().cloned().collect()))),
        }
    }

    /// The `T` of a union `T?` of two variants.
    pub fn as_nullable(&self) -> Option<&Type> {
        match self {
            Type::Union(variants) => match variants.as_slice() {
                [t, Type::Null] | [Type::Null, t] => Some(t),
                _ => None,
            },
            _ => None,
        }
    }

    /// `[A, B, C…]` — prefix-list with a fixed `prefix` and homogeneous `tail`.
    ///
    /// **Normalises** an empty prefix to `List(tail)`: `[C…]` and `List(C)` are
    /// the same type and must have exactly one internal representation, so a
    /// `PrefixList` with an empty prefix is never constructed (design §3.1,
    /// owner decision Q3).
    pub fn prefix_list(prefix: Vec<Type>, tail: Type) -> Self {
        if prefix.is_empty() {
            Type::list(tail)
        } else {
            Type::PrefixList {
                prefix,
                tail: Box::new(tail),
            }
        }
    }

    /// Star-kinded type variable (the common case).
    pub fn var(id: TypeVarId) -> Self {
        Type::Var(id, Kind::Star)
    }

    /// Higher-kinded type variable.
    pub fn hk_var(id: TypeVarId, kind: Kind) -> Self {
        Type::Var(id, kind)
    }
}

// ── Lists ─────────────────────────────────────────────────────────────────────

/// What a list type says of a list: the types of its first items and, unless it
/// ends there, the type of those that may follow.
///
/// The four list types are all of this form, so a rule for lists is written once
/// for it, and not for each pair of them:
///
/// | Type              | `prefix` | `tail` |
/// |-------------------|----------|--------|
/// | `(A, B)`          | `A, B`   | none   |
/// | `[A, B, C…]`      | `A, B`   | `C`    |
/// | `NonEmpty([T])`   | `T`      | `T`    |
/// | `[T]`             |          | `T`    |
///
/// Nothing is a `never`, so a tail of `never` is no tail: `[never]`, the type of
/// `[]`, is the list of no items.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ListShape<'a> {
    pub prefix: &'a [Type],
    pub tail: Option<&'a Type>,
}

impl<'a> ListShape<'a> {
    /// The shape of `ty`, if it is a list type.
    pub fn of(ty: &'a Type) -> Option<Self> {
        let (prefix, tail) = match ty {
            Type::Tuple(items) => (items.as_slice(), None),
            Type::PrefixList { prefix, tail } => (prefix.as_slice(), Some(tail.as_ref())),
            _ => match ty.as_applied_single()? {
                ("List", item) => ([].as_slice(), Some(item)),
                ("NonEmpty", item) => (std::slice::from_ref(item), Some(item)),
                _ => return None,
            },
        };
        Some(ListShape {
            prefix,
            tail: tail.filter(|t| **t != Type::Never),
        })
    }

    /// The type of any item of the list.
    pub fn item(&self) -> Type {
        Type::union(self.prefix.iter().chain(self.tail).cloned())
    }
}

/// Add to `variants` the alternatives of `ty`: those of a union, and of a
/// recursive type that stands for a union or for a type with a shape of its
/// own. `depth` bounds the unfolding, which a type such as `μX. X` never ends.
pub(super) fn variants_of(ty: &Type, depth: usize, variants: &mut Vec<Type>) {
    match ty {
        Type::Union(types) => {
            for ty in types {
                variants_of(ty, depth, variants);
            }
        }
        Type::Mu(x, body) if depth > 0 => {
            variants_of(&unfold_mu(x, body, ty), depth - 1, variants);
        }
        _ => variants.push(ty.clone()),
    }
}

// ── Decomposition helpers ─────────────────────────────────────────────────────

impl Type {
    /// If `self` is `App(Con(name), inner)`, return `(name, inner)`.
    pub fn as_applied_single(&self) -> Option<(&str, &Type)> {
        if let Type::App(f, inner) = self {
            if let Type::Con(name) = f.as_ref() {
                return Some((name.as_str(), inner.as_ref()));
            }
        }
        None
    }

    /// If `self` is `App(App(Con(name), a), b)`, return `(name, a, b)`.
    pub fn as_applied_two(&self) -> Option<(&str, &Type, &Type)> {
        if let Type::App(outer, b) = self {
            if let Type::App(f, a) = outer.as_ref() {
                if let Type::Con(name) = f.as_ref() {
                    return Some((name.as_str(), a.as_ref(), b.as_ref()));
                }
            }
        }
        None
    }

    /// If `self` is `App(Con("List"), inner)`, return `inner`.
    pub fn as_list(&self) -> Option<&Type> {
        self.as_applied_single()
            .filter(|(n, _)| *n == "List")
            .map(|(_, t)| t)
    }

    /// If `self` is `App(Con("IO"), inner)`, return `inner`.
    pub fn as_io(&self) -> Option<&Type> {
        self.as_applied_single()
            .filter(|(n, _)| *n == "IO")
            .map(|(_, t)| t)
    }

    /// If `self` is `App(Con("block"), inner)`, return `inner`.
    pub fn as_block(&self) -> Option<&Type> {
        self.as_applied_single()
            .filter(|(n, _)| *n == "block")
            .map(|(_, t)| t)
    }

    /// If `self` is `App(Con("NonEmpty"), inner)`, return `inner`.
    pub fn as_non_empty(&self) -> Option<&Type> {
        self.as_applied_single()
            .filter(|(n, _)| *n == "NonEmpty")
            .map(|(_, t)| t)
    }

    /// If `self` is a `PrefixList`, return `(prefix, tail)`.
    pub fn as_prefix_list(&self) -> Option<(&[Type], &Type)> {
        if let Type::PrefixList { prefix, tail } = self {
            Some((prefix.as_slice(), tail.as_ref()))
        } else {
            None
        }
    }

    /// If `self` is a single-argument built-in constructor application
    /// (List, IO, block, or NonEmpty), return the inner type.
    pub fn as_unary_con_inner(&self) -> Option<&Type> {
        self.as_applied_single()
            .filter(|(n, _)| matches!(*n, "List" | "IO" | "block" | "NonEmpty"))
            .map(|(_, t)| t)
    }

    /// Replace literal types with their base types, recursing into
    /// compound types.  Used when registering synthesised (non-annotated)
    /// `type-def:` / `result-def:` aliases so that, e.g.,
    /// `{ type: :circle }` widens to `{ type: symbol }`.
    pub fn widen_literals(self) -> Self {
        match self {
            Type::LiteralSymbol(_) => Type::Symbol,
            Type::LiteralString(_) => Type::String,
            Type::Tuple(ts) => Type::Tuple(ts.into_iter().map(Type::widen_literals).collect()),
            Type::PrefixList { prefix, tail } => Type::prefix_list(
                prefix.into_iter().map(Type::widen_literals).collect(),
                tail.widen_literals(),
            ),
            Type::Union(ts) => Type::Union(ts.into_iter().map(Type::widen_literals).collect()),
            Type::Function(a, b) => {
                Type::Function(Box::new(a.widen_literals()), Box::new(b.widen_literals()))
            }
            Type::Record { fields, open, rows } => Type::Record {
                fields: fields
                    .into_iter()
                    .map(|(k, fp)| (k, fp.map_type(Type::widen_literals)))
                    .collect(),
                open,
                rows,
            },
            Type::App(f, x) => {
                Type::App(Box::new(f.widen_literals()), Box::new(x.widen_literals()))
            }
            Type::Forall(vars, body) => Type::Forall(vars, Box::new(body.widen_literals())),
            Type::Mu(v, body) => Type::Mu(v, Box::new(body.widen_literals())),
            Type::Lam(v, body) => Type::Lam(v, Box::new(body.widen_literals())),
            other => other,
        }
    }
}

// ── union smart constructor ───────────────────────────────────────────────────

impl Type {
    /// Canonical union constructor implementing the §6.1 smart-constructor algorithm.
    ///
    /// Steps (in order):
    /// 1. Flatten nested unions, however deep. The sets of overloads that a call
    ///    with a union operand leaves (a union of unions) become one set.
    /// 2. Absorb `Any` — if any member is `Any`, return `Any`.
    /// 3. Drop `Never`.
    /// 4. Deduplicate.
    /// 5. Absorb literals into bases.
    /// 6. Normalise — empty → `Never`; singleton → unwrap; else `Union`.
    pub fn union(types: impl IntoIterator<Item = Type>) -> Type {
        fn flatten(types: Vec<Type>, flat: &mut Vec<Type>) {
            for ty in types {
                match ty {
                    Type::Union(variants) => flatten(variants, flat),
                    other => flat.push(other),
                }
            }
        }
        let mut flat: Vec<Type> = Vec::new();
        flatten(types.into_iter().collect(), &mut flat);

        if flat.iter().any(|t| matches!(t, Type::Any)) {
            return Type::Any;
        }

        flat.retain(|t| !matches!(t, Type::Never));

        let mut seen: Vec<Type> = Vec::new();
        for ty in flat {
            if !seen.contains(&ty) {
                seen.push(ty);
            }
        }

        let has_symbol = seen.iter().any(|t| matches!(t, Type::Symbol));
        let has_string = seen.iter().any(|t| matches!(t, Type::String));
        if has_symbol || has_string {
            seen.retain(|t| {
                !(has_symbol && matches!(t, Type::LiteralSymbol(_))
                    || has_string && matches!(t, Type::LiteralString(_)))
            });
        }

        match seen.len() {
            0 => Type::Never,
            1 => seen.remove(0),
            _ => Type::Union(seen),
        }
    }
}

// ── Display ───────────────────────────────────────────────────────────────────

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Number => write!(f, "number"),
            Type::String => write!(f, "string"),
            Type::Symbol => write!(f, "symbol"),
            Type::Bool => write!(f, "bool"),
            Type::Null => write!(f, "null"),
            Type::DateTime => write!(f, "datetime"),
            Type::Any => write!(f, "any"),
            Type::Top => write!(f, "top"),
            Type::Never => write!(f, "never"),
            Type::ExecutionError => write!(f, "ExecutionError"),
            Type::Set => write!(f, "set"),
            Type::Vec => write!(f, "vec"),
            Type::Array => write!(f, "array"),
            Type::LiteralSymbol(name) => write!(f, ":{name}"),
            Type::LiteralString(s) => {
                let escaped = s.replace('\\', "\\\\").replace('"', "\\\"");
                write!(f, "\"{escaped}\"")
            }
            Type::Var(v, _) => write!(f, "{v}"),

            // Re-sugar known constructors; generic application by juxtaposition.
            Type::App(head, inner) => fmt_app(f, head, inner),

            // Bare constructor name.
            Type::Con(name) => write!(f, "{name}"),

            Type::Tuple(elems) => {
                write!(f, "(")?;
                match elems.as_slice() {
                    [] => write!(f, ")")?,
                    [single] => write!(f, "{single},)")?,
                    _ => {
                        let mut iter = elems.iter();
                        write!(f, "{}", iter.next().unwrap())?;
                        for t in iter {
                            write!(f, ", {t}")?;
                        }
                        write!(f, ")")?;
                    }
                }
                Ok(())
            }
            // `[A, B, C…]` — prefix elements comma-joined, then the tail type
            // followed by the canonical `…` ellipsis (owner decision Q1).
            Type::PrefixList { prefix, tail } => {
                write!(f, "[")?;
                for p in prefix {
                    write!(f, "{p}, ")?;
                }
                write!(f, "{tail}…]")
            }
            Type::Record { fields, open, rows } => {
                write!(f, "{{")?;
                let mut any_written = false;
                for (k, fp) in fields.iter() {
                    if any_written {
                        write!(f, ", ")?;
                    }
                    if fp.is_optional() {
                        write!(f, "{k}?: {}", fp.ty())?;
                    } else {
                        write!(f, "{k}: {}", fp.ty())?;
                    }
                    any_written = true;
                }
                for r in rows {
                    if any_written {
                        write!(f, ", ")?;
                    }
                    write!(f, "..{r}")?;
                    any_written = true;
                }
                if *open {
                    if any_written {
                        write!(f, ", ")?;
                    }
                    write!(f, "..")?;
                }
                write!(f, "}}")
            }
            // Recursive type: print just the alias name — never unfold.
            Type::Mu(x, _) => write!(f, "{x}"),
            Type::Function(a, b) => {
                let lhs_needs_parens =
                    matches!(a.as_ref(), Type::Function(_, _) | Type::Union(_)) || is_binder(a);
                let rhs_needs_parens = matches!(b.as_ref(), Type::Union(_)) || is_binder(b);
                match (lhs_needs_parens, rhs_needs_parens) {
                    (true, true) => write!(f, "({a}) → ({b})"),
                    (true, false) => write!(f, "({a}) → {b}"),
                    (false, true) => write!(f, "{a} → ({b})"),
                    (false, false) => write!(f, "{a} → {b}"),
                }
            }
            Type::Union(variants) => {
                // Re-sugar `T | ExecutionError` → `T!` and `T | null` → `T?`.
                // Both bind tighter than `→` and `|`: `(a → b)?`, not `a → b?`.
                let postfix = match self.as_fallible() {
                    Some(t) => Some((t, '!')),
                    None => self.as_nullable().map(|t| (Cow::Borrowed(t), '?')),
                };
                if let Some((t, mark)) = postfix {
                    return if matches!(*t, Type::Function(_, _) | Type::Union(_)) || is_binder(&t) {
                        write!(f, "({t}){mark}")
                    } else {
                        write!(f, "{t}{mark}")
                    };
                }
                for (i, t) in variants.iter().enumerate() {
                    if i > 0 {
                        write!(f, " | ")?;
                    }
                    if is_binder(t) {
                        write!(f, "({t})")?;
                    } else {
                        write!(f, "{t}")?;
                    }
                }
                Ok(())
            }
            Type::Forall(binders, body) => {
                write!(f, "forall")?;
                for (id, kind) in binders {
                    if *kind == Kind::Star {
                        write!(f, " {id}")?;
                    } else {
                        write!(f, " ({id} :: {kind})")?;
                    }
                }
                write!(f, ". {body}")
            }
            // Type-level lambda: display as λx. body.
            Type::Lam(x, body) => write!(f, "λ{x}. {body}"),
        }
    }
}

/// Format a constructor application, re-sugaring known constructors.
fn fmt_app(f: &mut fmt::Formatter<'_>, head: &Type, arg: &Type) -> fmt::Result {
    // Two-arg constructors: `App(App(Con("Lens"), a), b)` → `Lens(a, b)`
    if let Some((name, a)) = two_arg_sugar(head) {
        return write!(f, "{name}({a}, {arg})");
    }
    // Single-arg constructors.
    if let Some(name) = one_arg_sugar(head) {
        return match name {
            "List" => write!(f, "[{arg}]"),
            "NonEmpty" => write!(f, "NonEmpty([{arg}])"),
            _ => write!(f, "{name}({arg})"),
        };
    }
    // Generic application by juxtaposition.  An argument that itself
    // renders by juxtaposition (`m a`) or with an infix or binder form
    // (`a → b`, `a | b`, `forall a. …`) is parenthesised, so that the
    // rendering re-parses to the same type: `m (m a)`, not `m m a`, which
    // reads back as `(m m) a` (eu-oaz72.183).  Likewise a head that is not
    // itself an application or atom.
    if needs_parens_in_app(head, false) {
        write!(f, "({head})")?;
    } else {
        write!(f, "{head}")?;
    }
    if needs_parens_in_app(arg, true) {
        write!(f, " ({arg})")
    } else {
        write!(f, " {arg}")
    }
}

/// Whether `ty` renders with a leading binder (`forall a. …`, `λx. …`),
/// whose body extends as far right as it can, so that it needs parentheses
/// inside any other infix or postfix form.
fn is_binder(ty: &Type) -> bool {
    matches!(ty, Type::Forall(_, _) | Type::Lam(_, _))
}

/// Whether `ty` must be parenthesised when rendered as the head
/// (`is_arg == false`) or argument (`is_arg == true`) of a juxtaposed type
/// application.
fn needs_parens_in_app(ty: &Type, is_arg: bool) -> bool {
    match ty {
        Type::Function(_, _) | Type::Forall(_, _) | Type::Lam(_, _) => true,
        Type::Union(variants) => variants.len() > 1,
        // A juxtaposed application is left-associative, so it needs
        // parentheses only in argument position; sugared constructors
        // (`[a]`, `IO(a)`, `Lens(a, b)`, …) are self-delimiting.
        Type::App(_, _) => is_arg && renders_by_juxtaposition(ty),
        _ => false,
    }
}

/// The single-argument constructors [`fmt_app`] renders in a
/// self-delimiting sugared form (`[a]`, `IO(a)`, …), if `head` is one.
fn one_arg_sugar(head: &Type) -> Option<&str> {
    match head {
        Type::Con(name) => match name.as_str() {
            n @ ("List" | "IO" | "block" | "NonEmpty" | "Random" | "State") => Some(n),
            _ => None,
        },
        _ => None,
    }
}

/// The two-argument constructors [`fmt_app`] renders as `Name(a, b)`, with
/// the first argument, if `head` (`App(Con(name), a)`) is one.
fn two_arg_sugar(head: &Type) -> Option<(&str, &Type)> {
    match head {
        Type::App(inner, a) => match inner.as_ref() {
            Type::Con(name) => match name.as_str() {
                n @ ("Lens" | "Traversal" | "dict") => Some((n, a.as_ref())),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

/// Whether an application renders by juxtaposition (`m a`) rather than
/// through one of the self-delimiting sugared forms in [`fmt_app`].
fn renders_by_juxtaposition(ty: &Type) -> bool {
    match ty {
        Type::App(head, _) => one_arg_sugar(head).is_none() && two_arg_sugar(head).is_none(),
        _ => false,
    }
}

// ── humanise ─────────────────────────────────────────────────────────────────

/// Replace internal unification variables (`_t0`, `_t1`, etc.) with
/// user-friendly names (`a`, `b`, `c`, ...) for display in diagnostics.
///
/// Named type variables (e.g. from annotations) are left unchanged.
/// Only variables whose name starts with `_t` are replaced. A row variable the
/// checker made for a parameter used as a block (`_r0`, `_r1`, etc.) shows as
/// the `..` of an open record.
pub fn humanise(ty: &Type) -> Type {
    use std::collections::HashMap;

    fn collect_fresh_vars(ty: &Type, seen: &mut Vec<String>) {
        match ty {
            Type::Var(v, _) if v.0.starts_with("_t") && !seen.contains(&v.0) => {
                seen.push(v.0.clone());
            }
            Type::App(f, inner) => {
                collect_fresh_vars(f, seen);
                collect_fresh_vars(inner, seen);
            }
            Type::Con(_) => {}
            Type::Tuple(elems) => {
                for e in elems {
                    collect_fresh_vars(e, seen);
                }
            }
            Type::PrefixList { prefix, tail } => {
                for p in prefix {
                    collect_fresh_vars(p, seen);
                }
                collect_fresh_vars(tail, seen);
            }
            Type::Function(a, b) => {
                collect_fresh_vars(a, seen);
                collect_fresh_vars(b, seen);
            }
            Type::Record { fields, rows, .. } => {
                for fp in fields.values() {
                    collect_fresh_vars(fp.ty(), seen);
                }
                for r in rows {
                    if r.0.starts_with("_t") && !seen.contains(&r.0) {
                        seen.push(r.0.clone());
                    }
                }
            }
            Type::Union(variants) => {
                for v in variants {
                    collect_fresh_vars(v, seen);
                }
            }
            Type::Mu(_, body) => {
                collect_fresh_vars(body, seen);
            }
            Type::Forall(_, body) => {
                collect_fresh_vars(body, seen);
            }
            Type::Lam(_, body) => {
                collect_fresh_vars(body, seen);
            }
            _ => {}
        }
    }

    fn replace(ty: &Type, mapping: &HashMap<String, String>) -> Type {
        match ty {
            Type::Var(v, kind) => {
                if let Some(replacement) = mapping.get(&v.0) {
                    Type::Var(TypeVarId(replacement.clone()), kind.clone())
                } else {
                    ty.clone()
                }
            }
            Type::App(f, inner) => Type::App(
                Box::new(replace(f, mapping)),
                Box::new(replace(inner, mapping)),
            ),
            Type::Con(_) => ty.clone(),
            Type::Tuple(elems) => Type::Tuple(elems.iter().map(|e| replace(e, mapping)).collect()),
            Type::PrefixList { prefix, tail } => Type::prefix_list(
                prefix.iter().map(|p| replace(p, mapping)).collect(),
                replace(tail, mapping),
            ),
            Type::Function(a, b) => {
                Type::Function(Box::new(replace(a, mapping)), Box::new(replace(b, mapping)))
            }
            Type::Record { fields, open, rows } => Type::Record {
                fields: fields
                    .iter()
                    .map(|(k, fp)| (k.clone(), fp.clone().map_type(|t| replace(&t, mapping))))
                    .collect(),
                open: *open,
                rows: rows
                    .iter()
                    .map(|r| {
                        if let Some(replacement) = mapping.get(&r.0) {
                            TypeVarId(replacement.clone())
                        } else {
                            r.clone()
                        }
                    })
                    .collect(),
            },
            Type::Union(variants) => {
                Type::Union(variants.iter().map(|v| replace(v, mapping)).collect())
            }
            Type::Mu(x, body) => Type::Mu(x.clone(), Box::new(replace(body, mapping))),
            Type::Forall(binders, body) => {
                Type::Forall(binders.clone(), Box::new(replace(body, mapping)))
            }
            Type::Lam(x, body) => Type::Lam(x.clone(), Box::new(replace(body, mapping))),
            _ => ty.clone(),
        }
    }

    fn hide_inferred_rows(ty: &mut Type) {
        if let Type::Record { open, rows, .. } = ty {
            let named = rows.len();
            rows.retain(|r| !r.0.starts_with("_r"));
            *open |= rows.len() < named;
        }
        ty.for_each_child_mut(&mut hide_inferred_rows);
    }

    let mut ty = ty.clone();
    hide_inferred_rows(&mut ty);

    let mut fresh_vars = Vec::new();
    collect_fresh_vars(&ty, &mut fresh_vars);

    if fresh_vars.is_empty() {
        return ty;
    }

    let mut mapping = HashMap::new();
    for (i, var_name) in fresh_vars.iter().enumerate() {
        let letter = (b'a' + (i as u8 % 26)) as char;
        let name = if i < 26 {
            letter.to_string()
        } else {
            format!("{letter}{}", i / 26)
        };
        mapping.insert(var_name.clone(), name);
    }

    replace(&ty, &mapping)
}

// ── unfold_mu ─────────────────────────────────────────────────────────────────

/// One-step unfolding of a `Mu` type.
///
/// Substitutes `replacement` for every free occurrence of `x` in `ty`. A type
/// that would have more than [`MAX_EXPANDED_TYPE_SIZE`] parts unfolds to `any`:
/// one of a few thousand parts may refer to itself in most of them.
pub fn unfold_mu(x: &TypeVarId, ty: &Type, replacement: &Type) -> Type {
    let mut uses = 0;
    ty.for_each_name(&mut |name| uses += usize::from(name == x));
    if uses.saturating_mul(replacement.size()) > MAX_EXPANDED_TYPE_SIZE {
        return Type::Any;
    }
    substitute(x, ty, replacement)
}

fn substitute(x: &TypeVarId, ty: &Type, replacement: &Type) -> Type {
    match ty {
        Type::Var(id, _) if id == x => replacement.clone(),
        // Binder shadowing.
        Type::Mu(y, _) if y == x => ty.clone(),
        Type::Mu(y, body) => Type::Mu(y.clone(), Box::new(substitute(x, body, replacement))),
        Type::App(f, inner) => Type::App(
            Box::new(substitute(x, f, replacement)),
            Box::new(substitute(x, inner, replacement)),
        ),
        Type::Con(_) => ty.clone(),
        Type::Tuple(elems) => Type::Tuple(
            elems
                .iter()
                .map(|e| substitute(x, e, replacement))
                .collect(),
        ),
        Type::PrefixList { prefix, tail } => Type::prefix_list(
            prefix
                .iter()
                .map(|p| substitute(x, p, replacement))
                .collect(),
            substitute(x, tail, replacement),
        ),
        Type::Function(a, b) => Type::Function(
            Box::new(substitute(x, a, replacement)),
            Box::new(substitute(x, b, replacement)),
        ),
        Type::Record { fields, open, rows } => Type::Record {
            fields: fields
                .iter()
                .map(|(k, fp)| {
                    (
                        k.clone(),
                        fp.clone().map_type(|t| substitute(x, &t, replacement)),
                    )
                })
                .collect(),
            open: *open,
            rows: rows.clone(),
        },
        Type::Union(variants) => Type::Union(
            variants
                .iter()
                .map(|v| substitute(x, v, replacement))
                .collect(),
        ),
        Type::Forall(binders, body) => {
            Type::Forall(binders.clone(), Box::new(substitute(x, body, replacement)))
        }
        Type::Lam(param, body) => {
            if param == x {
                // x is bound by the Lam — do not substitute inside.
                ty.clone()
            } else {
                Type::Lam(param.clone(), Box::new(substitute(x, body, replacement)))
            }
        }
        other => other.clone(),
    }
}

// ── Tests ─────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    fn var(name: &str) -> Type {
        Type::var(TypeVarId(name.to_string()))
    }

    fn hk_var(name: &str) -> Type {
        Type::hk_var(TypeVarId(name.to_string()), Kind::star_to_star())
    }

    #[test]
    fn unions_are_equal_in_any_order() {
        let union = |parts: &[Type]| Type::Union(parts.to_vec());
        let ab = union(&[Type::Number, Type::String]);
        assert_eq!(ab, union(&[Type::String, Type::Number]));
        assert_ne!(ab, union(&[Type::String, Type::Null]));
        assert_ne!(ab, union(&[Type::Number, Type::String, Type::Null]));
        assert_eq!(
            Type::list(ab),
            Type::list(union(&[Type::String, Type::Number]))
        );
    }

    #[test]
    fn display_primitives() {
        assert_eq!(Type::Number.to_string(), "number");
        assert_eq!(Type::String.to_string(), "string");
        assert_eq!(Type::Symbol.to_string(), "symbol");
        assert_eq!(Type::Bool.to_string(), "bool");
        assert_eq!(Type::Null.to_string(), "null");
        assert_eq!(Type::DateTime.to_string(), "datetime");
        assert_eq!(Type::Any.to_string(), "any");
        assert_eq!(Type::Top.to_string(), "top");
        assert_eq!(Type::Never.to_string(), "never");
        assert_eq!(Type::Set.to_string(), "set");
        assert_eq!(Type::Vec.to_string(), "vec");
        assert_eq!(Type::Array.to_string(), "array");
    }

    #[test]
    fn display_literal_symbol() {
        assert_eq!(
            Type::LiteralSymbol("active".to_string()).to_string(),
            ":active"
        );
    }

    #[test]
    fn display_list() {
        assert_eq!(Type::list(Type::Number).to_string(), "[number]");
    }

    #[test]
    fn display_prefix_list() {
        assert_eq!(
            Type::prefix_list(vec![Type::Symbol, Type::Number], Type::String).to_string(),
            "[symbol, number, string…]"
        );
        // Union tail displays inline.
        assert_eq!(
            Type::prefix_list(
                vec![Type::Symbol],
                Type::union([Type::String, var("Element")])
            )
            .to_string(),
            "[symbol, string | Element…]"
        );
    }

    #[test]
    fn prefix_list_kind_is_star() {
        assert_eq!(
            kind_of(&Type::prefix_list(vec![Type::Symbol], Type::String)),
            Kind::Star
        );
    }

    #[test]
    fn prefix_list_empty_prefix_normalises_to_list() {
        // The smart constructor never produces an empty-prefix PrefixList; it
        // canonicalises to List(tail) (owner decision Q3).
        assert_eq!(
            Type::prefix_list(vec![], Type::String),
            Type::list(Type::String)
        );
    }

    #[test]
    fn prefix_list_widen_literals() {
        // Literal element types widen through the prefix and tail.
        assert_eq!(
            Type::prefix_list(
                vec![Type::LiteralSymbol("div".to_string())],
                Type::LiteralString("x".to_string())
            )
            .widen_literals(),
            Type::prefix_list(vec![Type::Symbol], Type::String)
        );
    }

    #[test]
    fn display_io() {
        assert_eq!(Type::io(Type::String).to_string(), "IO(string)");
    }

    #[test]
    fn display_block() {
        assert_eq!(Type::block(Type::Number).to_string(), "block(number)");
    }

    #[test]
    fn display_non_empty() {
        assert_eq!(
            Type::non_empty(Type::Number).to_string(),
            "NonEmpty([number])"
        );
    }

    #[test]
    fn display_ordered_dict() {
        assert_eq!(
            Type::ordered_dict(Type::list(Type::Number), Type::String).to_string(),
            "dict([number], string)"
        );
        assert_eq!(
            kind_of(&Type::Con("dict".into())),
            Kind::star_to_star_to_star()
        );
    }

    #[test]
    fn display_lens() {
        let t = Type::lens(
            Type::Record {
                fields: BTreeMap::new(),
                open: true,
                rows: vec![],
            },
            Type::Any,
        );
        assert_eq!(t.to_string(), "Lens({..}, any)");
    }

    #[test]
    fn display_traversal() {
        let t = Type::traversal(Type::list(var("a")), var("a"));
        assert_eq!(t.to_string(), "Traversal([a], a)");
    }

    #[test]
    fn display_generic_app() {
        let t = Type::App(Box::new(hk_var("m")), Box::new(var("a")));
        assert_eq!(t.to_string(), "m a");
    }

    #[test]
    fn display_forall_star() {
        let t = Type::Forall(
            vec![
                (TypeVarId("a".into()), Kind::Star),
                (TypeVarId("b".into()), Kind::Star),
            ],
            Box::new(Type::Function(Box::new(var("a")), Box::new(var("b")))),
        );
        assert_eq!(t.to_string(), "forall a b. a → b");
    }

    #[test]
    fn display_forall_hk() {
        let m = TypeVarId("m".into());
        let a = TypeVarId("a".into());
        let m_a = Type::App(
            Box::new(Type::Var(m.clone(), Kind::star_to_star())),
            Box::new(Type::Var(a.clone(), Kind::Star)),
        );
        let t = Type::Forall(
            vec![(m, Kind::star_to_star()), (a, Kind::Star)],
            Box::new(Type::Function(Box::new(m_a.clone()), Box::new(m_a))),
        );
        assert_eq!(t.to_string(), "forall (m :: * → *) a. m a → m a");
    }

    #[test]
    fn display_tuple_1() {
        let t = Type::Tuple(vec![Type::String]);
        assert_eq!(t.to_string(), "(string,)");
    }

    #[test]
    fn display_tuple_2() {
        let t = Type::Tuple(vec![Type::Symbol, Type::Any]);
        assert_eq!(t.to_string(), "(symbol, any)");
    }

    #[test]
    fn display_function() {
        let t = Type::Function(Box::new(var("a")), Box::new(var("b")));
        assert_eq!(t.to_string(), "a → b");
    }

    #[test]
    fn display_curried_function() {
        let t = Type::Function(
            Box::new(Type::Number),
            Box::new(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        assert_eq!(t.to_string(), "number → number → number");
    }

    #[test]
    fn display_closed_record() {
        let mut fields = BTreeMap::new();
        fields.insert("name".to_string(), FieldPresence::Required(Type::String));
        fields.insert("age".to_string(), FieldPresence::Required(Type::Number));
        let t = Type::Record {
            fields,
            open: false,
            rows: vec![],
        };
        assert_eq!(t.to_string(), "{age: number, name: string}");
    }

    #[test]
    fn display_open_record() {
        let mut fields = BTreeMap::new();
        fields.insert("name".to_string(), FieldPresence::Required(Type::String));
        let t = Type::Record {
            fields,
            open: true,
            rows: vec![],
        };
        assert_eq!(t.to_string(), "{name: string, ..}");
    }

    #[test]
    fn display_optional_field_record() {
        let mut fields = BTreeMap::new();
        fields.insert("name".to_string(), FieldPresence::Required(Type::String));
        fields.insert("age".to_string(), FieldPresence::Optional(Type::Number));
        let t = Type::Record {
            fields,
            open: false,
            rows: vec![],
        };
        // BTreeMap sorts keys: age < name
        assert_eq!(t.to_string(), "{age?: number, name: string}");
    }

    #[test]
    fn roundtrip_optional_field_record() {
        use super::super::parse::parse_type;
        let ty = parse_type("{name: string, age?: number}").unwrap();
        let displayed = ty.to_string();
        let ty2 = parse_type(&displayed).unwrap();
        assert_eq!(ty, ty2);
    }

    #[test]
    fn display_union() {
        let t = Type::Union(vec![Type::Number, Type::String]);
        assert_eq!(t.to_string(), "number | string");
    }

    #[test]
    fn display_type_var() {
        assert_eq!(var("a").to_string(), "a");
        assert_eq!(var("result").to_string(), "result");
    }

    #[test]
    fn type_scheme_mono() {
        let s = TypeScheme::mono(Type::Number);
        assert_eq!(s.to_string(), "number");
    }

    #[test]
    fn type_scheme_poly() {
        let s = TypeScheme::poly(
            vec![TypeVarId("a".to_string()), TypeVarId("b".to_string())],
            Type::Function(
                Box::new(Type::Function(Box::new(var("a")), Box::new(var("b")))),
                Box::new(Type::Function(
                    Box::new(Type::list(var("a"))),
                    Box::new(Type::list(var("b"))),
                )),
            ),
        );
        assert_eq!(s.to_string(), "forall a b. (a → b) → [a] → [b]");
    }

    #[test]
    fn humanise_replaces_fresh_vars() {
        let ty = Type::Function(
            Box::new(Type::Var(TypeVarId("_t0".into()), Kind::Star)),
            Box::new(Type::list(Type::Var(TypeVarId("_t1".into()), Kind::Star))),
        );
        let h = humanise(&ty);
        assert_eq!(h.to_string(), "a → [b]");
    }

    #[test]
    fn humanise_preserves_named_vars() {
        let ty = Type::Function(Box::new(var("x")), Box::new(var("y")));
        let h = humanise(&ty);
        assert_eq!(h.to_string(), "x → y");
    }

    #[test]
    fn humanise_mixed_vars() {
        let ty = Type::Function(
            Box::new(Type::Var(TypeVarId("_t5".into()), Kind::Star)),
            Box::new(Type::Function(
                Box::new(var("x")),
                Box::new(Type::Var(TypeVarId("_t5".into()), Kind::Star)),
            )),
        );
        let h = humanise(&ty);
        assert_eq!(h.to_string(), "a → x → a");
    }

    #[test]
    fn humanise_no_change_for_concrete() {
        let ty = Type::Function(Box::new(Type::Number), Box::new(Type::String));
        let h = humanise(&ty);
        assert_eq!(h.to_string(), "number → string");
    }

    #[test]
    fn display_block_number() {
        assert_eq!(Type::block(Type::Number).to_string(), "block(number)");
    }

    #[test]
    fn display_block_list() {
        assert_eq!(
            Type::block(Type::list(Type::Number)).to_string(),
            "block([number])"
        );
    }

    #[test]
    fn display_single_row_var() {
        let t = Type::Record {
            fields: BTreeMap::new(),
            open: false,
            rows: vec![TypeVarId("r".to_string())],
        };
        assert_eq!(t.to_string(), "{..r}");
    }

    #[test]
    fn display_row_var_with_fields() {
        let mut fields = BTreeMap::new();
        fields.insert("x".to_string(), FieldPresence::Required(Type::Number));
        let t = Type::Record {
            fields,
            open: false,
            rows: vec![TypeVarId("r".to_string())],
        };
        assert_eq!(t.to_string(), "{x: number, ..r}");
    }

    #[test]
    fn display_two_row_vars() {
        let t = Type::Record {
            fields: BTreeMap::new(),
            open: false,
            rows: vec![TypeVarId("r".to_string()), TypeVarId("s".to_string())],
        };
        assert_eq!(t.to_string(), "{..r, ..s}");
    }

    #[test]
    fn display_row_var_and_anon_open() {
        let t = Type::Record {
            fields: BTreeMap::new(),
            open: true,
            rows: vec![TypeVarId("r".to_string())],
        };
        assert_eq!(t.to_string(), "{..r, ..}");
    }

    #[test]
    fn union_empty_is_never() {
        assert_eq!(Type::union(std::iter::empty()), Type::Never);
    }

    #[test]
    fn union_singleton_unwraps() {
        assert_eq!(Type::union(std::iter::once(Type::Number)), Type::Number);
    }

    #[test]
    fn union_multiple_wraps() {
        let u = Type::union(vec![Type::Number, Type::String]);
        assert_eq!(u, Type::Union(vec![Type::Number, Type::String]));
    }

    #[test]
    fn humanise_block_with_fresh_var() {
        let ty = Type::block(Type::Var(TypeVarId("_t0".into()), Kind::Star));
        let h = humanise(&ty);
        assert_eq!(h.to_string(), "block(a)");
    }

    #[test]
    fn display_mu_shows_binder_name() {
        let body = Type::Union(vec![
            Type::Number,
            Type::Var(TypeVarId("Json".to_string()), Kind::Star),
        ]);
        let mu = Type::Mu(TypeVarId("Json".to_string()), Box::new(body));
        assert_eq!(mu.to_string(), "Json");
    }

    #[test]
    fn display_mu_in_function_type() {
        let body = Type::Union(vec![
            Type::Number,
            Type::Var(TypeVarId("Json".to_string()), Kind::Star),
        ]);
        let mu = Type::Mu(TypeVarId("Json".to_string()), Box::new(body));
        let func = Type::Function(Box::new(Type::String), Box::new(mu));
        assert_eq!(func.to_string(), "string → Json");
    }

    #[test]
    fn humanise_mu_body_renames_fresh_vars() {
        let tree_id = TypeVarId("Tree".to_string());
        let body = Type::Record {
            fields: {
                let mut m = BTreeMap::new();
                m.insert(
                    "value".to_string(),
                    FieldPresence::Required(Type::Var(TypeVarId("_t0".into()), Kind::Star)),
                );
                m.insert(
                    "left".to_string(),
                    FieldPresence::Required(Type::Var(tree_id.clone(), Kind::Star)),
                );
                m
            },
            open: false,
            rows: vec![],
        };
        let mu = Type::Mu(tree_id, Box::new(body));
        let h = humanise(&mu);
        assert_eq!(h.to_string(), "Tree");
    }

    // ── Kind tests ────────────────────────────────────────────────────────────

    #[test]
    fn kind_of_primitives_is_star() {
        assert_eq!(kind_of(&Type::Number), Kind::Star);
        assert_eq!(kind_of(&Type::String), Kind::Star);
        assert_eq!(kind_of(&Type::Any), Kind::Star);
    }

    #[test]
    fn kind_of_con_list_is_star_to_star() {
        assert_eq!(kind_of(&Type::Con("List".into())), Kind::star_to_star());
        assert_eq!(kind_of(&Type::Con("IO".into())), Kind::star_to_star());
        assert_eq!(kind_of(&Type::Con("block".into())), Kind::star_to_star());
    }

    #[test]
    fn kind_of_applied_list_is_star() {
        assert_eq!(kind_of(&Type::list(Type::Number)), Kind::Star);
    }

    #[test]
    fn kind_of_var_star() {
        assert_eq!(kind_of(&var("a")), Kind::Star);
    }

    #[test]
    fn kind_of_hk_var() {
        assert_eq!(kind_of(&hk_var("m")), Kind::star_to_star());
    }

    #[test]
    fn kind_of_partially_applied_lens() {
        // App(Con("Lens"), a) :: * → *  (Lens is * → * → *, applied to one arg)
        let partial = Type::App(Box::new(Type::Con("Lens".into())), Box::new(Type::Any));
        assert_eq!(kind_of(&partial), Kind::star_to_star());
    }

    #[test]
    fn smart_constructors_produce_applied_form() {
        assert_eq!(
            Type::list(var("a")),
            Type::App(Box::new(Type::Con("List".into())), Box::new(var("a")))
        );
        assert_eq!(
            Type::lens(var("a"), var("b")),
            Type::App(
                Box::new(Type::App(
                    Box::new(Type::Con("Lens".into())),
                    Box::new(var("a"))
                )),
                Box::new(var("b"))
            )
        );
    }

    #[test]
    fn decomposition_helpers() {
        let list_n = Type::list(Type::Number);
        assert_eq!(list_n.as_list(), Some(&Type::Number));
        assert!(list_n.as_io().is_none());
        assert_eq!(list_n.as_applied_single(), Some(("List", &Type::Number)));

        let lens_ab = Type::lens(var("a"), var("b"));
        assert_eq!(
            lens_ab.as_applied_two(),
            Some(("Lens", &var("a"), &var("b")))
        );
    }

    #[test]
    fn kind_display() {
        assert_eq!(Kind::Star.to_string(), "*");
        assert_eq!(Kind::star_to_star().to_string(), "* → *");
        assert_eq!(Kind::star_to_star_to_star().to_string(), "* → * → *");
        let k = Kind::Arrow(Box::new(Kind::star_to_star()), Box::new(Kind::Star));
        assert_eq!(k.to_string(), "(* → *) → *");
    }

    #[test]
    fn widen_literals_replaces_literal_types() {
        // Leaf cases
        assert_eq!(
            Type::LiteralSymbol("circle".into()).widen_literals(),
            Type::Symbol
        );
        assert_eq!(
            Type::LiteralString("hello".into()).widen_literals(),
            Type::String
        );
        // Non-literal leaves are unchanged
        assert_eq!(Type::Number.widen_literals(), Type::Number);
        assert_eq!(Type::Bool.widen_literals(), Type::Bool);
    }

    #[test]
    fn widen_literals_recurses_into_record() {
        let rec = Type::Record {
            fields: BTreeMap::from([
                (
                    "type".into(),
                    FieldPresence::Required(Type::LiteralSymbol("circle".into())),
                ),
                ("area".into(), FieldPresence::Required(Type::Number)),
            ]),
            open: false,
            rows: vec![],
        };
        let widened = rec.widen_literals();
        if let Type::Record { fields, .. } = widened {
            assert_eq!(fields["type"].ty(), &Type::Symbol);
            assert_eq!(fields["area"].ty(), &Type::Number);
        } else {
            panic!("expected Record");
        }
    }

    /// A type inside another that would capture part of it, such as an
    /// application, function or union as the argument of a juxtaposed
    /// application, renders with parentheses, so the rendering parses back
    /// to the same type (eu-oaz72.183).
    #[test]
    fn display_nested_application_round_trips() {
        use crate::core::typecheck::parse::parse_type;
        for src in [
            "m (m a) → m a",
            "m (a → b)",
            "m (a | b)",
            "f a b",
            "m [a]",
            "m IO(a)",
            "[m (m a)]",
            "m (n (m a))",
            // A `?` or `→` beside a function or a `forall` (eu-h3y8w)
            "(a → b)?",
            "a → b?",
            "(a | b → c)?",
            "a | b → c?",
            "(forall a. a)?",
            "(forall a. a) → b",
            "a → (forall b. b)",
            "(forall a. a) | b",
            "a | (forall b. b)",
            "forall a. a | b",
        ] {
            let parsed = parse_type(src).unwrap();
            let rendered = parsed.to_string();
            assert_eq!(
                parse_type(&rendered).unwrap(),
                parsed,
                "{src} rendered as {rendered}, which parses differently"
            );
        }
        let nested = Type::App(
            Box::new(hk_var("m")),
            Box::new(Type::App(Box::new(hk_var("m")), Box::new(var("a")))),
        );
        assert_eq!(nested.to_string(), "m (m a)");
    }
}
