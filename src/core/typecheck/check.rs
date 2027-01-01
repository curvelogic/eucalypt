//! Bidirectional type checker for eucalypt core expressions.
//!
//! Implements two modes:
//!
//! - **Synthesis** (⇒): compute the type of an expression from its structure.
//! - **Checking** (⇐): verify that an expression is consistent with an expected type.
//!
//! ## Polymorphism
//!
//! Type annotations may contain type variables (`a`, `b`, etc.), forming
//! polymorphic schemes (`forall a b. (a -> b) -> [a] -> [b]`).  The checker
//! stores schemes in the scope; on each variable reference the scheme is
//! *freshened* — its quantified variables are replaced with fresh unification
//! variables (`_t0`, `_t1`, …).  As arguments are applied, the fresh variables
//! are unified with the concrete argument types, propagating information
//! through the return type.
//!
//! ## Overloaded operators
//!
//! Operators such as `+` carry a `Union` type covering all overloads.  When
//! an argument is applied to a union-typed function, the checker tries each
//! variant in order and commits to the first that unifies.
//!
//! Type issues are always warnings — they never prevent evaluation.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};

use serde::{Deserialize, Serialize};

use crate::{
    common::sourcemap::{intrinsic_display_name, HasSmid, Smid},
    core::{
        binding::{BoundVar, Var},
        expr::{BlockMap, CoreBinding, Expr, LetType, Primitive, RcExpr},
        typecheck::{
            aliases::{AliasMap, AliasScopes, ScopeId, ScopedType, Undecided},
            error::{comparison_not_declaration_note, CallSite, TypeWarning, UncallableOperand},
            names::for_each_part,
            parse,
            resolve_typedata::ResolvedTypeData,
            subtype::{is_abstract_hkt_app, is_arg_subtype, is_consistent, is_subtype},
            types::{
                unfold_mu, variants_of, Constraint, FieldPresence, Kind, ListShape, Type,
                TypeScheme, TypeVarId,
            },
            unify::{
                apply_subst, free_higher_kinded_vars, fresh_var_id, freshen, freshen_forall,
                freshen_with_constraints, infer_scheme, keep_given, unify, Substitution,
            },
        },
    },
};

// ── Flow-sensitive narrowing types ───────────────────────────────────────────

/// Stable binding identity for a narrowed bound variable.
///
/// The first element is the *anchored frame index*:
/// `scope_stack.len() - 1 - bv.scope` at the point narrowing is
/// established. This value is invariant under inner scope pushes — when
/// an extra frame is pushed, both `len` and the variable's `bv.scope`
/// grow by one, so the difference is unchanged. A narrowing fact installed
/// for a particular variable therefore continues to match that same
/// variable deeper inside the branch without matching inner rebindings of
/// the same name (which have a different anchored index).
type BoundKey = (usize, String);

/// Anchored index of the outermost frame — the prelude's root let frame
/// when `keep_root_scope` preserves it for `extract_prelude_summary`.
const ROOT_FRAME: usize = 0;

/// One narrowing frame: a set of type overrides for variables within a branch.
///
/// Installed on the `narrow_stack` before synthesising a branch body and
/// popped immediately after. Keyed by `BoundKey` so a fact matches the
/// *specific binding* whose type was narrowed, not just any variable with
/// the same name.
#[derive(Debug, Default, Clone)]
struct NarrowFrame {
    entries: HashMap<BoundKey, Type>,
}

impl NarrowFrame {
    fn new() -> Self {
        NarrowFrame {
            entries: HashMap::new(),
        }
    }

    /// Merge `other` into `self`. For the same key, the existing entry wins
    /// (the caller controls priority by choosing which frame is `self`).
    fn merge_from(&mut self, other: NarrowFrame) {
        for (k, v) in other.entries {
            self.entries.entry(k).or_insert(v);
        }
    }
}

/// Facts derived from analysing a condition expression.
///
/// `positive` applies in the branch where the condition is *true*.
/// `negative` applies in the branch where the condition is *false*.
#[derive(Debug, Default, Clone)]
struct ConditionFacts {
    positive: NarrowFrame,
    negative: NarrowFrame,
}

impl ConditionFacts {
    fn empty() -> Self {
        ConditionFacts::default()
    }

    /// Swap positive and negative (models `not(c)` inversion).
    fn negated(self) -> Self {
        ConditionFacts {
            positive: self.negative,
            negative: self.positive,
        }
    }
}

/// The kind of branching construct recognised by the checker.
#[derive(Debug, Clone, Copy, Serialize, Deserialize)]
pub enum BranchKind {
    /// `if(condition, true_branch, false_branch)` — 3-argument form.
    If,
    /// `and(left, right)` — synthesise `right` under positive facts from `left`.
    And,
    /// `or(left, right)` — synthesise `right` under negative facts from `left`.
    Or,
    /// `cond(clause_list)` — multi-way conditional with `=>` clauses.
    Cond,
}

/// The structural shape of a recognised branch combinator.
///
/// Records the arity, condition parameter index, and branch parameter
/// indices so that `synthesise_branch` can extract the right arguments
/// from a flattened application spine.  Constructed once per binding and
/// memoised.
///
/// For `BranchKind::Cond`, `condition` is unused; `branches[0]` is the
/// clause-list argument index.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BranchShape {
    /// Total number of arguments when fully applied.
    pub arity: usize,
    /// Index into the flattened argument list for the condition expression.
    pub condition: usize,
    /// Indices into the flattened argument list for the branch arms.
    pub branches: Vec<usize>,
    /// Semantics — determines how narrowing is applied.
    pub kind: BranchKind,
}

/// A type predicate recognisable from the condition expression.
#[derive(Debug, Clone, PartialEq)]
enum PredicateKind {
    Number,
    String,
    Symbol,
    Bool,
    List,
    Block,
    /// `nil?` — empty-list check (`= []`).
    /// Positive branch: no structural narrowing (empty is `[a]`).
    /// Negative branch: `List(a) → NonEmpty(a)` (§A6.4).
    Nil,
    /// `non-nil?` — non-empty list check.
    /// Positive branch: `List(a) → NonEmpty(a)` (§A6.4).
    /// Negative branch: no structural narrowing.
    NonNil,
    /// `null?` — null check (`= null`).
    /// Positive branch: `Type::Null`.
    /// Negative branch: subtract `Null` from union.
    Null,
    /// `✓` — not-null check, `null?` with its branches exchanged.
    NonNull,
}

// ── Prelude summary ──────────────────────────────────────────────────────────

/// The types of the prelude: what [`type_check_for_prelude`] finds in it once
/// it is cooked, with nothing pruned.
///
/// With a compiled prelude, which is not part of the program's core, this
/// seeds the checker ([`Checker::with_seed`]) that works out what the type
/// strings in the program stand for ([`resolve_type_strings`]). The check that
/// warns the user has the prelude's core to walk, and is not seeded.
#[derive(Clone, Default, Debug, Serialize, Deserialize)]
pub struct PreludeSummary {
    /// Exported binding name → its type scheme.
    ///
    /// Polymorphic schemes are preserved so that every use-site freshens
    /// the type variables independently.
    #[serde(with = "crate::common::serde_sorted")]
    pub bindings: HashMap<String, TypeScheme>,

    /// Type aliases the prelude registers (from `type-def:` / `types:`
    /// metadata).  User-file annotations can reference these alias names.
    #[serde(with = "crate::common::serde_sorted")]
    pub aliases: AliasMap,

    /// BranchShape classification for recognised brancher combinators,
    /// keyed by binding *name* (not `BoundKey`) for `Var::Free` lookup.
    ///
    /// With prelude caching, prelude functions appear as `Var::Free` in user
    /// code.  `recognise_brancher` consults this map when the head is a
    /// free variable so that `if`, `then`, `and`, etc. are still recognised.
    #[serde(with = "crate::common::serde_sorted")]
    pub branch_shapes: HashMap<String, BranchShape>,

    /// Pre-cook operator type overloads for constraint discharge (§B2).
    ///
    /// An operator that a file does not use, but that a constraint names, has
    /// been eliminated before the check.  This map captures its annotation
    /// beforehand, so that `discharge_constraint` can still verify the
    /// constraint.
    #[serde(with = "crate::common::serde_sorted")]
    pub operator_overloads: HashMap<String, TypeScheme>,
}

// ── Checker ─────────────────────────────────────────────────────────────────

/// The type and constraints of a `type:` or `__type_hint:` annotation, whether
/// it is asserted, and whether it is a hint.
type ParsedAnnotation = (Type, Vec<Constraint>, bool, bool);

/// Bidirectional type checker for core expressions.
///
/// Walk a `RcExpr` with `check_expr()` to collect all `TypeWarning`s.
/// The checker is stateful — it builds up a scope stack as it descends
/// into let-bindings and lambdas.
///
/// # Scope stack invariant
///
/// The scope stack corresponds 1:1 with de Bruijn scope levels.  Every
/// scope-introducing form the checker enters (Let bindings, Lambda
/// parameters via `check_lambda`) pushes exactly one frame.  This means
/// `scope_stack[i]` is the frame for de Bruijn level `i` (0 = innermost).
///
/// Bound variables use their de Bruijn `scope` index to look up directly
/// in the correct frame via `lookup_bound`, avoiding name-shadowing bugs
/// that plague name-based lookup.
///
/// The checker only encounters `BoundVar` nodes inside code it has
/// actually traversed (you can't reach a variable without entering its
/// enclosing scopes), so the scope index is always within range for
/// variables the checker synthesises — except for references to scopes
/// outside the checker's root expression (the global/prelude scope),
/// which fall back to name-based lookup.
pub struct Checker {
    /// Scope stack.  Front = innermost scope.
    ///
    /// Each frame maps binding name → `TypeScheme`.  Polymorphic schemes are
    /// freshened on every lookup; monomorphic schemes are returned as-is.
    ///
    /// Position in the deque corresponds to de Bruijn scope level:
    /// index 0 is the innermost scope, index N is N scopes outward.
    scope_stack: VecDeque<HashMap<String, TypeScheme>>,

    /// Counter for generating unique fresh type-variable names (`_t0`, `_t1`, …).
    var_counter: u32,

    /// The type variables of the annotations whose bodies are being checked.
    /// In the body of an `(a → b) → [a] → b`, `a` is a type that the caller has
    /// chosen, where a variable of a function that the body calls is still to
    /// be solved.
    given_vars: Vec<TypeVarId>,

    /// The call synthesised last, if it is a function still to be applied.
    partial_call: Option<PartialCall>,

    /// How many times a tuple has had no item at the place that a projection
    /// gives.
    missing_items: usize,

    /// Accumulated warnings.
    warnings: Vec<TypeWarning>,

    /// The type aliases declared by `type-def:`, `result-def:` and `types:`
    /// metadata, by scope, as the checker walks the expression tree. Used in
    /// `extract_annotation` to resolve alias references before erasing type
    /// variables.
    aliases: AliasScopes,

    /// The scope of the aliases of each let synthesised, by the let's node
    /// address (see [`resolve_type_strings`]).
    let_scopes: HashMap<usize, ScopeId>,

    /// Whether an expression already synthesised is being synthesised again
    /// for its type alone.
    resynthesising: bool,

    /// Lambda parameter types inferred during function argument checking.
    ///
    /// Maps `Smid` (source location of the lambda) → parameter types.
    /// Used by LSP features (inlay hints on monadic block bound
    /// variables) to show the unwrapped element type.
    lambda_params: HashMap<Smid, Vec<(String, Type)>>,

    /// Flow-sensitive narrowing stack.
    ///
    /// Each entry overrides a variable's type within the branch currently
    /// being synthesised. This is a *parallel* stack — it is never pushed
    /// onto `scope_stack`, which would shift all de Bruijn indices. Instead,
    /// `lookup_bound` consults this stack before the normal scope lookup.
    /// Push before synthesising a branch body; pop immediately after.
    narrowing: Vec<NarrowFrame>,

    /// Binding bodies for structural BranchShape classification (§A5.3).
    ///
    /// Populated eagerly during Let synthesis: for each binding `(name, val)`,
    /// the metadata-peeled expression is stored under the binding's `BoundKey`.
    /// Consulted during `recognise_brancher` to classify wrapper functions
    /// such as `then(t,f,c): if(c,t,f)` and user-defined equivalents.
    binding_bodies: HashMap<BoundKey, RcExpr>,

    /// Memoised BranchShape classification per binding (§A5.3).
    ///
    /// `None` = classified, not a brancher.
    /// `Some(shape)` = recognised brancher with this shape.
    ///
    /// Populated eagerly during Let synthesis alongside `binding_bodies`.
    /// The `None` entry also serves as a recursion guard: a binding already
    /// inserted as `None` (tentative) is treated as "not a brancher" if
    /// re-encountered during its own classification.
    branch_shapes: HashMap<BoundKey, Option<BranchShape>>,

    /// Memoised ProjectionShape classification per binding (§B6.3).
    ///
    /// `None` = classified, not a projection.
    /// `Some(index)` = tuple-element projector at position `index`.
    ///   index 0 = first element (head), index 1 = second (head∘tail), etc.
    ///
    /// Populated eagerly during Let synthesis alongside `binding_bodies`.
    projection_shapes: HashMap<BoundKey, Option<usize>>,
    /// Memoised tuple-drop classification per binding: `Some(n)` when the
    /// binding is `drop(n)` for a literal count `n`, or an alias of one.
    drop_shapes: HashMap<BoundKey, Option<usize>>,
    /// Types of application arguments already synthesised by a precise
    /// typing path (head/tail, drop, projection) that then fell through to
    /// the generic path, keyed by the argument's node address.  The generic
    /// path takes the type from here instead of synthesising the argument a
    /// second time, which would repeat every warning inside it (and, for
    /// nested calls, multiply the work).  Entries live only for the
    /// application that made them: `synthesise_app` removes them on return.
    presynthesised: HashMap<usize, Type>,

    /// When `true`, the outermost scope frame is preserved rather than
    /// popped when `synthesise(Let)` would otherwise call `pop_scope`.
    ///
    /// Set during prelude cache building so that
    /// `extract_prelude_summary` can read the root frame after
    /// `check_expr` returns.  Always `false` in user-file checks.
    keep_root_scope: bool,

    /// Pre-cook operator overload types for constraint discharge (§B2).
    ///
    /// Populated from type annotations extracted from the raw (pre-cook)
    /// expression, before dead code elimination removes the operators that the
    /// file does not use.  `discharge_constraint` consults this map as a
    /// fallback when the scope has no type for the operator.
    ///
    /// Keyed by operator name (e.g. `"<"`, `">"`, `"+"`).
    operator_overloads: HashMap<String, TypeScheme>,

    /// BranchShape classification seeded from a pre-checked prelude (§B7).
    ///
    /// Maps prelude binding name → `BranchShape`.  Consulted by
    /// `recognise_brancher` and `classify_lam_body` when the head
    /// expression is a `Var::Free` in prelude-cached user-file checks.
    seed_branch_shapes: HashMap<String, BranchShape>,

    /// `Smid`s of `type:`/`__type_hint:` annotations whose syntax has
    /// already produced an `invalid type annotation` warning (eu-5q08).
    ///
    /// `extract_annotation` is invoked more than once per malformed
    /// annotation in normal control flow — once while pre-seeding a `Let`
    /// frame (`annotation_scheme_of`), once during synthesis
    /// (`synthesise_meta`), and again if the binding also carries
    /// `type-def:`/`result-def:` metadata — so this set prevents the same
    /// parse failure from being reported more than once.
    warned_annotation_smids: HashSet<Smid>,

    /// Whether the bindings of an enclosing let are being synthesised for the
    /// aliases they declare alone (see [`Self::register_sibling_aliases`]).
    finding_aliases: bool,

    /// The fields each parameter inferred to be a block is read for, by the
    /// row variable standing for the rest of the block, to name them in a
    /// message.
    inferred_row_fields: HashMap<TypeVarId, BTreeSet<String>>,
}

impl Default for Checker {
    fn default() -> Self {
        Checker::new()
    }
}

impl Checker {
    /// Create a new, empty checker.
    pub fn new() -> Self {
        Checker {
            scope_stack: VecDeque::new(),
            var_counter: 0,
            given_vars: Vec::new(),
            partial_call: None,
            missing_items: 0,
            warnings: Vec::new(),
            aliases: AliasScopes::default(),
            let_scopes: HashMap::new(),
            resynthesising: false,
            lambda_params: HashMap::new(),
            narrowing: Vec::new(),
            binding_bodies: HashMap::new(),
            branch_shapes: HashMap::new(),
            projection_shapes: HashMap::new(),
            drop_shapes: HashMap::new(),
            presynthesised: HashMap::new(),
            keep_root_scope: false,
            seed_branch_shapes: HashMap::new(),
            operator_overloads: HashMap::new(),
            warned_annotation_smids: HashSet::new(),
            finding_aliases: false,
            inferred_row_fields: HashMap::new(),
        }
    }

    /// Create a checker pre-seeded with a prelude summary (§B7).
    ///
    /// Installs the prelude's binding type schemes into the outermost
    /// scope frame (pushed at the back of `scope_stack` so that user
    /// bindings pushed at the front shadow them), pre-populates the
    /// alias map, and seeds `seed_branch_shapes` for `Var::Free`
    /// recognition of prelude combinators.
    ///
    /// Used where the prelude is not part of the program's core — the
    /// program's own Let frame is pushed on top during normal
    /// synthesis, and `Var::Free` references to prelude names resolve
    /// via the `lookup_bound` → `lookup_name` fallback.
    pub fn with_seed(summary: &PreludeSummary) -> Self {
        let mut checker = Checker::new();
        checker.aliases = AliasScopes::new(&summary.aliases);
        checker.seed_branch_shapes = summary.branch_shapes.clone();
        checker.operator_overloads = summary.operator_overloads.clone();
        // Push prelude bindings at the back (outermost) so user-file
        // frames pushed via push_front sit in front and shadow them.
        let frame: HashMap<String, TypeScheme> = summary.bindings.clone();
        checker.scope_stack.push_back(frame);
        checker
    }

    /// Extract a `PreludeSummary` from the current checker state.
    ///
    /// Intended to be called after `check_expr` when `keep_root_scope`
    /// was `true`, ensuring the root scope frame is still present in
    /// `scope_stack`.
    pub fn extract_prelude_summary(&self) -> PreludeSummary {
        // Collect type schemes from all frames (there should be exactly
        // one frame — the root prelude Let frame — when keep_root_scope).
        let bindings: HashMap<String, TypeScheme> = self
            .scope_stack
            .iter()
            .flat_map(|frame| frame.iter().map(|(k, v)| (k.clone(), v.clone())))
            .collect();

        // Extract the root frame's named branch shapes — only the name
        // matters for Free-var lookups during prelude-cached user-file
        // checks.  Shapes of nested frames outlive their frames, so taking
        // every index would publish a brancher local to some prelude
        // function as a top-level one (eu-oaz72.204).
        let branch_shapes: HashMap<String, BranchShape> = self
            .branch_shapes
            .iter()
            .filter_map(|((anchored, name), opt_shape)| {
                (*anchored == ROOT_FRAME)
                    .then_some(opt_shape.as_ref())
                    .flatten()
                    .map(|s| (name.clone(), s.clone()))
            })
            .collect();

        PreludeSummary {
            bindings,
            aliases: self.aliases.flatten(),
            branch_shapes,
            operator_overloads: self.operator_overloads.clone(),
        }
    }

    /// Consume the checker and return all accumulated warnings.
    pub fn into_warnings(self) -> Vec<TypeWarning> {
        self.warnings
    }

    /// Consume the checker and return warnings plus the alias map.
    pub fn into_warnings_and_aliases(self) -> (Vec<TypeWarning>, AliasMap) {
        (self.warnings, self.aliases.flatten())
    }

    /// Return the flattened type environment from the scope stack.
    ///
    /// Merges all scope frames (innermost wins) into a single map of
    /// name → `Type`.  This is the checker's view of all bindings it
    /// has seen, suitable for IDE features like hover and completion.
    pub fn type_env(&self) -> HashMap<String, Type> {
        let mut env = HashMap::new();
        // Iterate outermost-first so inner scopes overwrite
        for frame in self.scope_stack.iter().rev() {
            for (name, scheme) in frame {
                env.insert(name.clone(), scheme.body.clone());
            }
        }
        env
    }

    /// Consume the checker and return warnings plus the type environment.
    pub fn into_results(self) -> TypeCheckResult {
        let type_env = self.type_env();
        TypeCheckResult {
            warnings: self.warnings,
            types: type_env,
            lambda_params: self.lambda_params,
            aliases: self.aliases.flatten(),
        }
    }

    /// Primary entry point: walk `expr` and collect warnings.
    pub fn check_expr(&mut self, expr: &RcExpr) {
        self.synthesise(expr);
    }

    // ── Scope management ────────────────────────────────────────────────────

    /// Classify the bindings of the let frame just pushed.
    ///
    /// Shared by let synthesis and the block-parameter scan, which pushes
    /// the frames of a lambda body to recognise the branchers it defines
    /// (eu-oaz72.204).
    fn classify_let_frame(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        // BranchShape + ProjectionShape classification.
        //
        // Eagerly classify each binding as a branch combinator (§A5.3)
        // and/or a tuple-element projector (§B6.3) so that later uses
        // are recognised during synthesis.
        //
        // anchored = scope_stack.len() - 1 (the newly-pushed innermost frame).
        let anchored = self.scope_stack.len() - 1;
        // Store every body first: a definition may use any of its siblings.
        for b in pattern {
            let body = peel_meta(&b.expr).clone();
            self.binding_bodies.insert((anchored, b.name.clone()), body);
        }
        for b in pattern {
            let key: BoundKey = (anchored, b.name.clone());
            // Tentative `None` entries double as recursion guards: if
            // classification recurses back to this binding, it sees
            // "not a brancher/projector" and terminates.
            self.branch_shapes.insert(key.clone(), None);
            self.projection_shapes.insert(key.clone(), None);
            self.drop_shapes.insert(key.clone(), None);
            // Classify and update.
            let body = peel_meta(&b.expr).clone();
            let shape = self.classify_binding_shape(&body, self.scope_stack.len());
            self.branch_shapes.insert(key.clone(), shape);
            let proj = self.classify_projection_body(&body, self.scope_stack.len());
            self.projection_shapes.insert(key.clone(), proj);
            let drop = self.classify_drop_body(&body, self.scope_stack.len());
            self.drop_shapes.insert(key, drop);
        }
    }

    fn push_scope(&mut self, frame: HashMap<String, TypeScheme>) {
        // A new frame reuses the anchored index of any earlier frame popped at
        // this depth: drop that frame's stored body and shapes so a lambda
        // parameter never reads a sibling let binding's under the same name
        // (eu-oaz72.204).  A let frame records its own straight after.
        let anchored = self.scope_stack.len();
        for name in frame.keys() {
            let key = (anchored, name.clone());
            self.binding_bodies.remove(&key);
            self.branch_shapes.remove(&key);
            self.projection_shapes.remove(&key);
            self.drop_shapes.remove(&key);
        }
        self.scope_stack.push_front(frame);
    }

    fn pop_scope(&mut self) {
        // When keep_root_scope is set, preserve the last remaining frame so
        // that extract_prelude_summary can read it after check_expr returns.
        if self.keep_root_scope && self.scope_stack.len() == 1 {
            return;
        }
        self.scope_stack.pop_front();
    }

    /// Look up a name, searching from the innermost scope outward.
    ///
    /// Polymorphic schemes are freshened on each lookup so every use gets its
    /// own set of unification variables.  Monomorphic schemes are returned
    /// with their body type unchanged.
    fn lookup_name(&mut self, name: &str) -> Type {
        let scheme = self
            .scope_stack
            .iter()
            .find_map(|frame| frame.get(name))
            .cloned();
        match scheme {
            Some(s) => freshen(&s, &mut self.var_counter),
            None => Type::Any,
        }
    }

    /// Look up a bound variable using its de Bruijn scope index.
    ///
    /// Uses the scope index to look directly in the correct frame, avoiding
    /// name-shadowing false positives.  Falls back to name-based lookup only
    /// when the scope index exceeds the stack depth — this happens for
    /// references to bindings outside the checker's root expression (e.g.
    /// prelude globals when checking a single unit).
    ///
    /// Before the normal scope lookup, consults the narrowing stack.  A hit
    /// overrides the stored type with the narrowed type for the current branch.
    fn lookup_bound(&mut self, bv: &BoundVar) -> Type {
        let name = match bv.name.as_deref() {
            Some(n) => n,
            None => return Type::Any,
        };
        let idx = bv.scope as usize;

        // ── Narrowing check ──────────────────────────────────────────────────
        // Compute the stable anchored index for this variable (invariant under
        // inner scope pushes).  Only check narrowing for in-scope variables
        // (scope index within the stack) — prelude fall-through refs are not
        // narrowed.
        if idx < self.scope_stack.len() {
            let anchored = self.scope_stack.len() - 1 - idx;
            let key = (anchored, name.to_string());
            if let Some(narrowed_ty) = self.narrowed_type(&key) {
                return narrowed_ty;
            }
        }

        if let Some(frame) = self.scope_stack.get(idx) {
            if let Some(scheme) = frame.get(name) {
                return freshen(scheme, &mut self.var_counter);
            }
            // The frame exists but doesn't contain the name.  This shouldn't
            // happen for well-formed core expressions — the de Bruijn index
            // should point to the frame that actually binds this name.
            debug_assert!(
                false,
                "BoundVar '{name}' at scope {idx} not found in frame (frame has: {:?})",
                frame.keys().collect::<Vec<_>>()
            );
            return Type::Any;
        }
        // Scope index beyond the stack — this variable refers to a binding
        // outside the checker's root (e.g. prelude globals).  Fall back to
        // name-based search which covers pre-seeded outer scopes.
        self.lookup_name(name)
    }

    /// The type the enclosing guards have narrowed the binding `key` to, if
    /// any has. The innermost narrowing frame wins.
    fn narrowed_type(&self, key: &BoundKey) -> Option<Type> {
        self.narrowing
            .iter()
            .rev()
            .find_map(|frame| frame.entries.get(key))
            .cloned()
    }

    // ── Constraint support (B2) ──────────────────────────────────────────────

    /// Look up the raw (unfrenshened) `TypeScheme` for a simple named
    /// variable expression without consuming `self.var_counter`.
    ///
    /// Returns `None` when the expression is not a simple variable (e.g. it is
    /// a nested application or a literal), or when the name is not in scope.
    fn lookup_scheme_for_expr(&self, expr: &RcExpr) -> Option<TypeScheme> {
        match &*expr.inner {
            Expr::Var(_, Var::Free(name)) | Expr::Name(_, name) => self
                .scope_stack
                .iter()
                .find_map(|frame| frame.get(name))
                .cloned(),
            Expr::Var(_, Var::Bound(bv)) => {
                let name = bv.name.as_deref()?;
                let idx = bv.scope as usize;
                if let Some(frame) = self.scope_stack.get(idx) {
                    frame.get(name).cloned()
                } else {
                    // Out-of-range scope index — fall back to name search.
                    self.scope_stack.iter().find_map(|f| f.get(name)).cloned()
                }
            }
            _ => None,
        }
    }

    /// Discharge an operator constraint after all arguments have been applied.
    ///
    /// A constraint `op(T₁, …, Tₙ)` is discharged as follows:
    ///
    /// - If any `Tᵢ` (after applying `subst`) is `any`: vacuously satisfied.
    /// - If any `Tᵢ` is still an unbound type variable: the constraint is not
    ///   yet concrete — skip silently (constrained polymorphism; the outer
    ///   scheme carries it forward).
    /// - Otherwise: look up `op`'s declared type and check that some overload
    ///   accepts `(T₁, …, Tₙ)`.  Emit a warning if none match.
    fn discharge_constraint(&mut self, constraint: &Constraint, subst: &Substitution, smid: Smid) {
        let resolved: Vec<Type> = constraint
            .args
            .iter()
            .map(|a| apply_subst(a, subst))
            .collect();

        // Gradual: `any` arg means we cannot say anything — stay silent.
        if resolved.iter().any(|a| matches!(a, Type::Any)) {
            return;
        }

        // Not yet concrete — constraint propagates.
        if resolved.iter().any(|a| matches!(a, Type::Var(_, _))) {
            return;
        }

        // Look up the operator's declared type (body without freshening).
        // First check the scope stack; if it has no type for the operator
        // (because the operator was unused and so eliminated), fall back to the
        // operator overload map, which was populated before that.
        let op_type_from_scope = self
            .scope_stack
            .iter()
            .find_map(|f| f.get(&constraint.function))
            .cloned()
            .map(|s| s.body.clone());

        let op_type = match op_type_from_scope {
            Some(Type::Any) | None => {
                // Scope has no useful type — try the pre-cook overload registry.
                self.operator_overloads
                    .get(&constraint.function)
                    .map(|s| s.body.clone())
            }
            other => other,
        };

        let Some(op_type) = op_type else {
            // Unknown operator — cannot verify, stay silent (gradual).
            return;
        };

        // Gradual: if the overload itself is Any, stay silent.
        if matches!(op_type, Type::Any) {
            return;
        }

        // Check whether any overload of the operator accepts the resolved args.
        if !constraint_overload_matches(&op_type, &resolved) {
            let args_str = resolved
                .iter()
                .map(|t| t.to_string())
                .collect::<Vec<_>>()
                .join(", ");
            let warning = TypeWarning::new(format!(
                "`{}` does not accept ({})",
                constraint.function, args_str
            ))
            .at(smid);
            self.warnings.push(warning);
        }
    }

    // ── Alias management ────────────────────────────────────────────────────

    /// Replace every `Type::Var(name)` in `ty` that names an alias in scope
    /// with the alias's type (see [`AliasScopes::resolve`]).
    ///
    /// Type variables that name no alias (e.g. `a`, `b`) are left untouched, so
    /// `erase_type_vars` still handles them. It is an error for the result to
    /// be too deep for the checker's recursion.
    fn resolve_aliases_in_type(&self, ty: Type) -> Result<Type, parse::ParseError> {
        self.aliases.resolve(self.aliases.here(ty))
    }

    /// [`Self::resolve_aliases_in_type`], for a type that the checker is to
    /// check against, with its unions flattened ([`flatten_unions`]). A type
    /// string that the program uses as data keeps the form it was written in.
    fn resolve_annotation(&self, ty: Type) -> Result<Type, parse::ParseError> {
        self.resolve_aliases_in_type(ty).map(flatten_unions)
    }

    /// Run `f` with the aliases of the `types:` block of `meta` in scope.
    fn with_types_of<T>(&mut self, meta: &RcExpr, f: impl FnOnce(&mut Self) -> T) -> T {
        let types = self.types_of(meta);
        if types.is_empty() {
            return f(self);
        }
        let outer = self.aliases.enter_types(types);
        let result = f(self);
        self.aliases.enter(outer);
        result
    }

    /// The aliases that the `types:` block of a metadata expression declares.
    ///
    /// A string that is no type at all is skipped, since a `types:` block may
    /// hold other strings. One refused only for its depth is a type, so
    /// skipping it in silence would turn off the checks that use the alias.
    fn types_of(&mut self, meta: &RcExpr) -> Vec<(String, Smid, Type)> {
        let mut types = Vec::new();
        for_each_types_entry(meta, &mut |name, value| {
            let Some(type_str) = extract_string_literal(value) else {
                return;
            };
            match parse::parse_type(&type_str) {
                Ok(ty) => {
                    self.warn_deprecated_syntax(value.smid(), &type_str);
                    types.push((name.to_string(), value.smid(), ty));
                }
                Err(e) if e.too_deep => self.warn_invalid_annotation(value.smid(), &e),
                Err(_) => {}
            }
        });
        types
    }

    /// Extract the `type-def:` alias name from a binding value, if present.
    ///
    /// Accepts:
    /// - `type-def: "Name"` — returns `"Name"`.
    /// - `type-def: true` — returns `binding_name` (the declaration's own name).
    ///
    /// Returns `None` when no `type-def` key is present.
    pub(super) fn extract_type_def_name(value: &RcExpr, binding_name: &str) -> Option<String> {
        let meta = match &*value.inner {
            Expr::Meta(_, _, m) => m,
            _ => return None,
        };
        let block = match &*meta.inner {
            Expr::Block(_, b) => b,
            _ => return None,
        };
        let type_def_val = block.get("type-def")?;
        if let Some(s) = extract_string_literal(type_def_val) {
            return Some(s);
        }
        if is_bool_true(type_def_val) {
            return Some(binding_name.to_string());
        }
        None
    }

    /// Extract the `result-def:` alias name from a binding value, if present.
    ///
    /// Accepts:
    /// - `result-def: "Name"` — returns `"Name"`.
    /// - `result-def: true` — returns `binding_name` (the declaration's own name).
    ///
    /// Returns `None` when no `result-def` key is present.
    pub(super) fn extract_result_def_name(value: &RcExpr, binding_name: &str) -> Option<String> {
        let meta = match &*value.inner {
            Expr::Meta(_, _, m) => m,
            _ => return None,
        };
        let block = match &*meta.inner {
            Expr::Block(_, b) => b,
            _ => return None,
        };
        let result_def_val = block.get("result-def")?;
        if let Some(s) = extract_string_literal(result_def_val) {
            return Some(s);
        }
        if is_bool_true(result_def_val) {
            return Some(binding_name.to_string());
        }
        None
    }

    // ── Type annotation extraction ───────────────────────────────────────────

    /// Try to extract a `Type` from a metadata block expression.
    ///
    /// Looks for the `type:` key (user annotation) and the `__type_hint:` key
    /// (desugarer hint).  User annotations take priority.
    ///
    /// After parsing, alias references (`Type::Var` with a capitalised name)
    /// are resolved, those of the metadata's own `types:` block included.
    /// Extract a type annotation from metadata, returning the parsed type
    /// and whether it was asserted (prefixed with `!`).
    ///
    /// Asserted annotations are trusted without body verification.
    /// Extract a type annotation from metadata.
    ///
    /// Returns `(type, asserted, is_hint)`:
    /// - `asserted`: `!` prefix — body not verified
    /// - `is_hint`: came from `__type_hint` (monad binding) — the
    ///   annotation is for checking only, not for overriding the
    ///   synthesised type
    fn extract_annotation(&mut self, meta: &RcExpr) -> Option<ParsedAnnotation> {
        self.with_types_of(meta, |checker| checker.annotation_in_scope(meta))
    }

    /// [`Self::extract_annotation`], with the aliases of the `types:` block in
    /// scope already.
    fn annotation_in_scope(&mut self, meta: &RcExpr) -> Option<ParsedAnnotation> {
        let (type_str, (ty, constraints, asserted, is_hint)) = self.parse_annotation(meta)?;
        match self.resolve_annotation(ty) {
            Ok(ty) => {
                self.warn_deprecated_syntax(meta.smid(), &type_str);
                Some((ty, constraints, asserted, is_hint))
            }
            Err(e) => {
                self.warn_invalid_annotation(meta.smid(), &e);
                None
            }
        }
    }

    /// The type that the annotation in `meta` gives a `type-def:` alias, with
    /// the aliases in it by name. Expanding them here as well as where the
    /// alias is used would multiply the size of aliases that refer to each
    /// other.
    fn annotated_alias_type(&mut self, meta: &RcExpr) -> Option<ScopedType> {
        self.with_types_of(meta, |checker| {
            checker.annotation_in_scope(meta)?;
            let (_, (ty, _, _, _)) = checker.parse_annotation(meta)?;
            Some(checker.aliases.here(ty))
        })
    }

    /// The type that the annotation in `meta` gives a `result-def:` alias.
    fn annotated_result_type(&mut self, meta: &RcExpr) -> Option<ScopedType> {
        let annotated = self.annotated_alias_type(meta)?;
        self.aliases.final_return(annotated).ok().flatten()
    }

    /// The text of the annotation in `meta`, and what
    /// [`Self::extract_annotation`] gives for it but with its aliases by name.
    fn parse_annotation(&mut self, meta: &RcExpr) -> Option<(String, ParsedAnnotation)> {
        let block = match &*meta.inner {
            Expr::Block(_, b) => b,
            _ => return None,
        };

        let (type_str, is_hint): (String, bool) = if let Some(e) = block.get("type") {
            let Some(type_str) = extract_string_literal(e) else {
                if is_interpolated(e) && self.warned_annotation_smids.insert(e.smid()) {
                    self.warnings.push(
                        TypeWarning::new("type annotation ignored: it is an interpolated string")
                            .at(e.smid())
                            .with_note("write a type that has braces as s\"{…}\""),
                    );
                }
                return None;
            };
            (type_str, false)
        } else {
            let e = block.get("__type_hint")?;
            (extract_string_literal(e)?, true)
        };

        // A leading `!` marks the annotation as asserted (body not verified)
        let (type_str, asserted) = if let Some(stripped) = type_str.strip_prefix('!') {
            (stripped.trim().to_string(), true)
        } else {
            (type_str, false)
        };

        // `_` as the final return type is allowed only with `result-def`.
        let parsed = if !is_hint && block_defines_result(block) {
            parse::parse_scheme_inferring(&type_str).map(|(ty, cs, _)| (ty, cs))
        } else {
            parse::parse_scheme(&type_str)
        };
        match parsed {
            Ok((ty, constraints)) => Some((type_str, (ty, constraints, asserted, is_hint))),
            Err(e) => {
                self.warn_invalid_annotation(meta.smid(), &e);
                None
            }
        }
    }

    /// Emit an `invalid type annotation` warning for a `type:`/`__type_hint:`
    /// string that failed to parse (eu-5q08).
    ///
    /// Previously the parse error was discarded (`.ok()?`), silently
    /// treating a malformed annotation as if it were absent — a hard error
    /// under `eu check --strict` but invisible under plain `eu` evaluation,
    /// even though type checking runs unconditionally on every invocation.
    /// The message mirrors `eu check`'s `check_annotation_syntax` pre-pass
    /// (`invalid type annotation on '<name>': <parse error>`) so the two
    /// paths agree; the binding name is not always available at this call
    /// site, so it is omitted here in favour of the warning's `Smid`
    /// location, which `to_diagnostic` renders as a source label.
    /// Deduplicated by `Smid` — see `warned_annotation_smids`.
    fn warn_invalid_annotation(&mut self, smid: Smid, err: &parse::ParseError) {
        if self.warned_annotation_smids.insert(smid) {
            self.warnings
                .push(TypeWarning::new(invalid_annotation_message(err)).at(smid));
        }
    }

    /// Emit a warning for each deprecated construct in a successfully
    /// parsed annotation or alias string, such as the block type's old
    /// spelling `Dict(T)` (eu-oaz72.129). Deduplicated by `Smid` like
    /// [`Self::warn_invalid_annotation`], so call it only for an annotation
    /// that is used: the warning that one is dropped must not lose to this.
    fn warn_deprecated_syntax(&mut self, smid: Smid, type_str: &str) {
        let notes = parse::deprecation_notes(type_str);
        if !notes.is_empty() && self.warned_annotation_smids.insert(smid) {
            for note in notes {
                self.warnings.push(TypeWarning::new(note).at(smid));
            }
        }
    }

    /// Try to extract a `TypeScheme` from a binding value's `Meta` wrapper.
    ///
    /// Returns `Some(scheme)` when the value is wrapped in a `Meta` node that
    /// carries a `type:` or `__type_hint:` annotation, `None` otherwise.  The
    /// type variables in the annotation are quantified into the scheme via
    /// `infer_scheme`.  Alias references are resolved before quantification.
    fn annotation_scheme_of(&mut self, value: &RcExpr) -> Option<TypeScheme> {
        if let Expr::Meta(_, _, meta) = &*value.inner {
            self.extract_annotation(meta)
                .map(|(ty, constraints, _asserted, _is_hint)| {
                    let mut scheme = infer_scheme(ty);
                    scheme.constraints = constraints;
                    scheme
                })
        } else {
            None
        }
    }

    // ── Synthesis ────────────────────────────────────────────────────────────

    /// Synthesise the type of `expr`, recursing to gather warnings along the way.
    pub fn synthesise(&mut self, expr: &RcExpr) -> Type {
        if let Some(ty) = self.presynthesised.remove(&expr_key(expr)) {
            return ty;
        }
        match &*expr.inner {
            // ── Literals ─────────────────────────────────────────────────────
            Expr::Literal(_, prim) => synthesise_primitive(prim),

            // ── List ─────────────────────────────────────────────────────────
            //
            // Non-empty list literals synthesise as `Tuple` up to a
            // practicality cap (`LIST_TUPLE_CAP`), preserving element positions
            // for precise head/tail typing (§A6.3).  Beyond the cap the tuple
            // would become unwieldy so only the first items are named,
            // which still captures non-emptiness. The empty literal is `[any]`.
            Expr::List(_, items) => {
                let elem_types: Vec<Type> = items.iter().map(|e| self.synthesise(e)).collect();
                synthesise_list_literal(elem_types)
            }

            // ── Block ─────────────────────────────────────────────────────────
            Expr::Block(_, fields) => self.synthesise_block(fields),

            // ── Variables ────────────────────────────────────────────────────
            Expr::Var(_, Var::Free(name)) => self.lookup_name(name),
            Expr::Var(_, Var::Bound(bv)) => self.lookup_bound(bv),

            // ── Name (pre-varify) ─────────────────────────────────────────────
            Expr::Name(_, name) => self.lookup_name(name),

            // ── Intrinsic ─────────────────────────────────────────────────────
            Expr::Intrinsic(_, name) => self.lookup_name(name),

            // ── Metadata ─────────────────────────────────────────────────────
            Expr::Meta(smid, inner, meta) => self.synthesise_meta(*smid, inner, meta),

            // ── Let ───────────────────────────────────────────────────────────
            Expr::Let(_, scope, let_type) => {
                let outer = self.enter_let_aliases(expr);
                self.register_sibling_aliases(&scope.pattern);
                self.push_annotated_frame(&scope.pattern);
                self.synthesise_bindings(&scope.pattern);
                if matches!(
                    let_type,
                    LetType::DestructureBlockLet | LetType::DestructureListLet | LetType::OtherLet
                ) {
                    self.record_pattern_types(&scope.pattern);
                }
                let body_type = self.synthesise(&scope.body);
                if let Some(mut call) = self.partial_call.take() {
                    // One left from a function defined here has names that are
                    // no longer in scope.
                    if call.is_of(&scope.body) {
                        self.take_out_of_scope(&mut call);
                    }
                    self.partial_call = Some(call);
                }
                self.pop_scope();
                self.aliases.enter(outer);
                body_type
            }

            // ── Lambda ────────────────────────────────────────────────────────
            // B9: attempt row-variable inference for unannotated lambdas whose
            // parameters are used as blocks.  Gives `any` when no block usage
            // is detected (preserving the gradual boundary), but checks the body.
            Expr::Lam(_, _, scope) => self.synthesise_lam(scope),

            // ── Application ──────────────────────────────────────────────────
            Expr::App(smid, func, args) => self.synthesise_app(*smid, func, args),

            // ── Lookup ───────────────────────────────────────────────────────
            //
            // `.field` on an expression with a known record type resolves to
            // the field's type.  Unknown fields on a closed record emit a
            // warning; unknown fields on an open record return `any`
            // (the record might have more fields at runtime).
            Expr::Lookup(smid, obj, field, fallback) => {
                let obj_type = self.synthesise(obj);
                if let Some(f) = fallback {
                    self.synthesise(f);
                }
                self.synthesise_lookup(*smid, &obj_type, field)
            }

            // ── Everything else ───────────────────────────────────────────────
            _ => Type::Any,
        }
    }

    /// Enter a scope for the aliases of `expr`, a let, and return the one
    /// around it.
    fn enter_let_aliases(&mut self, expr: &RcExpr) -> ScopeId {
        let outer = self.aliases.enter_new();
        let scope = self.aliases.current();
        let recorded = self.let_scopes.entry(expr_key(expr)).or_insert(scope);
        if !self.resynthesising {
            *recorded = scope;
        }
        outer
    }

    /// Declare the type aliases of the bindings of a let in the current scope,
    /// so that an annotation may use one declared after it.
    ///
    /// An alias with a type of its own is read from its metadata. One inferred
    /// from its value needs the types of its siblings, so for those the
    /// bindings are synthesised once in advance, for the aliases alone.
    fn register_sibling_aliases(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        let any_inferred = self.register_annotated_aliases(pattern);
        // Within a pass in advance the aliases of inner lets are found in order,
        // so that nesting does not double the work at each level.
        if self.finding_aliases {
            return;
        }

        if any_inferred {
            self.finding_aliases = true;
            let reported = self.warnings.len();
            let lambda_params = self.lambda_params.clone();
            let warned_annotation_smids = self.warned_annotation_smids.clone();
            let exported = self.aliases.exported().clone();
            self.push_annotated_frame(pattern);
            self.synthesise_bindings(pattern);
            self.pop_scope();
            self.declare_annotated_results(pattern);
            self.aliases.forget_undecided();
            self.aliases.set_exported(exported);
            self.aliases.export_current();
            self.warnings.truncate(reported);
            self.lambda_params = lambda_params;
            self.warned_annotation_smids = warned_annotation_smids;
            self.finding_aliases = false;
        } else {
            self.aliases.forget_undecided();
        }
    }

    /// Declare an alias met while synthesising the bindings of a let.
    ///
    /// One found in advance stays as it is: its type may hold those of its
    /// siblings, expanded, and to expand theirs in it again, and so on in turn,
    /// would multiply the size of aliases that refer to each other.
    fn declare_found_alias(&mut self, name: String, smid: Smid, alias: ScopedType) {
        if self.finding_aliases || !self.aliases.declares(&name) {
            let alias = ScopedType {
                ty: self.aliases.fold(alias.ty),
                ..alias
            };
            self.aliases.declare(name, smid, alias);
        }
    }

    /// Declare those aliases of the bindings of a let that have a type of their
    /// own. Returns whether there are others, to be inferred.
    fn register_annotated_aliases(&mut self, pattern: &[CoreBinding<RcExpr>]) -> bool {
        let mut declared = Vec::new();
        for b in pattern {
            let Expr::Meta(_, _, meta) = &*b.expr.inner else {
                continue;
            };
            let type_def = Self::extract_type_def_name(&b.expr, &b.name);
            let result_def = Self::extract_result_def_name(&b.expr, &b.name);
            // All are declared before any annotation is read, so that none is
            // taken for one of the same name outside.
            for name in [&type_def, &result_def].into_iter().flatten() {
                self.aliases.declare_undecided(name.clone(), b.expr.smid());
            }
            if type_def.is_some() || result_def.is_some() {
                declared.push((b.expr.smid(), meta, type_def));
            }
        }
        let mut any_inferred = false;
        for (smid, meta, type_def) in declared {
            match self.annotated_alias_type(meta) {
                Some(ty) if !annotation_infers_return(meta) => {
                    if let Some(name) = type_def {
                        self.aliases.declare(name, smid, ty);
                    }
                }
                _ => any_inferred = true,
            }
        }
        self.declare_annotated_results(pattern);
        any_inferred
    }

    /// Declare those undecided `result-def:` aliases of the bindings of a let
    /// that have an annotation and depend on no undecided alias.
    ///
    /// The function type annotated may itself be an alias, even one of these,
    /// declared after it, so this goes on until no more can be declared.
    fn declare_annotated_results(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        let mut waiting = Vec::new();
        for b in pattern {
            let Expr::Meta(_, _, meta) = &*b.expr.inner else {
                continue;
            };
            let Some(name) = Self::extract_result_def_name(&b.expr, &b.name) else {
                continue;
            };
            if annotation_infers_return(meta) || !self.aliases.is_undecided(&name) {
                continue;
            }
            if let Some(annotated) = self.annotated_alias_type(meta) {
                waiting.push((name, b.expr.smid(), annotated));
            }
        }
        loop {
            let before = waiting.len();
            waiting.retain(|(name, smid, annotated)| {
                match self.aliases.final_return(annotated.clone()) {
                    Ok(Some(result)) => self.aliases.declare(name.clone(), *smid, result),
                    Ok(None) => {}
                    Err(Undecided) => return true,
                }
                false
            });
            if waiting.is_empty() || waiting.len() == before {
                break;
            }
        }
    }

    /// Push the frame of a let: the annotated type of each binding, or an
    /// `any` placeholder for one that has none, so that annotated bindings are
    /// visible when synthesising their siblings.
    fn push_annotated_frame(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        let mut frame: HashMap<String, TypeScheme> = HashMap::new();
        for b in pattern {
            let scheme = self
                .annotation_scheme_of(&b.expr)
                .unwrap_or(TypeScheme::mono(Type::Any));
            frame.insert(b.name.clone(), scheme);
        }
        self.push_scope(frame);
        self.classify_let_frame(pattern);
    }

    /// Synthesise the bindings of the let whose frame has just been pushed,
    /// checking each against its annotation, recording the types of the others
    /// in the frame, and registering the aliases they declare.
    fn synthesise_bindings(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        // Pass 1b: a `result-def` binding whose `type:` ends in `→ _`
        // exposes its inferred return type to callers, wherever they
        // are in the block (decision 69, eu-7c6er).  Pass 2 refines it
        // once earlier siblings have their synthesised types.
        for b in pattern {
            self.expose_inferred_result_def(&b.name, &b.expr);
        }

        // Pass 2: synthesise each binding value — triggers consistency
        // checks against any annotations.  For unannotated bindings,
        // replace the placeholder with the synthesised mono type so
        // later sibling bindings and the body can use it.
        for b in pattern {
            let name = &b.name;
            let value = &b.expr;
            self.aliases.enter_value();
            let synthesised = self.synthesise_binding_value(value);
            self.aliases.leave_value();
            let synthesised = self.resolve_monad_constructors(value, synthesised);
            let placeholder = TypeScheme::mono(Type::Any);
            if let Some(frame) = self.scope_stack.front_mut() {
                if frame.get(name) == Some(&placeholder) {
                    frame.insert(name.clone(), TypeScheme::mono(synthesised.clone()));
                }
            }
            let value_smid = value.smid();
            // Register `type-def:` alias when present.
            if has_true_metadata_key(value, "type-def") && !is_normal_identifier(name) {
                // `:type-def` / `type-def: true` on an operator binding —
                // no meaningful alias name; warn and skip.
                self.warnings.push(
                    TypeWarning::new("`type-def: true` requires a normal-identifier binding name")
                        .at(value_smid),
                );
            } else if matches!(&*value.inner, Expr::Meta(_, _, meta)
                if annotation_infers_return(meta))
                && Self::extract_type_def_name(value, name).is_some()
            {
                // `→ _` is a `result-def` request; it has no meaning
                // for the full function type `type-def` registers.
                self.warnings.push(
                    TypeWarning::new(
                        "`type-def` cannot use a `type:` ending in `→ _`, which only \
                         `result-def` infers — give a concrete return type",
                    )
                    .at(value_smid),
                );
            } else if let Some(alias_name) = Self::extract_type_def_name(value, name) {
                // Use the explicit `type:` annotation if given; otherwise
                // the synthesised type (inferred from the value shape),
                // widening literal types to their base types so that
                // e.g. `:circle` becomes `symbol`.
                let alias_ty = if let Expr::Meta(_, _, meta) = &*value.inner {
                    self.annotated_alias_type(meta)
                } else {
                    None
                }
                .unwrap_or_else(|| self.aliases.here(synthesised.clone().widen_literals()));
                self.declare_found_alias(alias_name, value_smid, alias_ty);
            }
            // Register `result-def:` alias when present.
            if has_true_metadata_key(value, "result-def") && !is_normal_identifier(name) {
                // `result-def: true` on an operator binding — no meaningful
                // alias name; warn and skip.
                self.warnings.push(
                    TypeWarning::new(
                        "`result-def: true` requires a normal-identifier binding name",
                    )
                    .at(value_smid),
                );
            } else if let Some(alias_name) = Self::extract_result_def_name(value, name) {
                // Use the explicit `type:` annotation if given; otherwise
                // the type inferred from the value, widening literal
                // types to their base types.
                let (annotated, infers) = match &*value.inner {
                    Expr::Meta(_, _, meta) => (
                        self.extract_annotation(meta).map(|(ty, _, _, _)| ty),
                        annotation_infers_return(meta),
                    ),
                    _ => (None, false),
                };
                let return_ty = match annotated {
                    Some(ty) if infers => self
                        .infer_result_def_return(value, Some(&ty), &synthesised)
                        .map(|ty| self.aliases.here(ty)),
                    Some(_) => match &*value.inner {
                        Expr::Meta(_, _, meta) => self.annotated_result_type(meta),
                        _ => None,
                    },
                    None => self
                        .infer_result_def_return(value, None, &synthesised)
                        .map(|ty| self.aliases.here(ty)),
                };
                match return_ty {
                    Some(return_ty) if self.aliases.resolve(return_ty.clone()) == Ok(Type::Any) => {
                        self.warnings.push(
                            TypeWarning::new(
                                "`result-def` on a function annotated to return `any` \
                                 registers nothing useful — write `→ _` as the return \
                                 type to infer it from the body",
                            )
                            .at(value_smid),
                        );
                    }
                    Some(return_ty) => {
                        if infers {
                            self.expose_return_type(name, return_ty.ty.clone());
                        }
                        self.declare_found_alias(alias_name, value_smid, return_ty)
                    }
                    None if infers => {
                        self.warnings.push(
                            TypeWarning::new(
                                "`result-def` inferred only `any` for `_` — give a \
                                 concrete return type in its place",
                            )
                            .at(value_smid),
                        );
                    }
                    None => {
                        self.warnings.push(
                            TypeWarning::new(
                                "`result-def` found no return type to capture — give a \
                                 function binding a `type:` annotation, or use `type-def` \
                                 for a non-function binding",
                            )
                            .at(value_smid),
                        );
                    }
                }
            }
        }
    }

    /// Resolve the type constructor of a monad namespace binding
    /// (eu-oaz72.183, eu-oaz72.171).
    ///
    /// `monad(m)` has type `forall (m :: * → *). {..} → {bind: …, map: …}`,
    /// and its argument never constrains `m`, so a binding such as
    /// `io: monad{…}` synthesises a record whose members mention a free
    /// higher-kinded variable.  Left free, `m` is solved afresh at each use:
    /// either it stays abstract (so misuse such as `io.map(inc, 41)` is
    /// not reported) or higher-order unification guesses a constant functor
    /// from the first argument (`m a ~ number` gives `m := λx. number`, so
    /// `let.bind(1, …)` is typed `number`).
    ///
    /// Here, at the binding where `m` escapes, it is fixed once:
    ///
    /// - from the binding's `monad: "T"` metadata when present, as `λa. T`
    ///   (see [`Self::monad_metadata_constructor`]);
    /// - otherwise (`monad: true`, or no metadata) as `λa. any`: the monad's
    ///   wrapper is unknown, so its members are gradual.
    ///
    /// Only record-typed bindings (monad namespaces) are affected; functions
    /// and other higher-kinded polymorphic code keep their variables.
    fn resolve_monad_constructors(&mut self, value: &RcExpr, ty: Type) -> Type {
        if !matches!(ty, Type::Record { .. }) {
            return ty;
        }
        let hk_vars = free_higher_kinded_vars(&ty);
        if hk_vars.is_empty() {
            return ty;
        }
        // The declared wrapper describes one `* → *` constructor; it is
        // used only when exactly one such variable escapes.
        let declared = match hk_vars.as_slice() {
            [(_, kind)] if *kind == Kind::star_to_star() => self.monad_metadata_constructor(value),
            _ => None,
        };
        let mut subst = Substitution::new();
        for (id, kind) in &hk_vars {
            let ctor = match &declared {
                Some(ctor) => ctor.clone(),
                None => self.any_constructor(kind),
            };
            subst.insert(id.clone(), ctor);
        }
        apply_subst(&ty, &subst)
    }

    /// The type constructor `λa. T` declared by a binding's `monad: "T"`
    /// (or `monad: s"T"`) metadata, or `None` when there is no such string.
    ///
    /// `a` is the element variable (the only free variable, if `a` is not
    /// used; with several free variables and no `a`, `None`); any other
    /// free variable in `T`, such as `stream` in
    /// `stream → {value: a, rest: stream}`, stands for a type the
    /// metadata does not fix and becomes `any`.
    fn monad_metadata_constructor(&mut self, value: &RcExpr) -> Option<Type> {
        let Expr::Meta(_, _, meta) = &*value.inner else {
            return None;
        };
        let Expr::Block(_, block) = &*meta.inner else {
            return None;
        };
        let type_str = extract_string_literal(block.get("monad")?)?;
        // The desugarer validates `monad:` strings; one that still fails to
        // parse here leaves the monad gradual rather than raising a second,
        // differently worded diagnostic.
        let parsed = parse::parse_type(&type_str).ok()?;
        let wrapper = self
            .with_types_of(meta, |checker| checker.resolve_annotation(parsed))
            .ok()?;
        let mut free = infer_scheme(wrapper.clone()).vars;
        let mut seen = HashSet::new();
        free.retain(|v| seen.insert(v.clone()));
        // Without a recognisable element variable the wrapper cannot be read
        // as a constructor, so the monad stays gradual.
        let element = TypeVarId("a".to_string());
        let element = if free.contains(&element) {
            element
        } else if let [only] = free.as_slice() {
            only.clone()
        } else {
            return None;
        };
        let param = self.fresh_type_var_id();
        let mut subst = Substitution::new();
        for v in free {
            let replacement = if v == element {
                Type::var(param.clone())
            } else {
                Type::Any
            };
            subst.insert(v, replacement);
        }
        Some(Type::Lam(param, Box::new(apply_subst(&wrapper, &subst))))
    }

    /// A type constructor of the given kind that ignores its arguments and
    /// yields `any`, e.g. `λx. any` for `* → *`.
    fn any_constructor(&mut self, kind: &Kind) -> Type {
        match kind {
            Kind::Star => Type::Any,
            Kind::Arrow(_, result) => {
                let param = self.fresh_type_var_id();
                Type::Lam(param, Box::new(self.any_constructor(result)))
            }
        }
    }

    /// A fresh type-variable name from the checker's counter.
    fn fresh_type_var_id(&mut self) -> TypeVarId {
        fresh_var_id(&mut self.var_counter)
    }

    /// The return type a `result-def:` infers, or `None` when there is
    /// nothing informative to capture (eu-7c6er).
    ///
    /// For a lambda, the alias is the type of its body.  With an `annotated`
    /// type (whose return is `_`, see `annotation_infers_return`), each
    /// parameter is bound to its annotated
    /// type, so a field filled from a parameter takes that parameter's type.
    /// The annotation check has already synthesised the body under the same
    /// bindings, so warnings from this second pass are discarded.
    ///
    /// With no annotation, each parameter is `any`: when B9's fast path gave
    /// the binding plain `any` (no parameter used as a block), the body is
    /// synthesised here, for the alias only, and the binding's own type in
    /// scope stays `any`.  Exactly as many arrows are peeled as the lambda
    /// has parameters, so a body that is itself a function is captured as
    /// that function type.
    ///
    /// A body that synthesises to `any` registers nothing, so the alias
    /// never silently stands for `any`.  For any other value, the return
    /// type of its synthesised function type, if it has one, is used.
    fn infer_result_def_return(
        &mut self,
        value: &RcExpr,
        annotated: Option<&Type>,
        synthesised: &Type,
    ) -> Option<Type> {
        let infer = |checker: &mut Self| checker.infer_return(value, annotated, synthesised);
        match &*value.inner {
            Expr::Meta(_, _, meta) => self.with_types_of(meta, infer),
            _ => infer(self),
        }
    }

    /// [`Self::infer_result_def_return`], with the aliases of the binding's
    /// `types:` block in scope.
    fn infer_return(
        &mut self,
        value: &RcExpr,
        annotated: Option<&Type>,
        synthesised: &Type,
    ) -> Option<Type> {
        let lam_scope = match &*value.inner {
            Expr::Meta(_, inner, _) => match &*inner.inner {
                Expr::Lam(_, _, scope) => Some(scope),
                _ => None,
            },
            Expr::Lam(_, _, scope) => Some(scope),
            _ => None,
        };
        let return_ty = match (lam_scope, annotated) {
            (Some(scope), Some(ty)) => {
                // Type variables (quantified or not) stand for `any` here:
                // the alias is a concrete type.
                let ty = match ty {
                    Type::Forall(_, body) => body.as_ref(),
                    other => other,
                };
                let to_any: Substitution = infer_scheme(ty.clone())
                    .vars
                    .into_iter()
                    .map(|v| (v, Type::Any))
                    .collect();
                let ty = apply_subst(ty, &to_any);
                let mut remaining = &ty;
                let param_types: Vec<Type> = scope
                    .pattern
                    .iter()
                    .map(|_| match remaining {
                        Type::Function(p, r) => {
                            remaining = r;
                            (**p).clone()
                        }
                        _ => Type::Any,
                    })
                    .collect();
                // Arrows the annotation has beyond the lambda's parameters
                // are the body's own: peel them so the alias is the final
                // return, as with a concrete return type.
                let extra = count_arrows(remaining);
                let body_ty =
                    self.resynthesise_quietly(|c| c.synthesise_lam_body(scope, &param_types));
                if extra == 0 {
                    body_ty
                } else {
                    peel_arrows(body_ty, extra)?
                }
            }
            (None, Some(ty)) => {
                // A point-free binding (`mk: g`): the value's own type, with
                // as many arrows peeled as the annotation has.
                let inner = match &*value.inner {
                    Expr::Meta(_, inner, _) => inner,
                    _ => value,
                };
                let value_ty = self.resynthesise_quietly(|c| c.synthesise(inner));
                // Look under the quantifiers, as the lambda arm does: the
                // annotation `forall a. a → _` has one arrow. The value's
                // type variables, quantified or implicit, stand for `any`:
                // `forall a. a → { v: a }` and `a → { v: a }` both peel to
                // `{ v: any }` (eu-k03gs).
                let ty = match ty {
                    Type::Forall(_, body) => body.as_ref(),
                    other => other,
                };
                let value_ty = match value_ty {
                    Type::Forall(_, body) => *body,
                    other => other,
                };
                let to_any: Substitution = infer_scheme(value_ty.clone())
                    .vars
                    .into_iter()
                    .map(|v| (v, Type::Any))
                    .collect();
                let value_ty = apply_subst(&value_ty, &to_any);
                peel_arrows(value_ty, count_arrows(ty))?
            }
            (Some(scope), None) => {
                let fn_ty = match synthesised {
                    Type::Function(_, _) => synthesised.clone(),
                    _ => self.synthesise_lam_with(scope, true),
                };
                peel_arrows(fn_ty, scope.pattern.len())?
            }
            (None, None) => final_return_type(synthesised.clone())?,
        }
        .widen_literals();
        (!matches!(return_ty, Type::Any)).then_some(return_ty)
    }

    /// For a `result-def` binding whose `type:` ends in `→ _`, infer the
    /// return type and expose it in the binding's scheme in the innermost
    /// frame, so callers see `… → T` rather than `… → any`.  Nothing
    /// changes when inference yields only `any` (pass 2 warns then).
    fn expose_inferred_result_def(&mut self, name: &str, value: &RcExpr) {
        let Expr::Meta(_, _, meta) = &*value.inner else {
            return;
        };
        if !annotation_infers_return(meta)
            || !is_normal_identifier(name)
            || Self::extract_result_def_name(value, name).is_none()
        {
            return;
        }
        let Some((ty, _, _, _)) = self.extract_annotation(meta) else {
            return;
        };
        if let Some(return_ty) = self.infer_result_def_return(value, Some(&ty), &Type::Any) {
            self.expose_return_type(name, return_ty);
        }
    }

    /// Replace the final return type (the `_`) of `name`'s annotated scheme
    /// in the innermost frame with `return_ty`.
    fn expose_return_type(&mut self, name: &str, return_ty: Type) {
        if let Some(frame) = self.scope_stack.front_mut() {
            if let Some(scheme) = frame.get_mut(name) {
                scheme.body = with_final_return(&scheme.body, return_ty);
            }
        }
    }

    /// Synthesise the type of a let-binding value, giving priority to any
    /// type annotation present in a `Meta` wrapper.
    ///
    /// This is a thin wrapper around `synthesise_meta` that unwraps the outer
    /// `Meta` layer when present, so that `synthesise_meta` can handle alias
    /// registration, annotation checking, and synthesis in one place.
    fn synthesise_binding_value(&mut self, value: &RcExpr) -> Type {
        if let Expr::Meta(smid, inner, meta) = &*value.inner {
            return self.synthesise_meta(*smid, inner, meta);
        }
        self.synthesise(value)
    }

    /// Synthesise the type of a `Meta(smid, inner, meta)` node.
    ///
    /// Steps:
    /// 1. Bring any `types:` aliases declared in `meta` into scope for its
    ///    annotation and the inner expression.
    /// 2. If `meta` carries a `type:` or `__type_hint:` annotation, freshen its
    ///    scheme (instantiating type variables), check the inner expression
    ///    against the working type, and return it (authoritative).
    /// 3. Otherwise synthesise the inner expression.
    fn synthesise_meta(&mut self, smid: Smid, inner: &RcExpr, meta: &RcExpr) -> Type {
        self.with_types_of(meta, |checker| {
            checker.aliases.export_current();
            checker.synthesise_annotated(smid, inner, meta)
        })
    }

    /// [`Self::synthesise_meta`], with the aliases of the `types:` block in
    /// scope.
    fn synthesise_annotated(&mut self, smid: Smid, inner: &RcExpr, meta: &RcExpr) -> Type {
        if let Some((annotated_type, _constraints, asserted, is_hint)) =
            self.annotation_in_scope(meta)
        {
            let scheme = infer_scheme(annotated_type);
            let working_type = freshen(&scheme, &mut self.var_counter);
            // Asserted annotations (prefixed with `!`) are trusted without
            // checking the body.  Used when the body has type-level assumptions
            // the checker cannot verify (e.g. dependent-length lists as tuples).
            if is_hint {
                // For __type_hint (monad bindings), synthesise the inner
                // expression ONCE, emit a warning if it doesn't match the
                // hint type, then return the synthesised type (not the hint)
                // so downstream unification sees concrete types.
                let inner_type = self.synthesise(inner);

                // Check consistency and warn (replicates check_against logic
                // without double-synthesising).
                if !asserted
                    && is_informative(&inner_type)
                    && is_informative(&working_type)
                    && !is_consistent(&inner_type, &working_type)
                {
                    self.emit_type_mismatch(
                        smid,
                        &working_type,
                        &inner_type,
                        "expression type does not match annotation",
                    );
                    // Reported once, here: the value is gradual from now on,
                    // so the bind it feeds (whose parameter is the same
                    // wrapper once `m` is resolved) does not report it again.
                    return Type::Any;
                }

                // Small list literals synthesise as tuples (e.g. [1,2,3] →
                // (number, number, number)) which don't unify with the
                // wrapper's list type [a].  Convert homogeneous tuples to
                // lists; heterogeneous tuples fall back to the wrapper type.
                if is_informative(&inner_type) {
                    normalise_tuple_to_list(inner_type)
                } else {
                    working_type
                }
            } else if !asserted {
                let outer = self.given_vars.len();
                working_type.for_each_name(&mut |var| self.given_vars.push(var.clone()));
                self.check_against(inner, &working_type, smid);
                self.given_vars.truncate(outer);
                working_type
            } else {
                working_type
            }
        } else {
            self.synthesise(inner)
        }
    }

    /// Synthesise a record type from a block's fields.
    ///
    /// Every field except a `never`-typed one is included: an unannotated
    /// field synthesises as `any` and is kept as `any`, because its key is
    /// certainly present and a record missing it would fail a check that
    /// requires it.  Annotated function members (type
    /// `A -> B`) ARE included; the type system treats all block members
    /// equally for type checking even though functions don't appear in
    /// rendered output.
    ///
    /// The record is always marked **open** (`{k: T, ..}`) because a block
    /// may have additional unannotated members beyond what we can enumerate.
    fn synthesise_block(&mut self, fields: &BlockMap<RcExpr>) -> Type {
        let mut field_types: BTreeMap<String, FieldPresence> = BTreeMap::new();
        for (key, value) in fields.iter() {
            let ty = self.synthesise(value);
            // The key is certainly present, so an unannotated field is kept
            // as `any` rather than dropped: a dropped field would make the
            // record fail a check that requires it (`{value: r.value}`
            // against `{value: a}`, eu-oaz72.183).  `never` fields (which
            // cannot evaluate) are still left out.
            if !matches!(ty, Type::Never) {
                field_types.insert(key.clone(), FieldPresence::Required(ty));
            }
        }
        Type::Record {
            fields: field_types,
            open: true, // open: unannotated members may exist at runtime
            rows: vec![],
        }
    }

    /// Synthesise the result type of a field lookup `.field` on `obj_type`.
    ///
    /// - Known record + present field → return the field's type.
    /// - Known open record + absent field → return `any` (may be present at runtime).
    /// - Known closed record + absent field → emit a warning and return `any`.
    /// - `any` object type → return `any` (gradual boundary, no warning).
    /// - A type that no block has, such as `number` or `IO(a)` → emit a warning
    ///   and return `any`, since the lookup can only fail.
    /// - Any other type → return `any` (cannot reason about field access).
    pub fn synthesise_lookup(&mut self, smid: Smid, obj_type: &Type, field: &str) -> Type {
        match obj_type {
            Type::Record { fields, open, rows } => {
                if let Some(field_presence) = fields.get(field) {
                    // Field is known — return its type directly.
                    field_presence.ty().clone()
                } else if *open || !rows.is_empty() {
                    // Open record (or record with row variables) may have this
                    // field at runtime — no warning.
                    Type::Any
                } else {
                    // Closed record with no row variables: field is definitely absent.
                    let known: Vec<&str> = fields.keys().map(String::as_str).collect();
                    let warning = TypeWarning::new(format!(
                        "field '{field}' not found in closed record type"
                    ))
                    .at(smid)
                    .with_types(format!("{{{}}}", known.join(", ")), format!(".{field}"));
                    self.warnings.push(warning);
                    Type::Any
                }
            }
            // Gradual boundary or unknown — no warning.
            _ if may_be_block(obj_type) => Type::Any,
            _ => {
                self.emit_type_mismatch(
                    smid,
                    &any_block(),
                    obj_type,
                    &format!("field '{field}' read from a value that is not a block"),
                );
                Type::Any
            }
        }
    }

    /// Synthesise the result type of a function application.
    ///
    /// Maintains a `Substitution` across all arguments so that type variables
    /// unified by one argument automatically constrain later arguments and the
    /// return type.
    ///
    /// Before the generic application loop, attempts to recognise the function
    /// as a branching construct (`if`, `then`, `and`, `or`, `cond`, or any
    /// user-defined wrapper) and delegates to the narrowing-aware
    /// `synthesise_branch_*` helpers when recognised.
    ///
    /// Spine flattening: `x then(a, b)` cooks to `App(App(then, [a,b]), [x])`.
    /// We flatten `func` into `(head, prefix_args)` and prepend to `args` so
    /// the full argument list `[a, b, x]` is visible for recognition.
    fn synthesise_app(&mut self, smid: Smid, func: &RcExpr, args: &[RcExpr]) -> Type {
        // Core that was cooked before it was written out has its calls already,
        // and cooking it again leaves the fixity on the operator called.
        let func = match &*func.inner {
            Expr::Operator(_, _, _, operator) => operator,
            _ => func,
        };
        self.check_function_comparison(smid, func, args);
        let ty = self.synthesise_app_inner(smid, func, args);
        // Drop any argument type a precise path stored but the generic path
        // did not consume, so it cannot leak to a later synthesis of the same
        // node in another context.
        let (_, prefix_args) = flatten_app_spine(func);
        for arg in prefix_args.into_iter().chain(args.iter()) {
            self.presynthesised.remove(&expr_key(arg));
            if let Some((_, inner)) = extract_monad_hint_inner(arg) {
                self.presynthesised.remove(&expr_key(inner));
            }
        }
        ty
    }

    /// Warn of `count = 3`: the name of a function before `=`, and a value that
    /// is never a function after it. That is always false, and was most often
    /// meant as a declaration or as `(xs count) = 3`.
    fn check_function_comparison(&mut self, smid: Smid, func: &RcExpr, args: &[RcExpr]) {
        let [left, right] = args else {
            return;
        };
        if self.prelude_equality(func) != Some(true) {
            return;
        }
        let len = self.scope_stack.len();
        let (Some(name), Some((_, ty))) = (
            var_name(left),
            self.defined_function(left, len, self.frame_of(func, len), 16),
        ) else {
            return;
        };
        let right_type = without_failure(self.synthesise_once(right));
        let Some(kind) = kind_of_value(&right_type) else {
            return;
        };
        // A block can have a function type, such as `{..} → {..}`.
        if kind == "a block" && ty.as_ref().is_some_and(may_be_block) {
            return;
        }
        let warning = TypeWarning::new(format!(
            "'{name}' is a function, so comparing it with {kind} is always false"
        ))
        .at(smid)
        .with_note(comparison_not_declaration_note(name))
        .with_note(format!(
            "'=' binds more tightly than a pipeline; to compare a result of '{name}', \
             use parentheses, as in '(x {name}) = …'"
        ));
        self.warnings.push(warning);
    }

    /// The anchored index of the frame that binds `expr`, under a scope stack
    /// of `stack_len` frames. `None` for a free name, or one bound beyond the
    /// stack root.
    fn frame_of(&self, expr: &RcExpr, stack_len: usize) -> Option<usize> {
        match &*peel_meta(expr).inner {
            Expr::Var(_, Var::Bound(bv)) => stack_len.checked_sub(1 + bv.scope as usize),
            _ => None,
        }
    }

    /// How many arguments `expr` takes, if its definition shows that it is a
    /// function, and its type if it is made from one of the prelude's.
    ///
    /// That is a name for a lambda, for a function of the prelude, or for
    /// another such name; or a call of one with too few arguments. The type of
    /// any other call, or of a parameter, is not proof: what the checker infers
    /// may be wrong where an argument has an unknown type.
    ///
    /// `expr` is resolved under a scope stack of `stack_len` frames, in which
    /// `prelude` is the prelude's. `steps` limits how many definitions are
    /// followed, as they may go round in a circle.
    fn defined_function(
        &self,
        expr: &RcExpr,
        stack_len: usize,
        prelude: Option<usize>,
        steps: usize,
    ) -> Option<(usize, Option<Type>)> {
        let steps = steps.checked_sub(1)?;
        let expr = peel_meta(expr);
        match &*expr.inner {
            Expr::Lam(_, _, scope) => Some((scope.pattern.len(), None)),
            Expr::App(_, func, args) => {
                let (arity, ty) = self.defined_function(func, stack_len, prelude, steps)?;
                let arity = arity.checked_sub(args.len()).filter(|left| *left > 0)?;
                Some((arity, ty.and_then(|ty| peel_arrows(ty, args.len()))))
            }
            Expr::Var(..) => {
                let name = var_name(expr)?;
                let frame = self.frame_of(expr, stack_len);
                if let (Some(anchored), true) = (frame, frame != prelude) {
                    let body = self.binding_bodies.get(&(anchored, name.to_string()))?;
                    return self.defined_function(body, anchored + 1, prelude, steps);
                }
                let scheme = match frame {
                    Some(anchored) => {
                        let index = self.scope_stack.len().checked_sub(1 + anchored)?;
                        self.scope_stack.get(index)?.get(name)
                    }
                    None => self.scope_stack.iter().find_map(|frame| frame.get(name)),
                };
                let ty = scheme?.body.clone();
                match count_arrows(&ty) {
                    0 => None,
                    arity => Some((arity, Some(ty))),
                }
            }
            _ => None,
        }
    }

    /// Synthesise an argument for a precise typing path that may fall through
    /// to the generic application path, recording the type so the generic
    /// path reuses it rather than synthesising the argument again.
    fn synthesise_once(&mut self, arg: &RcExpr) -> Type {
        let ty = self.synthesise(arg);
        self.presynthesised.insert(expr_key(arg), ty.clone());
        ty
    }

    fn synthesise_app_inner(&mut self, smid: Smid, func: &RcExpr, args: &[RcExpr]) -> Type {
        // ── String interpolation (JOIN) ─────────────────────────────────────
        //
        // The desugarer produces `App(Intrinsic("JOIN"), [List(…), sep])` for
        // interpolated strings.  The result is always a string regardless of
        // the interpolated values, which are checked for themselves alone.
        if is_intrinsic(func, "JOIN") {
            for arg in args {
                self.synthesise(arg);
            }
            return Type::String;
        }

        // ── Spine flattening + branch recognition (§A5.2, §A5.3) ─────────────
        //
        // Flatten the function spine to find the outermost head and the full
        // argument list.  Required for pipelined branchers like `x then(a,b)`.
        let (head, prefix_args) = flatten_app_spine(func);
        let spine_args: Vec<&RcExpr> = prefix_args.iter().copied().chain(args.iter()).collect();

        // The call site this application represents, carried on every
        // argument-mismatch warning it emits so a later runtime error blamed
        // on the same call can pick the warning up (eu-1tkk.7.40).
        let call_site = CallSite::new(head.smid(), smid);

        if let Some(shape) = self.recognise_brancher(head) {
            if spine_args.len() == shape.arity {
                if let Some(ty) =
                    self.synthesise_branch_with_shape(&shape, head, &spine_args, call_site)
                {
                    return ty;
                }
            }
            // Wrong arity (partial application) — fall through to generic path.
        }

        // ── LOOKUP literal-key typed access (§B6.2) ─────────────────────────
        //
        // When `lookup` / `LOOKUP` is applied to a literal-symbol key and a
        // known record type, return the precise field type (or warn on a key
        // typo in a closed record).  This fires before the generic annotation
        // path so that the precise field type overrides the `block(a) → a`
        // annotation.
        //
        // The type checker runs before inlining, so the head may be either:
        // - `Expr::Intrinsic(_, "LOOKUP")` — the raw intrinsic (post-inline context)
        // - `Expr::Var(Bound, "lookup" | "lookup-in")` — the prelude alias
        let special = self.special_fn(head);
        if spine_args.len() == 2 && matches!(special, Some(SpecialFn::Lookup | SpecialFn::LookupIn))
        {
            let (key, block) = match special {
                Some(SpecialFn::LookupIn) => (spine_args[1], spine_args[0]),
                _ => (spine_args[0], spine_args[1]),
            };
            let key_type = self.expect_argument(key, &Type::Symbol, head, call_site);
            let block_type = self.expect_argument(block, &any_block(), head, call_site);
            // A key that is not literal may be absent at run time: gradual.
            return match key_type {
                Type::LiteralSymbol(name) => {
                    self.synthesise_lookup_with_literal_key(&name, &block_type, key.smid())
                }
                _ => Type::Any,
            };
        }

        // ── HEAD/TAIL-on-Tuple precise typing (§A6.8) ────────────────────────
        //
        // When `head` or `tail` is applied to a `Tuple` argument, override the
        // annotation result with precise element-type information:
        //   head(Tuple([T₀,…,Tₙ])) → T₀
        //   tail(Tuple([T₀,T₁,…])) → Tuple([T₁,…])   (1-elem → List(never))
        //
        // Also: head/tail on `List(Never)` (the empty literal `[]`) returns
        // `Never`, ensuring the annotation check warns (AC2).
        //
        // This is checked AFTER branch recognition (which takes priority) and
        // only fires when there is exactly one argument.
        if spine_args.len() == 1 {
            if let Some(proj @ (SpecialFn::Head | SpecialFn::Tail)) = special {
                let arg_type = self.synthesise_once(spine_args[0]);
                if let Some(result) = apply_head_tail_to_tuple(proj, &arg_type) {
                    return result;
                }
                // Empty list literal: `[]` synthesises as `List(Never)`.
                // `head`/`tail` on an empty list always panics at runtime —
                // emit a direct type warning so the user is alerted even if
                // the call site annotation is `any`.  Return `Any` so that
                // downstream checks can continue without cascading errors.
                if arg_type.as_list().is_some_and(|e| matches!(e, Type::Never)) {
                    // A `nil?` test narrows only a name, so the `xs tail` here
                    // may well be under one.
                    if self.is_rest_of_list(spine_args[0]) {
                        return Type::Any;
                    }
                    let proj_name = match proj {
                        SpecialFn::Tail => "tail",
                        _ => "head",
                    };
                    let smid = func.smid();
                    let warning = TypeWarning::new(format!("{proj_name} of empty list"))
                        .at(smid)
                        .with_note(format!(
                            "guard against empty lists with 'nil?', e.g. \
                         'if(xs nil?, default, xs {proj_name})'"
                        ))
                        .with_note(
                            "'head' and 'tail' are only defined on non-empty lists".to_string(),
                        );
                    self.warnings.push(warning);
                    return Type::Any;
                }
                // Not a Tuple or empty — fall through to generic path which uses
                // the NonEmpty([a]) annotation.
            }
        }

        // ── FILTER by a type test ───────────────────────────────────────────
        //
        // The elements that `filter(number?)` keeps are numbers, as `x` is in
        // the branch of `if(x number?, …)`.
        if let ([pred, target], Some(SpecialFn::Filter)) = (spine_args.as_slice(), special) {
            let test = self
                .prelude_predicate(pred)
                .filter(|test| !matches!(test, PredicateKind::Nil | PredicateKind::NonNil));
            if let Some(test) = test {
                let elem = ListShape::of(&self.synthesise_once(target)).map(|list| list.item());
                if let Some(elem) = elem.filter(is_informative) {
                    return Type::list(narrow_by_test(&elem, &test).0);
                }
            }
        }

        // ── `!!` on a tuple ─────────────────────────────────────────────────
        //
        // `t !! 2` with a literal index is the third element of a tuple. Any
        // other is an element of some type in it.
        if let ([target, index], Some(SpecialFn::Index)) = (spine_args.as_slice(), special) {
            if let Some(index) = literal_count(index) {
                if let Type::Tuple(elems) = self.synthesise_once(target) {
                    if let Some(elem) = elems.get(index) {
                        return elem.clone();
                    }
                }
            }
        }

        // ── DROP-on-Tuple precise typing (§A6.8) ───────────────────────────
        //
        // `drop(n)` with a literal count, applied to a `Tuple`, keeps the
        // positional shape of the suffix rather than widening to the list of
        // the union of every element (which would include the dropped ones):
        //   drop(n, Tuple([T₀,…,Tₖ])) → Tuple([Tₙ,…,Tₖ])   (n > k → List(never))
        // Covers both a direct call (`xs drop(2)`) and a binding classified
        // as a dropper (`content: drop(2)`, then `xs content`).
        if let Some((count, target)) = self.recognise_tuple_drop(head, &spine_args) {
            let arg_type = self.synthesise_once(target);
            if let Some(result) = apply_drop_to_tuple(count, &arg_type) {
                return result;
            }
            // Not a Tuple or prefix-list — fall through to the generic path.
        }

        // ── ProjectionShape precise tuple typing (§B6.3) ─────────────────────
        //
        // When a bound variable function has a ProjectionShape of index `i` and
        // is applied to a `Tuple([T₀,…,Tₙ])`, return `Tᵢ` precisely.
        // This handles `second(Tuple([K,V])) → V`, `value(Tuple([K,V])) → V`, etc.
        //
        // Head/first/key at index 0 are already handled by `special_fn` above;
        // this path covers index ≥ 1 (and also 0 for completeness via bound vars).
        if spine_args.len() == 1 {
            if let Some(index) = self.recognise_projection_index(head) {
                let synth = self.synthesise_once(spine_args[0]);
                if let Some(item) = self.item_at(&synth, index, head.smid()) {
                    return item;
                }
                // Not a Tuple or prefix-list — fall through to generic path.
            }
        }

        // Extract the function name for use in warning messages.
        // For intrinsics, map to the user-facing display name (e.g. "ADD" → "+").
        // Bound variables preserve their original name in the `name` field even
        // after varify replaces free variables with de Bruijn indices.
        let func_name: Option<String> = match &*func.inner {
            Expr::Var(_, Var::Free(name)) | Expr::Name(_, name) => Some(name.clone()),
            Expr::Var(_, Var::Bound(bv)) => bv.name.clone(),
            Expr::Intrinsic(_, name) => {
                // Prefer the user-facing display name; fall back to the raw name.
                Some(
                    intrinsic_display_name(name)
                        .map(str::to_owned)
                        .unwrap_or_else(|| name.clone()),
                )
            }
            _ => None,
        };

        // ── §A10: Monadic bind element-type pre-pass ─────────────────────────
        //
        // Detect the two-argument monadic bind pattern produced by
        // `desugar_monadic_block`:
        //
        //   App(bind_fn, [Meta(inner, {__type_hint: "T(a)"}), Lam(x, body)])
        //
        // When recognised, synthesise the inner value directly (bypassing the
        // Meta wrapper to avoid double-synthesising via `synthesise_meta`),
        // normalise any homogeneous tuple to a list, and infer the concrete
        // element type `a` by unifying the freshened wrapper against the
        // synthesised value type.
        //
        // If a concrete element type is found, record the resolved lambda
        // parameter types in `self.lambda_params` (keyed by the lambda's Smid)
        // for LSP inlay hints.
        //
        // Body type-checking is deliberately left to the normal application
        // loop below — when the bind function carries a type annotation (as
        // `for.bind` and `io.bind` do), `apply_one_with_subst` fires the
        // `check_lambda` branch and emits any warnings from the body.  The
        // pre-pass avoids calling `check_against` on the lambda to prevent
        // duplicate warnings.
        if args.len() == 2 {
            if let Some((hint_str, inner_val)) = extract_monad_hint_inner(&args[0]) {
                if let Expr::Lam(lam_smid, _, scope) = &*args[1].inner {
                    // Once, for this and the application loop below: twice
                    // would double the work for each bind nested in it.
                    let raw_val_type = self.synthesise_once(inner_val);
                    let val_type = normalise_tuple_to_list(raw_val_type);
                    if let Some(elem_type) =
                        self.infer_elem_type_from_hint_str(&hint_str, &val_type)
                    {
                        // Record the bound name's type for LSP inlay hints:
                        // the continuation is `elem → _`.
                        let continuation = Type::Function(Box::new(elem_type), Box::new(Type::Any));
                        self.record_lambda_params(
                            *lam_smid,
                            scope,
                            &continuation,
                            &Substitution::new(),
                        );
                    }
                }
            }
        }

        // ── Constraint extraction (B2) ────────────────────────────────────────
        //
        // If the head of the application spine has a constrained scheme
        // (e.g. `<(a, a) => a -> a -> a`), freshen the constraints with the
        // same rename map as the body so that constraint variables unify
        // correctly with the accumulated substitution.
        //
        // When the head has no constraints (the common case), fall back to the
        // ordinary `synthesise(func)` path.
        self.partial_call = None;
        let mut prefix_call = None;
        let func_type = {
            let head_scheme = self.lookup_scheme_for_expr(head);
            if let Some(ref scheme) = head_scheme {
                if !scheme.constraints.is_empty() {
                    // Freshen head scheme body and constraints together so
                    // they share the same rename map.
                    let (head_body, constraints) =
                        freshen_with_constraints(scheme, &mut self.var_counter);
                    // Apply any prefix args (from the flattened spine) to the
                    // freshened head body to arrive at the partially-applied
                    // type that `synthesise(func)` would normally produce.
                    let mut prefix = PartialCall::new(head_body);
                    prefix.constraints = constraints;
                    for arg in &prefix_args {
                        self.apply_to_argument(&mut prefix, arg, func_name.as_deref(), call_site);
                    }
                    prefix.ty = apply_subst(&prefix.ty, &prefix.subst);
                    prefix.subst = Substitution::new();
                    let ty = prefix.ty.clone();
                    prefix_call = Some(prefix);
                    ty
                } else {
                    self.synthesise(func)
                }
            } else {
                self.synthesise(func)
            }
        };

        // `x same(y)` is `same(y)` applied to `x`: go on from what `y` left, where
        // variables may yet be widened, not from the type of `same(y)`.
        let mut call = match (prefix_call, self.partial_call.take()) {
            (Some(call), _) => call,
            (None, Some(mut call)) if call.shown == func_type => {
                if !call.is_of(func) {
                    // One of several that `func` may be, accepted as it is.
                    call.is_settled = true;
                    call.warnings.clear();
                }
                call
            }
            _ => PartialCall::new(func_type),
        };
        call.id = args.as_ptr() as usize;
        call.smid = smid;

        for arg in args {
            self.apply_to_argument(&mut call, arg, func_name.as_deref(), call_site);
        }
        self.settle(&mut call);
        let ty = call.shown.clone();
        self.partial_call = matches!(call.ty, Type::Function(..)).then_some(call);
        ty
    }

    // ── Projections given as functions ───────────────────────────────────────

    /// Apply `call` to one more argument, and keep back what it warns of for
    /// [`Self::settle`].
    ///
    /// A projection such as `second` has here the type written for it,
    /// `[a] → a`, which takes a pair for a list with items of one type.
    fn apply_to_argument(
        &mut self,
        call: &mut PartialCall,
        arg: &RcExpr,
        func_name: Option<&str>,
        call_site: CallSite,
    ) {
        let mut given = GivenArgument {
            arg: arg.clone(),
            ty: None,
            projector: None,
            reported: Vec::new(),
            func_name: func_name.map(str::to_owned),
            call_site,
        };
        let is_typed_by_param = match (&*arg.inner, &call.ty) {
            (Expr::Lam(..), _) => true,
            (Expr::List(..), Type::Function(param, _)) => matches!(**param, Type::Tuple(_)),
            _ => false,
        };
        let warnings;
        let mut found = None;
        if is_typed_by_param {
            warnings = self.warnings.len();
        } else {
            let (ty, projector) = self.synthesise_projector(arg);
            warnings = self.warnings.len();
            if takes_function(&call.ty, &call.subst) {
                given.projector = projector;
            }
            found = Some(ty.clone());
            // What was kept back of a call given is wrong here too, for a list.
            if let Some(Projector::Call(inner)) = &given.projector {
                call.warnings.extend(inner.warnings.iter().cloned());
            }
            // A parameter with no variables says what pair the projection has.
            if let (Some(projector), Type::Function(param, _)) = (&given.projector, &call.ty) {
                if param.is_closed() {
                    let param = param.clone();
                    found = self.projector_type(projector, &param, arg).or(found);
                }
            }
            given.ty = Some(ty);
        }
        let reported = is_typed_by_param.then(|| self.warned_annotation_smids.clone());
        let ty = std::mem::replace(&mut call.ty, Type::Any);
        call.ty = self.apply_to_given(ty, &given, found, &mut call.subst);
        call.warnings.extend(self.warnings.drain(warnings..));
        if let Some(reported) = reported {
            let now = self.warned_annotation_smids.difference(&reported);
            given.reported = now.copied().collect();
        }
        call.given.push(given);
    }

    /// Make `call` fit to be typed again outside the scope that it was written
    /// in, by giving each argument that the parameter's type was needed for the
    /// type that it has without it.
    fn take_out_of_scope(&mut self, call: &mut PartialCall) {
        if call.is_settled {
            return;
        }
        if !call.has_projector() {
            call.is_settled = call.given.iter().any(|given| given.ty.is_none());
            return;
        }
        for given in &mut call.given {
            if let Some(Projector::Call(inner)) = &mut given.projector {
                self.take_out_of_scope(inner);
            }
            if given.ty.is_some() {
                continue;
            }
            // What is wrong within it has been found already.
            let warnings = self.warnings.len();
            let reported = self.warned_annotation_smids.clone();
            let lambda_params = self.lambda_params.clone();
            given.ty = Some(self.synthesise(&given.arg));
            self.warnings.truncate(warnings);
            self.warned_annotation_smids = reported;
            self.lambda_params = lambda_params;
            // A name has no more to it than its type.
            given.arg = RcExpr::from(Expr::Name(given.arg.smid(), String::new()));
        }
    }

    /// Apply a function of type `ty` to the argument `given`, taken to be of type
    /// `found`, or of the type that it has for the parameter if that is `None`.
    fn apply_to_given(
        &mut self,
        ty: Type,
        given: &GivenArgument,
        found: Option<Type>,
        subst: &mut Substitution,
    ) -> Type {
        let key = expr_key(&given.arg);
        if let Some(found) = found {
            self.presynthesised.insert(key, found);
        }
        // The argument's own Smid makes warnings point at the offending
        // argument, not the function call site.
        let ty = self.apply_one_with_subst(
            given.arg.smid(),
            ty,
            &given.arg,
            subst,
            given.func_name.as_deref(),
            given.call_site,
        );
        self.presynthesised.remove(&key);
        ty
    }

    /// Give `call`, for the arguments that it has so far, its type, and warn of
    /// those that do not suit.
    ///
    /// What `second` gives for a pair is known only with the type of the pair,
    /// and in `ps sort-by(second, <)` that comes from a later argument. So the
    /// pair is found first, from the other arguments, and the call is then typed
    /// again as if `second` were a function written for that pair alone. The
    /// argument is right if either way to type the call finds nothing wrong, so a
    /// projection never brings a warning that its written type does not, unless
    /// the pair has no such item.
    fn settle(&mut self, call: &mut PartialCall) {
        let start = self.warnings.len();
        for constraint in &call.constraints {
            self.discharge_constraint(constraint, &call.subst, call.smid);
        }
        let mut as_lists = Attempt {
            ty: call.ty.clone(),
            warnings: call.warnings.clone(),
            params: Vec::new(),
            subst: call.subst.clone(),
        };
        as_lists.warnings.extend(self.warnings.drain(start..));

        let mut best = None;
        if !call.is_settled && call.has_projector() {
            let missing = self.missing_items;
            let is_typed_again = call.given.iter().any(|given| given.ty.is_none());
            let lambda_params = is_typed_again.then(|| self.lambda_params.clone());
            let (types, is_guess) = self.types_for_pairs(call);
            let warnings: Vec<_> = self.warnings.drain(start..).collect();
            if self.missing_items > missing {
                as_lists.warnings.extend(warnings.iter().cloned());
            }
            if !types.is_empty() {
                best = self.attempt(call, &types, true).map(|mut typed| {
                    typed.warnings.extend(warnings);
                    typed
                });
                // One that rests on a guess has to be better.
                let (most, guess) = (as_lists.warnings.len(), usize::from(is_guess));
                best = best.filter(|best| best.warnings.len() + guess <= most);
            }
            if let (None, Some(lambda_params)) = (&best, lambda_params) {
                self.lambda_params = lambda_params;
            }
        }
        let best = best.unwrap_or(as_lists);
        call.shown = apply_subst(&best.ty, &best.subst);
        if !best.warnings.is_empty() {
            // Each is given once, whatever the call is applied to next.
            call.is_settled = true;
            call.ty = best.ty;
            call.subst = best.subst;
            self.warnings.extend(best.warnings);
        }
        if call.is_settled {
            call.warnings.clear();
        }
    }

    /// The type that each projection given to `call`, by its place among the
    /// arguments, has for the pair that the other arguments make it take, where
    /// that is known. Warns if there is no such item.
    ///
    /// Where nothing is known of the pair, a projection that may not suit it is
    /// guessed to, and the second value returned is true.
    fn types_for_pairs(&mut self, call: &PartialCall) -> (HashMap<usize, Type>, bool) {
        let mut types = HashMap::new();
        loop {
            // The pair for one may come from what another gives, as it does in
            // `second ; first`.
            let Some(others) = self.attempt(call, &types, false) else {
                return (types, false);
            };
            let mut found = Vec::new();
            let mut guesses = Vec::new();
            for (place, param) in &others.params {
                let given = &call.given[*place];
                let (Some(projector), Some(written)) = (&given.projector, &given.ty) else {
                    continue;
                };
                let wanted = apply_subst(param, &others.subst);
                let ty = self.projector_type(projector, &wanted, &given.arg);
                match ty {
                    Some(ty) => found.push((*place, ty)),
                    None => {
                        guesses.extend(projector.guess(&wanted, written).map(|ty| (*place, ty)))
                    }
                }
            }
            if found.is_empty() {
                let is_guess = !guesses.is_empty();
                types.extend(guesses);
                return (types, is_guess);
            }
            types.extend(found);
        }
    }

    /// Type `call` afresh, with the type in `types` for each projection there. One
    /// that has none is left out, unless `is_whole`.
    ///
    /// `None` if one is left out where no one function type is wanted.
    fn attempt(
        &mut self,
        call: &PartialCall,
        types: &HashMap<usize, Type>,
        is_whole: bool,
    ) -> Option<Attempt> {
        let warnings = self.warnings.len();
        // An annotation in a lambda typed again is to be warned of again.
        for smid in call.given.iter().flat_map(|given| &given.reported) {
            self.warned_annotation_smids.remove(smid);
        }
        let mut ty = call.start.clone();
        let mut subst = Substitution::new();
        let mut params = Vec::new();
        for (place, given) in call.given.iter().enumerate() {
            if given.projector.is_some() {
                ty = the_overload_taking(ty, given.ty.as_ref(), &subst);
                if !is_whole && !types.contains_key(&place) {
                    let Type::Function(param, result) = ty else {
                        self.warnings.truncate(warnings);
                        let reported = call.given.iter().flat_map(|given| &given.reported);
                        self.warned_annotation_smids.extend(reported);
                        return None;
                    };
                    params.push((place, *param));
                    ty = *result;
                    continue;
                }
            }
            let found = types.get(&place).or(given.ty.as_ref()).cloned();
            ty = self.apply_to_given(ty, given, found, &mut subst);
        }
        for constraint in &call.constraints {
            self.discharge_constraint(constraint, &subst, call.smid);
        }
        let reported = call.given.iter().flat_map(|given| &given.reported);
        self.warned_annotation_smids.extend(reported);
        Some(Attempt {
            ty,
            subst,
            params,
            warnings: self.warnings.drain(warnings..).collect(),
        })
    }

    /// Synthesise `expr`, and say what it is if its type depends on that of the
    /// pair it is given: a projection, or a call still to be applied that one was
    /// given to, as `second ; f` is.
    fn synthesise_projector(&mut self, expr: &RcExpr) -> (Type, Option<Projector>) {
        self.partial_call = None;
        let ty = self.synthesise(expr);
        let call = self.partial_call.take();
        if let Some(index) = self.projection_index(expr) {
            let projector = is_type_of_any_projection(&ty).then_some(Projector::Item(index));
            return (ty, projector);
        }
        let projector = call
            .filter(|call| {
                call.is_of(expr) && !call.is_settled && call.shown == ty && call.has_projector()
            })
            .map(|call| Projector::Call(Box::new(call)));
        (ty, projector)
    }

    /// The place in a tuple of the item that `expr`, if it is a projection,
    /// gives.
    fn projection_index(&self, expr: &RcExpr) -> Option<usize> {
        if self.special_fn(expr) == Some(SpecialFn::Head) {
            return Some(0);
        }
        self.recognise_projection_index(peel_meta(expr))
    }

    /// The type of `projector`, written as `expr`, where a function of type
    /// `wanted` is, or `None` if it is no more than the type written for it.
    /// Warns if it cannot take what it is given.
    fn projector_type(
        &mut self,
        projector: &Projector,
        wanted: &Type,
        expr: &RcExpr,
    ) -> Option<Type> {
        let Type::Function(taken, _) = wanted else {
            return None;
        };
        if matches!(**taken, Type::Var(..)) {
            return None;
        }
        match projector {
            Projector::Item(index) => {
                let item = self.item_at(taken, *index, expr.smid())?;
                Some(Type::Function(taken.clone(), Box::new(item)))
            }
            Projector::Call(call) => {
                let mut call = (**call).clone();
                let mut wanted = wanted;
                let mut taken = Vec::new();
                while let (Type::Function(..), Type::Function(param, rest)) = (&call.ty, wanted) {
                    let warnings = self.warnings.len();
                    let given = GivenArgument {
                        arg: expr.clone(),
                        ty: Some((**param).clone()),
                        projector: None,
                        reported: Vec::new(),
                        func_name: None,
                        call_site: CallSite::new(expr.smid(), expr.smid()),
                    };
                    let ty = std::mem::replace(&mut call.ty, Type::Any);
                    call.ty = self.apply_to_given(ty, &given, given.ty.clone(), &mut call.subst);
                    call.warnings.extend(self.warnings.drain(warnings..));
                    call.given.push(given);
                    taken.push(param.clone());
                    wanted = rest;
                }
                self.settle(&mut call);
                Some(taken.into_iter().rev().fold(call.shown, |result, param| {
                    Type::Function(param, Box::new(result))
                }))
            }
        }
    }

    /// The type of the item at `index` of a tuple or prefix list `ty`, or of
    /// either in a union, or `None` for any other type. Warns if there is none.
    fn item_at(&mut self, ty: &Type, index: usize, smid: Smid) -> Option<Type> {
        // An index past the prefix lands in the homogeneous tail, which may be
        // empty at run time, so the type carries the possible failure.
        let item = |ty: &Type| match ty {
            Type::Tuple(items) => items.get(index).cloned(),
            Type::PrefixList { prefix, tail } => Some(match prefix.get(index) {
                Some(ty) => ty.clone(),
                None => Type::fallible(tail.as_ref().clone()),
            }),
            _ => None,
        };
        // One step into a recursive alias shows a prefix list such as the markup
        // `Element`.
        let unfolded = match ty {
            Type::Mu(x, body) => unfold_mu(x, body, ty),
            _ => ty.clone(),
        };
        match &unfolded {
            Type::Tuple(items) if index >= items.len() => {
                let warning = TypeWarning::new(format!("tuple index {index} out of range"))
                    .at(smid)
                    .with_note(format!("tuple has {} elements", items.len()));
                self.warnings.push(warning);
                self.missing_items += 1;
                Some(Type::Any)
            }
            Type::Union(variants) => {
                let items: Option<Vec<Type>> = variants.iter().map(item).collect();
                items.map(Type::union)
            }
            ty => item(ty),
        }
    }

    /// Infer the element type of a monadic container from its hint string and
    /// a concrete value type.
    ///
    /// §A10: Given a hint like `"[a]"` (for `List`) or `"io(a)"` (for `IO`),
    /// and the synthesised type of the bound value (e.g. `List(number)`), this
    /// method:
    ///
    /// 1. Parses and alias-resolves the hint to get a wrapper type such as
    ///    `List(Var("a"))`.
    /// 2. Freshens the wrapper, replacing `"a"` with a fresh unification
    ///    variable `_t5`.
    /// 3. Unifies the freshened wrapper with `val_type`.
    /// 4. Extracts the element component from the freshened wrapper and applies
    ///    the substitution to resolve it to a concrete type.
    ///
    /// Returns `None` when the hint cannot be parsed, the wrapper type is
    /// not a recognised container (`List`, `IO`, `block`, `NonEmpty`), or
    /// the unification fails (e.g. `val_type = string` vs wrapper `[a]`).
    fn infer_elem_type_from_hint_str(&mut self, hint_str: &str, val_type: &Type) -> Option<Type> {
        let parsed = parse::parse_type(hint_str).ok()?;
        let resolved = self.resolve_annotation(parsed).ok()?;
        let scheme = infer_scheme(resolved);
        let freshened = freshen(&scheme, &mut self.var_counter);

        // Extract the inner type variable from the freshened wrapper.
        // Accepts List, IO, block, and NonEmpty containers — all represented as
        // App(Con("X"), T) in the new HKT representation.
        let inner = freshened
            .as_list()
            .or_else(|| freshened.as_io())
            .or_else(|| freshened.as_block())
            .or_else(|| freshened.as_non_empty())
            .cloned()?;

        // Unify the freshened wrapper with the concrete value type.
        let mut subst = Substitution::new();
        unify(&freshened, val_type, &mut subst).ok()?;

        // Resolve the inner type variable through the substitution.
        let elem = apply_subst(&inner, &subst);

        // Return the element type only if it is concrete (informative and not
        // an unresolved type variable, which would give no useful information).
        if is_informative(&elem) && !matches!(&elem, Type::Var(_, _)) {
            Some(elem)
        } else {
            None
        }
    }

    /// Apply a single argument to the current function type using unification.
    ///
    /// Unifies the parameter type with the argument type, updating `subst`.
    /// Emits a warning when the types do not unify and neither is uninformative.
    /// `func_name` is the caller-supplied name of the function being applied
    /// (e.g. `"add"`, `"+"`) and is included in the warning message when present.
    /// `call_site` locates the application itself and is recorded on any warning
    /// emitted, so a runtime error blamed on the same call can find it.
    fn apply_one_with_subst(
        &mut self,
        smid: Smid,
        func_type: Type,
        arg: &RcExpr,
        subst: &mut Substitution,
        func_name: Option<&str>,
        call_site: CallSite,
    ) -> Type {
        // The variables in the function's type are left in it, so that one which
        // meets two lists of different lengths can still be widened.
        let func_type = match func_type {
            Type::Function(..) => func_type,
            _ => apply_subst(&func_type, subst),
        };

        match func_type {
            Type::Function(param_type, result_type) => {
                subst.keep_what_functions_take(&param_type);
                let param_applied = apply_subst(&param_type, subst);

                // When the parameter is a Tuple and the argument is a list
                // literal with matching arity, use checking mode (element-wise)
                // rather than synthesis (which loses tuple structure).
                if let (Type::Tuple(_), Type::Tuple(elem_types)) = (&*param_type, &param_applied) {
                    if let Expr::List(_, items) = &*arg.inner {
                        if items.len() == elem_types.len() {
                            for (item, expected_elem) in items.iter().zip(elem_types.iter()) {
                                let item_smid = item.smid();
                                self.check_against(item, expected_elem, item_smid);
                            }
                            return *result_type;
                        }
                    }
                }

                // When the argument is a lambda and the parameter type is a
                // known function type, use check_against so that check_lambda
                // fires — this infers parameter types for the lambda's bound
                // variables (needed for LSP inlay hints on monadic bindings).
                if let Expr::Lam(lam_smid, _, scope) = &*arg.inner {
                    if matches!(&param_applied, Type::Function(_, _))
                        && is_informative(&param_applied)
                    {
                        if self
                            .infer_lambda_result(scope, &param_applied, subst)
                            .is_some()
                        {
                            self.record_lambda_params(*lam_smid, scope, &param_applied, subst);
                            return *result_type;
                        }
                        self.check_against(arg, &param_applied, smid);
                        // Keyed by the lambda's Smid (source location) to
                        // avoid name collisions between different monadic
                        // blocks using the same binding name.
                        self.record_lambda_params(*lam_smid, scope, &param_applied, subst);
                        return *result_type;
                    }
                }

                let arg_type = self.synthesise(arg);
                self.take_argument(arg, &param_type, arg_type, subst, func_name, call_site);
                *result_type
            }

            // Union-typed function — try each overload variant.
            Type::Union(variants) => self.apply_union(variants, arg, subst, func_name, call_site),

            // Block application (catenation): record type applied to an argument.
            //
            // In eucalypt, `base override` (catenation) is cooked to `override(base)`:
            // the new/override block is in function position (LHS), and the base
            // block is the argument (RHS).  The function-position block wins on field
            // conflicts — its declared field types take precedence over the base.
            //
            // Merge: start with RHS (base) fields, then overlay LHS (override) fields.
            // LHS wins where both declare the same field.
            //
            // If the RHS type is `any` (unannotated base), the result is an open
            // record with all LHS fields — callers still benefit from the override's
            // known field types.
            Type::Record {
                fields: lhs_fields,
                open: lhs_open,
                rows: lhs_rows,
            } => {
                let rhs_type = self.synthesise(arg);
                match rhs_type {
                    Type::Record {
                        fields: rhs_fields,
                        open: rhs_open,
                        rows: rhs_rows,
                    } => {
                        // Merge: base (RHS) as starting point, overlay LHS (function).
                        // LHS fields override RHS on conflicts.
                        let mut merged = rhs_fields;
                        for (k, v) in lhs_fields {
                            merged.insert(k, v);
                        }
                        // Combine row variables from both sides (deduplicating)
                        let mut combined_rows = lhs_rows;
                        for r in rhs_rows {
                            if !combined_rows.contains(&r) {
                                combined_rows.push(r);
                            }
                        }
                        Type::Record {
                            fields: merged,
                            open: lhs_open || rhs_open,
                            rows: combined_rows,
                        }
                    }
                    // Gradual boundary: base unknown, preserve LHS (override) fields as open.
                    Type::Any => Type::Record {
                        fields: lhs_fields,
                        open: true,
                        rows: lhs_rows,
                    },
                    // RHS is not a record: can't reason about the merge result.
                    _ => Type::Any,
                }
            }

            // Polymorphic function — instantiate then apply.
            //
            // A `forall (m :: * -> *). m a → ...` type is encountered when a
            // field is accessed on a value whose type contains an explicit
            // `Forall` node (e.g. from a `monad()` annotation).  Freshen the
            // binders (allocating fresh unification variables) and recurse so
            // that the instantiated `Function` arm fires.
            Type::Forall(binders, body) => {
                let instantiated = freshen_forall(&binders, &body, &mut self.var_counter);
                self.apply_one_with_subst(smid, instantiated, arg, subst, func_name, call_site)
            }

            // Unknown function type — recurse into arg to collect sub-warnings.
            Type::Any => {
                self.synthesise(arg);
                Type::Any
            }

            // Applied to a non-function — still recurse.
            _ => {
                self.synthesise(arg);
                Type::Any
            }
        }
    }

    /// Unify the type `param_type` of a parameter with the type `arg_type` of the
    /// argument `arg` for it, and warn if the argument does not suit.
    fn take_argument(
        &mut self,
        arg: &RcExpr,
        param_type: &Type,
        arg_type: Type,
        subst: &mut Substitution,
        func_name: Option<&str>,
        call_site: CallSite,
    ) {
        let param_applied = apply_subst(param_type, subst);
        let arg_type = widen_tuple_for(param_type, arg_type);

        if !is_informative(&arg_type) || !is_informative(&param_applied) {
            // Gradual boundary — no warning.  A variable that stood for
            // the items of `[]` may now have a type.
            if param_applied == Type::Never {
                let _ = unify(param_type, &arg_type, subst);
            }
            return;
        }

        // B5.3 — Partial argument in total parameter position.
        // When the caller passes a partial result (`T!`) where the function
        // expects a total value, warn.  The Union consistency rule would
        // otherwise suppress the warning.  A type variable still to be
        // solved takes the `T!` whole, so the call may give one.
        if self.fails_where_total(&arg_type, &param_applied) {
            let message = build_arg_mismatch_message(func_name);
            self.emit_arg_mismatch(
                arg,
                call_site,
                &param_applied,
                &arg_type,
                (func_name, &message),
            );
            return;
        }

        let unified = unify(param_type, &arg_type, subst);
        keep_given(&self.given_vars, subst);
        // Fall back to subtyping (e.g. Lens <: Traversal, or a block
        // literal whose field types are subtypes of the parameter's,
        // eu-lrybm).
        let is_taken = unified.is_ok() || takes_argument(&param_applied, &arg_type);
        if !is_taken || self.fails_where_given(&param_applied, &arg_type, subst) {
            let message = build_arg_mismatch_message(func_name);
            self.emit_arg_mismatch(
                arg,
                call_site,
                &param_applied,
                &arg_type,
                (func_name, &message),
            );
        }
    }

    /// Infer the result of a lambda argument whose expected type returns a
    /// bare, unresolved type variable: checking the body against a bare
    /// variable tests nothing, so the body is synthesised once with the
    /// parameters bound and the variable is unified with its type.
    ///
    /// This is general: it applies to any higher-order call whose parameter
    /// is a function returning a bare variable, not only to a monad's
    /// `bind` continuation (`a → m b` once `m` is known).  So
    /// `apply(λx. "s", 1)` with `apply : (a → b) → a → b` is typed
    /// `string`, and `let.bind("s", λx. let.return(x))` is typed `string`
    /// rather than `b`, which keeps the mismatch in
    /// `double({ :let x: "s" }.(x))` (eu-oaz72.183).  If the body's type
    /// conflicts with what the variable is already bound to, the conflict
    /// is not reported here (the variable stays as it was, so the result
    /// is no less gradual than without this inference); it surfaces, if
    /// at all, where the result is used.
    ///
    /// Returns `None`, leaving the caller to check the lambda as before,
    /// when the expected result is not a bare variable or the lambda has
    /// more parameters than the expected type.
    fn infer_lambda_result(
        &mut self,
        scope: &crate::core::expr::LamScope<RcExpr>,
        expected: &Type,
        subst: &mut Substitution,
    ) -> Option<Type> {
        let mut frame: HashMap<String, TypeScheme> = HashMap::new();
        let mut remaining = expected.clone();
        for param in &scope.pattern {
            let Type::Function(p, r) = remaining else {
                return None;
            };
            frame.insert(param.clone(), TypeScheme::mono(apply_subst(&p, subst)));
            remaining = *r;
        }
        let remaining = apply_subst(&remaining, subst);
        if !matches!(&remaining, Type::Var(_, Kind::Star)) {
            return None;
        }
        self.push_scope(frame);
        let body_type = self.synthesise(&scope.body);
        self.pop_scope();
        if is_informative(&body_type) {
            // A failed unification leaves the variable unsolved (gradual).
            let _ = unify(&remaining, &body_type, subst);
        }
        Some(apply_subst(&remaining, subst))
    }

    /// Record a lambda argument's resolved parameter types for LSP inlay
    /// hints, keyed by the lambda's `Smid`.
    fn record_lambda_params(
        &mut self,
        lam_smid: Smid,
        scope: &crate::core::expr::LamScope<RcExpr>,
        expected: &Type,
        subst: &Substitution,
    ) {
        let mut params = Vec::new();
        let mut remaining = expected.clone();
        for param in &scope.pattern {
            if let Type::Function(p, r) = remaining {
                let resolved = apply_subst(&p, subst);
                if is_informative(&resolved) && !matches!(&resolved, Type::Var(_, _)) {
                    params.push((param.clone(), resolved));
                }
                remaining = *r;
            }
        }
        if !params.is_empty() {
            self.lambda_params.insert(lam_smid, params);
        }
    }

    /// Record the types of the names that a pattern binds in a lambda, each
    /// keyed by the `Smid` of its piece of the parameter, beside those of
    /// lambda parameters.
    ///
    /// The block that a monadic block returns for all its names reads the
    /// pieces again, in an `OtherLet`, and the pattern's own `let` is pruned.
    fn record_pattern_types(&mut self, pattern: &[CoreBinding<RcExpr>]) {
        let Some(frame) = self.scope_stack.front() else {
            return;
        };
        for b in pattern {
            let Some(ty) = frame.get(&b.name).map(|scheme| &scheme.body) else {
                continue;
            };
            if is_informative(ty) && !matches!(ty, Type::Var(_, _)) {
                self.lambda_params
                    .insert(b.expr.smid(), vec![(b.name.clone(), ty.clone())]);
            }
        }
    }

    /// Apply a single argument to a union-typed (overloaded) function.
    ///
    /// The result is that of the variant whose parameter takes the argument.
    /// When several do, as for an argument of unknown type, it is what
    /// [`overload_result`] makes of them.  When the argument may be of several
    /// types that no one variant takes, each may be taken by a variant of its
    /// own, and the call may give the result of any of them; if arguments are
    /// still to come, each must suit the variants left for every type of this
    /// one (see [`overload_sets`]).  If there is no such variant, emits a type
    /// warning.
    /// `func_name` is included in the warning message when present.
    fn apply_union(
        &mut self,
        variants: Vec<Type>,
        arg: &RcExpr,
        subst: &mut Substitution,
        func_name: Option<&str>,
        call_site: CallSite,
    ) -> Type {
        let arg_type = self.synthesise(arg);
        let sets = overload_sets(variants);

        if let [set] = sets.as_slice() {
            let mut taken = overloads_taking(set, &arg_type, subst);
            if taken.len() == 1 {
                let (trial, result) = taken.remove(0);
                *subst = trial;
                return result;
            }
        }

        let mut members = Vec::new();
        variants_of(&arg_type, 4, &mut members);
        let mut suited = vec![false; members.len()];
        let mut results: Vec<Type> = Vec::new();
        // The parameters of a set that takes no type of the argument.
        let mut unsuited: Option<Vec<Type>> = None;
        for set in &sets {
            // An argument of unknown type may suit every overload.
            let whole = overloads_taking(set, &arg_type, subst);
            let given = if whole.is_empty() {
                let mut given = Vec::new();
                for (member, suited) in members.iter().zip(&mut suited) {
                    let taken = overloads_taking(set, member, subst);
                    if !taken.is_empty() {
                        *suited = true;
                        given.push(overload_result(taken));
                    }
                }
                given
            } else {
                suited.fill(true);
                vec![overload_result(whole)]
            };
            if given.is_empty() && unsuited.is_none() {
                unsuited = Some(overload_params(set, subst));
            }
            results.extend(given);
        }
        if !suited.contains(&false) && unsuited.is_none() {
            return any_result_of(results);
        }

        let expected = match unsuited {
            Some(params) if !suited.contains(&false) => params,
            _ => sets
                .iter()
                .flat_map(|set| overload_params(set, subst))
                .collect(),
        };
        if !expected.is_empty() {
            let expected = Type::union(expected);
            let message = build_overload_mismatch_message(func_name);
            self.emit_arg_mismatch(arg, call_site, &expected, &arg_type, (func_name, &message));
        }

        Type::Any
    }

    // ── Flow-sensitive narrowing ──────────────────────────────────────────────

    /// Synthesise `arg`, an argument of `func` in a call typed by a rule of its
    /// own, and warn if it is not an `expected`, as [`Self::apply_one`] does in
    /// any other call.
    fn expect_argument(
        &mut self,
        arg: &RcExpr,
        expected: &Type,
        func: &RcExpr,
        call_site: CallSite,
    ) -> Type {
        let found = self.synthesise(arg);
        let is_partial = self.fails_where_total(&found, expected);
        if is_informative(&found) && (is_partial || !takes_argument(expected, &found)) {
            let name = var_name(func);
            let message = build_arg_mismatch_message(name);
            self.emit_arg_mismatch(arg, call_site, expected, &found, (name, &message));
        }
        found
    }

    /// Dispatch to the appropriate narrowing-aware branch synthesiser using
    /// a `BranchShape` extracted from the flattened application spine.
    ///
    /// `spine_args` contains the *full* argument list (flattened); the shape
    /// records which indices are the condition and branch arms.
    ///
    /// Returns `Some(ty)` on success, `None` for internal errors only (the
    /// arity check is done by the caller).
    fn synthesise_branch_with_shape(
        &mut self,
        shape: &BranchShape,
        func: &RcExpr,
        spine_args: &[&RcExpr],
        call_site: CallSite,
    ) -> Option<Type> {
        match shape.kind {
            BranchKind::If => {
                let condition = spine_args[shape.condition];
                let true_branch = spine_args[shape.branches[0]];
                let false_branch = spine_args[shape.branches[1]];
                Some(self.synthesise_branch_if(
                    func,
                    condition,
                    true_branch,
                    false_branch,
                    call_site,
                ))
            }
            BranchKind::And => {
                let left = spine_args[shape.condition];
                let right = spine_args[shape.branches[0]];
                Some(self.synthesise_branch_and(func, left, right, call_site))
            }
            BranchKind::Or => {
                let left = spine_args[shape.condition];
                let right = spine_args[shape.branches[0]];
                Some(self.synthesise_branch_or(func, left, right, call_site))
            }
            BranchKind::Cond => {
                let clause_list = spine_args[shape.branches[0]];
                Some(self.synthesise_branch_cond(func, clause_list, call_site))
            }
        }
    }

    /// Synthesise `if(condition, true_branch, false_branch)` with narrowing.
    ///
    /// Analyses the condition to derive narrowing facts, then synthesises
    /// each branch under the appropriate fact set.  Returns the union of
    /// the two branch result types (§A5.9).
    fn synthesise_branch_if(
        &mut self,
        func: &RcExpr,
        condition: &RcExpr,
        true_branch: &RcExpr,
        false_branch: &RcExpr,
        call_site: CallSite,
    ) -> Type {
        // Synthesise the function itself (for its type — not used for the
        // result but needed so any warnings on the function position fire).
        self.synthesise(func);

        self.expect_argument(condition, &Type::Bool, func, call_site);

        // Derive narrowing facts from the condition structure.
        let facts = self.analyse_condition(condition);

        // Synthesise true branch with positive narrowing.
        self.narrowing.push(facts.positive);
        let true_type = self.synthesise(true_branch);
        self.narrowing.pop();

        // Synthesise false branch with negative narrowing.
        self.narrowing.push(facts.negative);
        let false_type = self.synthesise(false_branch);
        self.narrowing.pop();

        // Result: union of branch types (§A5.9).
        make_union_type(true_type, false_type)
    }

    /// Synthesise `and(left, right)` with narrowing.
    ///
    /// `right` is synthesised under the positive facts from `left`.
    /// Returns `Bool`.
    fn synthesise_branch_and(
        &mut self,
        func: &RcExpr,
        left: &RcExpr,
        right: &RcExpr,
        call_site: CallSite,
    ) -> Type {
        self.synthesise(func);
        self.expect_argument(left, &Type::Bool, func, call_site);
        let facts = self.analyse_condition(left);
        self.narrowing.push(facts.positive);
        self.expect_argument(right, &Type::Bool, func, call_site);
        self.narrowing.pop();
        Type::Bool
    }

    /// Synthesise `or(left, right)` with narrowing.
    ///
    /// `right` is synthesised under the negative facts from `left`.
    /// Returns `Bool`.
    fn synthesise_branch_or(
        &mut self,
        func: &RcExpr,
        left: &RcExpr,
        right: &RcExpr,
        call_site: CallSite,
    ) -> Type {
        self.synthesise(func);
        self.expect_argument(left, &Type::Bool, func, call_site);
        let facts = self.analyse_condition(left);
        self.narrowing.push(facts.negative);
        self.expect_argument(right, &Type::Bool, func, call_site);
        self.narrowing.pop();
        Type::Bool
    }

    /// Synthesise `cond(clause_list)` with per-clause narrowing.
    ///
    /// Inspects the clause list statically when it is a list literal
    /// whose elements are `App(CLAUSE, [c, r])` pairs or a trailing default.
    /// Returns the union of all branch result types.
    ///
    /// When the clause list is not statically readable (a runtime-computed
    /// list), falls back to generic synthesis without narrowing.
    fn synthesise_branch_cond(
        &mut self,
        func: &RcExpr,
        clause_list: &RcExpr,
        call_site: CallSite,
    ) -> Type {
        self.synthesise(func);

        // Try to read a static clause list.
        let is_clause = |func: &RcExpr| self.special_fn(func) == Some(SpecialFn::Clause);
        let clauses = match extract_clause_list(clause_list, &is_clause) {
            Some(cs) => cs,
            None => {
                // Not statically readable — synthesise the list arg normally.
                self.synthesise(clause_list);
                return Type::Any;
            }
        };

        // Per-row narrowing with accumulated negative-fact set (§A5.7).
        let mut acc = NarrowFrame::new();
        let mut result_types: Vec<Type> = Vec::new();

        for clause in &clauses {
            match clause {
                Clause::Case { condition, result } => {
                    // Synthesise the condition, and derive its facts, under
                    // the current accumulated negations.
                    self.narrowing.push(acc.clone());
                    self.expect_argument(condition, &Type::Bool, func, call_site);
                    let facts = self.analyse_condition(condition);
                    self.narrowing.pop();

                    // Synthesise result under positive facts + accumulated negations.
                    let mut branch_frame = facts.positive.clone();
                    branch_frame.merge_from(acc.clone());
                    self.narrowing.push(branch_frame);
                    let branch_type = self.synthesise(result);
                    self.narrowing.pop();

                    result_types.push(branch_type);

                    // Accumulate negative facts for subsequent clauses. They
                    // were derived from the earlier ones, so they replace them.
                    let mut negative = facts.negative;
                    negative.merge_from(acc);
                    acc = negative;
                }
                Clause::Default(default_expr) => {
                    // Synthesise default under accumulated negations.
                    self.narrowing.push(acc.clone());
                    let default_type = self.synthesise(default_expr);
                    self.narrowing.pop();
                    result_types.push(default_type);
                }
            }
        }

        // Union of all branch and default result types.
        result_types.into_iter().fold(Type::Never, make_union_type)
    }

    /// Analyse a condition expression to derive narrowing facts.
    ///
    /// Returns a `ConditionFacts` with positive facts (hold when condition
    /// is true) and negative facts (hold when condition is false).
    /// Only bare variable references are narrowed — predicate applications
    /// to non-variables yield empty facts.
    fn analyse_condition(&self, condition: &RcExpr) -> ConditionFacts {
        match &*condition.inner {
            // Single-argument application: either `p?(x)` (predicate) or `not(c)`.
            Expr::App(_, func, args) if args.len() == 1 => {
                // `p?(x)` — the prelude's predicate applied to a variable.
                if let Some(pred) = self.prelude_predicate(func) {
                    if let Expr::Var(_, Var::Bound(bv)) = &*args[0].inner {
                        return self.facts_for_predicate(pred, bv);
                    }
                // `not(c)` — the prelude's `not` inverts the condition's facts.
                } else if self.is_prelude_not(func) {
                    return self.analyse_condition(&args[0]).negated();
                }
                ConditionFacts::empty()
            }
            // `x = null` or `x != null`, either way round, says what `x null?`
            // does or its opposite.
            Expr::App(_, func, args) => {
                let [l, r] = args.as_slice() else {
                    return ConditionFacts::empty();
                };
                let Some(equal) = self.prelude_equality(func) else {
                    return ConditionFacts::empty();
                };
                let tested = if self.is_prelude_null(r) {
                    l
                } else if self.is_prelude_null(l) {
                    r
                } else {
                    return ConditionFacts::empty();
                };
                match &*tested.inner {
                    Expr::Var(_, Var::Bound(bv)) => {
                        let facts = self.facts_for_predicate(PredicateKind::Null, bv);
                        if equal {
                            facts
                        } else {
                            facts.negated()
                        }
                    }
                    _ => ConditionFacts::empty(),
                }
            }
            _ => ConditionFacts::empty(),
        }
    }

    /// Derive narrowing facts for `predicate(variable)`.
    fn facts_for_predicate(&self, pred: PredicateKind, bv: &BoundVar) -> ConditionFacts {
        let name = match bv.name.as_deref() {
            Some(n) => n.to_string(),
            None => return ConditionFacts::empty(),
        };

        let idx = bv.scope as usize;
        // Only narrow in-scope variables (not prelude fall-throughs).
        if idx >= self.scope_stack.len() {
            return ConditionFacts::empty();
        }

        let anchored = self.scope_stack.len() - 1 - idx;
        let key = (anchored, name.clone());

        // The variable's type here, as an enclosing guard has narrowed it: the
        // facts of this guard add to that one's.
        let current_ty = self
            .narrowed_type(&key)
            .or_else(|| Some(self.scope_stack.get(idx)?.get(&name)?.body.clone()))
            .unwrap_or(Type::Any);

        let (positive_ty, negative_ty) = match pred {
            // `nil?` narrows to NonEmpty in the NEGATIVE branch (§A6.4).
            // Positive branch: no useful narrowing — leave as Any (suppressed).
            PredicateKind::Nil => (Type::Any, narrow_to_nonempty(&current_ty)),
            // `non-nil?` narrows to NonEmpty in the POSITIVE branch (§A6.4).
            PredicateKind::NonNil => (narrow_to_nonempty(&current_ty), Type::Any),
            _ => narrow_by_test(&current_ty, &pred),
        };

        let mut positive = NarrowFrame::new();
        let mut negative = NarrowFrame::new();

        // A list known to be empty is `never` where it is not `nil?`.
        let is_nil_test = matches!(pred, PredicateKind::Nil | PredicateKind::NonNil);
        let narrows = |ty: &Type| is_informative(ty) || (is_nil_test && *ty == Type::Never);

        if narrows(&positive_ty) {
            positive.entries.insert(key.clone(), positive_ty);
        }
        if narrows(&negative_ty) {
            negative.entries.insert(key, negative_ty);
        }

        ConditionFacts { positive, negative }
    }

    // ── Checking ─────────────────────────────────────────────────────────────

    /// Check `expr` against `expected`, emitting warnings on mismatch.
    pub fn check_against(&mut self, expr: &RcExpr, expected: &Type, smid: Smid) {
        if !is_informative(expected) {
            self.synthesise(expr);
            return;
        }

        if let Expr::Lam(_, _, scope) = &*expr.inner {
            let params = scope.pattern.len();
            if !accepts_function(expected, params) {
                let found = match params {
                    1 => "a function of 1 parameter".to_string(),
                    n => format!("a function of {n} parameters"),
                };
                let warning = TypeWarning::new("expression type does not match annotation")
                    .at(smid)
                    .with_types(self.describe(expected), found);
                self.warnings.push(warning);
                self.synthesise(expr);
                return;
            }
        }

        // Lambda checking: bind parameter types when the target is known.
        if let (Expr::Lam(_, _, scope), Type::Function(param_type, result_type)) =
            (&*expr.inner, expected)
        {
            return self.check_lambda(scope, param_type, result_type);
        }

        // List literal against tuple: check each element against its position.
        if let (Expr::List(_, items), Type::Tuple(elem_types)) = (&*expr.inner, expected) {
            if items.len() == elem_types.len() {
                for (item, expected_elem) in items.iter().zip(elem_types.iter()) {
                    let item_smid = item.smid();
                    self.check_against(item, expected_elem, item_smid);
                }
                return;
            }
            // Length mismatch — fall through to synthesis path for error
        }

        // A projection over pairs has a type of its own for the pair expected.
        let (found, projector) = self.synthesise_projector(expr);
        let found = projector
            .and_then(|projector| self.projector_type(&projector, expected, expr))
            .unwrap_or(found);

        if !is_informative(&found) {
            return;
        }

        // B5.3 — Partial type in total position.
        //
        // The Union consistency rule allows `T | ExecutionError ~ T` (consistent,
        // because the `T` variant is consistent with `T`).  However, when a caller
        // has explicitly annotated a *total* return type and the expression actually
        // returns a partial result, we want to warn so that the annotation is honest.
        //
        // We detect this by checking: if `found` is a partial type (union containing
        // ExecutionError) and `expected` is *not* partial (and not `any`), emit a
        // warning instead of relying on the consistency check which would silently
        // succeed.
        if self.fails_where_total(&found, expected) && is_informative(expected) {
            self.emit_type_mismatch(
                smid,
                expected,
                &found,
                "expression type does not match annotation",
            );
            return;
        }

        if !is_consistent(&found, expected) {
            self.emit_type_mismatch(
                smid,
                expected,
                &found,
                "expression type does not match annotation",
            );
        }
    }

    /// Whether a value of type `found` may fail where `wanted` does not allow it.
    ///
    /// A type variable still to be solved allows it, since it may stand for any
    /// type, `T!` included: `identity(nth(0, xs))` is as good as `nth(0, xs)`,
    /// and what uses its result is checked in turn.  A type variable that the
    /// caller chooses ([`Self::given_vars`]) does not.
    fn fails_where_total(&self, found: &Type, wanted: &Type) -> bool {
        let is_unsolved = matches!(wanted, Type::Var(id, _) if !self.given_vars.contains(id));
        is_partial_type(found) && !is_partial_type(wanted) && !is_unsolved
    }

    /// Whether an argument of type `arg` suits a parameter of type `param` only
    /// if a type that the caller chooses ([`Self::given_vars`]) may fail.
    ///
    /// In the body of an `(a → b) → [a] → b`, `f` takes an `a`, so it is not the
    /// `a! → b` that `apply-to(xs nth(0), f)` wants.  Comparing types takes a
    /// variable for `any`, and so passes over this: each variable is here a type
    /// of its own, or the one that `subst` has it stand for.
    fn fails_where_given(&self, param: &Type, arg: &Type, subst: &Substitution) -> bool {
        let mut total = Substitution::new();
        let mut fallible = Substitution::new();
        for var in &self.given_vars {
            let own = Type::Con(format!("'{var}"));
            let ty = match subst.get(var).map(|ty| apply_subst(ty, subst)) {
                Some(ty) if is_partial_type(&ty) => without_failure(ty),
                _ => own,
            };
            fallible.insert(var.clone(), Type::union([ty.clone(), Type::ExecutionError]));
            total.insert(var.clone(), ty);
        }
        let takes = |given| takes_argument(&apply_subst(param, given), &apply_subst(arg, given));
        !total.is_empty() && takes(&fallible) && !takes(&total)
    }

    /// Check a lambda body against an expected function type.
    ///
    /// Curries through the expected type for all parameters — a multi-param
    /// lambda `λ x y z. body` checked against `A -> B -> C -> D` binds
    /// `x : A`, `y : B`, `z : C`, and checks `body` against `D`.
    fn check_lambda(
        &mut self,
        scope: &crate::core::expr::LamScope<RcExpr>,
        param_type: &Type,
        result_type: &Type,
    ) {
        let mut frame: HashMap<String, TypeScheme> = HashMap::new();

        // Curry through the expected function type for all lambda parameters.
        // `remaining` tracks what the body is expected to produce.
        let mut remaining =
            Type::Function(Box::new(param_type.clone()), Box::new(result_type.clone()));

        for param in &scope.pattern {
            if let Type::Function(p, r) = remaining {
                frame.insert(param.clone(), TypeScheme::mono(*p));
                remaining = *r;
            } else {
                // More parameters than the function type accounts for — bind
                // the rest as `any` and leave the body unchecked.
                frame.insert(param.clone(), TypeScheme::mono(Type::Any));
            }
        }

        self.push_scope(frame);
        self.check_against(&scope.body, &remaining, scope.body.smid());
        self.pop_scope();
    }

    // ── B9: Row-variable inference at lambda boundaries ──────────────────────

    /// Synthesise a type for an unannotated lambda using use-driven row-variable
    /// inference (§B9).
    ///
    /// Scans the lambda body to identify which parameters are "used as a block"
    /// (appear in a projection or `merge` argument position).  Block-shaped
    /// parameters receive a fresh open record type `{..rN}` instead of `any`.
    ///
    /// If no parameter is block-shaped, the function's type is `any`, which
    /// preserves the gradual boundary for non-block lambdas. Its body is still
    /// checked, with parameters of unknown type.
    fn synthesise_lam(&mut self, scope: &crate::core::expr::LamScope<RcExpr>) -> Type {
        self.synthesise_lam_with(scope, false)
    }

    /// `synthesise_lam`, optionally giving a function type even when no
    /// parameter is block-shaped (`full`).  With `full`, such a lambda gets
    /// `any → … → body-type` rather than `any`.  Used only for a binding
    /// whose `result-def:` has no `type:` to take the return type from, so
    /// that calls to other unannotated lambdas stay unchecked.
    fn synthesise_lam_with(
        &mut self,
        scope: &crate::core::expr::LamScope<RcExpr>,
        full: bool,
    ) -> Type {
        let block_flags = self.detect_block_params(scope);

        // No block-shaped params → check the body for its own mistakes, but keep
        // `any` as the type of the function.
        if !full && block_flags.iter().all(Option::is_none) {
            self.synthesise_lam_body(scope, &vec![Type::Any; scope.pattern.len()]);
            return Type::Any;
        }

        // Allocate a fresh open record type for each block-shaped parameter,
        // `any` for the rest.
        let param_types: Vec<Type> = block_flags
            .into_iter()
            .map(|block_use| {
                if let Some(fields) = block_use {
                    let row_id = TypeVarId(format!("_r{}", self.var_counter));
                    self.var_counter += 1;
                    self.inferred_row_fields.insert(row_id.clone(), fields);
                    Type::Record {
                        fields: BTreeMap::new(),
                        open: true,
                        rows: vec![row_id],
                    }
                } else {
                    Type::Any
                }
            })
            .collect();

        let body_type = self.synthesise_lam_body(scope, &param_types);

        // Build a curried function type: T₀ → T₁ → … → body_type.
        param_types.into_iter().rev().fold(body_type, |acc, param| {
            Type::Function(Box::new(param), Box::new(acc))
        })
    }

    /// Run `f`, a second synthesis of code the annotation check has already
    /// visited, for its type alone: the warnings, lambda parameter types
    /// and aliases it records are discarded, so the first pass's stand.
    fn resynthesise_quietly(&mut self, f: impl FnOnce(&mut Self) -> Type) -> Type {
        let reported = self.warnings.len();
        let lambda_params = self.lambda_params.clone();
        let exported = self.aliases.exported().clone();
        let resynthesising = std::mem::replace(&mut self.resynthesising, true);
        let ty = f(self);
        self.resynthesising = resynthesising;
        self.warnings.truncate(reported);
        self.lambda_params = lambda_params;
        self.aliases.set_exported(exported);
        ty
    }

    /// Synthesise a lambda's body with each parameter bound to the
    /// corresponding entry of `param_types`.
    fn synthesise_lam_body(
        &mut self,
        scope: &crate::core::expr::LamScope<RcExpr>,
        param_types: &[Type],
    ) -> Type {
        let mut frame: HashMap<String, TypeScheme> = HashMap::new();
        for (name, ty) in scope.pattern.iter().zip(param_types.iter()) {
            frame.insert(name.clone(), TypeScheme::mono(ty.clone()));
        }
        self.push_scope(frame);
        let body_type = self.synthesise(&scope.body);
        self.pop_scope();
        body_type
    }

    // ── BranchShape recognition (§A5.3) ─────────────────────────────────────

    /// Look up the `BranchShape` for an expression in the head position of an
    /// application.
    ///
    /// Covers:
    /// - Raw branch intrinsics (`Expr::Intrinsic`).
    /// - Bound variables with a memoised shape in `branch_shapes`.
    ///
    /// Returns `None` for everything else (not a recognised brancher).
    fn recognise_brancher(&self, func: &RcExpr) -> Option<BranchShape> {
        match &*func.inner {
            Expr::Intrinsic(_, name) => intrinsic_branch_shape(name),
            Expr::Var(_, Var::Bound(bv)) => {
                let name = bv.name.as_deref()?;
                let idx = bv.scope as usize;
                // Saturating sub: if idx >= scope_stack.len(), the variable
                // is from an outer scope that we haven't seen (should not
                // normally happen after varify, but guard anyway).
                let anchored = self.scope_stack.len().saturating_sub(1 + idx);
                let key = (anchored, name.to_string());
                // Flatten Option<Option<BranchShape>> via and_then.
                self.branch_shapes.get(&key).and_then(|opt| opt.clone())
            }
            // Free variable — occurs in prelude-cached checks where
            // prelude references have not been merged in.  Check the seed
            // branch shapes populated from the cached prelude summary.
            Expr::Var(_, Var::Free(name)) => intrinsic_branch_shape(name)
                .or_else(|| self.seed_branch_shapes.get(name.as_str()).cloned()),
            _ => None,
        }
    }

    // ── B9: use-driven block-parameter detection ──────────────────────────

    /// Scan a lambda scope to determine which parameters are "used as a block"
    /// — i.e. appear in a projection (`Lookup`) or as arguments to `merge`
    /// in the body.
    ///
    /// A projection inside a branch guarded by `block?` on that parameter
    /// (`x block? then(x.a, 0)`) is not a use: the branch only runs when the
    /// parameter is already a block, so it says nothing about what callers
    /// may pass.
    ///
    /// Returns a `BlockUse` for each parameter.  `Some` means that it is
    /// block-shaped and should receive a fresh row-variable record type during
    /// synthesis.
    ///
    /// Called before the lambda's own frame is pushed.  The scan pushes that
    /// frame and every frame inside the body as it goes — classifying let
    /// bindings as let synthesis does — so a brancher defined inside the
    /// body is recognised like any other (eu-oaz72.204), and pops them
    /// again before returning.
    fn detect_block_params(
        &mut self,
        scope: &crate::core::expr::LamScope<RcExpr>,
    ) -> Vec<BlockUse> {
        let n = scope.pattern.len();
        let mut flags = vec![None; n];
        self.push_scope(placeholder_frame(scope.pattern.iter()));
        self.collect_block_uses(&scope.body, 0, &mut flags);
        self.pop_scope();
        flags
    }

    /// Recursively scan `expr` for block usages of the parameters introduced by
    /// the lambda that `flags` belongs to.
    ///
    /// `depth` is the number of additional binding scopes (lambdas and lets)
    /// entered since the original lambda boundary.  The original parameters
    /// are referenced by `Var::Bound { scope: depth, binder: i }`.
    fn collect_block_uses(&mut self, expr: &RcExpr, depth: usize, flags: &mut Vec<BlockUse>) {
        match &*expr.inner {
            // Projection: the object expression is used as a block.
            Expr::Lookup(_, obj, field, fallback) => {
                if let Some(fields) = mark_block_param(obj, depth, flags) {
                    fields.insert(field.clone());
                }
                self.collect_block_uses(obj, depth, flags);
                if let Some(f) = fallback {
                    self.collect_block_uses(f, depth, flags);
                }
            }

            // Application: if the function spine resolves to the prelude's
            // `merge`, every argument in the full spine is used as a block.
            // A fully applied branch combinator whose condition tests
            // `block?` on a parameter scans its guarded branches without
            // counting that parameter.
            Expr::App(_, func, args) => {
                let (head, prefix_args) = flatten_app_spine(func);
                if self.is_prelude_merge(head) {
                    for arg in &prefix_args {
                        mark_block_param(arg, depth, flags);
                    }
                    for arg in args {
                        mark_block_param(arg, depth, flags);
                    }
                }
                if let Some(shape) = self.recognise_brancher(peel_meta(head)) {
                    let spine: Vec<&RcExpr> =
                        prefix_args.iter().copied().chain(args.iter()).collect();
                    if let Some((branch, param)) = self.block_guarded_branch(&shape, &spine, depth)
                    {
                        // `head` is a variable or intrinsic: nothing in it to scan.
                        for (i, arg) in spine.iter().enumerate() {
                            if i != branch {
                                self.collect_block_uses(arg, depth, flags);
                                continue;
                            }
                            let mut branch_flags = vec![None; flags.len()];
                            self.collect_block_uses(arg, depth, &mut branch_flags);
                            for (j, used) in branch_flags.into_iter().enumerate() {
                                if let Some(fields) = used.filter(|_| j != param) {
                                    flags[j].get_or_insert_default().extend(fields);
                                }
                            }
                        }
                        return;
                    }
                }
                self.collect_block_uses(func, depth, flags);
                for arg in args {
                    self.collect_block_uses(arg, depth, flags);
                }
            }

            // Nested lambda: increase depth so outer parameters are still found.
            Expr::Lam(_, _, inner_scope) => {
                self.push_scope(placeholder_frame(inner_scope.pattern.iter()));
                self.collect_block_uses(&inner_scope.body, depth + 1, flags);
                self.pop_scope();
            }

            // Let binding: a let is recursive, so both the binding values and the
            // body sit inside the let's own scope (depth+1).  Scanning the values
            // at `depth` would mistake references to the let's own binders (e.g.
            // the `__p'1` introduced by list-destructuring parameters) for the
            // enclosing lambda's parameters.
            Expr::Let(_, inner_scope, _) => {
                self.push_scope(placeholder_frame(
                    inner_scope.pattern.iter().map(|b| &b.name),
                ));
                self.classify_let_frame(&inner_scope.pattern);
                for b in &inner_scope.pattern {
                    self.collect_block_uses(&b.expr, depth + 1, flags);
                }
                self.collect_block_uses(&inner_scope.body, depth + 1, flags);
                self.pop_scope();
            }

            // Meta wrappers: recurse through both.
            Expr::Meta(_, inner, meta) => {
                self.collect_block_uses(inner, depth, flags);
                self.collect_block_uses(meta, depth, flags);
            }

            // Block literal: scan field values.
            Expr::Block(_, fields) => {
                for (_, val) in fields.iter() {
                    self.collect_block_uses(val, depth, flags);
                }
            }

            // List literal: scan elements.
            Expr::List(_, items) => {
                for item in items {
                    self.collect_block_uses(item, depth, flags);
                }
            }

            // Variables and primitives: nothing to do.
            _ => {}
        }
    }

    /// For a fully applied branch combinator whose condition is `block?(p)` (or
    /// its negation) on one of the scanned lambda's parameters `p`, return
    /// `(spine index, p)` for the branch that only runs when `p` is a block:
    ///
    /// - `if(c, t, f)` and combinators derived from it (`then`): `t` when `c` is
    ///   `block?(p)`, `f` when it is `not(block?(p))`;
    /// - `and(c, r)`: `r` when `c` is `block?(p)`;
    /// - `or(c, r)`: `r` when `c` is `not(block?(p))`.
    ///
    /// `cond` is not covered.  Returns `None` when the arity is wrong or the
    /// condition is not such a test, so the caller scans as usual.
    fn block_guarded_branch(
        &self,
        shape: &BranchShape,
        spine: &[&RcExpr],
        depth: usize,
    ) -> Option<(usize, usize)> {
        if spine.len() != shape.arity {
            return None;
        }
        let (param, positive) = self.block_test_of_param(spine[shape.condition], depth)?;
        let branch = match (&shape.kind, positive) {
            (BranchKind::If, true) => shape.branches[0],
            (BranchKind::If, false) => shape.branches[1],
            (BranchKind::And, true) | (BranchKind::Or, false) => shape.branches[0],
            _ => return None,
        };
        Some((branch, param))
    }

    /// Recognise `block?(p)` or `not(block?(p))` where `p` is a parameter of
    /// the lambda being scanned (`scope == depth`); return `(p's index,
    /// polarity)`, polarity `true` for the un-negated test.
    ///
    /// `block?` and `not` are the prelude's only: a binding of the same name
    /// that is something else is not a guard (eu-oaz72.204).
    fn block_test_of_param(&self, condition: &RcExpr, depth: usize) -> Option<(usize, bool)> {
        let Expr::App(_, func, args) = &*peel_meta(condition).inner else {
            return None;
        };
        let [arg] = args.as_slice() else {
            return None;
        };
        let func = peel_meta(func);
        if self.is_prelude_not(func) {
            return self
                .block_test_of_param(arg, depth)
                .map(|(p, pos)| (p, !pos));
        }
        if !self.is_prelude_block_test(func) {
            return None;
        }
        match &*peel_meta(arg).inner {
            Expr::Var(_, Var::Bound(bv)) if bv.scope as usize == depth => {
                Some((bv.binder as usize, true))
            }
            _ => None,
        }
    }

    /// The stored binding body of `bv`, resolved against a scope stack of
    /// `stack_len` frames.  `None` for a lambda parameter, which has none.
    fn bound_body_at(&self, bv: &BoundVar, stack_len: usize) -> Option<&RcExpr> {
        let anchored = stack_len.checked_sub(1 + bv.scope as usize)?;
        let name = bv.name.as_ref()?;
        self.binding_bodies.get(&(anchored, name.clone()))
    }

    /// `bound_body_at`, distinguishing a variable whose scope lies beyond
    /// the stack root (`None`) from one in range (`Some`, holding the body
    /// if it has one).
    fn bound_body_or_beyond(&self, bv: &BoundVar, stack_len: usize) -> Option<Option<&RcExpr>> {
        if bv.scope as usize >= stack_len {
            return None;
        }
        Some(self.bound_body_at(bv, stack_len))
    }

    /// The prelude function with a typing rule of its own that `expr` is, if
    /// any: the intrinsic, a free name (prelude-cached checks), or a bound name
    /// whose binding is the prelude's definition. The user's own `head`, `drop`
    /// or `lookup` is typed by its definition like any other function
    /// (eu-xind0.6).
    fn special_fn(&self, expr: &RcExpr) -> Option<SpecialFn> {
        let len = self.scope_stack.len();
        self.special_fn_at(expr, len, len)
    }

    /// Whether `expr` is a call of `tail` or `drop`.
    fn is_rest_of_list(&self, expr: &RcExpr) -> bool {
        let (func, args) = flatten_app_spine(peel_meta(expr));
        match self.special_fn(func) {
            Some(SpecialFn::Tail) => args.len() == 1,
            Some(SpecialFn::Drop) => args.len() == 2,
            _ => false,
        }
    }

    /// [`Self::special_fn`] for an expression inside a definition being
    /// inspected; `stack_len` and `real_len` are as for
    /// [`Self::is_prelude_def`].
    fn special_fn_at(&self, expr: &RcExpr, stack_len: usize, real_len: usize) -> Option<SpecialFn> {
        let expr = peel_meta(expr);
        if let Expr::Intrinsic(_, name) = &*expr.inner {
            return match name.as_str() {
                "HEAD" => Some(SpecialFn::Head),
                "TAIL" => Some(SpecialFn::Tail),
                "LOOKUP" => Some(SpecialFn::Lookup),
                "CLAUSE" => Some(SpecialFn::Clause),
                _ => None,
            };
        }
        let name = var_name(expr)?;
        let is_def = |special: SpecialFn, is_def: &dyn Fn(&Self, &RcExpr, usize) -> bool| {
            self.is_prelude_def(expr, stack_len, real_len, name, is_def)
                .then_some(special)
        };
        match name {
            "head" => is_def(SpecialFn::Head, &|_, body, _| is_intrinsic(body, "HEAD")),
            "first" | "key" => is_def(SpecialFn::Head, &|c, body, len| {
                c.is_prelude_def(body, len, len, "head", &|_, body, _| {
                    is_intrinsic(body, "HEAD")
                })
            }),
            "tail" => is_def(SpecialFn::Tail, &|_, body, _| is_intrinsic(body, "TAIL")),
            "drop" => is_def(SpecialFn::Drop, &|_, body, _| is_drop_def(body)),
            "filter" => is_def(SpecialFn::Filter, &|_, body, _| is_filter_def(body)),
            "!!" => is_def(SpecialFn::Index, &|_, body, _| is_index_def(body)),
            "lookup" => is_def(SpecialFn::Lookup, &|_, body, _| {
                is_binary_call_of(body, "LOOKUP", [0, 1])
            }),
            "lookup-in" => is_def(SpecialFn::LookupIn, &|_, body, _| {
                is_binary_call_of(body, "LOOKUP", [1, 0])
            }),
            "=>" | "⇒" => is_def(SpecialFn::Clause, &|_, body, _| {
                is_binary_call_of(body, "CLAUSE", [0, 1])
            }),
            _ => None,
        }
    }

    /// Whether `func` is the prelude's `block?`: the intrinsic, a free
    /// `block?` (prelude-cached checks), or a bound `block?` whose binding is
    /// the intrinsic.
    fn is_prelude_block_test(&self, func: &RcExpr) -> bool {
        self.prelude_predicate(func) == Some(PredicateKind::Block)
    }

    /// Whether `expr` is the prelude's `merge`: the intrinsic, a free
    /// `merge` (prelude-cached checks), or a bound `merge` whose binding is
    /// the intrinsic.  A user function named `merge` is not: its arguments
    /// need not be blocks.  The prelude's `over` is the *lens* combinator
    /// (`over(lens, fn, data)`), whose arguments are not blocks, so it is
    /// deliberately not matched.
    fn is_prelude_merge(&self, expr: &RcExpr) -> bool {
        let len = self.scope_stack.len();
        self.is_prelude_def(expr, len, len, "merge", &|_, body, _| {
            is_intrinsic(body, "MERGE")
        })
    }

    /// The type predicate `func` names, if it is the prelude's: the
    /// intrinsic, a free name (prelude-cached checks), or a bound name whose
    /// binding is the prelude's definition.  A binding of the same name to
    /// anything else (`string?(x): x = "a"`) is not a predicate, so it
    /// narrows nothing.
    ///
    /// The intrinsic-backed predicates must be bound to their intrinsic.
    /// `non-nil?` must be bound to `nil? complement`, `null?` to `= null` and
    /// `✓` to `not(x = null)`, with every name in those definitions resolved
    /// through its own binding in turn (`is_non_nil_def`, `is_null_test_def`,
    /// `is_non_null_test_def`).
    fn prelude_predicate(&self, func: &RcExpr) -> Option<PredicateKind> {
        let kind = classify_predicate(func)?;
        let name = var_name(func).unwrap_or("");
        let len = self.scope_stack.len();
        let genuine = match kind {
            PredicateKind::NonNil => {
                self.is_prelude_def(func, len, len, name, &Self::is_non_nil_def)
            }
            PredicateKind::Null => {
                self.is_prelude_def(func, len, len, name, &Self::is_null_test_def)
            }
            PredicateKind::NonNull => {
                self.is_prelude_def(func, len, len, name, &Self::is_non_null_test_def)
            }
            _ => self.is_prelude_def(func, len, len, name, &|_, body, _| {
                matches!(&*body.inner, Expr::Intrinsic(..))
                    && classify_predicate(body).as_ref() == Some(&kind)
            }),
        };
        genuine.then_some(kind)
    }

    /// Whether `expr`, under a scope stack of `stack_len` frames, is the
    /// prelude's `name`: a free `name` (prelude-cached checks), a bound
    /// `name` whose scope lies beyond the stack root (no binding is
    /// visible, as `lookup_bound` falls back to the name there), or a bound
    /// `name` whose binding satisfies `is_def`.  Any other expression is
    /// judged by `is_def` itself, so the intrinsic in place of the name
    /// counts.  A variable of another name does not.
    ///
    /// `real_len` is how many of the `stack_len` frames are on the scope
    /// stack.  The frames above it belong to lambdas inside a definition
    /// being inspected, which hold only parameters, so a variable anchored
    /// in one of them is a lambda parameter and never counts: its index
    /// may hold an unrelated let frame's binding of the same name.
    ///
    /// `is_def` receives the metadata-peeled definition and the stack
    /// length its variables resolve against, all of which are real.  The
    /// definitions checked refer to one another in a fixed chain with no
    /// cycle, so this terminates whatever the user binds.
    fn is_prelude_def(
        &self,
        expr: &RcExpr,
        stack_len: usize,
        real_len: usize,
        name: &str,
        is_def: &dyn Fn(&Self, &RcExpr, usize) -> bool,
    ) -> bool {
        let expr = peel_meta(expr);
        match &*expr.inner {
            Expr::Var(_, Var::Free(n)) => n == name,
            Expr::Var(_, Var::Bound(bv)) if bv.name.as_deref() == Some(name) => {
                let anchored = stack_len.checked_sub(1 + bv.scope as usize);
                if anchored.is_some_and(|a| a >= real_len) {
                    return false;
                }
                match self.bound_body_or_beyond(bv, stack_len) {
                    None => true,
                    // The binding's body sits in its let frame,
                    // `stack_len - scope` frames deep.
                    Some(body) => body.is_some_and(|body| {
                        is_def(self, peel_meta(body), stack_len - bv.scope as usize)
                    }),
                }
            }
            Expr::Var(..) => false,
            _ => is_def(self, expr, stack_len),
        }
    }

    /// Whether `body` is the prelude's `non-nil?` definition,
    /// `nil? complement`: `complement(nil?)`, each name the prelude's.
    fn is_non_nil_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::App(_, f, args) = &*body.inner else {
            return false;
        };
        let [nil] = args.as_slice() else {
            return false;
        };
        self.is_prelude_def(
            f,
            stack_len,
            stack_len,
            "complement",
            &Self::is_complement_def,
        ) && self.is_prelude_def(nil, stack_len, stack_len, "nil?", &|_, body, _| {
            matches!(&*body.inner, Expr::Intrinsic(..))
                && classify_predicate(body) == Some(PredicateKind::Nil)
        })
    }

    /// Whether `body` is the prelude's `complement` definition,
    /// `complement(p?): compose(not, p?)`, each name the prelude's.
    fn is_complement_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::Lam(_, _, scope) = &*body.inner else {
            return false;
        };
        let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
            return false;
        };
        let [not, p] = args.as_slice() else {
            return false;
        };
        // The lambda's body is one frame deeper than the lambda.
        let inner_len = stack_len + 1;
        scope.pattern.len() == 1
            && is_param(p, 0)
            && self.is_prelude_def(f, inner_len, stack_len, "compose", &|_, body, _| {
                is_compose_def(body)
            })
            && self.is_prelude_def(not, inner_len, stack_len, "not", &|_, body, _| {
                is_intrinsic(body, "NOT")
            })
    }

    /// Whether `body` is the prelude's `null?` definition, `= null`:
    /// `λ(e). =(e, null)`, each name the prelude's (or `__EQ` for `=`).
    fn is_null_test_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::Lam(_, _, scope) = &*body.inner else {
            return false;
        };
        scope.pattern.len() == 1 && self.is_null_test_of_param(&scope.body, stack_len)
    }

    /// Whether `body` is the prelude's `✓` definition, `(x ✓): not(x = null)`,
    /// each name the prelude's.
    fn is_non_null_test_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::Lam(_, _, scope) = &*body.inner else {
            return false;
        };
        let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
            return false;
        };
        // The lambda's body is one frame deeper than the lambda.
        scope.pattern.len() == 1
            && self.is_prelude_def(f, stack_len + 1, stack_len, "not", &|_, body, _| {
                is_intrinsic(body, "NOT")
            })
            && matches!(args.as_slice(), [test] if self.is_null_test_of_param(test, stack_len))
    }

    /// Whether `expr`, the body of a lambda `stack_len` frames deep, is
    /// `=(e, null)` for its first parameter `e`.
    fn is_null_test_of_param(&self, expr: &RcExpr, stack_len: usize) -> bool {
        let Expr::App(_, f, args) = &*peel_meta(expr).inner else {
            return false;
        };
        let [e, null] = args.as_slice() else {
            return false;
        };
        // The lambda's body is one frame deeper than the lambda.
        let inner_len = stack_len + 1;
        is_param(e, 0)
            && self.is_prelude_def(f, inner_len, stack_len, "=", &|_, body, _| {
                is_eq_def(body) || is_intrinsic(body, "EQ")
            })
            && self.is_prelude_def(null, inner_len, stack_len, "null", &|_, body, _| {
                is_intrinsic(body, "NULL")
            })
    }

    /// Whether `func` is the prelude's `=` (`Some(true)`) or its `!=` or `≠`
    /// (`Some(false)`).
    fn prelude_equality(&self, func: &RcExpr) -> Option<bool> {
        let len = self.scope_stack.len();
        let name = var_name(func)?;
        let is = |is_def: &dyn Fn(&Self, &RcExpr, usize) -> bool| {
            self.is_prelude_def(func, len, len, name, is_def)
        };
        match name {
            "=" if is(&|_, body, _| is_eq_def(body)) => Some(true),
            "!=" if is(&|_, body, _| is_ne_def(body)) => Some(false),
            "≠" if is(&Self::is_ne_alias_def) => Some(false),
            _ => None,
        }
    }

    /// Whether `body` is the prelude's `≠` definition, `(l ≠ r): l != r`:
    /// `λ(l, r). !=(l, r)` with the prelude's `!=`.
    fn is_ne_alias_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::Lam(_, _, scope) = &*body.inner else {
            return false;
        };
        let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
            return false;
        };
        // The lambda's body is one frame deeper than the lambda.
        scope.pattern.len() == 2
            && matches!(args.as_slice(), [l, r] if is_param(l, 0) && is_param(r, 1))
            && self.is_prelude_def(f, stack_len + 1, stack_len, "!=", &|_, body, _| {
                is_ne_def(body)
            })
    }

    /// Whether `expr` is the prelude's `null`, or a literal one.
    fn is_prelude_null(&self, expr: &RcExpr) -> bool {
        let len = self.scope_stack.len();
        matches!(&*expr.inner, Expr::Literal(_, Primitive::Null))
            || self.is_prelude_def(expr, len, len, "null", &|_, body, _| {
                is_intrinsic(body, "NULL")
            })
    }

    /// Whether `func` is the prelude's `not` or `¬`: the intrinsic, a free
    /// name (prelude-cached checks), a bound `not` whose binding is the
    /// intrinsic, or a bound `¬` whose binding is the prelude's
    /// `(¬ b): b not` (`is_neg_def`).
    fn is_prelude_not(&self, func: &RcExpr) -> bool {
        let len = self.scope_stack.len();
        if var_name(func) == Some("¬") {
            self.is_prelude_def(func, len, len, "¬", &Self::is_neg_def)
        } else {
            self.is_prelude_def(func, len, len, "not", &|_, body, _| {
                is_intrinsic(body, "NOT")
            })
        }
    }

    /// Whether `body` is the prelude's `¬` definition, `(¬ b): b not`:
    /// `λ(b). not(b)` with the prelude's `not`.
    fn is_neg_def(&self, body: &RcExpr, stack_len: usize) -> bool {
        let Expr::Lam(_, _, scope) = &*body.inner else {
            return false;
        };
        let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
            return false;
        };
        // The lambda's body is one frame deeper than the lambda.
        scope.pattern.len() == 1
            && matches!(args.as_slice(), [b] if is_param(b, 0))
            && self.is_prelude_def(f, stack_len + 1, stack_len, "not", &|_, body, _| {
                is_intrinsic(body, "NOT")
            })
    }

    /// Classify a binding's body expression as a `BranchShape`.
    ///
    /// `body` is the metadata-peeled binding value.
    /// `stack_len` is `scope_stack.len()` at the time the enclosing Let is
    /// being processed (AFTER the frame has been pushed).
    ///
    /// Classification is one level deep (§A5.3):
    /// - An alias of a raw intrinsic inherits the intrinsic's shape.
    /// - A `Lam` whose body is a pass-through application of a known
    ///   brancher acquires a composed shape.
    /// - Everything else → `None`.
    fn classify_binding_shape(&self, body: &RcExpr, stack_len: usize) -> Option<BranchShape> {
        let peeled = peel_meta(body);
        match &*peeled.inner {
            // Direct alias: `if: __IF` — inherits the intrinsic's shape.
            Expr::Intrinsic(_, name) => intrinsic_branch_shape(name),
            // Lambda — inspect the body for a pass-through call (§A5.3 Mechanism 2).
            Expr::Lam(_, _, scope) => {
                self.classify_lam_body(&scope.pattern, &scope.body, stack_len)
            }
            _ => None,
        }
    }

    /// Attempt to classify a lambda as a pass-through wrapper around a
    /// known brancher.
    ///
    /// `params` — the parameter names in order (e.g. `["t","f","c"]`).
    /// `body` — the lambda body expression.
    /// `stack_len` — `scope_stack.len()` at the time of classification
    ///   (BEFORE entering the lambda's own scope).
    ///
    /// Returns a composed `BranchShape` when the body is `inner(args…)` where
    /// `inner` is a recognised brancher and every argument is one of the
    /// lambda's own parameters.
    fn classify_lam_body(
        &self,
        params: &[String],
        body: &RcExpr,
        stack_len: usize,
    ) -> Option<BranchShape> {
        // Inside the lambda there is one extra scope level for the params.
        let effective_len = stack_len + 1;

        let peeled = peel_meta(body);
        let (app_head, app_args) = match &*peeled.inner {
            Expr::App(_, head, args) => (head, args.as_slice()),
            _ => return None,
        };

        // Determine the inner brancher's shape from the application head.
        let inner_shape: BranchShape = match &*peel_meta(app_head).inner {
            // Head is a raw intrinsic.
            Expr::Intrinsic(_, name) => intrinsic_branch_shape(name)?,
            // Head is an outer bound variable — look up in branch_shapes.
            Expr::Var(_, Var::Bound(bv)) if bv.scope as usize >= 1 => {
                let name = bv.name.as_deref()?;
                let anchored = effective_len.checked_sub(1 + bv.scope as usize)?;
                let key = (anchored, name.to_string());
                self.branch_shapes.get(&key)?.clone()?
            }
            // Head is a free variable — with prelude caching, prelude
            // branchers such as `if`, `then`, `and` are Var::Free.
            Expr::Var(_, Var::Free(name)) => intrinsic_branch_shape(name)
                .or_else(|| self.seed_branch_shapes.get(name.as_str()).cloned())?,
            _ => return None,
        };

        // Verify the call arity matches the inner shape.
        if app_args.len() != inner_shape.arity {
            return None;
        }

        // Every app_arg must be one of the lambda's own parameters (scope = 0).
        // Map each to its parameter index in `params`.
        let param_positions: Vec<usize> = app_args
            .iter()
            .map(|arg| {
                let peeled = peel_meta(arg);
                if let Expr::Var(_, Var::Bound(bv)) = &*peeled.inner {
                    if bv.scope == 0 {
                        let pname = bv.name.as_deref()?;
                        return params.iter().position(|p| p == pname);
                    }
                }
                None
            })
            .collect::<Option<Vec<_>>>()?;

        // Compose: map inner shape's condition/branch arg indices through param_positions.
        let condition_param = *param_positions.get(inner_shape.condition)?;
        let branch_params: Option<Vec<usize>> = inner_shape
            .branches
            .iter()
            .map(|&bi| param_positions.get(bi).copied())
            .collect();

        Some(BranchShape {
            arity: params.len(),
            condition: condition_param,
            branches: branch_params?,
            kind: inner_shape.kind,
        })
    }

    // ── Warning emission ─────────────────────────────────────────────────────

    /// `ty` as a message shows it: no internal variable name, and a parameter
    /// inferred to be a block with the fields it is read for.
    fn describe(&self, ty: &Type) -> String {
        let mut ty = ty.clone();
        self.name_inferred_fields(&mut ty);
        super::types::humanise(&ty).to_string()
    }

    fn name_inferred_fields(&self, ty: &mut Type) {
        if let Type::Record { fields, rows, .. } = ty {
            for name in rows
                .iter()
                .filter_map(|row| self.inferred_row_fields.get(row))
                .flatten()
            {
                fields
                    .entry(name.clone())
                    .or_insert(FieldPresence::Required(Type::Any));
            }
        }
        ty.for_each_child_mut(&mut |child| self.name_inferred_fields(child));
    }

    fn emit_type_mismatch(&mut self, smid: Smid, expected: &Type, found: &Type, message: &str) {
        let warning = TypeWarning::new(message)
            .at(smid)
            .with_types(self.describe(expected), self.describe(found));
        self.warnings.push(warning);
    }

    /// The literal a bound variable is defined as, one binding deep: `5` for
    /// `n` given `n: 5` (eu-cro39).  `None` for anything else.
    fn bound_literal_text(&self, expr: &RcExpr) -> Option<String> {
        let Expr::Var(_, Var::Bound(bv)) = &*expr.inner else {
            return None;
        };
        let name = bv.name.as_ref()?;
        let anchored = self.scope_stack.len().checked_sub(1 + bv.scope as usize)?;
        let body = self.binding_bodies.get(&(anchored, name.clone()))?;
        literal_text(body)
    }

    /// Emit a type mismatch for `arg`, passed to a call of `callee`, recording
    /// the call site alongside the argument location (eu-1tkk.7.40).
    ///
    /// Identical to [`Self::emit_type_mismatch`] except for the `call_site`,
    /// which is what lets a runtime error blamed on the same call recover the
    /// argument-level span this warning already knows, and for the record of a
    /// value that can never be called where a function is expected, as in
    /// `(+ 1) ; (-1)`, where `(-1)` is the number -1 (eu-cro39).
    fn emit_arg_mismatch(
        &mut self,
        arg: &RcExpr,
        call_site: CallSite,
        expected: &Type,
        found: &Type,
        (callee, message): (Option<&str>, &str),
    ) {
        let mut warning = TypeWarning::new(message)
            .at(arg.smid())
            .at_call(call_site)
            .with_types(self.describe(expected), self.describe(found));
        if let (Some(callee), Some(kind), true) = (
            callee,
            never_callable_kind(found),
            expects_function(expected),
        ) {
            warning = warning.with_uncallable(UncallableOperand {
                callee: callee.to_string(),
                kind,
                literal: literal_text(arg).or_else(|| self.bound_literal_text(arg)),
                hint: None,
            });
        }
        self.warnings.push(warning);
    }

    // ── LOOKUP literal-key resolution (§B6.2) ────────────────────────────────

    /// Resolve `LOOKUP(LiteralSymbol(key), block_type)` to the precise field type.
    ///
    /// | block_type | key present | key absent | result |
    /// |------------|------------|------------|--------|
    /// | closed `Record` | yes | — | field type |
    /// | closed `Record` | — | yes | `any` + key-typo warning |
    /// | open `Record` or row-variable `Record` | — | yes | `any`, no warning |
    /// | `block(v)` | — | — | `v` |
    /// | other | — | — | `any` |
    fn synthesise_lookup_with_literal_key(
        &mut self,
        key: &str,
        block_type: &Type,
        smid: Smid,
    ) -> Type {
        match block_type {
            Type::Record { fields, open, rows } => {
                if let Some(field_presence) = fields.get(key) {
                    field_presence.ty().clone()
                } else if !open && rows.is_empty() {
                    // Closed record without the key — key typo warning.
                    let known: Vec<String> = fields.keys().map(|k| format!(":{k}")).collect();
                    let note = if known.is_empty() {
                        "the record has no known fields".to_string()
                    } else {
                        format!("known fields: {}", known.join(", "))
                    };
                    let warning = TypeWarning::new(format!("unknown record key :{key}"))
                        .at(smid)
                        .with_note(note);
                    self.warnings.push(warning);
                    Type::Any
                } else {
                    // Open record or has row variables — key may be in the tail.
                    Type::Any
                }
            }
            other => {
                if let Some(val_type) = other.as_block() {
                    val_type.clone()
                } else {
                    Type::Any
                }
            }
        }
    }

    // ── ProjectionShape recognition (§B6.3) ──────────────────────────────────

    /// Look up the `ProjectionShape` index for an expression in head position.
    ///
    /// Returns `Some(n)` when the function is a recognised tuple projector
    /// at index `n`.  Like `recognise_brancher`, this covers:
    /// - Bound variables whose `projection_shapes` entry is `Some(n)`.
    ///
    /// `head`/`first`/`key` at index 0 are already handled by `special_fn`
    /// earlier in `synthesise_app`; this function covers index ≥ 1 (e.g.
    /// `second`/`value`) and any user-defined projectors.
    fn recognise_projection_index(&self, func: &RcExpr) -> Option<usize> {
        match &*func.inner {
            Expr::Var(_, Var::Bound(bv)) => {
                let name = bv.name.as_deref()?;
                let idx = bv.scope as usize;
                let anchored = self.scope_stack.len().saturating_sub(1 + idx);
                let key = (anchored, name.to_string());
                *self.projection_shapes.get(&key)?
            }
            _ => None,
        }
    }

    /// Classify a binding body as a tuple projector and return its index.
    ///
    /// Classification cases (§B6.3):
    /// - `HEAD` intrinsic → index 0.
    /// - Bound variable named `"head"` / `"first"` / `"key"` → index 0.
    /// - Bound variable with a stored `projection_shapes` entry → inherited index.
    /// - Single-parameter lambda whose body matches `HEAD(TAIL^n(param))` → index n.
    ///
    /// Returns `None` for anything else (not a recognised projector).
    fn classify_projection_body(&self, body: &RcExpr, stack_len: usize) -> Option<usize> {
        let peeled = peel_meta(body);
        match &*peeled.inner {
            // Direct alias of HEAD intrinsic → index 0.
            Expr::Intrinsic(_, name) if name == "HEAD" => Some(0),
            // Alias of a bound variable: inherit from projection_shapes or classify by name.
            Expr::Var(_, Var::Bound(bv)) => {
                if self.special_fn_at(peeled, stack_len, stack_len) == Some(SpecialFn::Head) {
                    return Some(0);
                }
                let name = bv.name.as_deref()?;
                let anchored = stack_len.checked_sub(1 + bv.scope as usize)?;
                let key = (anchored, name.to_string());
                // Returns None if the binding hasn't been classified yet
                // (the tentative-None recursion guard handles this).
                *self.projection_shapes.get(&key)?
            }
            // Single-parameter lambda — inspect body for HEAD(TAIL^n(param)).
            Expr::Lam(_, _, scope) if scope.pattern.len() == 1 => {
                let param_name = &scope.pattern[0];
                self.classify_proj_lam_body(param_name, &scope.body, stack_len)
            }
            _ => None,
        }
    }

    /// Recognise a tuple drop in head position and return its literal count
    /// and the expression it is applied to.
    ///
    /// - `drop(n, xs)` (spine of two, `n` a non-negative integer literal);
    /// - `f(xs)` where `f` is a binding classified as `drop(n)` (§A6.8).
    fn recognise_tuple_drop<'e>(
        &self,
        head: &RcExpr,
        spine_args: &[&'e RcExpr],
    ) -> Option<(usize, &'e RcExpr)> {
        match spine_args {
            [count, target] if self.special_fn(head) == Some(SpecialFn::Drop) => {
                Some((literal_count(count)?, target))
            }
            [target] => {
                let Expr::Var(_, Var::Bound(bv)) = &*peel_meta(head).inner else {
                    return None;
                };
                let name = bv.name.as_deref()?;
                let anchored = self.scope_stack.len().checked_sub(1 + bv.scope as usize)?;
                let count = (*self.drop_shapes.get(&(anchored, name.to_string()))?)?;
                Some((count, target))
            }
            _ => None,
        }
    }

    /// Classify a binding body as a tuple dropper and return its count.
    ///
    /// - `drop(n)` partially applied to a non-negative integer literal → `n`;
    /// - an alias of a binding already classified as a dropper → its count.
    fn classify_drop_body(&self, body: &RcExpr, stack_len: usize) -> Option<usize> {
        let peeled = peel_meta(body);
        match &*peeled.inner {
            Expr::App(_, func, args) => {
                let (head, prefix) = flatten_app_spine(func);
                match (prefix.as_slice(), args.as_slice()) {
                    ([], [count])
                        if self.special_fn_at(head, stack_len, stack_len)
                            == Some(SpecialFn::Drop) =>
                    {
                        literal_count(count)
                    }
                    _ => None,
                }
            }
            Expr::Var(_, Var::Bound(bv)) => {
                let name = bv.name.as_deref()?;
                let anchored = stack_len.checked_sub(1 + bv.scope as usize)?;
                *self.drop_shapes.get(&(anchored, name.to_string()))?
            }
            _ => None,
        }
    }

    /// Classify a single-param lambda body as a projection of its parameter.
    ///
    /// Matches `HEAD_fn(TAIL_fn^n(param))` and returns the index `n`.
    /// `stack_len` is the depth outside the lambda.
    fn classify_proj_lam_body(
        &self,
        param_name: &str,
        body: &RcExpr,
        stack_len: usize,
    ) -> Option<usize> {
        let peeled = peel_meta(body);
        // Body must be App(head_fn, [inner]).
        let (app_head, app_args) = match &*peeled.inner {
            Expr::App(_, h, a) if a.len() == 1 => (h, a),
            _ => return None,
        };
        if self.special_fn_at(app_head, stack_len + 1, stack_len) != Some(SpecialFn::Head) {
            return None;
        }
        // inner must be TAIL^n(param).
        self.count_tail_wraps_to_param(&app_args[0], param_name, stack_len)
    }

    /// Count the number of TAIL wraps leading to `param_name`.
    ///
    /// - Returns `Some(0)` when `expr` IS the parameter variable.
    /// - Returns `Some(n)` when `expr` is `TAIL_fn(TAIL_fn(…(param)…))` with `n` tails.
    /// - Returns `None` when the pattern does not match.
    fn count_tail_wraps_to_param(
        &self,
        expr: &RcExpr,
        param_name: &str,
        stack_len: usize,
    ) -> Option<usize> {
        let peeled = peel_meta(expr);
        // Base case: the expression is the parameter itself.
        if let Expr::Var(_, Var::Bound(bv)) = &*peeled.inner {
            if bv.scope == 0 && bv.name.as_deref() == Some(param_name) {
                return Some(0);
            }
        }
        // Recursive case: App(tail_fn, [inner]).
        let (app_head, app_args) = match &*peeled.inner {
            Expr::App(_, h, a) if a.len() == 1 => (h, a),
            _ => return None,
        };
        if self.special_fn_at(app_head, stack_len + 1, stack_len) != Some(SpecialFn::Tail) {
            return None;
        }
        let inner_count = self.count_tail_wraps_to_param(&app_args[0], param_name, stack_len)?;
        Some(inner_count + 1)
    }
}

// ── Flow-sensitive narrowing — free functions ─────────────────────────────────

/// Return the `BranchShape` for a raw branch intrinsic, or `None`.
fn intrinsic_branch_shape(name: &str) -> Option<BranchShape> {
    match name {
        "IF" => Some(BranchShape {
            arity: 3,
            condition: 0,
            branches: vec![1, 2],
            kind: BranchKind::If,
        }),
        "AND" => Some(BranchShape {
            arity: 2,
            condition: 0,
            branches: vec![1],
            kind: BranchKind::And,
        }),
        "OR" => Some(BranchShape {
            arity: 2,
            condition: 0,
            branches: vec![1],
            kind: BranchKind::Or,
        }),
        "COND" => Some(BranchShape {
            arity: 1,
            condition: 0, // unused for cond
            branches: vec![0],
            kind: BranchKind::Cond,
        }),
        _ => None,
    }
}

/// Peel `Meta` wrappers from an expression, returning the innermost non-Meta node.
fn peel_meta(expr: &RcExpr) -> &RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => peel_meta(inner),
        _ => expr,
    }
}

/// Flatten a nested application spine into `(head, prefix_args)`.
///
/// Given `App(App(f, xs), ys)`, returns `(f, xs)` (without `ys`). The
/// caller is responsible for appending `ys` (the outer args) to get the
/// full argument list.
///
/// This handles pipelined branchers such as `x then(a, b)` which cook to
/// `App(App(then, [a, b]), [x])`: flattening yields `head = then`,
/// `prefix_args = [a, b]`, and the caller appends `[x]` to get the
/// full spine `[a, b, x]`.
fn flatten_app_spine(func: &RcExpr) -> (&RcExpr, Vec<&RcExpr>) {
    let mut head = func;
    let mut prefix: Vec<&RcExpr> = Vec::new();
    while let Expr::App(_, f, inner_args) = &*head.inner {
        // Prepend inner_args (they came before the outer args).
        let mut new_prefix: Vec<&RcExpr> = inner_args.iter().collect();
        new_prefix.extend_from_slice(&prefix);
        prefix = new_prefix;
        head = f;
    }
    (head, prefix)
}

// ── B9: use-driven block-parameter detection ──────────────────────────────────

/// A frame binding each of `names` to `any`, for scanning a scope without
/// synthesising it.
fn placeholder_frame<'n>(names: impl Iterator<Item = &'n String>) -> HashMap<String, TypeScheme> {
    names
        .map(|name| (name.clone(), TypeScheme::mono(Type::Any)))
        .collect()
}

/// If `expr` is a direct `Var::Bound` reference to one of the lambda's own
/// parameters (at de Bruijn `scope == depth`), set the corresponding flag.
fn mark_block_param<'f>(
    expr: &RcExpr,
    depth: usize,
    flags: &'f mut [BlockUse],
) -> Option<&'f mut BTreeSet<String>> {
    match &*peel_meta(expr).inner {
        Expr::Var(_, Var::Bound(bv)) if bv.scope as usize == depth => {
            let block_use = flags.get_mut(bv.binder as usize)?;
            Some(block_use.get_or_insert_default())
        }
        _ => None,
    }
}

/// Whether a lambda parameter is used as a block, and if so the fields read
/// from it by name.
type BlockUse = Option<BTreeSet<String>>;

/// The name of `expr` if it is a variable (bound or free).
fn var_name(expr: &RcExpr) -> Option<&str> {
    match &*peel_meta(expr).inner {
        Expr::Var(_, Var::Bound(BoundVar { name: Some(n), .. }) | Var::Free(n)) => Some(n),
        _ => None,
    }
}

/// Whether `expr` is the intrinsic `name`.
fn is_intrinsic(expr: &RcExpr, name: &str) -> bool {
    matches!(&*expr.inner, Expr::Intrinsic(_, n) if n == name)
}

/// Whether `expr` is parameter `binder` of the innermost enclosing lambda.
fn is_param(expr: &RcExpr, binder: u32) -> bool {
    matches!(&*peel_meta(expr).inner,
        Expr::Var(_, Var::Bound(bv)) if bv.scope == 0 && bv.binder == binder)
}

/// Whether `body` is the prelude's `compose` definition,
/// `compose(f, g, x): x g f`: `λ(f, g, x). f(g(x))`.
fn is_compose_def(body: &RcExpr) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
        return false;
    };
    let [inner] = args.as_slice() else {
        return false;
    };
    let Expr::App(_, g, inner_args) = &*peel_meta(inner).inner else {
        return false;
    };
    scope.pattern.len() == 3
        && is_param(f, 0)
        && is_param(g, 1)
        && matches!(inner_args.as_slice(), [x] if is_param(x, 2))
}

/// Whether `body` is the prelude's `=` definition, `(l = r): __EQ(l, r)`.
fn is_eq_def(body: &RcExpr) -> bool {
    is_binary_call_of(body, "EQ", [0, 1])
}

/// Whether `body` is the prelude's `!=` definition,
/// `(l != r): not(__EQ(l, r))`.
fn is_ne_def(body: &RcExpr) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let Expr::App(_, not, args) = &*peel_meta(&scope.body).inner else {
        return false;
    };
    let [eq] = args.as_slice() else {
        return false;
    };
    let Expr::App(_, f, args) = &*peel_meta(eq).inner else {
        return false;
    };
    scope.pattern.len() == 2
        && var_name(peel_meta(not)) == Some("not")
        && is_intrinsic(peel_meta(f), "EQ")
        && matches!(args.as_slice(), [l, r] if is_param(l, 0) && is_param(r, 1))
}

/// Whether `body` is `λ(a, b). __NAME(…)`, passing the two parameters on to
/// the intrinsic in the order `order` gives.
fn is_binary_call_of(body: &RcExpr, intrinsic: &str, order: [u32; 2]) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
        return false;
    };
    scope.pattern.len() == 2
        && is_intrinsic(peel_meta(f), intrinsic)
        && matches!(args.as_slice(), [l, r] if is_param(l, order[0]) && is_param(r, order[1]))
}

/// Whether `body` is the prelude's definition of `drop`,
/// `λ(n, l). __require-int("drop count", n, __drop(n, l))`.
fn is_drop_def(body: &RcExpr) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let Expr::App(_, f, args) = &*peel_meta(&scope.body).inner else {
        return false;
    };
    let [_, count, dropped] = args.as_slice() else {
        return false;
    };
    let Expr::App(_, g, inner) = &*peel_meta(dropped).inner else {
        return false;
    };
    scope.pattern.len() == 2
        && var_name(f) == Some("__require-int")
        && is_param(count, 0)
        && var_name(g) == Some("__drop")
        && matches!(inner.as_slice(), [n, l] if is_param(n, 0) && is_param(l, 1))
}

/// Whether `body` is the prelude's definition of `!!`,
/// `λ(l, n). if(…, …, nth(n)(l))`.
fn is_index_def(body: &RcExpr) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let (_, branches) = flatten_app_spine(peel_meta(&scope.body));
    let [_, _, item] = branches.as_slice() else {
        return false;
    };
    let (f, args) = flatten_app_spine(peel_meta(item));
    scope.pattern.len() == 2
        && var_name(f) == Some("nth")
        && matches!(args.as_slice(), [n, l] if is_param(n, 1) && is_param(l, 0))
}

/// Whether `body` is the prelude's definition of `filter`,
/// `λ(p?, l). __filter-by(p?)(l)`.
fn is_filter_def(body: &RcExpr) -> bool {
    let Expr::Lam(_, _, scope) = &*body.inner else {
        return false;
    };
    let (f, args) = flatten_app_spine(peel_meta(&scope.body));
    scope.pattern.len() == 2
        && var_name(f) == Some("__filter-by")
        && matches!(args.as_slice(), [p, l] if is_param(p, 0) && is_param(l, 1))
}

/// Classify a function expression as a type predicate.
///
/// Recognised predicates are the standard type-test functions from the prelude.
/// Both intrinsic nodes (`IS_NUMBER`, …) and prelude-alias bound variables
/// (`number?`, …) are recognised.
fn classify_predicate(func: &RcExpr) -> Option<PredicateKind> {
    match &*func.inner {
        Expr::Intrinsic(_, name) => match name.as_str() {
            "IS_NUMBER" | "ISNUMBER" => Some(PredicateKind::Number),
            "IS_STRING" | "ISSTRING" => Some(PredicateKind::String),
            "IS_SYMBOL" | "ISSYMBOL" => Some(PredicateKind::Symbol),
            "IS_BOOL" | "ISBOOL" => Some(PredicateKind::Bool),
            "IS_LIST" | "ISLIST" => Some(PredicateKind::List),
            "IS_BLOCK" | "ISBLOCK" => Some(PredicateKind::Block),
            "IS_NIL" | "ISNIL" | "NILP" => Some(PredicateKind::Nil),
            _ => None,
        },
        Expr::Var(_, Var::Bound(bv)) => match bv.name.as_deref() {
            Some("number?") => Some(PredicateKind::Number),
            Some("string?") => Some(PredicateKind::String),
            Some("symbol?") => Some(PredicateKind::Symbol),
            Some("bool?") => Some(PredicateKind::Bool),
            Some("list?") => Some(PredicateKind::List),
            Some("block?") => Some(PredicateKind::Block),
            Some("nil?") => Some(PredicateKind::Nil),
            Some("non-nil?") => Some(PredicateKind::NonNil),
            Some("null?") => Some(PredicateKind::Null),
            Some("✓") => Some(PredicateKind::NonNull),
            _ => None,
        },
        // Free variable — occurs in prelude-cached checks where
        // prelude predicates have not been merged in (§B7).
        Expr::Var(_, Var::Free(name)) => match name.as_str() {
            "number?" => Some(PredicateKind::Number),
            "string?" => Some(PredicateKind::String),
            "symbol?" => Some(PredicateKind::Symbol),
            "bool?" => Some(PredicateKind::Bool),
            "list?" => Some(PredicateKind::List),
            "block?" => Some(PredicateKind::Block),
            "nil?" => Some(PredicateKind::Nil),
            "non-nil?" => Some(PredicateKind::NonNil),
            "null?" => Some(PredicateKind::Null),
            "✓" => Some(PredicateKind::NonNull),
            _ => None,
        },
        _ => None,
    }
}

/// Subtract `remove` from `ty`, returning the remaining type.
///
/// For union types, removes every variant that is a subtype of `remove`.
/// For singleton types equal to `remove`, returns `Never`.
/// For `any` or other opaque types, returns the original type unchanged
/// (the gradual boundary is preserved — §A5.10).
/// Narrow a list type to its non-empty refinement (§A6.4).
///
/// `List(a)` → `NonEmpty(a)`.  Any other type (including `NonEmpty`, `Tuple`,
/// and `any`) is returned unchanged — the gradual boundary is preserved.  The
/// type of `[]` has no such refinement: code that would see one never runs.
fn narrow_to_nonempty(ty: &Type) -> Type {
    match ty.as_list() {
        Some(Type::Never) => Type::Never,
        Some(elem) => Type::non_empty(elem.clone()),
        None => ty.clone(),
    }
}

/// A prelude function to which the checker gives a more precise type than its
/// annotation can.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum SpecialFn {
    /// `head`, and its aliases `first` and `key`.
    Head,
    Tail,
    Drop,
    /// `lookup(key, block)`.
    Lookup,
    /// `lookup-in(block, key)`.
    LookupIn,
    /// `l !! n`.
    Index,
    /// `filter(p?, l)`.
    Filter,
    /// `=>`, which pairs a condition and a result for `cond`.
    Clause,
}

/// A call, given some or all of its arguments.
#[derive(Clone)]
struct PartialCall {
    /// The address of the last arguments given to it, which says which
    /// expression it is.
    id: usize,
    smid: Smid,
    /// The type of the function called.
    start: Type,
    /// The constraints on the variables in it.
    constraints: Vec<Constraint>,
    given: Vec<GivenArgument>,
    /// Its type, with the variables in it left as they are, if each projection
    /// given to it has the type written for it.
    ty: Type,
    /// What the variables stand for so far.
    subst: Substitution,
    /// What is wrong with it so typed, not yet warned of.
    warnings: Vec<TypeWarning>,
    /// The type synthesised for it (see [`Checker::settle`]).
    shown: Type,
    /// Whether projections given to it have the type written for them, whatever
    /// it is given next.
    is_settled: bool,
}

impl PartialCall {
    /// A function of type `ty`, given nothing yet.
    fn new(ty: Type) -> Self {
        PartialCall {
            id: 0,
            smid: Smid::default(),
            start: ty.clone(),
            constraints: Vec::new(),
            given: Vec::new(),
            shown: ty.clone(),
            ty,
            subst: Substitution::new(),
            warnings: Vec::new(),
            is_settled: false,
        }
    }

    /// Whether this is the call that `expr` is, and not one of several that it
    /// may be.
    fn is_of(&self, expr: &RcExpr) -> bool {
        match &*expr.inner {
            Expr::App(_, _, args) => args.as_ptr() as usize == self.id,
            Expr::Meta(_, inner, _) => self.is_of(inner),
            Expr::Let(_, scope, _) => self.is_of(&scope.body),
            _ => false,
        }
    }

    fn has_projector(&self) -> bool {
        self.given.iter().any(|given| given.projector.is_some())
    }
}

/// An argument given to a call.
#[derive(Clone)]
struct GivenArgument {
    arg: RcExpr,
    /// The type synthesised for it, or `None` if the parameter's type is needed
    /// to find it.
    ty: Option<Type>,
    projector: Option<Projector>,
    /// The annotations warned of when the parameter's type was needed.
    reported: Vec<Smid>,
    func_name: Option<String>,
    call_site: CallSite,
}

/// A function whose type depends on that of the pair it is given.
#[derive(Clone)]
enum Projector {
    /// `first`, `second` and the like: the item at an index.
    Item(usize),
    /// A call that was given one, such as `second ; f`.
    Call(Box<PartialCall>),
}

impl Projector {
    /// The type `ty` written for it, without the failure that it allows for, if
    /// `wanted` does not say what it is given and it may not suit a list.
    fn guess(&self, wanted: &Type, ty: &Type) -> Option<Type> {
        let (Type::Function(taken, _), Type::Function(list, item)) = (wanted, ty) else {
            return None;
        };
        let may_not_suit = match self {
            Projector::Item(_) => is_partial_type(item),
            Projector::Call(call) => !call.warnings.is_empty(),
        };
        (matches!(**taken, Type::Var(..)) && may_not_suit)
            .then(|| Type::Function(list.clone(), Box::new(without_failure((**item).clone()))))
    }
}

/// One way to type a call.
struct Attempt {
    /// Its type, with the variables in it left as they are.
    ty: Type,
    /// What the variables stand for.
    subst: Substitution,
    /// The type of the parameter for each projection left out, by its place
    /// among the arguments.
    params: Vec<(usize, Type)>,
    warnings: Vec<TypeWarning>,
}

/// Whether a function of type `ty` takes a function as its next argument.
fn takes_function(ty: &Type, subst: &Substitution) -> bool {
    match ty {
        Type::Function(param, _) => matches!(apply_subst(param, subst), Type::Function(..)),
        Type::Union(overloads) => overloads.iter().any(|ty| takes_function(ty, subst)),
        _ => false,
    }
}

/// The one overload of `ty` that takes a projection whose written type is
/// `projection`, or `ty` itself if it has no overloads or several take it.
fn the_overload_taking(ty: Type, projection: Option<&Type>, subst: &Substitution) -> Type {
    let (Type::Union(overloads), Some(projection)) = (&ty, projection) else {
        return ty;
    };
    let mut taking = overloads.iter().filter(|&overload| {
        !overloads_taking(std::slice::from_ref(overload), projection, subst).is_empty()
    });
    match (taking.next(), taking.next()) {
        (Some(overload), None) if takes_function(overload, subst) => overload.clone(),
        _ => ty,
    }
}

/// Whether the type `ty` of a projection is one that any projection has, such as
/// the prelude's `[a] → a`, and not an annotation that says what the list or its
/// item is. An `[a] → a!` is one too: that the item may be missing is known from
/// the type of the list.
fn is_type_of_any_projection(ty: &Type) -> bool {
    match ty {
        Type::Forall(_, body) => is_type_of_any_projection(body),
        Type::Function(list, item) if is_informative(list) => list
            .as_list()
            .or_else(|| list.as_non_empty())
            .is_some_and(|of| {
                matches!(of, Type::Var(..)) && *of == without_failure((**item).clone())
            }),
        Type::Function(..) => true,
        ty => !is_informative(ty),
    }
}

/// Apply a `head`/`tail` projection to a known `Tuple` or `PrefixList` type.
///
/// Tuple (§A6.8):
/// - `head(Tuple([T₀, …])) → T₀`
/// - `tail(Tuple([T₀, T₁, …])) → Tuple([T₁, …])`
/// - `tail(Tuple([T₀])) → List(Never)` (tail of a 1-element list is the empty list)
///
/// Prefix-list (§5.1) — the prefix is never empty (constructor invariant):
/// - `head(PrefixList{p, t}) → p[0]` (precise, guaranteed present)
/// - `tail(PrefixList{p, t}) → PrefixList{p[1..], t}` (normalises to `List(t)`
///   once the residual prefix is empty)
///
/// Returns `None` when `arg_type` is neither shape (caller falls through to the
/// generic annotation path).
fn apply_head_tail_to_tuple(proj: SpecialFn, arg_type: &Type) -> Option<Type> {
    // `tail` is `drop(1)`.
    if proj == SpecialFn::Tail {
        return apply_drop_to_tuple(1, arg_type);
    }
    // Unfold a recursive alias one step so projection sees the underlying shape
    // (the markup `Element` alias is `Mu`-wrapped because its tail is
    // self-referential).  Unfolding a `Mu(List(_))` yields a `List` which this
    // helper does not handle, so the plain recursive-list path is unaffected.
    if let Type::Mu(x, body) = arg_type {
        let unfolded = unfold_mu(x, body, arg_type);
        return apply_head_tail_to_tuple(proj, &unfolded);
    }
    match arg_type {
        Type::Tuple(elems) => elems.first().cloned(),
        Type::PrefixList { prefix, .. } => prefix.first().cloned(),
        _ => None,
    }
}

/// The address of an expression node, identifying it for the lifetime of
/// the checked tree (see `Checker::presynthesised`).
fn expr_key(expr: &RcExpr) -> usize {
    std::rc::Rc::as_ptr(&expr.inner) as usize
}

/// The value of a non-negative integer literal, or `None` for anything else.
fn literal_count(expr: &RcExpr) -> Option<usize> {
    match &*peel_meta(expr).inner {
        Expr::Literal(_, Primitive::Num(n)) => n.as_u64().and_then(|n| usize::try_from(n).ok()),
        _ => None,
    }
}

/// Apply `drop(count)` to a known `Tuple` or `PrefixList` type (§A6.8).
///
/// - `drop(n, Tuple([T₀, …, Tₖ])) → Tuple([Tₙ, …, Tₖ])`, or `List(Never)`, the
///   type of `[]`, when nothing is left (as for `tail` of a singleton);
/// - `drop(n, PrefixList{p, t}) → PrefixList{p[n..], t}` when `n` lies within
///   the prefix (past it, how much of the tail remains is unknown).
///
/// Returns `None` for any other shape (the caller falls through to the
/// generic annotation path).
fn apply_drop_to_tuple(count: usize, arg_type: &Type) -> Option<Type> {
    if let Type::Mu(x, body) = arg_type {
        let unfolded = unfold_mu(x, body, arg_type);
        return apply_drop_to_tuple(count, &unfolded);
    }
    match arg_type {
        Type::Tuple(elems) if count >= elems.len() => Some(Type::list(Type::Never)),
        Type::Tuple(elems) => Some(Type::Tuple(elems[count..].to_vec())),
        Type::PrefixList { prefix, tail } if count <= prefix.len() => Some(Type::prefix_list(
            prefix[count..].to_vec(),
            tail.as_ref().clone(),
        )),
        _ => None,
    }
}

/// Whether every value, or no value, of `ty` passes the type test `pred`, or
/// `None` when that is not known.
fn passes_test(ty: &Type, pred: &PredicateKind) -> Option<bool> {
    let is_list = |ty: &Type| {
        matches!(ty, Type::Tuple(_) | Type::PrefixList { .. })
            || ty.as_list().is_some()
            || ty.as_non_empty().is_some()
    };
    let is_block = |ty: &Type| matches!(ty, Type::Record { .. }) || ty.as_block().is_some();
    match ty {
        Type::Any | Type::Top | Type::Var(..) | Type::Forall(..) | Type::Lam(..) => None,
        // A union or recursive type here is one that `variants_of` left whole.
        Type::Union(_) | Type::Mu(..) => None,
        // Of the applied constructors, only these are known not to stand for
        // something else.
        Type::App(..) if !is_list(ty) && !is_block(ty) => None,
        _ => Some(match pred {
            PredicateKind::Number => matches!(ty, Type::Number),
            PredicateKind::String => matches!(ty, Type::String | Type::LiteralString(_)),
            PredicateKind::Symbol => matches!(ty, Type::Symbol | Type::LiteralSymbol(_)),
            PredicateKind::Bool => matches!(ty, Type::Bool),
            PredicateKind::Null => matches!(ty, Type::Null),
            PredicateKind::NonNull => !matches!(ty, Type::Null),
            PredicateKind::List => is_list(ty),
            PredicateKind::Block => is_block(ty),
            PredicateKind::Nil | PredicateKind::NonNil => return None,
        }),
    }
}

/// The types of a variable of type `current` where the type test `pred` on it
/// holds, and where it does not.
///
/// What is already known is kept: `list?` on a `[number]` leaves `[number]`,
/// not a list of anything. A variant the test says nothing of may be the type
/// tested for, and may equally not be.
fn narrow_by_test(current: &Type, pred: &PredicateKind) -> (Type, Type) {
    let tested = match pred {
        PredicateKind::Number => Type::Number,
        PredicateKind::String => Type::String,
        PredicateKind::Symbol => Type::Symbol,
        PredicateKind::Bool => Type::Bool,
        PredicateKind::Null => Type::Null,
        PredicateKind::List => Type::list(Type::Any),
        PredicateKind::Block => Type::Record {
            fields: Default::default(),
            open: true,
            rows: vec![],
        },
        PredicateKind::NonNull => {
            let (null, other) = narrow_by_test(current, &PredicateKind::Null);
            return (other, null);
        }
        PredicateKind::Nil | PredicateKind::NonNil => return (Type::Any, Type::Any),
    };
    let mut variants = Vec::new();
    variants_of(current, 4, &mut variants);
    let holds = Type::union(variants.iter().filter_map(|v| match passes_test(v, pred) {
        Some(true) => Some(v.clone()),
        Some(false) => None,
        None => Some(tested.clone()),
    }));
    // The test cannot hold of the declared type: go by what it tests for.
    let holds = match holds {
        Type::Never => tested,
        other => other,
    };
    let fails = variants
        .iter()
        .filter(|v| passes_test(v, pred) != Some(true))
        .cloned();
    (holds, Type::union(fails))
}

/// Build a union type from two branch result types.
///
/// Delegates to `Type::union` which deduplicates, absorbs literals into
/// their base types, and normalises singleton unions.
fn make_union_type(a: Type, b: Type) -> Type {
    Type::union([a, b])
}

/// A parsed clause from a `cond` clause list.
enum Clause<'a> {
    /// `condition => result` — a `__CLAUSE(condition, result)` application.
    Case {
        condition: &'a RcExpr,
        result: &'a RcExpr,
    },
    /// Trailing bare expression (the default branch).
    Default(&'a RcExpr),
}

/// Try to extract a static clause list from a `cond(…)` argument.
///
/// Returns `Some(clauses)` when the argument is a list literal (or a small
/// tuple that is equivalent) whose elements are `__CLAUSE(c, r)` applications
/// or a trailing default value.  Returns `None` for runtime-computed lists.
fn extract_clause_list<'a>(
    expr: &'a RcExpr,
    is_clause: &dyn Fn(&RcExpr) -> bool,
) -> Option<Vec<Clause<'a>>> {
    let items = match &*expr.inner {
        Expr::List(_, items) => items,
        _ => return None,
    };

    let mut clauses = Vec::new();
    for (i, item) in items.iter().enumerate() {
        match &*item.inner {
            Expr::App(_, func, args) if args.len() == 2 => {
                if is_clause(func) {
                    clauses.push(Clause::Case {
                        condition: &args[0],
                        result: &args[1],
                    });
                } else {
                    // Non-clause app in non-trailing position — fall back to generic.
                    if i + 1 < items.len() {
                        return None;
                    }
                    clauses.push(Clause::Default(item));
                }
            }
            _ => {
                // Bare expression: OK as trailing default.
                if i + 1 < items.len() {
                    // Non-trailing bare expression makes list unreadable.
                    return None;
                }
                clauses.push(Clause::Default(item));
            }
        }
    }
    Some(clauses)
}

// ── Helpers ─────────────────────────────────────────────────────────────────

/// The warning for a `type:` annotation that does not parse.
pub fn invalid_annotation_message(err: &parse::ParseError) -> String {
    format!("invalid type annotation: {err}")
}

/// Return `true` if `ty` contains a free `Type::Var` whose name matches `name`.
///
/// Used by `resolve_aliases` to detect self-referential aliases and
/// decide whether to wrap the resolved body in `Type::Mu`.
pub fn contains_var_named(ty: &Type, name: &str) -> bool {
    match ty {
        Type::Var(id, _) => id.0 == name,
        Type::App(f, x) => contains_var_named(f, name) || contains_var_named(x, name),
        Type::Con(_) => false,
        Type::Forall(binders, body) => {
            // Binders shadow the name — if any binder matches, it's not free.
            if binders.iter().any(|(b, _)| b.0 == name) {
                false
            } else {
                contains_var_named(body, name)
            }
        }
        Type::Function(a, b) => contains_var_named(a, name) || contains_var_named(b, name),
        Type::Tuple(elems) => elems.iter().any(|e| contains_var_named(e, name)),
        Type::PrefixList { prefix, tail } => {
            prefix.iter().any(|e| contains_var_named(e, name)) || contains_var_named(tail, name)
        }
        Type::Record { fields, .. } => fields.values().any(|fp| contains_var_named(fp.ty(), name)),
        Type::Union(variants) => variants.iter().any(|v| contains_var_named(v, name)),
        // Mu: the binder name `x` is bound, not free — stop if it shadows `name`.
        Type::Mu(x, body) => x.0 != name && contains_var_named(body, name),
        // Lam: the parameter `x` is bound, not free — stop if it shadows `name`.
        Type::Lam(x, body) => x.0 != name && contains_var_named(body, name),
        _ => false,
    }
}

/// Synthesise the type for a primitive literal.
fn synthesise_primitive(prim: &Primitive) -> Type {
    match prim {
        Primitive::Num(_) => Type::Number,
        Primitive::Str(s) => Type::LiteralString(s.clone()),
        Primitive::Sym(name) => Type::LiteralSymbol(name.clone()),
        Primitive::Bool(_) => Type::Bool,
        Primitive::Null => Type::Null,
        // Type-data synthesises as String for now (no distinct type-data type in 0.9)
        Primitive::TypeData(s) => Type::LiteralString(s.clone()),
    }
}

/// Maximum number of elements for which a non-empty list literal synthesises
/// as a `Tuple` (§A6.3).  Beyond this cap the type names only the first items.
const LIST_TUPLE_CAP: usize = 16;

/// Synthesise the type of a list literal from its element types.
///
/// Rules (§A6.3):
/// - `[]` → `List(never)` — definitively empty; `head` on it always warns.
/// - 1..=`LIST_TUPLE_CAP` elements → `Tuple(elem_types)` (preserves positions).
/// - More than `LIST_TUPLE_CAP` elements → a prefix list of the first `LIST_TUPLE_CAP`,
///   whose tail is the deduplicated union of the others.
///
/// Every non-empty result is a subtype of `NonEmpty`, so `head`/`tail` accept it.
fn synthesise_list_literal(mut elem_types: Vec<Type>) -> Type {
    let n = elem_types.len();
    if n == 0 {
        // `[]` is definitively empty — its element type is `Never`.
        // This causes `head([])` to synthesise `Never`, which is not
        // consistent with any concrete annotation → triggers a warning.
        Type::list(Type::Never)
    } else if n <= LIST_TUPLE_CAP {
        // Precise tuple: preserves arity and per-position types.
        Type::Tuple(elem_types)
    } else {
        let rest = Type::union(elem_types.split_off(LIST_TUPLE_CAP));
        Type::prefix_list(elem_types, rest)
    }
}

/// Synthesise a homogeneous list type from a collection of element types.
///
/// Used by paths that produce a `List` without knowing its length
/// (e.g. the result of `map`).  Element types are unioned; an empty
/// collection gives `List(any)`.
/// Extract a string value from a core expression.
///
/// Handles two forms:
/// 1. `Literal(Str(s))` — a plain string literal.
/// 2. `App(JOIN, [List([str…]), sep])` — the desugared form of a eucalypt
///    string with `{{…}}` escapes (e.g. `"{{x: number}} -> number"`).
///    When every list element and the separator are string literals, the join
///    is evaluated at compile time and the result is returned.
pub(crate) fn extract_string_literal(expr: &RcExpr) -> Option<String> {
    // Unwrap any metadata wrapper (e.g. a docstring on a `types:` alias
    // entry) so that `Meta(_, Literal(Str(…)), _)` is treated the same as
    // a bare `Literal(Str(…))`.
    let inner = unwrap_meta(expr);

    // Plain string literal — fast path.
    if let Expr::Literal(_, Primitive::Str(s)) = &*inner.inner {
        return Some(s.clone());
    }

    // Type-data literal (s"...") — accepted as type annotation string.
    if let Expr::Literal(_, Primitive::TypeData(s)) = &*inner.inner {
        return Some(s.clone());
    }

    // JOIN([chunk, …], sep) — produced by the desugarer for interpolated
    // strings.  Evaluate it statically when all chunks are string literals.
    if let Expr::App(_, func, args) = &*inner.inner {
        if let Expr::Intrinsic(_, name) = &*func.inner {
            if name == "JOIN" && args.len() == 2 {
                let sep = extract_plain_str(&args[1])?;
                if let Expr::List(_, items) = &*args[0].inner {
                    let parts: Option<Vec<String>> = items.iter().map(extract_plain_str).collect();
                    return parts.map(|ps| ps.join(&sep));
                }
            }
        }
    }

    None
}

/// Call `f` on the name and value of each entry in the `types:` block of the
/// metadata `meta`, if it has one.
///
/// In source, `types: { Point: "string" }` desugars the inner block to
/// `let Point = "string" in { Point: Point }`; core built directly may hold the
/// strings in the block itself.
pub(super) fn for_each_types_entry(meta: &RcExpr, f: &mut dyn FnMut(&str, &RcExpr)) {
    fn visit(expr: &RcExpr, f: &mut dyn FnMut(&str, &RcExpr)) {
        match &*expr.inner {
            // A `types:` block that computes an entry is wrapped in the earlier
            // units' lets that the entry uses (`RcExpr::merge_in`). What they
            // bind are not aliases.
            Expr::Let(_, scope, LetType::UnitScopeLet) => visit(&scope.body, f),
            // An imported file with metadata of its own, such as a doc string,
            // gives it to the block.
            Expr::Meta(_, e, _) => visit(e, f),
            Expr::Let(_, scope, _) => {
                for b in &scope.pattern {
                    f(&b.name, &b.expr);
                }
                visit(&scope.body, f);
            }
            Expr::Block(_, entries) => {
                for (name, value) in entries.iter() {
                    f(name, value);
                }
            }
            _ => {}
        }
    }
    if let Expr::Block(_, entries) = &*meta.inner {
        if let Some(types) = entries.get("types") {
            visit(types, f);
        }
    }
}

/// Unwrap any `Expr::Meta` wrappers to reach the underlying expression.
fn unwrap_meta(expr: &RcExpr) -> &RcExpr {
    let mut e = expr;
    while let Expr::Meta(_, inner, _) = &*e.inner {
        e = inner;
    }
    e
}

/// Whether `expr` is a string with interpolations in it.
fn is_interpolated(expr: &RcExpr) -> bool {
    matches!(&*unwrap_meta(expr).inner, Expr::App(_, func, _) if is_intrinsic(func, "JOIN"))
}

/// Extract a plain string literal (no interpolation) from a core expression.
fn extract_plain_str(expr: &RcExpr) -> Option<String> {
    if let Expr::Literal(_, Primitive::Str(s)) = &*expr.inner {
        Some(s.clone())
    } else {
        None
    }
}

/// Return `true` when `expr` represents the boolean value `true`.
///
/// Accepts three forms:
/// - `Literal(Bool(true))` — created by `normalise_metadata` for `` ` :key `` shorthands.
/// - A bound/free variable named `"true"` — the desugared form of `{ key: true }` written
///   in source, where eucalypt resolves `true` as the prelude binding.
/// - `Intrinsic("TRUE")` — the inlined form when the prelude blob is active.
pub(crate) fn is_bool_true(expr: &RcExpr) -> bool {
    match &*expr.inner {
        Expr::Literal(_, Primitive::Bool(true)) => true,
        Expr::Var(_, Var::Bound(BoundVar { name: Some(n), .. })) if n == "true" => true,
        Expr::Var(_, Var::Free(n)) if n == "true" => true,
        Expr::Intrinsic(_, n) if n == "TRUE" => true,
        _ => false,
    }
}

/// Return `true` when a binding value's metadata block contains `key: true`.
///
/// Used to detect the lone-keyword shorthand (`` ` :type-def ``, etc.) which
/// `normalise_metadata` expands to `{ key: true }`, as well as the
/// equivalent source form `{ key: true }`.
fn has_true_metadata_key(value: &RcExpr, key: &str) -> bool {
    let meta = match &*value.inner {
        Expr::Meta(_, _, m) => m,
        _ => return false,
    };
    let block = match &*meta.inner {
        Expr::Block(_, b) => b,
        _ => return false,
    };
    block.get(key).is_some_and(is_bool_true)
}

/// Return `true` when `name` looks like a normal (non-operator) identifier.
///
/// Normal identifiers start with an alphabetic character or `_` and contain
/// only alphanumeric characters, `_`, or `-`.  Operator names (e.g. `+`, `<=`)
/// fail this test.
pub(crate) fn is_normal_identifier(name: &str) -> bool {
    let mut chars = name.chars();
    match chars.next() {
        Some(c) if c.is_alphabetic() || c == '_' => {
            chars.all(|c| c.is_alphanumeric() || c == '_' || c == '-')
        }
        _ => false,
    }
}

/// Whether a parameter of type `param` takes an argument of type `arg`, where
/// neither has a type variable left to solve.
///
/// An abstract `m a` (unresolved higher-kinded head, e.g. a derived monad
/// combinator on an identity-like monad) may be any concrete type, so it does
/// not conflict with one, on either side.
fn takes_argument(param: &Type, arg: &Type) -> bool {
    is_arg_subtype(arg, param)
        || match (is_abstract_hkt_app(param), is_abstract_hkt_app(arg)) {
            (true, false) => !matches!(arg, Type::App(_, _)),
            (false, abstract_arg) => abstract_arg,
            (true, true) => false,
        }
}

/// Peel `Function(_, …)` layers to find the final codomain type.
///
/// For `a → b → c` returns `Some(c)`.  For a non-function type returns `None`.
fn final_return_type(ty: Type) -> Option<Type> {
    let mut current = ty;
    let mut is_function = false;
    loop {
        match current {
            Type::Function(_, ret) => {
                current = *ret;
                is_function = true;
            }
            other => {
                return if is_function { Some(other) } else { None };
            }
        }
    }
}

/// Whether a metadata block registers a `result-def` alias: its
/// `result-def:` is a name or `true`.  Only then may the block's `type:`
/// end in `→ _` (eu-7c6er).
fn block_defines_result(block: &BlockMap<RcExpr>) -> bool {
    block
        .get("result-def")
        .is_some_and(|v| extract_string_literal(v).is_some() || is_bool_true(v))
}

/// Whether a binding's metadata asks `result-def` to infer the alias from
/// the body: its `type:` ends in `→ _` (eu-7c6er).
fn annotation_infers_return(meta: &RcExpr) -> bool {
    let Expr::Block(_, block) = &*meta.inner else {
        return false;
    };
    if !block_defines_result(block) {
        return false;
    }
    let Some(type_str) = block.get("type").and_then(extract_string_literal) else {
        return false;
    };
    let type_str = type_str.strip_prefix('!').unwrap_or(&type_str).trim();
    parse::parse_scheme_inferring(type_str).is_ok_and(|(_, _, infers)| infers)
}

/// `ty` with the final return type on its function spine (looking under a
/// `forall`) replaced by `ret`: `a → b → any` becomes `a → b → ret`.  A
/// type with no arrow is returned unchanged.
fn with_final_return(ty: &Type, ret: Type) -> Type {
    match ty {
        Type::Forall(vars, body) => {
            Type::Forall(vars.clone(), Box::new(with_final_return(body, ret)))
        }
        Type::Function(p, r) => match **r {
            Type::Function(_, _) | Type::Forall(_, _) => {
                Type::Function(p.clone(), Box::new(with_final_return(r, ret)))
            }
            _ => Type::Function(p.clone(), Box::new(ret)),
        },
        other => other.clone(),
    }
}

/// The number of arrows on the spine of `ty`: `a → b → c` has two.
fn count_arrows(ty: &Type) -> usize {
    match ty {
        Type::Function(_, r) => 1 + count_arrows(r),
        _ => 0,
    }
}

/// The type left after peeling exactly `n` arrows from `ty`, or `None` when
/// `ty` has fewer than `n` arrows (or `n` is zero).
fn peel_arrows(ty: Type, n: usize) -> Option<Type> {
    if n == 0 {
        return None;
    }
    let mut current = ty;
    for _ in 0..n {
        match current {
            Type::Function(_, ret) => current = *ret,
            _ => return None,
        }
    }
    Some(current)
}

/// Extract the `__type_hint` string and inner value from a `Meta` node.
///
/// Returns `(hint_str, inner)` when `expr` is `Meta(_, inner, {__type_hint: "..."})`,
/// `None` otherwise.  Used by the §A10 monadic bind element-type pre-pass.
fn extract_monad_hint_inner(expr: &RcExpr) -> Option<(String, &RcExpr)> {
    if let Expr::Meta(_, inner, meta) = &*expr.inner {
        if let Expr::Block(_, block) = &*meta.inner {
            if let Some(hint_expr) = block.get("__type_hint") {
                if let Some(hint_str) = extract_string_literal(hint_expr) {
                    return Some((hint_str, inner));
                }
            }
        }
    }
    None
}

/// A tuple or a prefix list as a `List` of the union of its item types, which is
/// what a type constructor `m a` can be; any other type unchanged.
///
/// `[1, 2, 3]`, which synthesises as `(number, number, number)`, is a `[number]`
/// when matched against a monad wrapper type `[a]`.
fn normalise_tuple_to_list(ty: Type) -> Type {
    match &ty {
        Type::Tuple(_) | Type::PrefixList { .. } => {
            ListShape::of(&ty).map_or_else(|| ty.clone(), |list| Type::list(list.item()))
        }
        _ => ty,
    }
}

/// Returns `true` when `ty` carries useful information for type checking.
///
/// `any` and `never` are uninformative:
/// - `any` is the gradual boundary — it suppresses warnings.
/// - `never` represents empty or unreachable code.
fn is_informative(ty: &Type) -> bool {
    !matches!(ty, Type::Any | Type::Never)
}

/// Whether a function of `params` parameters may be a `ty`, as far as `ty` says.
///
/// Only a type known to hold no function rules it out. Constructors such as
/// `Lens` or a monad's may stand for functions.
fn accepts_function(ty: &Type, params: usize) -> bool {
    match ty {
        _ if params == 0 => true,
        Type::Function(_, result) => accepts_function(result, params - 1),
        Type::Union(variants) => variants.iter().any(|v| accepts_function(v, params)),
        Type::Forall(_, body) | Type::Mu(_, body) => accepts_function(body, params),
        Type::Any | Type::Top | Type::Var(_, _) | Type::Con(_) | Type::Lam(_, _) => true,
        Type::App(_, _) => ty.as_list().is_none() && ty.as_block().is_none(),
        _ => false,
    }
}

/// The type of an argument as a parameter of type `param` sees it.
///
/// A small list literal (≤ `LIST_TUPLE_CAP` items) synthesises as a tuple type
/// rather than a list type.  When the parameter expects a constructor
/// application — `[a]`, `IO(a)`, or an HKT variable `m a` — a homogeneous tuple
/// is widened to a list so that calls like `hk-id([1, 2, 3])` do not produce a
/// spurious type mismatch, and a heterogeneous one to `List(union)`, so as not
/// to mask head/tail precision elsewhere.
fn widen_tuple_for(param: &Type, arg: Type) -> Type {
    match param {
        Type::App(_, _) => normalise_tuple_to_list(arg),
        _ => arg,
    }
}

/// The substitution and result of each of the overloads `variants` that takes
/// an argument of type `arg`.
fn overloads_taking(
    variants: &[Type],
    arg: &Type,
    subst: &Substitution,
) -> Vec<(Substitution, Type)> {
    let mut taken = Vec::new();
    for variant in variants {
        let Type::Function(param, result) = variant else {
            continue;
        };
        let param = apply_subst(param, subst);
        let arg = widen_tuple_for(&param, arg.clone());
        let gradual = !is_informative(&arg) || !is_informative(&param);
        let mut trial = subst.clone();
        if !gradual && unify(&param, &arg, &mut trial).is_err() {
            trial = subst.clone();
            if !takes_argument(&param, &arg) {
                continue;
            }
        }
        let result = apply_subst(result, &trial);
        taken.push((trial, result));
    }
    taken
}

/// The parameter types of the overloads in `set`.
fn overload_params(set: &[Type], subst: &Substitution) -> Vec<Type> {
    set.iter()
        .filter_map(|variant| match variant {
            Type::Function(param, _) => Some(apply_subst(param, subst)),
            _ => None,
        })
        .collect()
}

/// The sets of overloads that a function of the union type `variants` may be.
///
/// A union of function types is one set, and a call may use any of them.  When
/// an earlier argument may be of several types, each may leave a set of its own
/// ([`any_result_of`]): the type is then a union of unions, and a call must suit
/// every set.  No annotation has a union directly in another
/// ([`flatten_unions`]).
fn overload_sets(variants: Vec<Type>) -> Vec<Vec<Type>> {
    if !variants.iter().all(|v| matches!(v, Type::Union(_))) {
        return vec![variants];
    }
    variants
        .into_iter()
        .map(|v| match v {
            Type::Union(set) => set,
            other => vec![other],
        })
        .collect()
}

/// The type of a call that may give any of `results`, one for each type that an
/// argument may be of.  Those that are functions still to be applied stay apart,
/// as [`overload_sets`] reads them.
fn any_result_of(results: Vec<Type>) -> Type {
    let mut distinct: Vec<Type> = Vec::new();
    for result in results {
        if !distinct.contains(&result) {
            distinct.push(result);
        }
    }
    let is_function = |ty: &Type| matches!(ty, Type::Function(_, _));
    let is_applicable = |ty: &Type| match ty {
        Type::Union(set) => set.iter().all(is_function),
        _ => is_function(ty),
    };
    if distinct.len() < 2 || !distinct.iter().all(is_applicable) {
        return Type::union(distinct);
    }
    Type::Union(
        distinct
            .into_iter()
            .map(|ty| match ty {
                Type::Union(_) => ty,
                _ => Type::Union(vec![ty]),
            })
            .collect(),
    )
}

/// `ty` with each union written directly in another made part of it, so that
/// `A | B` is one set of overloads when the aliases `A` and `B` are unions too.
fn flatten_unions(mut ty: Type) -> Type {
    fn flatten(ty: &mut Type) {
        ty.for_each_child_mut(&mut flatten);
        if let Type::Union(variants) = ty {
            if variants.iter().any(|v| matches!(v, Type::Union(_))) {
                *variants = std::mem::take(variants)
                    .into_iter()
                    .flat_map(|v| match v {
                        Type::Union(inner) => inner,
                        other => vec![other],
                    })
                    .collect();
            }
        }
    }
    flatten(&mut ty);
    ty
}

/// The type of a call that several overloads accept so far, given the result of
/// each: the overloads that are left when these are functions still to be
/// applied, or else the most specific result. Where no result is a subtype of
/// all the others, nothing says which one the call gives, so it is `any`.
fn overload_result(taken: Vec<(Substitution, Type)>) -> Type {
    let results: Vec<Type> = taken.into_iter().map(|(_, result)| result).collect();
    if results.iter().all(|t| matches!(t, Type::Function(_, _))) {
        return Type::union(results);
    }
    results
        .iter()
        .find(|t| results.iter().all(|other| is_subtype(t, other)))
        .cloned()
        .unwrap_or(Type::Any)
}

/// Returns `true` when `ty` is a partial type — i.e. a union that includes
/// `ExecutionError`.
///
/// Used by `check_against` to warn when a partial result flows into a position
/// annotated with a total type (§B5.3).
fn is_partial_type(ty: &Type) -> bool {
    match ty {
        Type::Union(variants) => variants
            .iter()
            .any(|t| *t == Type::ExecutionError || is_partial_type(t)),
        _ => false,
    }
}

/// `T` for a `T!`, and any other type unchanged.
fn without_failure(ty: Type) -> Type {
    match ty {
        Type::Union(variants) => Type::union(
            variants
                .into_iter()
                .filter(|t| *t != Type::ExecutionError)
                .map(without_failure),
        ),
        other => other,
    }
}

/// The kind of value, in the runtime's words, when `ty` is a type no value of
/// which can be applied to arguments: a scalar primitive, its literal type, or
/// a union of scalars of one kind.  `None` for every other type — blocks
/// (which can be called), lists, functions and the gradual types.
fn never_callable_kind(ty: &Type) -> Option<&'static str> {
    match ty {
        Type::Number => Some("number"),
        Type::String | Type::LiteralString(_) => Some("string"),
        Type::Symbol | Type::LiteralSymbol(_) => Some("symbol"),
        Type::Bool => Some("bool"),
        Type::Null => Some("null"),
        Type::DateTime => Some("datetime"),
        Type::Union(variants) => {
            let mut kinds = variants.iter().map(never_callable_kind);
            let first = kinds.next()??;
            kinds.all(|k| k == Some(first)).then_some(first)
        }
        _ => None,
    }
}

/// What to call a value of type `ty`, when `ty` says what it is and that it is
/// no function. `None` for a union of more than one kind.
fn kind_of_value(ty: &Type) -> Option<&'static str> {
    match ty {
        Type::Null => Some("null"),
        Type::Set => Some("a set"),
        Type::Vec => Some("a vec"),
        Type::Array => Some("an array"),
        Type::Record { .. } => Some("a block"),
        Type::Union(variants) => {
            let mut kinds = variants.iter().map(kind_of_value);
            let first = kinds.next()??;
            kinds.all(|kind| kind == Some(first)).then_some(first)
        }
        _ if ListShape::of(ty).is_some() => Some("a list"),
        _ => match never_callable_kind(ty)? {
            "number" => Some("a number"),
            "string" => Some("a string"),
            "symbol" => Some("a symbol"),
            "bool" => Some("a boolean"),
            "datetime" => Some("a date-time"),
            _ => None,
        },
    }
}

/// `{..}`, the type of every block.
fn any_block() -> Type {
    Type::Record {
        fields: BTreeMap::new(),
        open: true,
        rows: vec![],
    }
}

/// Whether some value of type `ty` may be a block, as far as `ty` says.
///
/// A block may be used as a function from block to block, so a value of such a
/// type may be one.  The failure in a `T!` is no block: it is `T` that says.
fn may_be_block(ty: &Type) -> bool {
    match ty {
        Type::Union(variants) => variants
            .iter()
            .any(|v| *v != Type::ExecutionError && may_be_block(v)),
        Type::Forall(_, body) | Type::Mu(_, body) => may_be_block(body),
        // Unknown, or no value at all.
        Type::Any | Type::Top | Type::Never | Type::ExecutionError => true,
        _ => takes_argument(&any_block(), ty) || takes_argument(ty, &any_block()),
    }
}

/// Whether `ty` is a function type, or a union with one in it.
fn expects_function(ty: &Type) -> bool {
    match ty {
        Type::Function(_, _) => true,
        Type::Union(variants) => variants.iter().any(expects_function),
        _ => false,
    }
}

/// The value of a literal expression, as [`UncallableOperand::literal`]
/// records it.
fn literal_text(expr: &RcExpr) -> Option<String> {
    match &*expr.inner {
        Expr::Literal(_, Primitive::Num(n)) => Some(n.to_string()),
        Expr::Literal(_, Primitive::Str(s)) => Some(s.clone()),
        Expr::Literal(_, Primitive::Sym(s)) => Some(s.clone()),
        Expr::Literal(_, Primitive::Bool(b)) => Some(b.to_string()),
        Expr::Literal(_, Primitive::Null) => Some("null".to_string()),
        _ => None,
    }
}

/// Build the type-mismatch warning message for a single-argument call.
///
/// When `func_name` is available, the message names the function so that the
/// warning is self-contained even without reading the source snippet.
fn build_arg_mismatch_message(func_name: Option<&str>) -> String {
    match func_name {
        Some(name) => format!("type mismatch calling '{name}'"),
        None => "argument type does not match function parameter".to_string(),
    }
}

/// Build the type-mismatch warning message for an overloaded call.
///
/// When `func_name` is available, the message names the function.
fn build_overload_mismatch_message(func_name: Option<&str>) -> String {
    match func_name {
        Some(name) => format!("type mismatch calling '{name}': no matching overload"),
        None => "argument type does not match any overload".to_string(),
    }
}

// ── Constraint discharge helpers ─────────────────────────────────────────────

/// Return `true` if any overload of `op_type` accepts `args` as positional
/// parameters.
///
/// - `Union` types are tried variant-by-variant (any match succeeds).
/// - `Function(p, rest)` checks that `args[0]` is consistent with `p`, then
///   recurses with `args[1..]` and `rest`.
/// - An empty `args` slice is vacuously satisfied by any type.
fn constraint_overload_matches(op_type: &Type, args: &[Type]) -> bool {
    use crate::core::typecheck::subtype::is_consistent;
    match op_type {
        Type::Union(variants) => variants
            .iter()
            .any(|v| constraint_overload_matches(v, args)),
        Type::Function(param, rest) => {
            if args.is_empty() {
                return true;
            }
            if !is_consistent(&args[0], param) {
                return false;
            }
            constraint_overload_matches(rest, &args[1..])
        }
        _ => args.is_empty(),
    }
}

// ── Public entry point ───────────────────────────────────────────────────────

/// Result of running the type checker: warnings and the inferred type environment.
pub struct TypeCheckResult {
    /// Type warnings (mismatches, missing fields, etc.).
    pub warnings: Vec<TypeWarning>,
    /// Flattened type environment mapping binding names to their inferred types.
    pub types: HashMap<String, Type>,
    /// Lambda parameter types inferred during type checking.
    ///
    /// Maps `Smid` (source location of the lambda) → list of
    /// `(param_name, inferred_type)` pairs.  Keyed by Smid to avoid
    /// name collisions between different lambdas with the same param
    /// names.
    pub lambda_params: HashMap<Smid, Vec<(String, Type)>>,
    /// Type alias definitions registered during type checking.
    ///
    /// Maps alias name (e.g. `"Point"`) to its resolved `Type`.  Used
    /// by the LSP hover provider to show the resolved type for alias
    /// references in `type:` annotation strings.
    pub aliases: HashMap<String, Type>,
}

/// Run the type checker over `expr` and return all warnings found,
/// along with the alias map built during checking.
pub fn type_check(expr: &RcExpr) -> (Vec<TypeWarning>, AliasMap) {
    let mut checker = Checker::new();
    checker.check_expr(expr);
    checker.into_warnings_and_aliases()
}

/// Run the type checker over `expr` and return warnings plus the type environment.
pub fn type_check_full(expr: &RcExpr) -> TypeCheckResult {
    let mut checker = Checker::new();
    checker.check_expr(expr);
    checker.into_results()
}

/// Check the prelude expression and capture a `PreludeSummary` for caching.
///
/// The checker's `keep_root_scope` flag is set so that the outermost
/// Let frame is not popped on exit, allowing `extract_prelude_summary`
/// to read the binding type schemes.
///
/// Called once per process to build the prelude cache.
pub fn type_check_for_prelude(expr: &RcExpr) -> (Vec<TypeWarning>, PreludeSummary) {
    let mut checker = Checker::new();
    checker.keep_root_scope = true;
    checker.check_expr(expr);
    let summary = checker.extract_prelude_summary();
    let warnings = checker.into_warnings();
    (warnings, summary)
}

/// What each type string (`s"…"`) in `expr` that uses a type alias stands for,
/// with the aliases in scope where it is written.
///
/// Where `expr` does not hold the prelude, `prelude` has its types, so that an
/// inferred `type-def` or `result-def` alias sees those of prelude functions
/// and operators rather than `any`.
pub fn resolve_type_strings(expr: &RcExpr, prelude: Option<&PreludeSummary>) -> ResolvedTypeData {
    let mut checker = prelude.map_or_else(Checker::new, Checker::with_seed);
    checker.check_expr(expr);
    let mut resolved = ResolvedTypeData::new();
    checker.resolve_type_strings_in(expr, &mut resolved);
    resolved
}

/// Run the type checker over `expr` with pre-cook operator type overloads.
///
/// `operator_overloads` maps operator names (e.g. `"<"`, `">"`) to their
/// annotated `TypeScheme`s, extracted from the raw (pre-cook) expression.
/// The checker consults this map in `discharge_constraint` when the normal
/// scope-stack lookup finds no type (because the operator was unused and so
/// eliminated).
pub fn type_check_with_operator_overloads(
    expr: &RcExpr,
    operator_overloads: HashMap<String, TypeScheme>,
) -> Vec<TypeWarning> {
    let mut checker = Checker::new();
    checker.operator_overloads = operator_overloads;
    checker.check_expr(expr);
    checker.into_warnings()
}

/// Parse a map of operator name → (annotation string, definition `Smid`)
/// into TypeSchemes.
///
/// Strings that fail to parse produce an `invalid type annotation` warning
/// (eu-5q08) instead of being silently skipped; the constraint stays
/// gradual for that operator. Operator annotations are captured from the
/// pre-cook expression (see `UnitInterface::extract_operators_from_expr`)
/// because an unused operator has been eliminated by the time of the check. One
/// that is still there is checked in place, so the caller leaves out the
/// warnings for those.
pub fn parse_operator_overloads(
    raw: &HashMap<String, (String, Smid)>,
) -> (HashMap<String, TypeScheme>, Vec<TypeWarning>) {
    let mut overloads = HashMap::new();
    let mut warnings = Vec::new();
    for (name, (type_str, smid)) in raw {
        match parse::parse_scheme(type_str) {
            Ok((ty, constraints)) => {
                for note in parse::deprecation_notes(type_str) {
                    warnings.push(TypeWarning::new(note).at(*smid));
                }
                let mut scheme = infer_scheme(ty);
                scheme.constraints = constraints;
                overloads.insert(name.clone(), scheme);
            }
            Err(e) => {
                warnings.push(TypeWarning::new(invalid_annotation_message(&e)).at(*smid));
            }
        }
    }
    (overloads, warnings)
}

/// Extract type alias definitions from `expr` without running full type checking.
///
/// Walks all `Meta` nodes and registers any `types:` block entries found,
/// then returns the alias map.  Cheaper than `type_check_full` — intended
/// for use on the pre-pruned expression where aliases may be stripped by
/// dead-code elimination before the full type-check pass.
pub fn extract_aliases(expr: &RcExpr) -> AliasMap {
    let mut checker = Checker::new();
    let mut aliases = AliasMap::new();
    for_each_part(expr, &mut |part| {
        if let Expr::Meta(_, _, meta) = &*part.inner {
            let types = checker.types_of(meta);
            aliases.extend(types.into_iter().map(|(name, _, ty)| (name, ty)));
        }
    });
    aliases
}

impl Checker {
    /// Record what the type strings in `expr` stand for, once it has been
    /// checked.
    ///
    /// The checker does not visit every part of a program, so this walk has
    /// scopes of its own for a let the checker passed over, without the aliases
    /// that would have to be inferred.
    fn resolve_type_strings_in(&mut self, expr: &RcExpr, resolved: &mut ResolvedTypeData) {
        match &*expr.inner {
            Expr::Literal(smid, Primitive::TypeData(text)) => {
                resolved.add(*smid, text, |ty| self.resolve_aliases_in_type(ty));
            }
            Expr::Meta(_, inner, meta) => self.with_types_of(meta, |checker| {
                checker.resolve_type_strings_in(inner, resolved);
                checker.resolve_type_strings_in(meta, resolved);
            }),
            Expr::Let(_, scope, _) => {
                let outer = match self.let_scopes.get(&expr_key(expr)) {
                    Some(&scope) => self.aliases.enter(scope),
                    None => {
                        let outer = self.aliases.enter_new();
                        self.register_annotated_aliases(&scope.pattern);
                        self.aliases.forget_undecided();
                        outer
                    }
                };
                expr.inner
                    .each_child(|e| self.resolve_type_strings_in(e, resolved));
                self.aliases.enter(outer);
            }
            _ => expr
                .inner
                .each_child(|e| self.resolve_type_strings_in(e, resolved)),
        }
    }
}

// ── Tests ────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::core;
    use crate::core::typecheck::types::{FieldPresence, TypeVarId};

    fn num_lit(n: i64) -> RcExpr {
        core::num(Smid::default(), n)
    }

    fn str_lit(s: &str) -> RcExpr {
        core::str(Smid::default(), s)
    }

    fn sym_lit(s: &str) -> RcExpr {
        core::sym(Smid::default(), s)
    }

    fn bool_lit(b: bool) -> RcExpr {
        core::bool_(Smid::default(), b)
    }

    fn null_lit() -> RcExpr {
        core::null(Smid::default())
    }

    fn list(items: Vec<RcExpr>) -> RcExpr {
        RcExpr::from(Expr::List(Smid::default(), items))
    }

    fn meta_with_type(inner: RcExpr, type_str: &str) -> RcExpr {
        let type_val = core::str(Smid::default(), type_str);
        let meta_block = core::block(Smid::default(), [("type".to_string(), type_val)]);
        core::meta(Smid::default(), inner, meta_block)
    }

    fn meta_with_hint(inner: RcExpr, hint_str: &str) -> RcExpr {
        let hint_val = core::str(Smid::default(), hint_str);
        let meta_block = core::block(Smid::default(), [("__type_hint".to_string(), hint_val)]);
        core::meta(Smid::default(), inner, meta_block)
    }

    fn mono(ty: Type) -> TypeScheme {
        TypeScheme::mono(ty)
    }

    // ── Literal synthesis ───────────────────────────────────────────────────

    #[test]
    fn synthesise_number_literal() {
        let mut c = Checker::new();
        assert_eq!(c.synthesise(&num_lit(42)), Type::Number);
    }

    #[test]
    fn synthesise_string_literal() {
        // String literals now synthesise their literal type (LiteralString),
        // not the base String type — consistent with how symbols work.
        let mut c = Checker::new();
        assert_eq!(
            c.synthesise(&str_lit("hello")),
            Type::LiteralString("hello".to_string())
        );
    }

    #[test]
    fn synthesise_symbol_literal() {
        let mut c = Checker::new();
        assert_eq!(
            c.synthesise(&sym_lit("foo")),
            Type::LiteralSymbol("foo".to_string())
        );
    }

    #[test]
    fn synthesise_bool_literal() {
        let mut c = Checker::new();
        assert_eq!(c.synthesise(&bool_lit(true)), Type::Bool);
    }

    #[test]
    fn a_union_with_a_fallible_part_may_fail() {
        for (annotation, partial) in [
            ("number!", true),
            ("number | (string!)", true),
            ("number | string", false),
            ("[number!]", false),
        ] {
            let ty = parse::parse_type(annotation).unwrap();
            assert_eq!(is_partial_type(&ty), partial, "{annotation}");
        }
    }

    #[test]
    fn synthesise_null_literal() {
        let mut c = Checker::new();
        assert_eq!(c.synthesise(&null_lit()), Type::Null);
    }

    // ── List synthesis ──────────────────────────────────────────────────────

    #[test]
    fn empty_list_has_never_element_type() {
        // `[]` synthesises as `List(Never)` — definitively empty.
        // This ensures `head([])` triggers a type warning rather than
        // silently returning `Any`.
        let mut c = Checker::new();
        assert_eq!(c.synthesise(&list(vec![])), Type::list(Type::Never));
    }

    #[test]
    fn small_list_synthesises_as_tuple() {
        let mut c = Checker::new();
        // 2-4 element lists synthesise as tuples (more informative).
        // String literals now synthesise as LiteralString.
        let l2 = list(vec![num_lit(1), str_lit("hello")]);
        assert_eq!(
            c.synthesise(&l2),
            Type::Tuple(vec![Type::Number, Type::LiteralString("hello".to_string())])
        );
        let l3 = list(vec![num_lit(1), num_lit(2), num_lit(3)]);
        assert_eq!(
            c.synthesise(&l3),
            Type::Tuple(vec![Type::Number, Type::Number, Type::Number])
        );
    }

    #[test]
    fn large_list_names_its_first_items() {
        let mut c = Checker::new();
        // 5-element list: within LIST_TUPLE_CAP (16) → Tuple.
        let l5 = list(vec![
            num_lit(1),
            num_lit(2),
            num_lit(3),
            num_lit(4),
            num_lit(5),
        ]);
        assert_eq!(c.synthesise(&l5), Type::Tuple(vec![Type::Number; 5]));

        // >16-element list: beyond cap → the first 16, then the union of the rest.
        let l18: Vec<_> = (0..17).map(num_lit).chain([str_lit("a")]).collect();
        assert_eq!(
            c.synthesise(&list(l18)),
            Type::prefix_list(
                vec![Type::Number; 16],
                Type::Union(vec![Type::Number, Type::LiteralString("a".to_string())])
            )
        );
    }

    // ── Unknown variable is any ──────────────────────────────────────────────

    #[test]
    fn unknown_free_var_is_any() {
        let mut c = Checker::new();
        let var_expr = RcExpr::from(Expr::Var(Smid::default(), Var::Free("unknown".to_string())));
        assert_eq!(c.synthesise(&var_expr), Type::Any);
    }

    // ── Meta annotation ─────────────────────────────────────────────────────

    #[test]
    fn meta_with_type_annotation_returns_annotation_type() {
        let mut c = Checker::new();
        let expr = meta_with_type(num_lit(1), "number");
        assert_eq!(c.synthesise(&expr), Type::Number);
    }

    #[test]
    fn meta_with_wrong_annotation_emits_warning() {
        let mut c = Checker::new();
        let expr = meta_with_type(str_lit("hello"), "number");
        c.synthesise(&expr);
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].expected.as_deref() == Some("number"));
        // String literals now synthesise as LiteralString — display as "\"hello\"".
        assert!(warnings[0].found.as_deref() == Some("\"hello\""));
    }

    #[test]
    fn meta_with_correct_annotation_no_warning() {
        let mut c = Checker::new();
        let expr = meta_with_type(num_lit(42), "number");
        c.synthesise(&expr);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn meta_type_hint_used_as_fallback() {
        let mut c = Checker::new();
        let expr = meta_with_hint(num_lit(1), "number");
        assert_eq!(c.synthesise(&expr), Type::Number);
    }

    /// Regression: synthesise_meta heterogeneous-tuple branch must route
    /// through Type::union (not Type::Union directly) so that a literal
    /// string mixed with the base String type is absorbed to just `string`.
    ///
    /// Before the fix the element type was `LiteralString("a") | string`
    /// (un-normalised).  After the fix Type::union absorbs the literal into
    /// its base type, yielding `string`.
    #[test]
    fn meta_type_hint_heterogeneous_tuple_normalises_union() {
        let mut c = Checker::new();
        // Build [str_lit("a"), x_annotated_string] where the second element
        // is annotated `type: "string"` so it synthesises as base String.
        // The resulting list has tuple type (LiteralString("a"), String).
        let elem_a = str_lit("a");
        let elem_b = meta_with_type(str_lit("b"), "string"); // synthesises String
        let lst = list(vec![elem_a, elem_b]);
        // Wrap in __type_hint to trigger the is_hint code path.
        let expr = meta_with_hint(lst, "[string]");
        // Must be List(String), not List(LiteralString("a") | String).
        assert_eq!(c.synthesise(&expr), Type::list(Type::String));
    }

    #[test]
    fn user_type_annotation_takes_priority_over_hint() {
        let mut c = Checker::new();
        let type_val = core::str(Smid::default(), "string");
        let hint_val = core::str(Smid::default(), "number");
        let meta_block = core::block(
            Smid::default(),
            [
                ("type".to_string(), type_val),
                ("__type_hint".to_string(), hint_val),
            ],
        );
        let expr = core::meta(Smid::default(), str_lit("hello"), meta_block);
        assert_eq!(c.synthesise(&expr), Type::String);
    }

    // ── Application checking ─────────────────────────────────────────────────

    #[test]
    fn app_with_correct_arg_no_warning() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "double".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        c.push_scope(frame);

        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let app = RcExpr::from(Expr::App(Smid::default(), double_var, vec![num_lit(5)]));

        c.synthesise(&app);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn app_with_wrong_arg_type_emits_warning() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "double".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        c.push_scope(frame);

        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let app = RcExpr::from(Expr::App(
            Smid::default(),
            double_var,
            vec![str_lit("oops")],
        ));

        c.synthesise(&app);
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
        assert_eq!(warnings[0].expected.as_deref(), Some("number"));
        // String literal "oops" synthesises as LiteralString.
        assert_eq!(warnings[0].found.as_deref(), Some("\"oops\""));
    }

    #[test]
    fn app_returns_result_type_of_function() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "str_of".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::String),
            )),
        );
        c.push_scope(frame);

        let func_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("str_of".to_string())));
        let app = RcExpr::from(Expr::App(Smid::default(), func_var, vec![num_lit(42)]));

        let result = c.synthesise(&app);
        assert_eq!(result, Type::String);
    }

    #[test]
    fn app_with_any_function_type_no_warning() {
        let mut c = Checker::new();
        let func_var = RcExpr::from(Expr::Var(
            Smid::default(),
            Var::Free("unknown_fn".to_string()),
        ));
        let app = RcExpr::from(Expr::App(Smid::default(), func_var, vec![str_lit("hello")]));

        c.synthesise(&app);
        assert!(c.into_warnings().is_empty());
    }

    // ── Polymorphic application ──────────────────────────────────────────────

    #[test]
    fn poly_identity_applied_to_number_returns_number() {
        let mut c = Checker::new();
        // identity : forall a. a -> a
        let scheme = TypeScheme::poly(
            vec![TypeVarId("a".to_string())],
            Type::Function(
                Box::new(Type::var(TypeVarId("a".to_string()))),
                Box::new(Type::var(TypeVarId("a".to_string()))),
            ),
        );
        let mut frame = HashMap::new();
        frame.insert("identity".to_string(), scheme);
        c.push_scope(frame);

        let id_var = RcExpr::from(Expr::Var(
            Smid::default(),
            Var::Free("identity".to_string()),
        ));
        let app = RcExpr::from(Expr::App(Smid::default(), id_var, vec![num_lit(1)]));

        let result = c.synthesise(&app);
        assert_eq!(result, Type::Number);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn poly_map_applied_correctly_no_warning() {
        let mut c = Checker::new();
        // map : forall a b. (a -> b) -> [a] -> [b]
        let a = TypeVarId("a".to_string());
        let b = TypeVarId("b".to_string());
        let scheme = TypeScheme::poly(
            vec![a.clone(), b.clone()],
            Type::Function(
                Box::new(Type::Function(
                    Box::new(Type::var(a.clone())),
                    Box::new(Type::var(b.clone())),
                )),
                Box::new(Type::Function(
                    Box::new(Type::list(Type::var(a.clone()))),
                    Box::new(Type::list(Type::var(b.clone()))),
                )),
            ),
        );
        let mut frame = HashMap::new();
        frame.insert("map".to_string(), scheme);
        // double : number -> number
        frame.insert(
            "double".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        c.push_scope(frame);

        // map(double, [1, 2, 3])
        let map_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("map".to_string())));
        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let nums = list(vec![num_lit(1), num_lit(2), num_lit(3)]);
        let app = RcExpr::from(Expr::App(Smid::default(), map_var, vec![double_var, nums]));

        let result = c.synthesise(&app);
        assert_eq!(result, Type::list(Type::Number));
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn poly_map_applied_with_wrong_list_type_emits_warning() {
        let mut c = Checker::new();
        // map : forall a b. (a -> b) -> [a] -> [b]
        let a = TypeVarId("a".to_string());
        let b = TypeVarId("b".to_string());
        let scheme = TypeScheme::poly(
            vec![a.clone(), b.clone()],
            Type::Function(
                Box::new(Type::Function(
                    Box::new(Type::var(a.clone())),
                    Box::new(Type::var(b.clone())),
                )),
                Box::new(Type::Function(
                    Box::new(Type::list(Type::var(a.clone()))),
                    Box::new(Type::list(Type::var(b.clone()))),
                )),
            ),
        );
        let mut frame = HashMap::new();
        frame.insert("map".to_string(), scheme);
        // double : number -> number
        frame.insert(
            "double".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        c.push_scope(frame);

        // map(double, ["a", "b"]) — list type mismatch: [number] expected, [string] found
        let map_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("map".to_string())));
        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let strs = list(vec![str_lit("a"), str_lit("b")]);
        let app = RcExpr::from(Expr::App(Smid::default(), map_var, vec![double_var, strs]));

        c.synthesise(&app);
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1, "expected one mismatch warning");
    }

    // ── Overloaded operators (union type) ────────────────────────────────────

    #[test]
    fn union_typed_plus_with_numbers_no_warning() {
        let mut c = Checker::new();
        // + : (number -> number -> number) | (string -> string -> string)
        let plus_type = Type::Union(vec![
            Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Function(
                    Box::new(Type::Number),
                    Box::new(Type::Number),
                )),
            ),
            Type::Function(
                Box::new(Type::String),
                Box::new(Type::Function(
                    Box::new(Type::String),
                    Box::new(Type::String),
                )),
            ),
        ]);
        let mut frame = HashMap::new();
        frame.insert("add".to_string(), mono(plus_type));
        c.push_scope(frame);

        let add_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("add".to_string())));
        let app = RcExpr::from(Expr::App(
            Smid::default(),
            add_var,
            vec![num_lit(1), num_lit(2)],
        ));

        let result = c.synthesise(&app);
        assert_eq!(result, Type::Number);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn union_typed_plus_with_mixed_types_emits_warning() {
        let mut c = Checker::new();
        let plus_type = Type::Union(vec![
            Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Function(
                    Box::new(Type::Number),
                    Box::new(Type::Number),
                )),
            ),
            Type::Function(
                Box::new(Type::String),
                Box::new(Type::Function(
                    Box::new(Type::String),
                    Box::new(Type::String),
                )),
            ),
        ]);
        let mut frame = HashMap::new();
        frame.insert("add".to_string(), mono(plus_type));
        c.push_scope(frame);

        // add(1, "hello") — string arg fails all overloads for the second arg
        // after the first arg selects the number branch
        let add_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("add".to_string())));
        let app = RcExpr::from(Expr::App(
            Smid::default(),
            add_var,
            vec![num_lit(1), str_lit("hello")],
        ));

        c.synthesise(&app);
        let warnings = c.into_warnings();
        assert!(!warnings.is_empty(), "expected a type mismatch warning");
    }

    // ── Let binding ──────────────────────────────────────────────────────────

    #[test]
    fn let_binding_seeds_scope_for_body() {
        let mut c = Checker::new();

        let double_meta = meta_with_type(
            RcExpr::from(Expr::Intrinsic(Smid::default(), "__DOUBLE".to_string())),
            "number -> number",
        );

        let x_ref = RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string())));
        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let app = RcExpr::from(Expr::App(Smid::default(), double_var, vec![x_ref]));

        let let_expr = core::let_(
            Smid::default(),
            vec![
                ("x".to_string(), num_lit(42)),
                ("double".to_string(), double_meta),
            ],
            app,
        );

        let result_type = c.synthesise(&let_expr);
        assert_eq!(result_type, Type::Number);
        assert!(c.into_warnings().is_empty());
    }

    // ── Lambda checking ──────────────────────────────────────────────────────

    #[test]
    fn lambda_checked_against_function_type_no_warning() {
        use crate::core::expr::close_lam_scope;

        let mut c = Checker::new();

        // λ x. x — checked against `number -> number`
        let x_free = RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string())));
        let scope = close_lam_scope(vec!["x".to_string()], x_free);
        let lam = RcExpr::from(Expr::Lam(Smid::default(), false, scope));

        let fn_type = Type::Function(Box::new(Type::Number), Box::new(Type::Number));
        c.check_against(&lam, &fn_type, Smid::default());
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn multi_param_lambda_checked_correctly() {
        use crate::core::expr::close_lam_scope;

        let mut c = Checker::new();

        // λ x y. x — checked against `number -> string -> number`
        // y is bound but unused; body returns x which is number.
        let x_free = RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string())));
        let scope = close_lam_scope(vec!["x".to_string(), "y".to_string()], x_free);
        let lam = RcExpr::from(Expr::Lam(Smid::default(), false, scope));

        let fn_type = Type::Function(
            Box::new(Type::Number),
            Box::new(Type::Function(
                Box::new(Type::String),
                Box::new(Type::Number),
            )),
        );
        c.check_against(&lam, &fn_type, Smid::default());
        assert!(c.into_warnings().is_empty());
    }

    // ── Pipeline / catenation style ──────────────────────────────────────────

    #[test]
    fn catenation_type_flows_left_to_right() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "double".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
        );
        frame.insert(
            "str_of".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::String),
            )),
        );
        c.push_scope(frame);

        let double_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("double".to_string())));
        let str_of_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("str_of".to_string())));

        let inner = RcExpr::from(Expr::App(Smid::default(), double_var, vec![num_lit(42)]));
        let outer = RcExpr::from(Expr::App(Smid::default(), str_of_var, vec![inner]));

        let result = c.synthesise(&outer);
        assert_eq!(result, Type::String);
        assert!(c.into_warnings().is_empty());
    }

    // ── Consistency boundary ─────────────────────────────────────────────────

    #[test]
    fn any_arg_passes_any_function_parameter_without_warning() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "f".to_string(),
            mono(Type::Function(Box::new(Type::Any), Box::new(Type::String))),
        );
        c.push_scope(frame);

        let f_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("f".to_string())));
        let arg = RcExpr::from(Expr::Var(Smid::default(), Var::Free("unknown".to_string())));
        let app = RcExpr::from(Expr::App(Smid::default(), f_var, vec![arg]));

        c.synthesise(&app);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn string_arg_to_number_param_emits_warning() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "f".to_string(),
            mono(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::String),
            )),
        );
        c.push_scope(frame);

        let f_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("f".to_string())));
        let app = RcExpr::from(Expr::App(Smid::default(), f_var, vec![str_lit("wrong")]));

        c.synthesise(&app);
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
    }

    #[test]
    fn type_check_top_level_collects_all_warnings() {
        let (warnings, _aliases) = type_check(&str_lit("hello"));
        assert!(warnings.is_empty(), "plain string literal has no warnings");
    }

    // ── Block synthesis ──────────────────────────────────────────────────────

    #[test]
    fn block_synthesis_includes_annotated_fields() {
        let mut c = Checker::new();
        // { name: "Alice", age: 30 } — both fields have known types
        let fields = vec![
            ("name".to_string(), str_lit("Alice")),
            ("age".to_string(), num_lit(30)),
        ];
        let block = core::block(Smid::default(), fields);
        let ty = c.synthesise(&block);
        assert_eq!(
            ty,
            Type::Record {
                fields: {
                    let mut m = std::collections::BTreeMap::new();
                    m.insert("age".to_string(), FieldPresence::Required(Type::Number));
                    // String literals synthesise as LiteralString.
                    m.insert(
                        "name".to_string(),
                        FieldPresence::Required(Type::LiteralString("Alice".to_string())),
                    );
                    m
                },
                open: true,
                rows: vec![],
            }
        );
    }

    #[test]
    fn block_synthesis_includes_annotated_function_member() {
        let mut c = Checker::new();
        // { greet: (greet_impl : string -> string) }
        let greet_impl = meta_with_type(
            RcExpr::from(Expr::Intrinsic(Smid::default(), "__GREET".to_string())),
            "string -> string",
        );
        let block = core::block(Smid::default(), [("greet".to_string(), greet_impl)]);
        let ty = c.synthesise(&block);
        assert_eq!(
            ty,
            Type::Record {
                fields: {
                    let mut m = std::collections::BTreeMap::new();
                    m.insert(
                        "greet".to_string(),
                        FieldPresence::Required(Type::Function(
                            Box::new(Type::String),
                            Box::new(Type::String),
                        )),
                    );
                    m
                },
                open: true,
                rows: vec![],
            }
        );
    }

    // ── Lookup typing ────────────────────────────────────────────────────────

    fn lookup(obj: RcExpr, field: &str) -> RcExpr {
        RcExpr::from(Expr::Lookup(Smid::default(), obj, field.to_string(), None))
    }

    #[test]
    fn lookup_known_field_returns_field_type() {
        let mut c = Checker::new();
        // Seed scope with `rec : {name: string, age: number, ..}`
        let mut frame = HashMap::new();
        frame.insert(
            "rec".to_string(),
            mono(Type::Record {
                fields: {
                    let mut m = std::collections::BTreeMap::new();
                    m.insert("name".to_string(), FieldPresence::Required(Type::String));
                    m.insert("age".to_string(), FieldPresence::Required(Type::Number));
                    m
                },
                open: true,
                rows: vec![],
            }),
        );
        c.push_scope(frame);

        let rec_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("rec".to_string())));
        let ty = c.synthesise(&lookup(rec_var, "name"));
        assert_eq!(ty, Type::String);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn lookup_unknown_field_on_open_record_returns_any() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "rec".to_string(),
            mono(Type::Record {
                fields: std::collections::BTreeMap::new(),
                open: true,
                rows: vec![],
            }),
        );
        c.push_scope(frame);

        let rec_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("rec".to_string())));
        let ty = c.synthesise(&lookup(rec_var, "missing"));
        assert_eq!(ty, Type::Any);
        // Open record — no warning
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn lookup_unknown_field_on_closed_record_emits_warning() {
        let mut c = Checker::new();
        let mut frame = HashMap::new();
        frame.insert(
            "rec".to_string(),
            mono(Type::Record {
                fields: {
                    let mut m = std::collections::BTreeMap::new();
                    m.insert("x".to_string(), FieldPresence::Required(Type::Number));
                    m
                },
                open: false,
                rows: vec![],
            }),
        );
        c.push_scope(frame);

        let rec_var = RcExpr::from(Expr::Var(Smid::default(), Var::Free("rec".to_string())));
        let ty = c.synthesise(&lookup(rec_var, "missing"));
        assert_eq!(ty, Type::Any);
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].message.contains("'missing'"));
    }

    #[test]
    fn lookup_on_any_returns_any_no_warning() {
        let mut c = Checker::new();
        // Unknown var — type is `any`
        let unknown = RcExpr::from(Expr::Var(Smid::default(), Var::Free("x".to_string())));
        let ty = c.synthesise(&lookup(unknown, "field"));
        assert_eq!(ty, Type::Any);
        assert!(c.into_warnings().is_empty());
    }

    // ── Namespace block typing ───────────────────────────────────────────────

    #[test]
    fn namespace_block_lookup_resolves_function_member() {
        let mut c = Checker::new();
        // Simulate a namespace block like `str` with an annotated `length` member.
        //   { length: (__LEN : string -> number) }
        let length_impl = meta_with_type(
            RcExpr::from(Expr::Intrinsic(Smid::default(), "__LEN".to_string())),
            "string -> number",
        );
        let ns_block = core::block(Smid::default(), [("length".to_string(), length_impl)]);
        // Synthesise the block to get its record type, then look up `length`.
        let ns_type = c.synthesise(&ns_block);

        // Simulate `str.length` — a lookup of `length` on the namespace.
        let result = c.synthesise_lookup(Smid::default(), &ns_type, "length");
        assert_eq!(
            result,
            Type::Function(Box::new(Type::String), Box::new(Type::Number))
        );
        assert!(c.into_warnings().is_empty());
    }

    // ── Type aliases ─────────────────────────────────────────────────────────

    #[test]
    fn type_def_registers_alias() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { type-def: "Point" }
        // origin: { x: 0, y: 0 }
        let type_def_val = core::str(Smid::default(), "Point");
        let meta_block = core::block(Smid::default(), [("type-def".to_string(), type_def_val)]);
        let inner_block = core::block(
            Smid::default(),
            [("x".to_string(), num_lit(0)), ("y".to_string(), num_lit(0))],
        );
        let annotated = core::meta(Smid::default(), inner_block, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("origin".to_string(), annotated)],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("origin".to_string()))),
        );

        c.synthesise(&let_expr);
        // The alias "Point" should now be registered.
        assert!(c.aliases.flatten().contains_key("Point"));
    }

    #[test]
    fn types_block_in_metadata_registers_aliases() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // { types: { MyStr: "string" } }
        // bound to some expression
        let alias_type_str = core::str(Smid::default(), "string");
        let types_inner = core::block(Smid::default(), [("MyStr".to_string(), alias_type_str)]);
        let meta_block = core::block(Smid::default(), [("types".to_string(), types_inner)]);
        let meta_expr = core::meta(Smid::default(), num_lit(0), meta_block);

        c.synthesise(&meta_expr);
        assert!(c.aliases.flatten().contains_key("MyStr"));
        assert_eq!(c.aliases.flatten().get("MyStr"), Some(&Type::String));
    }

    #[test]
    fn alias_resolved_in_type_annotation() {
        use crate::core::expr::core;

        let mut c = Checker::new();
        // Register alias manually.
        c.aliases = AliasScopes::new(&HashMap::from([("Num".to_string(), Type::Number)]));

        // Annotation `"Num"` should resolve to `number`.
        let type_val = core::str(Smid::default(), "Num");
        let meta_block = core::block(Smid::default(), [("type".to_string(), type_val)]);
        let annotated = core::meta(Smid::default(), num_lit(42), meta_block);

        let ty = c.synthesise(&annotated);
        // Alias "Num" → number, erased type vars don't change it.
        assert_eq!(ty, Type::Number);
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn type_def_true_registers_alias_from_binding_name() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` :type-def  (normalised to { type-def: true })
        // Person: { name: "Alice" }
        let meta_block = core::block(
            Smid::default(),
            [("type-def".to_string(), core::bool_(Smid::default(), true))],
        );
        let inner_block = core::block(
            Smid::default(),
            [("name".to_string(), core::str(Smid::default(), "Alice"))],
        );
        let annotated = core::meta(Smid::default(), inner_block, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("Person".to_string(), annotated)],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("Person".to_string()))),
        );

        c.synthesise(&let_expr);
        // Alias "Person" should be registered (binding name used as alias name).
        assert!(c.aliases.flatten().contains_key("Person"));
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn type_def_true_on_operator_emits_warning() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { type-def: true } on operator binding "+"
        let meta_block = core::block(
            Smid::default(),
            [("type-def".to_string(), core::bool_(Smid::default(), true))],
        );
        let inner = core::str(Smid::default(), "placeholder");
        let annotated = core::meta(Smid::default(), inner, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("+".to_string(), annotated)],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("+".to_string()))),
        );

        c.synthesise(&let_expr);
        // No alias registered for operator binding.
        assert!(!c.aliases.flatten().contains_key("+"));
        // A warning should have been emitted.
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].message.contains("type-def: true"));
    }

    #[test]
    fn result_def_registers_return_type_alias() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { result-def: "Thing", type: "string → {name: string}" }
        // make-thing(name): <impl>
        let type_val = core::str(Smid::default(), "string → {name: string}");
        let meta_block = core::block(
            Smid::default(),
            [
                (
                    "result-def".to_string(),
                    core::str(Smid::default(), "Thing"),
                ),
                ("type".to_string(), type_val),
            ],
        );
        // Use a free variable as the impl — synthesises to Any, consistent with
        // any annotation, so no spurious type-mismatch warning.
        let inner = RcExpr::from(Expr::Var(Smid::default(), Var::Free("_impl".to_string())));
        let annotated = core::meta(Smid::default(), inner, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("make-thing".to_string(), annotated)],
            RcExpr::from(Expr::Var(
                Smid::default(),
                Var::Free("make-thing".to_string()),
            )),
        );

        c.synthesise(&let_expr);
        // Alias "Thing" should map to the return type {name: string}.
        assert!(c.aliases.flatten().contains_key("Thing"));
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn result_def_true_uses_binding_name() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { result-def: true, type: "string → {name: string}" }
        // Thing(name): <impl>
        let type_val = core::str(Smid::default(), "string → {name: string}");
        let meta_block = core::block(
            Smid::default(),
            [
                ("result-def".to_string(), core::bool_(Smid::default(), true)),
                ("type".to_string(), type_val),
            ],
        );
        // Use a free variable as the impl — synthesises to Any, consistent with
        // any annotation, so no spurious type-mismatch warning.
        let inner = RcExpr::from(Expr::Var(Smid::default(), Var::Free("_impl".to_string())));
        let annotated = core::meta(Smid::default(), inner, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("Thing".to_string(), annotated)],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("Thing".to_string()))),
        );

        c.synthesise(&let_expr);
        // Alias "Thing" registered using binding name.
        assert!(c.aliases.flatten().contains_key("Thing"));
        assert!(c.into_warnings().is_empty());
    }

    #[test]
    fn result_def_on_non_function_emits_warning() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { result-def: true }
        // count: 42
        let meta_block = core::block(
            Smid::default(),
            [("result-def".to_string(), core::bool_(Smid::default(), true))],
        );
        let inner = num_lit(42);
        let annotated = core::meta(Smid::default(), inner, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("count".to_string(), annotated)],
            RcExpr::from(Expr::Var(Smid::default(), Var::Free("count".to_string()))),
        );

        c.synthesise(&let_expr);
        // No alias registered.
        assert!(!c.aliases.flatten().contains_key("count"));
        // Warning about non-function binding.
        let warnings = c.into_warnings();
        assert_eq!(warnings.len(), 1);
        assert!(warnings[0].message.contains("result-def"));
    }

    #[test]
    fn both_type_def_and_result_def_register_two_aliases() {
        use crate::core::expr::core;

        let mut c = Checker::new();

        // ` { type-def: "MakeThing", result-def: "Thing", type: "string → {name: string}" }
        // make-thing(name): <impl>
        let type_val = core::str(Smid::default(), "string → {name: string}");
        let meta_block = core::block(
            Smid::default(),
            [
                (
                    "type-def".to_string(),
                    core::str(Smid::default(), "MakeThing"),
                ),
                (
                    "result-def".to_string(),
                    core::str(Smid::default(), "Thing"),
                ),
                ("type".to_string(), type_val),
            ],
        );
        // Use a free variable as the impl — synthesises to Any, consistent with
        // any annotation, so no spurious type-mismatch warning.
        let inner = RcExpr::from(Expr::Var(Smid::default(), Var::Free("_impl".to_string())));
        let annotated = core::meta(Smid::default(), inner, meta_block);

        let let_expr = core::let_(
            Smid::default(),
            vec![("make-thing".to_string(), annotated)],
            RcExpr::from(Expr::Var(
                Smid::default(),
                Var::Free("make-thing".to_string()),
            )),
        );

        c.synthesise(&let_expr);
        // Both aliases registered.
        assert!(c.aliases.flatten().contains_key("MakeThing"));
        assert!(c.aliases.flatten().contains_key("Thing"));
        assert!(c.into_warnings().is_empty());
    }

    // ── Bound variable scope resolution ──────────────────────────────────────

    #[test]
    fn bound_var_resolves_to_correct_scope_when_shadowed() {
        // Simulates the arr.map scenario: outer scope has `map: (a→b)→[a]→[b]`,
        // inner scope shadows it with `map: (number→number)→array→array`.
        // A BoundVar at scope 1 (outer) should get the outer type, not the
        // inner shadow.
        let mut c = Checker::new();

        // Outer scope: list map
        let list_map_type = Type::Function(
            Box::new(Type::Function(
                Box::new(Type::var(TypeVarId("a".into()))),
                Box::new(Type::var(TypeVarId("b".into()))),
            )),
            Box::new(Type::Function(
                Box::new(Type::list(Type::var(TypeVarId("a".into())))),
                Box::new(Type::list(Type::var(TypeVarId("b".into())))),
            )),
        );
        let mut outer = HashMap::new();
        outer.insert("map".to_string(), TypeScheme::mono(list_map_type.clone()));
        c.push_scope(outer);

        // Inner scope: arr.map (narrower type)
        let arr_map_type = Type::Function(
            Box::new(Type::Function(
                Box::new(Type::Number),
                Box::new(Type::Number),
            )),
            Box::new(Type::Function(Box::new(Type::Array), Box::new(Type::Array))),
        );
        let mut inner = HashMap::new();
        inner.insert("map".to_string(), TypeScheme::mono(arr_map_type.clone()));
        c.push_scope(inner);

        // BoundVar at scope 0 (inner) → arr.map type
        let bv_inner = BoundVar {
            scope: 0,
            binder: 0,
            name: Some("map".to_string()),
        };
        let inner_result = c.lookup_bound(&bv_inner);
        assert_eq!(
            inner_result, arr_map_type,
            "scope 0 should resolve to inner (arr.map)"
        );

        // BoundVar at scope 1 (outer) → list map type
        let bv_outer = BoundVar {
            scope: 1,
            binder: 0,
            name: Some("map".to_string()),
        };
        let outer_result = c.lookup_bound(&bv_outer);
        assert_eq!(
            outer_result, list_map_type,
            "scope 1 should resolve to outer (list map)"
        );

        // Name-based lookup would find the inner shadow — verify they differ.
        let name_result = c.lookup_name("map");
        assert_eq!(name_result, arr_map_type, "name lookup finds innermost");
        assert_ne!(
            name_result, list_map_type,
            "name lookup does NOT find outer — this is the bug that lookup_bound fixes"
        );
    }

    #[test]
    fn bound_var_beyond_stack_falls_back_to_name_lookup() {
        // BoundVar referencing a scope outside the checker's stack (e.g. prelude
        // globals) should fall back to name-based lookup.
        let mut c = Checker::new();

        let mut frame = HashMap::new();
        frame.insert("x".to_string(), mono(Type::Number));
        c.push_scope(frame);

        // scope 5 is well beyond the stack (depth 1)
        let bv = BoundVar {
            scope: 5,
            binder: 0,
            name: Some("x".to_string()),
        };
        // Falls back to name lookup, which finds "x" in the single frame.
        let result = c.lookup_bound(&bv);
        assert_eq!(result, Type::Number);
    }

    // ── §A10: Monadic bound-variable element-type hints ──────────────────────

    /// Helper: make `App(Name("bind"), [Meta(inner, {__type_hint: hint}), Lam(x, body)])`
    /// which is the shape produced by `desugar_monadic_block`.
    fn monadic_bind_app(hint: &str, inner: RcExpr, lam_body: RcExpr) -> RcExpr {
        use crate::core::expr::core;
        let hint_val = core::str(Smid::default(), hint);
        let meta_block = core::block(Smid::default(), [("__type_hint".to_string(), hint_val)]);
        let value = core::meta(Smid::default(), inner, meta_block);
        let lam = RcExpr::from(Expr::Lam(
            Smid::default(),
            false,
            crate::core::expr::LamScope {
                pattern: vec!["x".to_string()],
                body: lam_body,
            },
        ));
        let bind_fn = RcExpr::from(Expr::Name(Smid::default(), "bind".to_string()));
        RcExpr::from(Expr::App(Smid::default(), bind_fn, vec![value, lam]))
    }

    #[test]
    fn a10_infer_elem_type_from_list_hint() {
        // `infer_elem_type_from_hint_str("[a]", List(number))` → `Some(number)`.
        let mut c = Checker::new();
        let val_type = Type::list(Type::Number);
        let result = c.infer_elem_type_from_hint_str("[a]", &val_type);
        assert_eq!(result, Some(Type::Number));
    }

    #[test]
    fn a10_infer_elem_type_from_io_hint() {
        // `infer_elem_type_from_hint_str("IO(a)", IO(string))` → `Some(string)`.
        let mut c = Checker::new();
        let val_type = Type::io(Type::String);
        let result = c.infer_elem_type_from_hint_str("IO(a)", &val_type);
        assert_eq!(result, Some(Type::String));
    }

    #[test]
    fn a10_infer_elem_type_no_match() {
        // Hint wrapper does not match concrete type → `None`.
        let mut c = Checker::new();
        // Hint says "[a]" (list) but val_type is number — unification fails.
        let result = c.infer_elem_type_from_hint_str("[a]", &Type::Number);
        assert_eq!(result, None);
    }

    #[test]
    fn a10_normalise_homogeneous_tuple_to_list() {
        // `[1, 2, 3]` synthesises as `Tuple([number, number, number])`.
        // `normalise_tuple_to_list` should give `List(number)`.
        let tuple = Type::Tuple(vec![Type::Number, Type::Number, Type::Number]);
        assert_eq!(normalise_tuple_to_list(tuple), Type::list(Type::Number));
    }

    #[test]
    fn a10_normalise_non_tuple_unchanged() {
        // Non-tuple types pass through unchanged.
        assert_eq!(
            normalise_tuple_to_list(Type::list(Type::Number)),
            Type::list(Type::Number)
        );
        assert_eq!(normalise_tuple_to_list(Type::Number), Type::Number);
    }

    // ── Prefix-list projection (§5.1) ────────────────────────────────────────

    #[test]
    fn prefix_list_head_is_first_prefix_element() {
        let pl = Type::prefix_list(vec![Type::Symbol, Type::Number], Type::String);
        assert_eq!(
            apply_head_tail_to_tuple(SpecialFn::Head, &pl),
            Some(Type::Symbol)
        );
    }

    #[test]
    fn prefix_list_tail_drops_first_prefix_element() {
        // tail([symbol, number, string…]) → [number, string…]
        let pl = Type::prefix_list(vec![Type::Symbol, Type::Number], Type::String);
        assert_eq!(
            apply_head_tail_to_tuple(SpecialFn::Tail, &pl),
            Some(Type::prefix_list(vec![Type::Number], Type::String))
        );
    }

    #[test]
    fn prefix_list_tail_of_single_prefix_normalises_to_list() {
        // tail([symbol, string…]) → [string] (residual prefix empty → List).
        let pl = Type::prefix_list(vec![Type::Symbol], Type::String);
        assert_eq!(
            apply_head_tail_to_tuple(SpecialFn::Tail, &pl),
            Some(Type::list(Type::String))
        );
    }

    #[test]
    fn prefix_list_projection_sees_through_mu() {
        // A recursive alias (`Element`) is Mu-wrapped; projection unfolds it.
        let inner = Type::prefix_list(
            vec![Type::Symbol, Type::Number],
            Type::union([Type::String, Type::var(TypeVarId("Element".to_string()))]),
        );
        let mu = Type::Mu(TypeVarId("Element".to_string()), Box::new(inner));
        assert_eq!(
            apply_head_tail_to_tuple(SpecialFn::Head, &mu),
            Some(Type::Symbol)
        );
    }

    #[test]
    fn a10_monadic_bind_lambda_params_recorded() {
        // The A10 pre-pass should record `x: number` in `lambda_params` when
        // the monadic bind pattern is `App(bind, [Meta([1,2,3], {__type_hint: "[a]"}), Lam(x, body)])`.
        let mut c = Checker::new();
        // Use `num_lit(0)` as the body — its synthesis doesn't affect param recording.
        let inner = list(vec![num_lit(1), num_lit(2), num_lit(3)]);
        let app = monadic_bind_app("[a]", inner, num_lit(0));
        c.synthesise(&app);

        // The lambda's Smid is Smid::default() (from our helper).
        let lam_smid = Smid::default();
        let params = c.lambda_params.get(&lam_smid);
        assert!(
            params.is_some(),
            "lambda_params should be recorded for the monadic lambda"
        );
        let params = params.unwrap();
        assert_eq!(params.len(), 1);
        assert_eq!(params[0].0, "x");
        assert_eq!(params[0].1, Type::Number, "x should be inferred as number");
    }

    #[test]
    fn contains_var_named_in_nonempty() {
        // NonEmpty(X) should detect X as a free variable.
        let ty = Type::non_empty(Type::var(TypeVarId("X".to_string())));
        assert!(contains_var_named(&ty, "X"));
        assert!(!contains_var_named(&ty, "Y"));
    }

    #[test]
    fn a10_extract_monad_hint_inner_basic() {
        // `extract_monad_hint_inner(Meta(num, {__type_hint: "[a]"}))` → `Some(("[a]", num))`.
        let meta_expr = {
            let hint_val = core::str(Smid::default(), "[a]");
            let meta_block = core::block(Smid::default(), [("__type_hint".to_string(), hint_val)]);
            core::meta(Smid::default(), num_lit(42), meta_block)
        };
        let result = extract_monad_hint_inner(&meta_expr);
        assert!(result.is_some(), "should extract hint from Meta node");
        let (hint, _inner) = result.unwrap();
        assert_eq!(hint, "[a]");
    }

    // ── Monad constructor resolution (eu-oaz72.183, eu-oaz72.171) ───────────

    /// A binding value carrying `monad: "<wrapper>"` metadata.
    fn with_monad_meta(wrapper: &str) -> RcExpr {
        let meta = core::block(Smid::default(), [("monad".to_string(), str_lit(wrapper))]);
        RcExpr::from(Expr::Meta(Smid::default(), num_lit(0), meta))
    }

    /// `{f: m number, g: n number}` for the given higher-kinded variables.
    fn record_of_hk_apps(vars: &[&str]) -> Type {
        let fields = vars
            .iter()
            .enumerate()
            .map(|(i, v)| {
                let app = Type::App(
                    Box::new(Type::hk_var(TypeVarId(v.to_string()), Kind::star_to_star())),
                    Box::new(Type::Number),
                );
                (format!("f{i}"), FieldPresence::Required(app))
            })
            .collect();
        Type::Record {
            fields,
            open: false,
            rows: vec![],
        }
    }

    fn field(ty: &Type, name: &str) -> Type {
        match ty {
            Type::Record { fields, .. } => fields[name].ty().clone(),
            other => panic!("expected a record, got {other:?}"),
        }
    }

    #[test]
    fn monad_metadata_resolves_single_constructor() {
        let mut c = Checker::new();
        let ty = c.resolve_monad_constructors(&with_monad_meta("[a]"), record_of_hk_apps(&["m"]));
        assert_eq!(field(&ty, "f0"), Type::list(Type::Number));
    }

    #[test]
    fn monad_metadata_other_vars_become_any() {
        let mut c = Checker::new();
        let value = with_monad_meta("stream → {value: a, rest: stream}");
        let ty = c.resolve_monad_constructors(&value, record_of_hk_apps(&["m"]));
        let mut fields = BTreeMap::new();
        fields.insert("value".to_string(), FieldPresence::Required(Type::Number));
        fields.insert("rest".to_string(), FieldPresence::Required(Type::Any));
        let expected = Type::Function(
            Box::new(Type::Any),
            Box::new(Type::Record {
                fields,
                open: false,
                rows: vec![],
            }),
        );
        assert_eq!(field(&ty, "f0"), expected);
    }

    #[test]
    fn monad_metadata_ignored_when_several_constructors_escape() {
        // One wrapper cannot describe two monads: both become gradual.
        let mut c = Checker::new();
        let ty =
            c.resolve_monad_constructors(&with_monad_meta("[a]"), record_of_hk_apps(&["m", "n"]));
        assert_eq!(field(&ty, "f0"), Type::Any);
        assert_eq!(field(&ty, "f1"), Type::Any);
    }

    #[test]
    fn monad_without_wrapper_is_gradual() {
        let mut c = Checker::new();
        let ty = c.resolve_monad_constructors(&num_lit(0), record_of_hk_apps(&["m"]));
        assert_eq!(field(&ty, "f0"), Type::Any);
    }

    #[test]
    fn non_record_binding_keeps_its_constructor_variables() {
        let mut c = Checker::new();
        let app = Type::App(
            Box::new(Type::hk_var(
                TypeVarId("m".to_string()),
                Kind::star_to_star(),
            )),
            Box::new(Type::Number),
        );
        let fun = Type::Function(Box::new(app.clone()), Box::new(app));
        let ty = c.resolve_monad_constructors(&with_monad_meta("[a]"), fun.clone());
        assert_eq!(ty, fun);
    }

    #[test]
    fn monad_metadata_without_element_variable_is_gradual() {
        // Two free variables, neither `a`: no element, so `m` stays gradual
        // rather than becoming a constant functor.
        let mut c = Checker::new();
        let ty = c.resolve_monad_constructors(
            &with_monad_meta("s → {value: t, rest: s}"),
            record_of_hk_apps(&["m"]),
        );
        assert_eq!(field(&ty, "f0"), Type::Any);
    }

    // ── Stale shapes of popped frames (eu-oaz72.204) ────────────────────────

    /// A brancher bound in a nested let of the prelude is not published as a
    /// top-level brancher in the prelude summary.
    #[test]
    fn prelude_summary_omits_nested_let_branchers() {
        let smid = Smid::default();
        let nested = core::let_(
            smid,
            vec![("local-if".to_string(), core::bif(smid, "IF"))],
            core::var(smid, "local-if".to_string()),
        );
        let root = core::let_(
            smid,
            vec![
                ("top-if".to_string(), core::bif(smid, "IF")),
                ("helper".to_string(), nested),
            ],
            core::var(smid, "helper".to_string()),
        );
        let (_, summary) = type_check_for_prelude(&root);
        assert!(summary.branch_shapes.contains_key("top-if"));
        assert!(
            !summary.branch_shapes.contains_key("local-if"),
            "nested-let brancher leaked into the prelude summary"
        );
    }
}
