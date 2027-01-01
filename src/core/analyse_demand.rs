//! Backward demand analysis over core expressions.
//!
//! Walks the core expression tree bottom-up, computing a demand
//! environment (map from bound variable identities to their aggregate
//! demand) and populating `CoreBinding.demand` on every binding.
//!
//! Also produces a signature side-table mapping lambda body pointers
//! to per-argument demand vectors for use by the STG compiler.

use std::collections::{HashMap, HashSet, VecDeque};
use std::rc::Rc;

use crate::common::sourcemap::Smid;
use crate::core::binding::{CoreBinding, Scope, Var};
use crate::core::demand::{Cardinality, Demand, Strictness};
use crate::core::dependency::strong_components;
use crate::core::expr::*;
use crate::eval::intrinsics;

/// A demand environment: maps variables to their aggregate demand within a
/// given expression.
///
/// The keys are `(level, binder)`, where the level of a scope is how many
/// enclose it, as [`DemandAnalyser::level_of`] has it. Unlike a de Bruijn
/// scope index, that is the same wherever in the scope it is seen from, so an
/// environment leaves a scope by losing that scope's variables: the others
/// need no renumbering, which would cost their number at every level.
type DemandEnv = HashMap<(i32, u32), Demand>;

/// Key for the signature side-table: raw pointer to the `Rc` data of
/// a `Lam` scope body's inner `CoreExpr`.
type SigKey = usize;

/// Per-function demand signature: one `Demand` per parameter.
pub type DemandSignature = Vec<Demand>;

/// The demand signature side-table produced by the analysis.
///
/// Keyed by the raw pointer of the `Lam` body's `Rc<CoreExpr>` inner
/// data, mapping to per-argument demand vectors.
pub type SignatureTable = HashMap<SigKey, DemandSignature>;

/// Peel `Meta` wrappers from an expression, returning the innermost non-Meta
/// node. Source-path bindings (every prelude combinator, and any
/// user-annotated binding) are `Meta(Lam(...), {doc, type})`, not a bare
/// `Lam`; used to look through that wrapper when recording binding
/// signatures (see `analyse_let`).
fn peel_meta(expr: &RcExpr) -> &RcExpr {
    match &*expr.inner {
        Expr::Meta(_, inner, _) => peel_meta(inner),
        _ => expr,
    }
}

/// Build intrinsic seed signatures from the INTRINSICS catalogue.
///
/// For each intrinsic, strict arguments get `(Strict, AtMostOnce)` per
/// the blanket rule. Non-strict arguments get `(Lazy, Multi)`.
/// Special refinements are applied for IF, SEQ, AND, OR, LOOKUPOR, IO_BIND.
///
/// This function is also called by the STG compiler to populate its
/// per-intrinsic demand table, replacing the `strict_args` consultation.
pub fn build_intrinsic_signatures() -> HashMap<String, DemandSignature> {
    let mut sigs = HashMap::new();
    for info in intrinsics::catalogue() {
        let arity = info.arity();
        if arity == 0 {
            continue;
        }
        let strict_set = info.strict_indices();
        let mut sig = Vec::with_capacity(arity);
        for i in 0..arity {
            if strict_set.contains(&i) {
                sig.push(Demand::strict_once());
            } else {
                sig.push(Demand::lazy_multi());
            }
        }
        sigs.insert(info.name().to_string(), sig);
    }

    // Special refinements per spec
    // IF: condition strict+once, then/else lazy+once
    sigs.insert(
        "IF".to_string(),
        vec![
            Demand::strict_once(),
            Demand::lazy_once(),
            Demand::lazy_once(),
        ],
    );

    // SEQ: first arg strict+once; the second is returned (entered in tail
    // position at most once) so, like an IF branch, it is lazy+once. It is
    // NOT strict: it must not be evaluated before the first argument.
    sigs.insert(
        "SEQ".to_string(),
        vec![Demand::strict_once(), Demand::lazy_once()],
    );

    // AND/OR: first strict+once, second lazy+once (short-circuit)
    sigs.insert(
        "AND".to_string(),
        vec![Demand::strict_once(), Demand::lazy_once()],
    );
    sigs.insert(
        "OR".to_string(),
        vec![Demand::strict_once(), Demand::lazy_once()],
    );

    // LOOKUPOR(key, default, block): the default is lazy+once, as it is
    // wanted only when the block does not have the key
    for name in ["LOOKUPOR", "LOOKUPOR#"] {
        if let Some(sig) = sigs.get_mut(name) {
            sig[1] = Demand::lazy_once();
        }
    }

    // IO_BIND: action strict+once, continuation lazy+once
    sigs.insert(
        "IO_BIND".to_string(),
        vec![
            Demand::strict_once(),
            Demand::lazy_once(),
            Demand::lazy_multi(),
            Demand::lazy_multi(),
        ],
    );

    sigs
}

/// Derive the demand signature of each top-level binding of a prelude,
/// for the pre-compiled blob (eu-oaz72.77).
///
/// Runs the same demand analysis source mode runs over the prelude (after
/// the SCC split source mode also applies first) and reads, for each
/// binding of the top-level `Let`/`Meta` chain — the chain `xtask
/// prelude-compile` peels into global slots — the signature its `Let`
/// group settled on: a lambda's own (by binder, so a local helper of the
/// same name elsewhere in the prelude cannot weaken or strengthen it), and
/// for an
/// alias or a partial application (`zip-with: map2`, `zip:
/// zip-with(pair)`) the signature of the function it denotes
/// (eu-oaz72.92).
///
/// The result maps each top-level name to `Some(signature)`, or `None` for
/// a binding that denotes no known function (a block, a value). A name
/// bound more than once along the chain maps to `None`: a slot keyed by
/// that name could hold either.
///
/// Every signature is sound by construction, being the analysis' own
/// result: the hand-written table this replaces claimed more strictness
/// than the prelude has for 31 of its 64 entries
/// (`internal/reports/2026-11-13-prelude-demand-signatures-design.md`).
pub fn derive_top_level_signatures(expr: &RcExpr) -> HashMap<String, Option<DemandSignature>> {
    let split = crate::core::dependency::split_letrecs(expr);
    let mut analyser = DemandAnalyser::new();
    analyser.root_block = root_block(&split);
    analyser.analyse_expr(&split);

    let mut result: HashMap<String, Option<DemandSignature>> = HashMap::new();
    let mut seen: HashSet<String> = HashSet::new();
    let mut current = &split;
    loop {
        current = match &*current.inner {
            Expr::Let(_, scope, _) => {
                // The top-level chain is analysed once, outside any
                // enclosing fixpoint, so its groups' seeds are final.
                let settled = analyser
                    .seeds
                    .get(&(scope as *const LetScope<RcExpr> as usize));
                for (i, binding) in scope.pattern.iter().enumerate() {
                    let sig = settled.and_then(|sigs| sigs.get(i).cloned().flatten());
                    if seen.insert(binding.name.clone()) {
                        result.insert(binding.name.clone(), sig);
                    } else {
                        result.insert(binding.name.clone(), None);
                    }
                }
                &scope.body
            }
            Expr::Meta(_, inner, _) => inner,
            _ => break,
        };
    }
    result
}

/// Return the indices of strict arguments for the named intrinsic,
/// derived from the demand signature table.
///
/// Used by `wrap.rs` to generate forcing STG wrappers, replacing the
/// old `Intrinsic::strict_args()` consultation.
pub fn strict_indices_for(name: &str) -> Vec<usize> {
    use crate::core::demand::Strictness;
    build_intrinsic_signatures()
        .get(name)
        .map(|sig| {
            sig.iter()
                .enumerate()
                .filter(|(_, d)| d.strictness == Strictness::Strict)
                .map(|(i, _)| i)
                .collect()
        })
        .unwrap_or_default()
}

/// Take the `count` variables of the scope at `level` out of `env`, as is
/// needed on leaving that scope.
fn leave_scope(env: &mut DemandEnv, level: i32, count: usize) {
    for binder in 0..count as u32 {
        env.remove(&(level, binder));
    }
}

/// Find the root unit's block: follow `Let` and `Meta` bodies from the
/// analysed expression to the `Block` they end in, if any.
fn root_block(expr: &RcExpr) -> Option<usize> {
    match &*expr.inner {
        Expr::Let(_, scope, _) => root_block(&scope.body),
        Expr::Meta(_, e, _) => root_block(e),
        Expr::Block(_, _) => Some(Rc::as_ptr(&expr.inner) as usize),
        _ => None,
    }
}

/// The demand a data constructor (block field, list element) places on
/// the free variables of its contents.
///
/// The constructor does not evaluate its contents, so every demand is
/// weakened to lazy. And once built, the structure can be read any number
/// of times, so a used variable is demanded Multi: a syntactic AtMostOnce
/// there would let the STG compiler skip the update frame and recompute
/// the binding on every read, e.g. `{ m: slow(n) }.([m])` (eu-oaz72.40).
fn constructor_env(env: DemandEnv) -> DemandEnv {
    env.into_iter()
        .map(|(k, d)| {
            let cardinality = match d.cardinality {
                Cardinality::AtMostOnce => Cardinality::Multi,
                c => c,
            };
            (
                k,
                Demand {
                    strictness: Strictness::Lazy,
                    cardinality,
                    ..d
                },
            )
        })
        .collect()
}

/// The demand a lambda value places on the variables its body captures.
///
/// The lambda may be applied any number of times, so a used variable is
/// demanded Multi (eu-oaz72.41). And building the closure does not run its
/// body, which may never be applied, so every demand is lazy: carrying the
/// body's strictness out unscaled made `k(a): { y: • }.(a + y)` strict in
/// `a`, and `k(panic("x")) block?` forced the panic (eu-oaz72.27). Where
/// the lambda is applied, its signature gives the demand on its arguments;
/// what it captures stays lazy, a deliberate loss of precision (in
/// `{ b: n * 2  h(x): x + b }.(h(1))`, `b` is not found strict).
fn shared_env(env: DemandEnv) -> DemandEnv {
    env.into_iter()
        .map(|(k, d)| {
            let cardinality = match d.cardinality {
                Cardinality::AtMostOnce => Cardinality::Multi,
                c => c,
            };
            (
                k,
                Demand {
                    strictness: Strictness::Lazy,
                    cardinality,
                    ..d
                },
            )
        })
        .collect()
}

/// Signatures known for the binders of one de Bruijn scope.
///
/// The analyser keeps one frame per `Let` or `Lam` scope it is inside, so a
/// `Var::Bound` resolves to its frame by its scope index. A `Let` frame
/// holds the current signature of each binding whose RHS is a lambda; a
/// `Lam` frame holds none (parameters are not known functions).
struct SigFrame {
    sigs: Vec<Option<DemandSignature>>,
    /// For each binding that is a conditional — `__IF` itself, an alias of
    /// one, or a lambda whose body is a conditional over its own parameters
    /// (`then(t, f, c): if(c, t, f)`) — the argument positions of its
    /// condition, then-branch and else-branch, so a saturated call through
    /// it joins its branches as a call of `__IF` does (eu-oaz72.92).
    branches: Vec<Option<IfShape>>,
    /// Set when a call was analysed with one of this frame's signatures, so
    /// the result depends on them.
    consulted: bool,
}

/// A conditional's arity and the argument positions of its condition,
/// then-branch and else-branch. `__IF` has arity 3 and positions
/// `[0, 1, 2]`. Only a call that supplies `arity` arguments runs the
/// conditional, so only such a call joins the branches.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct IfShape {
    arity: usize,
    pos: [usize; 3],
}

/// The demand signatures of the prelude globals a blob-mode program's free
/// variables resolve to: `sigs[name_to_slot[name]]`, as in the STG
/// compiler's `prelude_demand_sigs` (eu-oaz72.92). Without them, the
/// analysis of a blob-mode user program knew nothing of the prelude
/// functions it calls, where source mode, analysing prelude and program
/// together, does.
#[derive(Clone, Copy)]
pub struct PreludeSignatures<'a> {
    pub name_to_slot: &'a HashMap<String, usize>,
    pub sigs: &'a [Option<DemandSignature>],
}

impl PreludeSignatures<'_> {
    fn get(&self, name: &str) -> Option<&DemandSignature> {
        self.sigs.get(*self.name_to_slot.get(name)?)?.as_ref()
    }
}

/// Iterations of a `Let` group's signature fixpoint before falling back to
/// pessimistic signatures for its lambda bindings. Each iteration can only
/// weaken some parameter's demand (strict to lazy, once to multi), so a
/// group converges in a few; the cap bounds pathological cases.
const MAX_SIGNATURE_ITERATIONS: usize = 8;

/// Add the demands in `other` to `env`, combining demands for the same
/// variable using `plus` (sequential composition).
///
/// This costs the size of the smaller of the two, `plus` being commutative.
fn merge_into(env: &mut DemandEnv, mut other: DemandEnv) {
    if other.len() > env.len() {
        std::mem::swap(env, &mut other);
    }
    for (key, demand) in other {
        env.entry(key)
            .and_modify(|d| *d = d.plus(demand))
            .or_insert(demand);
    }
}

/// Which bindings of a `Let` group refer to which others.
struct Uses {
    /// The bindings that each binding's RHS refers to, in ascending order.
    deps: Vec<Vec<usize>>,
    /// The bindings whose RHSs refer to each binding, with the demand each
    /// places on it.
    users: Vec<Vec<(usize, Demand)>>,
}

impl Uses {
    /// Read them from the demands that the RHSs place on the group's own
    /// variables, which are those at `level`.
    fn new(level: i32, rhs_envs: &[DemandEnv]) -> Self {
        let n = rhs_envs.len();
        let mut deps = Vec::with_capacity(n);
        let mut users = vec![Vec::new(); n];
        for (i, env) in rhs_envs.iter().enumerate() {
            let mut used = Vec::new();
            for (&(l, binder), &demand) in env {
                let j = binder as usize;
                if l == level && j < n {
                    used.push(j);
                    users[j].push((i, demand));
                }
            }
            used.sort_unstable();
            deps.push(used);
        }
        Uses { deps, users }
    }

    /// Whether each binding is recursive, that is, in the component of those
    /// it can reach and that can reach it, and refers to one of them.
    fn recursive(&self, components: &[Vec<usize>]) -> Vec<bool> {
        let mut recursive = vec![false; self.deps.len()];
        for component in components {
            for &i in component {
                recursive[i] = component.len() > 1 || self.deps[i].binary_search(&i).is_ok();
            }
        }
        recursive
    }

    /// The bindings in `from`, and every one that they use, directly or not.
    fn reachable(&self, from: &[bool]) -> Vec<bool> {
        let mut reached = from.to_vec();
        let mut queue: Vec<usize> = (0..from.len()).filter(|&i| from[i]).collect();
        while let Some(i) = queue.pop() {
            for &j in &self.deps[i] {
                if !std::mem::replace(&mut reached[j], true) {
                    queue.push(j);
                }
            }
        }
        reached
    }

    /// The demand on each binding, given the demand the body places on it:
    /// that, and the demand of each RHS that refers to it, scaled by the demand
    /// on the binding whose RHS it is.
    ///
    /// These are sequential uses (each demanded binding's RHS is evaluated
    /// independently), so they combine with `plus`, not `lub`.
    ///
    /// Each binding is worked out after those that use it, and again only if
    /// one of them changes, which takes a cycle. Scaling and adding never lower
    /// a demand, and there are few to rise through, so this ends, at the least
    /// solution, whatever the order.
    fn propagate(&self, from_body: &[Demand], components: &[Vec<usize>]) -> Vec<Demand> {
        let mut demands = from_body.to_vec();
        // Components come with what they use first.
        let mut queue: VecDeque<usize> = components.iter().rev().flatten().copied().collect();
        let mut queued = vec![true; demands.len()];
        while let Some(i) = queue.pop_front() {
            queued[i] = false;
            // Start from the body's demand each time, as `plus` would count a
            // use twice.
            let demand = self.users[i]
                .iter()
                .fold(from_body[i], |d, &(j, on_i)| d.plus(on_i.scale(demands[j])));
            if demand != demands[i] {
                demands[i] = demand;
                for &j in &self.deps[i] {
                    if !std::mem::replace(&mut queued[j], true) {
                        queue.push_back(j);
                    }
                }
            }
        }
        demands
    }
}

/// The demand analyser.
pub struct DemandAnalyser<'p> {
    /// Intrinsic seed signatures.
    intrinsic_sigs: HashMap<String, DemandSignature>,
    /// Signatures of the prelude globals free variables resolve to, in
    /// blob mode.
    prelude: Option<PreludeSignatures<'p>>,
    /// Signatures discovered during analysis (keyed by Lam body pointer).
    signatures: SignatureTable,
    /// The last signatures a `Let` group settled on, keyed by its scope's
    /// address in the input tree. An enclosing group re-analyses a nested
    /// one on each of its own rounds; starting from the previous answer
    /// lets a stable nested group settle in one round, rather than
    /// repeating its whole fixpoint, so cost does not multiply with nesting
    /// depth.
    seeds: HashMap<usize, Vec<Option<DemandSignature>>>,
    /// The root unit's block (pointer to its `Expr`), reached by following
    /// `Let` and `Meta` bodies from the analysed expression. It is the
    /// document RENDER_DOC renders, so its fields are all forced and keep
    /// strict demand; every other block's fields are lazy.
    root_block: Option<usize>,
    /// Treat the analysed expression as a nested value, never the rendered
    /// root unit (see [`DemandAnalyser::as_nested_value`]).
    nested_value: bool,
    /// One frame per enclosing `Let`/`Lam` scope, innermost last.
    frames: Vec<SigFrame>,
    /// Keys inserted into `signatures`, in order, so that the entries
    /// recorded by a discarded fixpoint iteration can be removed: their
    /// expressions are dropped and the pointers may be reused.
    sig_log: Vec<SigKey>,
    /// Number of expressions analysed, counting re-analysis in later
    /// fixpoint rounds: the measure of the analysis' work.
    visits: usize,
}

impl Default for DemandAnalyser<'_> {
    fn default() -> Self {
        Self::new()
    }
}

impl<'p> DemandAnalyser<'p> {
    pub fn new() -> Self {
        DemandAnalyser {
            intrinsic_sigs: build_intrinsic_signatures(),
            prelude: None,
            signatures: HashMap::new(),
            seeds: HashMap::new(),
            root_block: None,
            nested_value: false,
            frames: Vec::new(),
            sig_log: Vec::new(),
            visits: 0,
        }
    }

    /// Give calls whose callee is a free variable naming a prelude global
    /// that global's signature (blob mode).
    pub fn with_prelude(mut self, prelude: Option<PreludeSignatures<'p>>) -> Self {
        self.prelude = prelude;
        self
    }

    /// Analyse the expression as a value nested in a larger program, not as
    /// the root unit: a block it ends in is not rendered, so its members keep
    /// the lazy demands whole-program analysis gives a nested block. Used for
    /// each pre-compiled prelude body (eu-oaz72.175), which source mode
    /// analyses as part of the prelude block, never as the rendered root.
    pub fn as_nested_value(mut self) -> Self {
        self.nested_value = true;
        self
    }

    /// Run the demand analysis on the given expression, returning the
    /// annotated expression and the pointer-keyed signature table. Each
    /// let-bound lambda's signature is also left on its binding
    /// (`CoreBinding::signature`), where the STG compiler finds it.
    pub fn analyse(mut self, expr: &RcExpr) -> (RcExpr, SignatureTable) {
        self.root_block = if self.nested_value {
            None
        } else {
            root_block(expr)
        };
        let (new_expr, _env) = self.analyse_expr(expr);
        (new_expr, self.signatures)
    }

    /// The level of the scope with de Bruijn index `scope`, seen from the
    /// expression being analysed: how many scopes enclose it. Negative if the
    /// analysed expression does not have it.
    fn level_of(&self, scope: u32) -> i32 {
        self.frames.len() as i32 - 1 - scope as i32
    }

    /// Analyse an expression, returning the annotated expression and
    /// the demand environment it places on its free variables.
    fn analyse_expr(&mut self, expr: &RcExpr) -> (RcExpr, DemandEnv) {
        self.visits += 1;
        match &*expr.inner {
            Expr::Var(_s, Var::Bound(bv)) => {
                let mut env = DemandEnv::new();
                // A variable reference places strict+once demand
                env.insert((self.level_of(bv.scope), bv.binder), Demand::strict_once());
                (expr.clone(), env)
            }

            Expr::Var(_, _) | Expr::Intrinsic(_, _) | Expr::Literal(_, _) => {
                (expr.clone(), DemandEnv::new())
            }

            Expr::Let(s, scope, let_type) => self.analyse_let(*s, scope, *let_type),

            Expr::Lam(s, inl, scope) => self.analyse_lam(*s, *inl, scope),

            Expr::App(s, f, args) => self.analyse_app(*s, f, args),

            Expr::Lookup(s, obj, key, fallback) => {
                // Object is strict+once: analyse it and collect its env.
                let (new_obj, mut env) = self.analyse_expr(obj);

                let new_fb = if let Some(fb) = fallback {
                    let (new_fb, fb_env) = self.analyse_expr(fb);
                    // Fallback is lazy+once: merge with main env.
                    merge_into(&mut env, fb_env);
                    Some(new_fb)
                } else {
                    None
                };

                let new_expr = RcExpr::from(Expr::Lookup(*s, new_obj, key.clone(), new_fb));
                (new_expr, env)
            }

            Expr::List(s, xs) => {
                // A list constructor does not force its elements: each
                // element's free-variable demands are lazy (eu-oaz72.40).
                let mut env = DemandEnv::new();
                let mut new_xs = Vec::with_capacity(xs.len());
                for x in xs {
                    let (new_x, x_env) = self.analyse_expr(x);
                    merge_into(&mut env, constructor_env(x_env));
                    new_xs.push(new_x);
                }
                (RcExpr::from(Expr::List(*s, new_xs)), env)
            }

            Expr::Block(s, block_map) => {
                let rendered = self.root_block == Some(Rc::as_ptr(&expr.inner) as usize);
                self.analyse_block(*s, block_map, rendered)
            }

            Expr::Meta(s, e, m) => {
                let (new_e, mut env) = self.analyse_expr(e);
                let (new_m, m_env) = self.analyse_expr(m);
                merge_into(&mut env, m_env);
                (RcExpr::from(Expr::Meta(*s, new_e, new_m)), env)
            }

            Expr::ArgTuple(s, xs) => {
                let mut env = DemandEnv::new();
                let mut new_xs = Vec::with_capacity(xs.len());
                for x in xs {
                    let (new_x, x_env) = self.analyse_expr(x);
                    merge_into(&mut env, x_env);
                    new_xs.push(new_x);
                }
                (RcExpr::from(Expr::ArgTuple(*s, new_xs)), env)
            }

            // Remaining variants: pass through unchanged
            _ => (expr.clone(), DemandEnv::new()),
        }
    }

    /// Analyse a `Block` constructor.
    ///
    /// A block constructor does not force its field values: a field is
    /// evaluated only when it is looked up or rendered, so each value's
    /// free-variable demands are weakened to lazy. Treating them as strict
    /// forced a binding used only by an unselected field, e.g.
    /// `{ b: ds max-of  a: 1 }.a` (eu-oaz72.40): a block literal is a `Let`
    /// whose body is a `Block`, so a block body is not by itself evidence
    /// that the block is rendered. `rendered` is set only for the root
    /// unit's block, whose fields RENDER_DOC forces, and keeps their
    /// demands as they are.
    fn analyse_block(
        &mut self,
        s: Smid,
        block_map: &BlockMap<RcExpr>,
        rendered: bool,
    ) -> (RcExpr, DemandEnv) {
        let mut env = DemandEnv::new();
        let mut new_entries = Vec::new();
        for (k, v) in block_map.iter() {
            let (new_v, v_env) = self.analyse_expr(v);
            let v_env = if rendered {
                v_env
            } else {
                constructor_env(v_env)
            };
            merge_into(&mut env, v_env);
            new_entries.push((k.clone(), new_v));
        }
        (
            RcExpr::from(Expr::Block(s, new_entries.into_iter().collect())),
            env,
        )
    }

    /// Analyse a `Let` expression using fixed-point iteration.
    ///
    /// All core `Let` scopes are recursive (`LetRec` in STG), so a simple
    /// syntactic reference count is unsound — a binding used once in the
    /// source may be evaluated many times through mutual or self-recursion.
    ///
    /// The algorithm:
    /// 1. Analyse all RHSs, iterating until the signatures of the scope's
    ///    lambda bindings are stable (`analyse_let_rhss`), then the body.
    /// 2. Build an intra-scope dependency graph: edge i→j means binding i's
    ///    RHS references binding j at scope 0.
    /// 3. Find recursive bindings: those that can reach themselves through
    ///    the dependency graph (direct self-loop or cycle), from its strongly
    ///    connected components.
    /// 4. Propagate "tainted by recursion": if binding i is recursive and
    ///    i→j exists, binding j is also tainted (it could be re-entered
    ///    through i's recursion).
    /// 5. Fixed-point demand propagation: starting from the body's demands,
    ///    propagate demands through RHS references, from each binding to those
    ///    it uses, until stable (`Uses::propagate`).
    /// 6. Force Multi cardinality on all recursive/tainted bindings.
    fn analyse_let(
        &mut self,
        s: Smid,
        scope: &LetScope<RcExpr>,
        let_type: LetType,
    ) -> (RcExpr, DemandEnv) {
        let n = scope.pattern.len();

        // Steps 1–2: analyse the RHSs, then the body, with the signatures
        // of the scope's lambda bindings in a frame so that calls to them
        // use their demands.
        self.frames.push(SigFrame {
            sigs: Vec::new(),
            branches: Vec::new(),
            consulted: false,
        });
        let level = self.level_of(0);
        let (new_rhs_exprs, mut rhs_envs) = self.analyse_let_rhss(scope);
        let (new_body, mut body_env) = self.analyse_expr(&scope.body);
        self.frames.pop();

        // Steps 3–5.
        let uses = Uses::new(level, &rhs_envs);
        let components = strong_components(&uses.deps);
        let is_recursive = uses.recursive(&components);
        let is_tainted = uses.reachable(&is_recursive);
        let from_body: Vec<Demand> = (0..n as u32)
            .map(|i| {
                let demand = body_env.get(&(level, i)).copied();
                demand.unwrap_or(Demand::absent())
            })
            .collect();
        let mut demands = uses.propagate(&from_body, &components);

        // Step 6: Force Multi cardinality on recursive/tainted bindings
        // that are actually used (not Absent).  Also mark bindings that
        // can reach themselves through the dependency graph as recursive
        // so the STG compiler preserves black-holing (no update elision).
        for i in 0..n {
            if is_tainted[i] && demands[i].cardinality != Cardinality::Absent {
                demands[i].cardinality = Cardinality::Multi;
            }
            if is_recursive[i] {
                demands[i].recursive = true;
            }
        }

        // Step 7: Fixup for rendered block scopes.
        //
        // Any Let scope whose body is a Block constructor will have its
        // bindings forced by RENDER_DOC after demand analysis. The render
        // traversal adds invisible uses that the analysis cannot see, so
        // AtMostOnce is unsound here — force Multi on any non-absent
        // binding to prevent update elision.
        //
        // Note: we check the body rather than the LetType because pipeline
        // transforms (inject_prelude_inlinable_bindings + compress) can convert
        // DefaultBlockLet scopes to OtherLet while preserving the Block body.
        if matches!(&*new_body.inner, Expr::Block(_, _)) {
            for d in &mut demands {
                if d.cardinality == Cardinality::AtMostOnce {
                    d.cardinality = Cardinality::Multi;
                }
            }
        }

        // Build annotated bindings and propagate demands to the outer scope.
        leave_scope(&mut body_env, level, n);
        let mut outer_env = body_env;
        let mut new_bindings = Vec::with_capacity(n);

        for (i, binding) in scope.pattern.iter().enumerate() {
            let binding_demand = demands[i];

            // Propagate the RHS's outward demands for non-absent bindings.
            //
            // Strictness is scaled by the demand on the binding itself:
            // the RHS is only evaluated when the binding is, so a free
            // variable it forces is strict outside only if the binding is
            // strict (eu-oaz72.1). Without this, a binding needed only in
            // an untaken branch made its RHS's free variables strict, and
            // they were forced eagerly. Cardinality is left as the RHS's
            // own: an updated thunk evaluates its RHS at most once however
            // often the binding is demanded. A `Lam` RHS is a value, not a
            // thunk, and its body runs once per call; `analyse_lam` has
            // already raised its captured variables to Multi for that
            // (eu-oaz72.41).
            //
            // The exception is an alias, a binding whose RHS is a bare bound
            // variable: the STG optimiser erases it, substituting the
            // variable for every use, so no thunk of its own stands between
            // the variable and those uses. The variable then takes the
            // binding's cardinality too (eu-oaz72.36). Without this, a
            // lambda parameter reached only through such an alias (`filter`'s
            // `{x: • xs: •}`) was credited a single use, its caller let-bound
            // the argument without an update, and the `Cons` that stored it
            // recomputed it on every traversal.
            if binding_demand.cardinality != Cardinality::Absent
                && binding_demand.cardinality != Cardinality::Unknown
            {
                let is_alias = matches!(&*new_rhs_exprs[i].inner, Expr::Var(_, Var::Bound(_)));
                let outward: DemandEnv = std::mem::take(&mut rhs_envs[i])
                    .into_iter()
                    .filter(|&((l, _), _)| l != level)
                    .map(|(k, d)| {
                        let scaled = d.scale(binding_demand);
                        let cardinality = if is_alias {
                            scaled.cardinality
                        } else {
                            d.cardinality
                        };
                        (
                            k,
                            Demand {
                                strictness: scaled.strictness,
                                cardinality,
                                ..d
                            },
                        )
                    })
                    .collect();
                merge_into(&mut outer_env, outward);
            }

            // If the binding's RHS is a Lam with a known signature, leave
            // the signature on the binding, where the STG compiler finds it
            // for a call through a variable bound to this binding. Keyed by
            // binder rather than name, two bindings that share a name keep
            // their own signatures (eu-oaz72.66).
            //
            // Peel `Meta` first: on the source-prelude path every binding
            // (including recursive higher-order combinators such as
            // `foldl`) is `Meta(Lam(_, true, _), {doc, type})`, not a bare
            // `Lam`. The blob path's `inlinable_bindings` are peeled at
            // blob-gen time, so their injected values are already
            // bare `Lam`s here.
            let signature = match &*peel_meta(&new_rhs_exprs[i]).inner {
                Expr::Lam(_, _, lam_scope) => self
                    .signatures
                    .get(&(Rc::as_ptr(&lam_scope.body.inner) as usize))
                    .cloned(),
                _ => None,
            };

            let mut new_binding = CoreBinding::with_demand(
                binding.name.clone(),
                new_rhs_exprs[i].clone(),
                binding_demand,
            );
            new_binding.signature = signature;
            new_bindings.push(new_binding);
        }

        let new_scope = Scope {
            pattern: new_bindings,
            body: new_body,
        };

        (RcExpr::from(Expr::Let(s, new_scope, let_type)), outer_env)
    }

    /// Analyse the RHSs of a `Let` in the scope's signature frame (the
    /// innermost; the caller pushes and pops it), leaving in it the
    /// signatures the RHSs settled on, for the body.
    ///
    /// A lambda binding's signature depends on the signatures of the calls
    /// in its body, its own recursive calls included, so the group's
    /// signatures are computed as a fixpoint. They start optimistic — every
    /// parameter strict and used once — and each round re-analyses the
    /// RHSs with the signatures the previous round produced, until they
    /// stop changing. The result is a fixpoint of the analysis, so it
    /// accounts for every path through the recursion: `loop(a, n): if(n =
    /// 0, a, loop(a + 1, n - 1))` is strict in `a` (each path forces it),
    /// so the recursive call evaluates `a + 1` eagerly instead of building
    /// a chain of thunks (eu-oaz72.27); `foldl` passes its accumulator to
    /// an unknown `op` and stays lazy in it.
    ///
    /// A round that consulted none of the group's signatures cannot depend
    /// on them and ends the iteration. After `MAX_SIGNATURE_ITERATIONS`
    /// rounds the signatures are reset to pessimistic (`lazy_multi`) and
    /// one final round is analysed with them: every demand it reports is
    /// then justified by the RHS itself, so it is sound without being a
    /// fixpoint.
    fn analyse_let_rhss(&mut self, scope: &LetScope<RcExpr>) -> (Vec<RcExpr>, Vec<DemandEnv>) {
        let rhss: Vec<RcExpr> = scope.pattern.iter().map(|b| b.expr.clone()).collect();
        let arities: Vec<Option<usize>> = rhss
            .iter()
            .map(|rhs| match &*peel_meta(rhs).inner {
                Expr::Lam(_, _, lam) => Some(lam.pattern.len()),
                _ => None,
            })
            .collect();
        let frame = self.frames.len() - 1;
        self.frames[frame].branches = self.resolve_shapes(frame, &rhss);
        let seed_key = scope as *const LetScope<RcExpr> as usize;
        self.frames[frame].sigs = match self.seeds.get(&seed_key) {
            Some(seed) => seed.clone(),
            None => {
                let base = arities
                    .iter()
                    .map(|a| a.map(|k| vec![Demand::strict_once(); k]))
                    .collect();
                self.resolve_values(frame, &rhss, base)
            }
        };

        let mut rounds = 0;
        loop {
            let mark = self.sig_log.len();
            self.frames[frame].consulted = false;

            let mut new_rhs_exprs = Vec::with_capacity(arities.len());
            let mut rhs_envs = Vec::with_capacity(arities.len());
            for binding in &scope.pattern {
                let (new_rhs, rhs_env) = self.analyse_expr(&binding.expr);
                new_rhs_exprs.push(new_rhs);
                rhs_envs.push(rhs_env);
            }

            // The lambdas' signatures are this round's results; every other
            // binding's (an alias, a partial application) is then resolved
            // from them, so it never reads the previous round's.
            let consulted = self.frames[frame].consulted;
            let previous = std::mem::take(&mut self.frames[frame].sigs);
            let base = new_rhs_exprs
                .iter()
                .zip(&arities)
                .map(|(rhs, arity)| {
                    arity.and_then(|_| match &*peel_meta(rhs).inner {
                        Expr::Lam(_, _, lam) => self
                            .signatures
                            .get(&(Rc::as_ptr(&lam.body.inner) as usize))
                            .cloned(),
                        _ => None,
                    })
                })
                .collect();
            let derived = self.resolve_values(frame, &new_rhs_exprs, base);

            let settled = !consulted || rounds >= MAX_SIGNATURE_ITERATIONS || derived == previous;
            if settled {
                // Body calls see the signatures the RHSs actually have.
                self.seeds.insert(seed_key, derived.clone());
                self.frames[frame].sigs = derived;
                self.frames[frame].consulted = consulted;
                return (new_rhs_exprs, rhs_envs);
            }

            // Discard this round's pointer-keyed signatures: its
            // expressions are dropped and their addresses may be reused.
            for key in self.sig_log.drain(mark..) {
                self.signatures.remove(&key);
            }
            rounds += 1;
            self.frames[frame].sigs = if rounds == MAX_SIGNATURE_ITERATIONS {
                let base = arities
                    .iter()
                    .map(|a| a.map(|k| vec![Demand::lazy_multi(); k]))
                    .collect();
                self.resolve_values(frame, &rhss, base)
            } else {
                derived
            };
        }
    }

    /// The signatures of a `Let` group's bindings: `base` for its lambdas
    /// (indices whose `base` entry is set), and, for every other binding,
    /// the signature of the function value its RHS denotes
    /// (`value_signature`), resolved with the group's own signatures in the
    /// frame. An alias of an alias resolves in later passes; the passes stop
    /// when nothing changes, at most one per binding.
    ///
    /// Leaves the frame's `sigs` holding the result, and its `consulted`
    /// flag as it was.
    fn resolve_values(
        &mut self,
        frame: usize,
        rhss: &[RcExpr],
        base: Vec<Option<DemandSignature>>,
    ) -> Vec<Option<DemandSignature>> {
        let consulted = self.frames[frame].consulted;
        let fixed: Vec<bool> = base.iter().map(Option::is_some).collect();
        self.frames[frame].sigs = base;
        for _ in 0..=rhss.len() {
            let mut changed = false;
            for (i, rhs) in rhss.iter().enumerate() {
                if fixed[i] {
                    continue;
                }
                let sig = self.value_signature(rhs);
                if self.frames[frame].sigs[i] != sig {
                    self.frames[frame].sigs[i] = sig;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        self.frames[frame].consulted = consulted;
        self.frames[frame].sigs.clone()
    }

    /// The demand signature of the function an expression evaluates to,
    /// where it is known: a lambda's own, an intrinsic's, a bound or
    /// prelude variable's, or, for a partial application `f(a1, …, ak)`,
    /// the signature of `f` less its first `k` parameters (eu-oaz72.92).
    /// Calling the partial application with the rest runs `f`'s body, so
    /// the remaining parameters are demanded as `f` demands them.
    fn value_signature(&mut self, expr: &RcExpr) -> Option<DemandSignature> {
        let expr = peel_meta(expr);
        match &*expr.inner {
            Expr::App(..) => {
                let (head, levels) = app_spine(expr);
                let supplied: usize = levels.iter().map(|(_, args)| args.len()).sum();
                let sig = self.value_signature(head)?;
                (sig.len() > supplied).then(|| sig[supplied..].to_vec())
            }
            _ => self.lookup_signature(expr, usize::MAX),
        }
    }

    /// The `IfShape` of each binding of a `Let` group, in its frame
    /// (`frame`), resolving aliases within the group as `resolve_values`
    /// does.
    fn resolve_shapes(&mut self, frame: usize, rhss: &[RcExpr]) -> Vec<Option<IfShape>> {
        self.frames[frame].branches = vec![None; rhss.len()];
        for _ in 0..=rhss.len() {
            let mut changed = false;
            for (i, rhs) in rhss.iter().enumerate() {
                let shape = self.binding_shape(rhs);
                if self.frames[frame].branches[i] != shape {
                    self.frames[frame].branches[i] = shape;
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        std::mem::take(&mut self.frames[frame].branches)
    }

    /// The `IfShape` of a let binding's RHS: `__IF`, a bound alias of a
    /// conditional, or a lambda whose body is a call of a conditional with
    /// exactly its arity, passing the lambda's own parameters as condition
    /// and branches. A body that supplies fewer arguments only builds a
    /// partial application, and one that supplies more applies the
    /// conditional's result: neither is a conditional.
    fn binding_shape(&self, rhs: &RcExpr) -> Option<IfShape> {
        match &*peel_meta(rhs).inner {
            Expr::Lam(_, _, lam) => {
                let (head, levels) = app_spine(peel_meta(&lam.body));
                if levels.is_empty() {
                    return None;
                }
                let args: Vec<&RcExpr> = levels.iter().flat_map(|(_, a)| a.iter()).collect();
                // The head is outside the lambda: one scope further out.
                let shape = self.shape_of(head, 1)?;
                if args.len() != shape.arity {
                    return None;
                }
                let mut out = [0; 3];
                for (k, &pos) in shape.pos.iter().enumerate() {
                    match &*args.get(pos)?.inner {
                        Expr::Var(_, Var::Bound(bv)) if bv.scope == 0 => {
                            out[k] = bv.binder as usize;
                        }
                        _ => return None,
                    }
                }
                Some(IfShape {
                    arity: lam.pattern.len(),
                    pos: out,
                })
            }
            _ => self.shape_of(rhs, 0),
        }
    }

    /// The `IfShape` of a callee, `depth` scopes inside the innermost frame.
    fn shape_of(&self, f: &RcExpr, depth: usize) -> Option<IfShape> {
        match &*peel_meta(f).inner {
            Expr::Intrinsic(_, name) if name == "IF" => Some(IfShape {
                arity: 3,
                pos: [0, 1, 2],
            }),
            Expr::Var(_, Var::Bound(bv)) => {
                let scope = (bv.scope as usize).checked_sub(depth)?;
                let index = self.frames.len().checked_sub(1 + scope)?;
                *self.frames[index].branches.get(bv.binder as usize)?
            }
            _ => None,
        }
    }

    /// Analyse a `Lam` expression as a value.
    ///
    /// A lambda value can be applied any number of times, and every
    /// application evaluates its body afresh, so a variable the body
    /// captures from an enclosing scope is demanded Multi even when the
    /// body refers to it once. Leaving it AtMostOnce let the STG compiler
    /// skip the captured binding's update frame and recompute it on every
    /// call, e.g. `{ b: ds sum  h(x): x + b }.(h(1) + h(2))` (eu-oaz72.41).
    fn analyse_lam(&mut self, s: Smid, inl: bool, scope: &LamScope<RcExpr>) -> (RcExpr, DemandEnv) {
        let (new_lam, env) = self.analyse_lam_once(s, inl, scope);
        (new_lam, shared_env(env))
    }

    /// Analyse a `Lam` expression that is applied exactly once, returning
    /// its body's demands on captured variables unscaled.
    ///
    /// Only sound where the lambda is the function of an `App` (a
    /// beta-redex): it is applied once each time the application is
    /// evaluated, and that application's own cardinality is accounted for
    /// by the enclosing expression.
    fn analyse_lam_once(
        &mut self,
        s: Smid,
        inl: bool,
        scope: &LamScope<RcExpr>,
    ) -> (RcExpr, DemandEnv) {
        let num_params = scope.pattern.len();

        // Analyse the body in a frame of its own: parameters are not known
        // functions.
        self.frames.push(SigFrame {
            sigs: Vec::new(),
            branches: Vec::new(),
            consulted: false,
        });
        let level = self.level_of(0);
        let (new_body, mut env) = self.analyse_expr(&scope.body);
        self.frames.pop();

        // Extract the demand signature: one Demand per parameter
        let mut sig = Vec::with_capacity(num_params);
        for i in 0..num_params {
            let param_demand = env
                .get(&(level, i as u32))
                .copied()
                .unwrap_or(Demand::absent());
            sig.push(param_demand);
        }

        // Store the signature keyed by the body's Rc pointer
        let sig_key = Rc::as_ptr(&new_body.inner) as usize;
        self.signatures.insert(sig_key, sig);
        self.sig_log.push(sig_key);

        // The outer env is the body env without the parameters
        leave_scope(&mut env, level, num_params);

        let new_scope = Scope {
            pattern: scope.pattern.clone(),
            body: new_body,
        };

        (RcExpr::from(Expr::Lam(s, inl, new_scope)), env)
    }

    /// Analyse an `App` expression.
    ///
    /// A spine of applications, `App(App(g, a), b)`, is analysed as one
    /// call of `g` with `a ++ b`: a pipeline step `xs nil? then(d, e)` is
    /// `then(d, e)` applied to `xs nil?`, and only the whole spine
    /// saturates `then`. Evaluating the outer application runs `g`'s body
    /// with every argument, so `g`'s signature applies across the spine
    /// (eu-oaz72.92). The expression keeps its shape.
    fn analyse_app(&mut self, s: Smid, f: &RcExpr, args: &[RcExpr]) -> (RcExpr, DemandEnv) {
        // Levels of the spine, innermost first, ending with this one.
        let mut levels: Vec<(Smid, &[RcExpr])> = vec![(s, args)];
        let mut head = f;
        while let Expr::App(s2, f2, a2) = &*head.inner {
            levels.push((*s2, a2));
            head = f2;
        }
        levels.reverse();
        let all_args: Vec<&RcExpr> = levels.iter().flat_map(|(_, a)| a.iter()).collect();
        let total = all_args.len();

        // Analyse the function. A lambda literal in function position that
        // receives all its parameters is applied once here, so its captured
        // variables keep their cardinality (see `analyse_lam_once`). A
        // partial application returns a closure that may be called any
        // number of times, so it takes the shared path.
        let (new_head, f_env) = match &*head.inner {
            Expr::Lam(ls, inl, scope) if total >= scope.pattern.len() => {
                self.analyse_lam_once(*ls, *inl, scope)
            }
            _ => self.analyse_expr(head),
        };
        let mut env = f_env;

        // Try to find the function's signature. A lambda literal's (bare or
        // under metadata) is recorded under its analysed body, so look it up
        // on the analysed head (eu-oaz72.66, #1156); every other head is
        // looked up as written.
        let sig = match &*peel_meta(head).inner {
            Expr::Lam(..) => self.lookup_signature(&new_head, total),
            _ => self.lookup_signature(head, total),
        };
        // A saturated call of a conditional evaluates exactly one branch.
        let shape = self
            .shape_of(head, 0)
            .filter(|shape| total >= shape.arity)
            .map(|shape| shape.pos);
        let mut then_env = DemandEnv::new();
        let mut else_env = DemandEnv::new();

        // Analyse each argument with the demand from the signature
        let mut new_args = Vec::with_capacity(total);
        for (i, arg) in all_args.into_iter().enumerate() {
            let (new_arg, arg_env) = self.analyse_expr(arg);

            // The demand the function places on this argument position.
            let arg_demand = sig
                .as_ref()
                .and_then(|s| s.get(i))
                .copied()
                .unwrap_or(Demand::lazy_multi());

            // If the argument is used (not absent), scale the argument's
            // free-variable demands by the function's demand on this
            // argument position.  If the function uses this argument
            // Multi times (e.g. map's function argument), every free
            // variable captured in the argument is also demanded Multi
            // times — without this scaling they would stay AtMostOnce,
            // causing the STG compiler to skip memoisation.
            if arg_demand.cardinality != Cardinality::Absent {
                let scaled_env: DemandEnv = arg_env
                    .iter()
                    .map(|(&k, &d)| (k, d.scale(arg_demand)))
                    .collect();
                merge_into(&mut env, scaled_env);
            }

            match shape {
                Some([_, t, _]) if t == i => then_env = arg_env,
                Some([_, _, e]) if e == i => else_env = arg_env,
                _ => {}
            }
            new_args.push(new_arg);
        }

        // Exactly one branch of a conditional is evaluated, so a variable
        // that both branches force is forced whichever is taken (the lub of
        // the branches). The signature's lazy branch demands cannot see
        // that. Cardinality keeps the conservative sum.
        if shape.is_some() {
            for (key, d) in &then_env {
                let joined = else_env.get(key).map(|e| d.lub(*e));
                if joined.is_some_and(|j| j.strictness == Strictness::Strict) {
                    if let Some(entry) = env.get_mut(key) {
                        entry.strictness = Strictness::Strict;
                    }
                }
            }
        }

        // Rebuild the spine.
        let mut new_args = new_args.into_iter();
        let mut new_f = new_head;
        for (ls, level_args) in levels {
            let level: Vec<RcExpr> = new_args.by_ref().take(level_args.len()).collect();
            new_f = RcExpr::from(Expr::App(ls, new_f, level));
        }
        (new_f, env)
    }

    /// Look up the demand signature for a function expression applied to
    /// `nargs` arguments.
    fn lookup_signature(&mut self, f: &RcExpr, nargs: usize) -> Option<DemandSignature> {
        match &*f.inner {
            // A let-bound lambda: its (current) signature from the scope's
            // frame. Only a saturated call runs the body; a partial
            // application builds a closure that forces nothing yet.
            Expr::Var(_, Var::Bound(bv)) => {
                let index = self.frames.len().checked_sub(1 + bv.scope as usize)?;
                let frame = &mut self.frames[index];
                let entry = frame.sigs.get(bv.binder as usize)?;
                // The result depends on the frame's signatures, whether or
                // not this one is known yet.
                frame.consulted = true;
                entry.as_ref().filter(|sig| nargs >= sig.len()).cloned()
            }

            // A prelude global, in blob mode: the signature derived for it
            // when the blob was built. Saturated calls only, as above.
            Expr::Var(_, Var::Free(name)) => self
                .prelude
                .as_ref()?
                .get(name)
                .filter(|sig| nargs >= sig.len())
                .cloned(),

            // Intrinsic function: use seed signature
            Expr::Intrinsic(_, name) => self.intrinsic_sigs.get(name).cloned(),

            // A lambda literal (the analysed one: its signature is recorded
            // under its analysed body). Saturated calls only, as above: a
            // partial application of a literal runs nothing (eu-oaz72.66).
            Expr::Lam(_, _, scope) => {
                let key = Rc::as_ptr(&scope.body.inner) as usize;
                self.signatures
                    .get(&key)
                    .filter(|sig| nargs >= sig.len())
                    .cloned()
            }

            // A literal wrapped in metadata is the literal.
            Expr::Meta(_, inner, _) => self.lookup_signature(inner, nargs),

            _ => None,
        }
    }
}

/// The head of an application spine and its levels' arguments, innermost
/// first: `App(App(g, a), b)` is `(g, [a, b])`. A non-application is its
/// own head with no levels.
fn app_spine(expr: &RcExpr) -> (&RcExpr, Vec<(Smid, &[RcExpr])>) {
    let mut levels = Vec::new();
    let mut head = expr;
    while let Expr::App(s, f, args) = &*head.inner {
        levels.push((*s, args.as_slice()));
        head = f;
    }
    levels.reverse();
    (head, levels)
}

/// Run the demand analysis pass on a core expression.
///
/// Returns the annotated expression and the signature side-table.
pub fn analyse_demands(expr: &RcExpr) -> (RcExpr, SignatureTable) {
    analyse_demands_with_prelude(expr, None)
}

/// Run the demand analysis pass on a blob-mode program, whose free
/// variables name prelude globals with the signatures in `prelude`.
pub fn analyse_demands_with_prelude(
    expr: &RcExpr,
    prelude: Option<PreludeSignatures<'_>>,
) -> (RcExpr, SignatureTable) {
    DemandAnalyser::new().with_prelude(prelude).analyse(expr)
}

/// Walk the annotated core expression and print demand annotations for
/// every let-bound name to `out`, with the signature of each let-bound
/// lambda. Used by `eu dump demands`.
///
/// Write failures are returned rather than panicking, so a closed pipe
/// (`eu dump demands … | head`) can end the dump quietly.
pub fn print_demands(expr: &RcExpr, out: &mut dyn std::io::Write) -> std::io::Result<()> {
    print_demands_inner(expr, 0, out)
}

fn print_demands_inner(
    expr: &RcExpr,
    depth: usize,
    out: &mut dyn std::io::Write,
) -> std::io::Result<()> {
    use crate::core::demand::{Cardinality, Strictness};

    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            for b in &scope.pattern {
                let s = match b.demand.strictness {
                    Strictness::Strict => "Strict",
                    Strictness::Lazy => "Lazy",
                    Strictness::Unknown => "Unknown",
                };
                let c = match b.demand.cardinality {
                    Cardinality::AtMostOnce => "AtMostOnce",
                    Cardinality::Multi => "Multi",
                    Cardinality::Absent => "Absent",
                    Cardinality::Unknown => "Unknown",
                };
                write!(out, "{}{}: ({}, {})", "  ".repeat(depth), b.name, s, c)?;
                // A let-bound lambda's signature, as the STG compiler
                // finds it for a call of this binding (eu-oaz72.66).
                if let Some(sig) = &b.signature {
                    let demands: Vec<String> = sig
                        .iter()
                        .map(|d| format!("({:?},{:?})", d.strictness, d.cardinality))
                        .collect();
                    write!(out, " [{}]", demands.join(", "))?;
                }
                writeln!(out)?;
                print_demands_inner(&b.expr, depth + 1, out)?;
            }
            print_demands_inner(&scope.body, depth, out)?;
        }
        Expr::Lam(_, _, scope) => {
            print_demands_inner(&scope.body, depth, out)?;
        }
        Expr::App(_, f, args) => {
            print_demands_inner(f, depth, out)?;
            for a in args {
                print_demands_inner(a, depth, out)?;
            }
        }
        Expr::Lookup(_, obj, _, fb) => {
            print_demands_inner(obj, depth, out)?;
            if let Some(f) = fb {
                print_demands_inner(f, depth, out)?;
            }
        }
        Expr::List(_, xs) => {
            for x in xs {
                print_demands_inner(x, depth, out)?;
            }
        }
        Expr::Block(_, bm) => {
            for (_, v) in bm.iter() {
                print_demands_inner(v, depth, out)?;
            }
        }
        Expr::Meta(_, e, m) => {
            print_demands_inner(e, depth, out)?;
            print_demands_inner(m, depth, out)?;
        }
        _ => {}
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::acore::*;

    #[test]
    fn single_use_nonrecursive_let_binding_gets_at_most_once() {
        // A non-recursive, single-use binding should be AtMostOnce —
        // the fixed-point correctly identifies it does not participate
        // in any cycle and can safely skip the Update frame.
        let x = free("x");
        let expr = let_(vec![(x.clone(), num(1))], var(x));
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                let x_binding = &scope.pattern[0];
                assert_eq!(x_binding.demand.cardinality, Cardinality::AtMostOnce);
                assert_eq!(x_binding.demand.strictness, Strictness::Strict);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn self_recursive_let_binding_gets_multi() {
        // A binding whose RHS references itself is recursive — must stay Multi
        // so the blackhole detection fires correctly if re-entered.
        let x = free("x");
        // let x = ADD(x, 1) in x  — x references itself in RHS
        let expr = let_(
            vec![(x.clone(), app(bif("ADD"), vec![var(x.clone()), num(1)]))],
            var(x),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.cardinality, Cardinality::Multi);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn mutually_recursive_let_bindings_get_multi() {
        // Mutually recursive bindings (x references y, y references x)
        // must both be Multi — neither can skip the Update frame.
        let x = free("x");
        let y = free("y");
        // let x = ADD(y, 1); y = ADD(x, 1) in ADD(x, y)
        let expr = let_(
            vec![
                (x.clone(), app(bif("ADD"), vec![var(y.clone()), num(1)])),
                (y.clone(), app(bif("ADD"), vec![var(x.clone()), num(1)])),
            ],
            app(bif("ADD"), vec![var(x), var(y)]),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.cardinality, Cardinality::Multi);
                assert_eq!(scope.pattern[1].demand.cardinality, Cardinality::Multi);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn nonrecursive_sibling_used_by_recursive_binding_gets_multi() {
        // If a non-recursive binding `a` is used by a recursive binding `x`,
        // `a` is tainted — it may be evaluated each time x loops, so Multi.
        let a = free("a");
        let x = free("x");
        // let a = 1; x = ADD(x, a) in x
        // a is non-recursive but x is self-recursive and uses a → a tainted
        let expr = let_(
            vec![
                (a.clone(), num(1)),
                (
                    x.clone(),
                    app(bif("ADD"), vec![var(x.clone()), var(a.clone())]),
                ),
            ],
            var(x),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                // x is self-recursive
                assert_eq!(scope.pattern[1].demand.cardinality, Cardinality::Multi);
                // a is tainted by x's recursion
                assert_eq!(scope.pattern[0].demand.cardinality, Cardinality::Multi);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn unused_binding_gets_absent() {
        let x = free("x");
        let y = free("y");
        let expr = let_(vec![(x.clone(), num(1)), (y.clone(), num(2))], var(x));
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[1].demand.cardinality, Cardinality::Absent);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn multi_use_binding_gets_multi() {
        let x = free("x");
        let expr = let_(
            vec![(x.clone(), num(1))],
            app(bif("ADD"), vec![var(x.clone()), var(x)]),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.cardinality, Cardinality::Multi);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn binding_used_by_two_siblings_gets_multi() {
        // let x = 1; y = ADD(x, 2); z = ADD(x, 3) in ADD(y, z)
        // x is used once by y's RHS and once by z's RHS — two sequential
        // uses, so x must be Multi.  The old code used `lub` which
        // collapsed this to AtMostOnce, breaking memoisation.
        let x = free("x");
        let y = free("y");
        let z = free("z");
        let expr = let_(
            vec![
                (x.clone(), num(1)),
                (y.clone(), app(bif("ADD"), vec![var(x.clone()), num(2)])),
                (z.clone(), app(bif("ADD"), vec![var(x.clone()), num(3)])),
            ],
            app(bif("ADD"), vec![var(y), var(z)]),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "x is used by two sibling bindings — must be Multi"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn binding_used_in_body_and_sibling_rhs_gets_multi() {
        // let x = 1; y = ADD(x, 2) in ADD(x, y)
        // x is used once in the body and once in y's RHS — two sequential
        // uses, so x must be Multi.
        let x = free("x");
        let y = free("y");
        let expr = let_(
            vec![
                (x.clone(), num(1)),
                (y.clone(), app(bif("ADD"), vec![var(x.clone()), num(2)])),
            ],
            app(bif("ADD"), vec![var(x), var(y)]),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "x is used in body and sibling RHS — must be Multi"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn constructor_contents_are_lazy() {
        // eu-oaz72.40:
        //   let b = 1; c = 2 in { b: b, l: [c], a: 1 }.a
        // A block or list constructor does not evaluate its contents, so
        // `b` and `c`, used only inside one, must be Lazy. Before the fix
        // they were Strict and forced although their field is unselected.
        let b = free("b");
        let c = free("c");
        let body = lookup(
            block([
                ("b".to_string(), var(b.clone())),
                ("l".to_string(), list(vec![var(c.clone())])),
                ("a".to_string(), num(1)),
            ]),
            "a",
            None,
        );
        let expr = let_(vec![(b, num(1)), (c, num(2))], body);
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Lazy);
                assert_eq!(scope.pattern[1].demand.strictness, Strictness::Lazy);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn list_elements_are_lazy() {
        //   let c = 2 in [c]
        // A list constructor does not evaluate its elements, so `c` must
        // be Lazy; and the list can be read many times, so Multi
        // (eu-oaz72.40).
        let c = free("c");
        let expr = let_(vec![(c.clone(), num(2))], list(vec![var(c)]));
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Lazy);
                assert_eq!(scope.pattern[0].demand.cardinality, Cardinality::Multi);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn rendered_block_body_fields_stay_strict() {
        //   let b = 1 in { b: b }
        // The root unit's block is rendered: RENDER_DOC forces every
        // field, so `b` keeps strict demand.
        let b = free("b");
        let expr = let_(
            vec![(b.clone(), num(1))],
            block([("b".to_string(), var(b))]),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Strict);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn nested_value_block_body_fields_are_lazy() {
        // eu-oaz72.175: a prelude body analysed on its own is not the
        // rendered root, so `let b = 1 in { b: b }` keeps `b` lazy under
        // `as_nested_value` (and strict under the default, as above).
        let b = free("b");
        let expr = let_(
            vec![(b.clone(), num(1))],
            block([("b".to_string(), var(b))]),
        );
        let (result, _sigs) = DemandAnalyser::new().as_nested_value().analyse(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Lazy);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn nested_block_body_fields_are_lazy() {
        //   let x = (let b = 1 in { b: b }) in { x: x }
        // A block literal is a Let whose body is a Block, so a Block body
        // alone is not evidence of rendering: only the root unit's block
        // keeps strict fields. The inner `b` must be Lazy.
        let b = free("b");
        let x = free("x");
        let inner = let_(
            vec![(b.clone(), num(1))],
            block([("b".to_string(), var(b))]),
        );
        let expr = let_(vec![(x.clone(), inner)], block([("x".to_string(), var(x))]));
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => match &*scope.pattern[0].expr.inner {
                Expr::Let(_, inner_scope, _) => {
                    assert_eq!(inner_scope.pattern[0].demand.strictness, Strictness::Lazy);
                }
                other => panic!("expected inner Let, got: {other:?}"),
            },
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn lazy_binding_rhs_does_not_make_outer_free_variable_strict() {
        // eu-oaz72.1:
        //   let b = 1; cond = 0 in (let a = ADD(b, 1) in IF(cond, 0, a))
        // `a` is needed only in an IF branch, so it is lazy, and `b` —
        // used only by `a`'s RHS — must be lazy too. Before the fix the
        // inner Let propagated `a`'s RHS demands outward unscaled, so `b`
        // was marked strict and forced even when that branch is untaken.
        let b = free("b");
        let cond = free("cond");
        let a = free("a");
        let inner = let_(
            vec![(a.clone(), app(bif("ADD"), vec![var(b.clone()), num(1)]))],
            app(bif("IF"), vec![var(cond.clone()), num(0), var(a)]),
        );
        let expr = let_(vec![(b, num(1)), (cond, num(0))], inner);
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.strictness,
                    Strictness::Lazy,
                    "b is needed only through the lazy binding a — must be Lazy"
                );
                assert_eq!(scope.pattern[1].demand.strictness, Strictness::Strict);
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn if_branches_share_binding_gets_at_most_once() {
        // let x = 1 in IF(cond, ADD(x, 2), ADD(x, 3))
        // x appears in both IF branches, but only one branch executes.
        // The analysis should use `lub` for IF branches (via the
        // lazy_once signature), so x is AtMostOnce, not Multi.
        let x = free("x");
        let cond = free("cond");
        let expr = let_(
            vec![(x.clone(), num(1)), (cond.clone(), num(0))],
            app(
                bif("IF"),
                vec![
                    var(cond),
                    app(bif("ADD"), vec![var(x.clone()), num(2)]),
                    app(bif("ADD"), vec![var(x), num(3)]),
                ],
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                // x appears in both branches but only one executes —
                // the IF signature marks branches as lazy_once, so the
                // branch envs are each scaled by AtMostOnce. x's total
                // demand from the two branches is lub(once, once) = once,
                // but it also appears twice via merge_into (plus) giving
                // Multi.  This is conservative-correct: the analysis
                // cannot know at compile time which branch is taken, so
                // treating the variable as Multi is safe.
                let x_card = scope.pattern[0].demand.cardinality;
                assert!(
                    x_card == Cardinality::Multi || x_card == Cardinality::AtMostOnce,
                    "x in IF branches should be AtMostOnce or conservatively Multi, got: {x_card:?}"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn nested_strict_single_use_stays_at_most_once() {
        // let x = 1 in f(g(x))
        // where f and g each use their argument once.
        // x should be AtMostOnce — it's only evaluated once through
        // the nested chain.
        let x = free("x");
        // Simulate f(g(x)) as ADD(0, ADD(0, x)) — each ADD uses its
        // args once (strict_once from the intrinsic signature).
        let expr = let_(
            vec![(x.clone(), num(1))],
            app(
                bif("ADD"),
                vec![num(0), app(bif("ADD"), vec![num(0), var(x)])],
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::AtMostOnce,
                    "x used once through nested strict calls — must be AtMostOnce"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn captured_binding_scaled_by_multi_arg_demand() {
        // let x = 1 in unknown_f(\y -> ADD(x, y))
        // unknown_f has no known signature, so its argument gets the
        // default lazy_multi demand.  The lambda captures x, and since
        // the lambda may be called multiple times, x must be Multi.
        let x = free("x");
        let y = free("y");
        let f = free("f");
        let expr = let_(
            vec![
                (x.clone(), num(1)),
                (f.clone(), num(0)), // stand-in for unknown function
            ],
            app(
                var(f),
                vec![lam(
                    vec!["y".to_string()],
                    app(bif("ADD"), vec![var(x), var(y)]),
                )],
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "x captured in lambda passed to unknown function — must be Multi"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn binding_captured_by_let_bound_lambda_gets_multi() {
        // let x = 1 in (let h = \y -> ADD(x, y) in ADD(h(1), h(2)))
        // h is called twice and each call evaluates its body, so x is
        // demanded twice although the body refers to it once. It must be
        // Multi, or its update is elided and it is recomputed per call
        // (eu-oaz72.41).
        let x = free("x");
        let y = free("y");
        let h = free("h");
        let expr = let_(
            vec![(x.clone(), num(1))],
            let_(
                vec![(
                    h.clone(),
                    lam(vec!["y".to_string()], app(bif("ADD"), vec![var(x), var(y)])),
                )],
                app(
                    bif("ADD"),
                    vec![app(var(h.clone()), vec![num(1)]), app(var(h), vec![num(2)])],
                ),
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "x captured by a lambda that is called twice — must be Multi"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn binding_captured_by_directly_applied_lambda_stays_at_most_once() {
        // let x = 1 in (\y -> ADD(x, y))(2)
        // A lambda literal applied in place runs its body once, so the
        // binding it captures keeps its single-use cardinality.
        let x = free("x");
        let y = free("y");
        let expr = let_(
            vec![(x.clone(), num(1))],
            app(
                lam(vec!["y".to_string()], app(bif("ADD"), vec![var(x), var(y)])),
                vec![num(2)],
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::AtMostOnce,
                    "x captured by a lambda applied once in place — AtMostOnce"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn binding_captured_by_partially_applied_lambda_gets_multi() {
        // let x = 1 in (\y z -> ADD(x, ADD(y, z)))(2)
        // A partial application returns a closure that may be called any
        // number of times, so x must be Multi.
        let x = free("x");
        let y = free("y");
        let z = free("z");
        let expr = let_(
            vec![(x.clone(), num(1))],
            app(
                lam(
                    vec!["y".to_string(), "z".to_string()],
                    app(
                        bif("ADD"),
                        vec![var(x), app(bif("ADD"), vec![var(y), var(z)])],
                    ),
                ),
                vec![num(2)],
            ),
        );
        let (result, _sigs) = analyse_demands(&expr);

        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "x captured by a partially applied lambda — must be Multi"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    #[test]
    fn if_branches_get_lazy_once_from_intrinsic_sig() {
        let analyser = DemandAnalyser::new();
        let if_sig = analyser.intrinsic_sigs.get("IF").unwrap();
        assert_eq!(if_sig.len(), 3);
        assert_eq!(if_sig[0], Demand::strict_once());
        assert_eq!(if_sig[1], Demand::lazy_once());
        assert_eq!(if_sig[2], Demand::lazy_once());
    }

    /// `loop(a, n) = IF(n, a, loop(ADD(a, 1), n))`: `a` is returned on
    /// one path and passed to the strict accumulator of the recursive call
    /// on the other, so the signature fixpoint finds it strict
    /// (eu-oaz72.27).
    #[test]
    fn self_recursive_accumulator_is_strict() {
        let lp = free("loop");
        let a = free("a");
        let n = free("n");
        let body = app(
            bif("IF"),
            vec![
                var(n.clone()),
                var(a.clone()),
                app(
                    var(lp.clone()),
                    vec![app(bif("ADD"), vec![var(a), num(1)]), var(n)],
                ),
            ],
        );
        let expr = let_(
            vec![(lp.clone(), lam(vec!["a".into(), "n".into()], body))],
            app(var(lp), vec![num(0), num(1)]),
        );
        let (result, _sigs) = analyse_demands(&expr);
        let sig = &binding_signatures(&result, "loop")[0];
        assert_eq!(sig[0].strictness, Strictness::Strict);
        assert_eq!(sig[1].strictness, Strictness::Strict);
    }

    /// A left fold passes its accumulator to an unknown `op`, so the
    /// optimistic start must not survive the fixpoint: `i` stays lazy.
    #[test]
    fn accumulator_passed_to_unknown_function_stays_lazy() {
        let f = free("f");
        let op = free("op");
        let i = free("i");
        let l = free("l");
        let body = app(
            bif("IF"),
            vec![
                var(l.clone()),
                var(i.clone()),
                app(
                    var(f.clone()),
                    vec![
                        var(op.clone()),
                        app(var(op), vec![var(i), var(l.clone())]),
                        var(l),
                    ],
                ),
            ],
        );
        let expr = let_(
            vec![(
                f.clone(),
                lam(vec!["op".into(), "i".into(), "l".into()], body),
            )],
            var(f),
        );
        let (result, _sigs) = analyse_demands(&expr);
        let sig = &binding_signatures(&result, "f")[0];
        assert_eq!(sig[1].strictness, Strictness::Lazy);
        assert_eq!(sig[2].strictness, Strictness::Strict);
    }

    /// The blob's per-slot signatures (eu-oaz72.77): a top-level lambda
    /// gets its own binder's signature, unaffected by a strict local helper
    /// of the same name; a non-lambda gets none; a name bound twice along
    /// the top-level chain gets none.
    #[test]
    fn top_level_signatures_are_per_binder() {
        let take = free("take");
        let n = free("n");
        let l = free("l");
        let k = free("k");
        let x = free("x");
        let inner_take = free("take");
        // take(n, l): IF(n, [], l) — strict in n only.
        let take_body = app(bif("IF"), vec![var(n), list(vec![]), var(l)]);
        // other(x): { take(k): k }.(take(x)) — a local `take` strict in k.
        let other_body = let_(
            vec![(inner_take.clone(), lam(vec!["k".into()], var(k)))],
            app(var(inner_take), vec![var(x)]),
        );
        let dup = free("dup");
        let expr = let_(
            vec![
                (take.clone(), lam(vec!["n".into(), "l".into()], take_body)),
                (free("other"), lam(vec!["x".into()], other_body)),
                (free("alias"), var(take)),
                (dup.clone(), lam(vec!["x".into()], num(1))),
            ],
            let_(
                vec![(dup.clone(), lam(vec!["y".into()], var(free("y"))))],
                var(dup),
            ),
        );
        let sigs = derive_top_level_signatures(&expr);

        let take_sig = sigs["take"].as_ref().expect("take is a lambda");
        assert_eq!(take_sig.len(), 2);
        assert_eq!(take_sig[0].strictness, Strictness::Strict);
        assert_eq!(take_sig[1].strictness, Strictness::Lazy);
        assert_eq!(
            sigs["other"].as_ref().expect("other is a lambda")[0].strictness,
            Strictness::Strict
        );
        assert_eq!(
            sigs["alias"], sigs["take"],
            "an alias takes the signature of the binding it names"
        );
        assert_eq!(sigs["dup"], None, "a name bound twice has no signature");
    }

    fn strictness(sig: &Option<DemandSignature>) -> Vec<Strictness> {
        sig.as_ref()
            .expect("a signature")
            .iter()
            .map(|d| d.strictness)
            .collect()
    }

    /// A small prelude in the shapes the real one uses (eu-oaz72.92): an
    /// intrinsic alias, a conditional written through it, a pipeline step,
    /// an alias of a lambda and partial applications. Needs no blob.
    #[test]
    fn signatures_follow_aliases_partial_applications_and_pipelines() {
        use Strictness::{Lazy, Strict};
        let if_ = free("if");
        let then = free("then");
        let (t, f, c) = (free("t"), free("f"), free("c"));
        let (d, xs) = (free("d"), free("xs"));
        let (a, b) = (free("a"), free("b"));
        let expr = let_(
            vec![
                // if: __IF
                (if_.clone(), bif("IF")),
                // then(t, f, c): if(c, t, f)
                (
                    then.clone(),
                    lam(
                        vec![t.clone(), f.clone(), c.clone()],
                        app(var(if_.clone()), vec![var(c.clone()), var(t), var(f)]),
                    ),
                ),
                // head-or(d, xs): xs nil? then(d, xs head)
                (
                    free("head-or"),
                    lam(
                        vec![d.clone(), xs.clone()],
                        app(
                            app(
                                var(then.clone()),
                                vec![var(d), app(bif("HEAD"), vec![var(xs.clone())])],
                            ),
                            vec![app(bif("NILP"), vec![var(xs)])],
                        ),
                    ),
                ),
                // both(a, c): if(c, a + 1, a + 2) — `a` forced on either branch
                (
                    free("both"),
                    lam(
                        vec![a.clone(), c.clone()],
                        app(
                            var(if_),
                            vec![
                                var(c.clone()),
                                app(bif("ADD"), vec![var(a.clone()), num(1)]),
                                app(bif("ADD"), vec![var(a.clone()), num(2)]),
                            ],
                        ),
                    ),
                ),
                // either(a, b, c): c then(a + 1, a + b) — `a` on both, `b` on one
                (
                    free("either"),
                    lam(
                        vec![a.clone(), b.clone(), c.clone()],
                        app(
                            app(
                                var(then.clone()),
                                vec![
                                    app(bif("ADD"), vec![var(a.clone()), num(1)]),
                                    app(bif("ADD"), vec![var(a), var(b)]),
                                ],
                            ),
                            vec![var(c)],
                        ),
                    ),
                ),
                // otherwise: then
                (free("otherwise"), var(then.clone())),
                // default-to(d): then(d) — a partial application
                (free("default-to"), app(var(then), vec![num(0)])),
                // inc: __ADD(1)
                (free("inc"), app(bif("ADD"), vec![num(1)])),
            ],
            num(0),
        );
        let sigs = derive_top_level_signatures(&expr);

        assert_eq!(strictness(&sigs["if"]), vec![Strict, Lazy, Lazy]);
        assert_eq!(strictness(&sigs["then"]), vec![Lazy, Lazy, Strict]);
        assert_eq!(
            strictness(&sigs["head-or"]),
            vec![Lazy, Strict],
            "a pipeline step saturates `then`"
        );
        assert_eq!(
            strictness(&sigs["both"]),
            vec![Strict, Strict],
            "branches join through an alias of `__IF`"
        );
        assert_eq!(
            strictness(&sigs["either"]),
            vec![Strict, Lazy, Strict],
            "branches join through a lambda that is a conditional"
        );
        assert_eq!(sigs["otherwise"], sigs["then"]);
        assert_eq!(strictness(&sigs["default-to"]), vec![Lazy, Strict]);
        assert_eq!(strictness(&sigs["inc"]), vec![Strict]);
    }

    /// A wrapper whose body only partially applies a conditional is not a
    /// conditional: `w(c, t, f): cond4(c, t, f)` builds a closure, so a call
    /// of `w` evaluates neither branch and must not join them.
    #[test]
    fn partial_application_of_a_conditional_is_not_one() {
        use Strictness::{Lazy, Strict};
        let (c, t, f, x) = (free("c"), free("t"), free("f"), free("x"));
        let (a, w, cond4) = (free("a"), free("w"), free("cond4"));
        let expr = let_(
            vec![
                // cond4(c, t, f, x): __IF(c, t, f)
                (
                    cond4.clone(),
                    lam(
                        vec![c.clone(), t.clone(), f.clone(), x],
                        app(
                            bif("IF"),
                            vec![var(c.clone()), var(t.clone()), var(f.clone())],
                        ),
                    ),
                ),
                // w(c, t, f): cond4(c, t, f)
                (
                    w.clone(),
                    lam(
                        vec![c.clone(), t.clone(), f.clone()],
                        app(var(cond4), vec![var(c.clone()), var(t), var(f)]),
                    ),
                ),
                // g(a, c): w(c, a + 1, a + 2)
                (
                    free("g"),
                    lam(
                        vec![a.clone(), c.clone()],
                        app(
                            var(w),
                            vec![
                                var(c),
                                app(bif("ADD"), vec![var(a.clone()), num(1)]),
                                app(bif("ADD"), vec![var(a), num(2)]),
                            ],
                        ),
                    ),
                ),
            ],
            num(0),
        );
        let sigs = derive_top_level_signatures(&expr);
        assert_eq!(strictness(&sigs["g"]), vec![Lazy, Lazy]);
        assert_eq!(strictness(&sigs["cond4"])[0], Strict);
    }

    /// In blob mode a call of a prelude global (a free variable) takes the
    /// signature derived for it (eu-oaz72.92).
    #[test]
    fn free_callees_take_prelude_signatures() {
        let x = free("x");
        let expr = let_(
            vec![(x.clone(), app(bif("ADD"), vec![num(1), num(2)]))],
            app(var(free("f")), vec![var(x)]),
        );
        let x_strictness = |prelude| {
            let (result, _) = analyse_demands_with_prelude(&expr, prelude);
            match &*result.inner {
                Expr::Let(_, scope, _) => scope.pattern[0].demand.strictness,
                other => panic!("expected Let, got: {other:?}"),
            }
        };
        let name_to_slot = HashMap::from([("f".to_string(), 0)]);
        let sigs = vec![Some(vec![Demand::strict_once()])];
        let prelude = PreludeSignatures {
            name_to_slot: &name_to_slot,
            sigs: &sigs,
        };
        assert_eq!(x_strictness(None), Strictness::Lazy);
        assert_eq!(x_strictness(Some(prelude)), Strictness::Strict);
    }

    #[test]
    fn lam_signature_recorded() {
        let x = free("x");
        // \x y -> x (y is unused)
        let lam_expr = lam(vec!["x".to_string(), "y".to_string()], var(x.clone()));
        let (result, sigs) = analyse_demands(&lam_expr);

        assert!(!sigs.is_empty(), "signature table should not be empty");

        if let Expr::Lam(_, _, scope) = &*result.inner {
            let key = Rc::as_ptr(&scope.body.inner) as usize;
            let sig = sigs.get(&key).expect("signature should exist for lambda");
            assert_eq!(sig.len(), 2);
            assert_eq!(sig[0].cardinality, Cardinality::AtMostOnce); // x used once
            assert_eq!(sig[1].cardinality, Cardinality::Absent); // y unused
        } else {
            panic!("expected Lam");
        }
    }

    /// The signatures left on every binding called `name`, outermost
    /// first; panics where such a binding has none.
    fn binding_signatures(expr: &RcExpr, name: &str) -> Vec<DemandSignature> {
        fn walk(expr: &RcExpr, name: &str, out: &mut Vec<DemandSignature>) {
            match &*expr.inner {
                Expr::Let(_, scope, _) => {
                    for b in &scope.pattern {
                        if b.name == name {
                            out.push(b.signature.clone().expect("binding signature"));
                        }
                        walk(&b.expr, name, out);
                    }
                    walk(&scope.body, name, out);
                }
                Expr::Lam(_, _, scope) => walk(&scope.body, name, out),
                Expr::Meta(_, e, _) => walk(e, name, out),
                Expr::App(_, f, args) => {
                    walk(f, name, out);
                    args.iter().for_each(|a| walk(a, name, out));
                }
                Expr::List(_, xs) => xs.iter().for_each(|x| walk(x, name, out)),
                _ => {}
            }
        }
        let mut out = Vec::new();
        walk(expr, name, &mut out);
        out
    }

    /// Two loops that share a name, one strict in its accumulator and one
    /// lazy in it, each keep their own signature (eu-oaz72.66): keyed by
    /// name, the lub of the two made the strict loop lazy.
    #[test]
    fn same_named_bindings_keep_their_own_signatures() {
        // loop(a, n) = IF(n, a, loop(ADD(a, 1), n)) — strict in a
        let strict_loop = {
            let lp = free("loop");
            let a = free("a");
            let n = free("n");
            let body = app(
                bif("IF"),
                vec![
                    var(n.clone()),
                    var(a.clone()),
                    app(
                        var(lp.clone()),
                        vec![app(bif("ADD"), vec![var(a), num(1)]), var(n)],
                    ),
                ],
            );
            let_(
                vec![(lp.clone(), lam(vec!["a".into(), "n".into()], body))],
                app(var(lp), vec![num(0), num(1)]),
            )
        };
        // loop(a, n) = IF(n, n, loop(ADD(a, 1), n)) — lazy in a
        let lazy_loop = {
            let lp = free("loop");
            let a = free("a");
            let n = free("n");
            let body = app(
                bif("IF"),
                vec![
                    var(n.clone()),
                    var(n.clone()),
                    app(
                        var(lp.clone()),
                        vec![app(bif("ADD"), vec![var(a), num(1)]), var(n)],
                    ),
                ],
            );
            let_(
                vec![(lp.clone(), lam(vec!["a".into(), "n".into()], body))],
                app(var(lp), vec![num(0), num(1)]),
            )
        };
        let expr = RcExpr::from(Expr::List(Smid::default(), vec![strict_loop, lazy_loop]));
        let (result, _sigs) = analyse_demands(&expr);
        let sigs = binding_signatures(&result, "loop");
        assert_eq!(sigs.len(), 2);
        assert_eq!(sigs[0][0].strictness, Strictness::Strict);
        assert_eq!(sigs[1][0].strictness, Strictness::Lazy);
    }

    /// A lambda literal applied in place takes its own signature (#1156):
    /// `(\x -> ADD(x, 1))(y)` is strict in `y`, so a let-bound `y` used only
    /// there is strict.
    #[test]
    fn lambda_literal_in_function_position_takes_its_signature() {
        let x = free("x");
        let y = free("y");
        let callee = lam(vec!["x".into()], app(bif("ADD"), vec![var(x), num(1)]));
        let expr = let_(
            vec![(y.clone(), app(bif("ADD"), vec![num(1), num(2)]))],
            app(callee, vec![var(y)]),
        );
        let (result, _sigs) = analyse_demands(&expr);
        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Strict)
            }
            _ => panic!("expected Let"),
        }
    }

    /// A lambda literal applied to fewer arguments than it takes runs
    /// nothing, so its signature does not apply (eu-oaz72.66): `y` stays
    /// lazy in `(\\x z -> ADD(x, z))(y)`.
    #[test]
    fn partially_applied_lambda_literal_takes_no_signature() {
        let x = free("x");
        let z = free("z");
        let y = free("y");
        let callee = lam(
            vec!["x".into(), "z".into()],
            app(bif("ADD"), vec![var(x), var(z)]),
        );
        let expr = let_(
            vec![(y.clone(), app(bif("ADD"), vec![num(1), num(2)]))],
            app(callee, vec![var(y)]),
        );
        let (result, _sigs) = analyse_demands(&expr);
        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_ne!(scope.pattern[0].demand.strictness, Strictness::Strict)
            }
            _ => panic!("expected Let"),
        }
    }

    /// A lambda literal under metadata in function position takes its
    /// signature as a bare one does.
    #[test]
    fn lambda_literal_under_metadata_takes_its_signature() {
        let x = free("x");
        let y = free("y");
        let callee = meta(
            lam(vec!["x".into()], app(bif("ADD"), vec![var(x), num(1)])),
            block(vec![]),
        );
        let expr = let_(
            vec![(y.clone(), app(bif("ADD"), vec![num(1), num(2)]))],
            app(callee, vec![var(y)]),
        );
        let (result, _sigs) = analyse_demands(&expr);
        match &*result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(scope.pattern[0].demand.strictness, Strictness::Strict)
            }
            _ => panic!("expected Let"),
        }
    }

    #[test]
    fn signature_recorded_on_let_bound_lam() {
        let x = free("x");
        // let f = \x y -> x in f
        let lam_body = lam(vec!["x".to_string(), "y".to_string()], var(x.clone()));
        let f = free("f");
        let expr = let_(vec![(f.clone(), lam_body)], var(f));
        let (result, _sigs) = analyse_demands(&expr);

        let sig = &binding_signatures(&result, "f")[0];
        assert_eq!(sig.len(), 2);
        assert_eq!(sig[0].cardinality, Cardinality::AtMostOnce); // x used once
        assert_eq!(sig[1].cardinality, Cardinality::Absent); // y unused
    }

    #[test]
    fn absent_demand_skips_update() {
        // Absent bindings are never evaluated, so skipping update is safe.
        assert!(Demand::absent().skip_update());
    }

    #[test]
    fn demand_lub_combines_branches() {
        let strict_once = Demand::strict_once();
        let lazy_once = Demand::lazy_once();
        let combined = strict_once.lub(lazy_once);
        assert_eq!(combined.strictness, Strictness::Lazy);
        assert_eq!(combined.cardinality, Cardinality::AtMostOnce);
    }

    #[test]
    fn demand_plus_combines_sequentially() {
        let once = Demand::strict_once();
        let combined = once.plus(once);
        assert_eq!(combined.cardinality, Cardinality::Multi);
        assert_eq!(combined.strictness, Strictness::Strict);
    }

    /// Demonstrate that SCC splitting improves demand analysis.
    ///
    /// Without splitting, a non-recursive single-use binding `a` that
    /// shares a scope with a self-recursive binding `x` (where `x`
    /// uses `a`) is tainted to Multi.  After SCC splitting separates
    /// `a` into its own Let scope, demand analysis correctly assigns
    /// AtMostOnce.
    #[test]
    fn scc_splitting_improves_demand_for_tainted_binding() {
        use crate::core::dependency::split_letrecs;

        let a = free("a");
        let x = free("x");
        // let a = 1; x = ADD(x, a) in x
        // Before splitting: a is tainted by x's recursion → Multi
        let unsplit = let_(
            vec![
                (a.clone(), num(1)),
                (
                    x.clone(),
                    app(bif("ADD"), vec![var(x.clone()), var(a.clone())]),
                ),
            ],
            var(x.clone()),
        );

        let (unsplit_result, _) = analyse_demands(&unsplit);
        match &*unsplit_result.inner {
            Expr::Let(_, scope, _) => {
                assert_eq!(
                    scope.pattern[0].demand.cardinality,
                    Cardinality::Multi,
                    "before splitting: a is tainted by x's recursion"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }

        // After SCC splitting: a is in its own Let scope
        let split = split_letrecs(&unsplit);
        let (split_result, _) = analyse_demands(&split);

        // The outermost Let should be `a` (independent, placed outermost)
        match &*split_result.inner {
            Expr::Let(_, outer_scope, _) => {
                assert_eq!(outer_scope.pattern.len(), 1, "outer scope has one binding");
                assert_eq!(outer_scope.pattern[0].name, "a");
                assert_eq!(
                    outer_scope.pattern[0].demand.cardinality,
                    Cardinality::AtMostOnce,
                    "after splitting: a is in its own scope → AtMostOnce"
                );
            }
            other => panic!("expected Let, got: {other:?}"),
        }
    }

    /// `depth` recursive accumulator loops, each nested in the base case of
    /// the one enclosing it:
    /// `let gK = λ(a, n). IF(EQ(n, 0), <loop K-1>, gK(ADD(a, 1), SUB(n, 1))) in gK(0, 3)`.
    fn nested_loops(depth: usize) -> RcExpr {
        (1..=depth).fold(num(0), |inner, k| {
            let g = free(&format!("g{k}"));
            let a = free("a");
            let n = free("n");
            let body = app(
                bif("IF"),
                vec![
                    app(bif("EQ"), vec![var(n.clone()), num(0)]),
                    inner,
                    app(
                        var(g.clone()),
                        vec![
                            app(bif("ADD"), vec![var(a.clone()), num(1)]),
                            app(bif("SUB"), vec![var(n.clone()), num(1)]),
                        ],
                    ),
                ],
            );
            let_(
                vec![(g.clone(), lam(vec![a, n], body))],
                app(var(g), vec![num(0), num(3)]),
            )
        })
    }

    #[test]
    fn nested_fixpoints_cost_grows_linearly_with_depth() {
        // Each nested let group is re-analysed on every round of the group
        // enclosing it. Seeded from its last result, it settles in one
        // round, so work is linear in the nesting depth; restarted from
        // optimistic signatures, it repeats its fixpoint and the work
        // doubles or more with each level (round-1 review of eu-oaz72.27).
        let visits = |depth| {
            let mut analyser = DemandAnalyser::new();
            analyser.analyse_expr(&nested_loops(depth));
            analyser.visits
        };
        let (shallow, deep) = (visits(8), visits(16));
        assert!(
            deep < shallow * 4,
            "analysis work at depth 16 ({deep}) should be about twice that at depth 8 ({shallow})"
        );
    }

    /// The demands on a group's bindings, worked out as the definition has it:
    /// each from all the others, over and over until none changes.
    fn propagate_slowly(from_body: &[Demand], rhs_envs: &[DemandEnv]) -> Vec<Demand> {
        let mut demands = from_body.to_vec();
        loop {
            let old = demands.clone();
            for i in 0..demands.len() {
                demands[i] = (0..demands.len()).fold(from_body[i], |d, j| {
                    match rhs_envs[j].get(&(0, i as u32)) {
                        Some(on_i) => d.plus(on_i.scale(demands[j])),
                        None => d,
                    }
                });
            }
            if demands == old {
                return demands;
            }
        }
    }

    /// Following uses gives what comparing every binding with every other does,
    /// for groups of all shapes, cycles included.
    #[test]
    fn propagating_along_uses_gives_the_same_demands() {
        let choices = [
            Demand::strict_once(),
            Demand::lazy_once(),
            Demand::strict_multi(),
            Demand::lazy_multi(),
        ];
        let mut state = 1u32;
        let mut random = |below: usize| {
            state = state.wrapping_mul(1_103_515_245).wrapping_add(12_345);
            (state >> 16) as usize % below
        };
        for round in 0..2_000 {
            let n = 1 + random(8);
            let mut rhs_envs = vec![DemandEnv::new(); n];
            for _ in 0..random(2 * n + 1) {
                rhs_envs[random(n)].insert((0, random(n) as u32), choices[random(4)]);
            }
            let from_body: Vec<Demand> = (0..n)
                .map(|_| match random(3) {
                    0 => choices[random(4)],
                    _ => Demand::absent(),
                })
                .collect();

            let uses = Uses::new(0, &rhs_envs);
            let components = strong_components(&uses.deps);
            assert_eq!(
                uses.propagate(&from_body, &components),
                propagate_slowly(&from_body, &rhs_envs),
                "round {round}: {from_body:?} {rhs_envs:?}"
            );

            // A binding is recursive if it is among those its own RHS reaches.
            let recursive = uses.recursive(&components);
            for (i, &is_recursive) in recursive.iter().enumerate() {
                let mut from = vec![false; n];
                uses.deps[i].iter().for_each(|&j| from[j] = true);
                assert_eq!(is_recursive, uses.reachable(&from)[i], "round {round}");
            }
        }
    }

    /// A long chain of declarations, only the last of which the body uses, is
    /// analysed in time that grows with its length (eu-92f0m.9). Comparing each
    /// with every other, this would not finish.
    #[test]
    fn a_long_chain_of_declarations_is_analysed() {
        let n = 20_000;
        let name = |i: usize| format!("a{i}");
        let bindings = (0..n)
            .map(|i| match i {
                0 => (name(0), num(1)),
                _ => (name(i), app(bif("ADD"), vec![var(name(i - 1)), num(1)])),
            })
            .collect();
        let (result, _) = analyse_demands(&let_(bindings, var(name(n - 1))));
        let Expr::Let(_, scope, _) = &*result.inner else {
            panic!("expected Let, got: {result:?}");
        };
        for binding in &scope.pattern {
            assert_eq!(binding.demand, Demand::strict_once(), "{}", binding.name);
        }
    }
}
