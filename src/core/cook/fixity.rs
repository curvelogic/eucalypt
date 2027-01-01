//! Distribute fixity metadata from definition site to call site.
use crate::common::sourcemap::{Smid, SourceMap};
use crate::core::binding::{CoreBinding, Scope, Var};
use crate::core::error::CoreError;
use crate::core::expr::*;
use crate::core::typecheck::check::{extract_string_literal, is_bool_true, is_normal_identifier};
use std::collections::HashMap;

pub fn distribute(expr: RcExpr) -> Result<RcExpr, CoreError> {
    Distributor::default().dist(expr)
}

/// Distribute fixities with a seed frame of prelude operator metadata.
///
/// Used on the blob path where the prelude source is not merged into the
/// expression but its operators must still be visible during cook.  The seed
/// frame has lower priority than operators defined in `expr` (user operators
/// shadow prelude operators because `env.get` searches from the top of the
/// stack, and the seed frame is pushed first / sits at the bottom).
pub fn distribute_with_prelude(
    expr: RcExpr,
    prelude_operators: &HashMap<String, crate::driver::unit_interface::OperatorInfo>,
) -> Result<RcExpr, CoreError> {
    let mut d = Distributor::default();
    let seed_frame: Frame = prelude_operators
        .iter()
        .map(|(name, info)| (name.clone(), (info.smid, info.fixity, info.precedence)))
        .collect();
    d.define(seed_frame);
    d.dist(expr)
}

/// Extract type annotation strings for operator bindings from the raw
/// (pre-cook) expression.
///
/// Before `distribute_fixities` (which strips `Meta` wrappers from operator
/// definitions), this function collects the `type:` annotation associated with
/// each operator binding so the type checker can use them for constraint
/// discharge even after cook has removed the metadata.
///
/// Returns a map from operator name (e.g. `"<"`, `">"`) to annotation string.
pub fn extract_operator_type_strings(expr: &RcExpr) -> HashMap<String, String> {
    let mut map = HashMap::new();
    collect_operator_type_strings(expr, &mut map);
    map
}

fn collect_operator_type_strings(expr: &RcExpr, out: &mut HashMap<String, String>) {
    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            // Walk bindings: check each value for an operator with type annotation.
            // We only open one Let level shallowly here because `dist()` is called
            // on the closed form; the body (which may contain nested Lets from user
            // files merged with the prelude) is walked recursively.
            for b in &scope.pattern {
                if let Some(type_str) = extract_op_type_string(&b.expr) {
                    out.insert(b.name.clone(), type_str);
                }
            }
            // Recurse into the Let body (may contain nested Lets).
            collect_operator_type_strings(&scope.body, out);
        }
        // Peek through Meta wrappers — the merged expression is wrapped in a
        // unit-level Meta node before the outer prelude Let.
        Expr::Meta(_, inner, _) => collect_operator_type_strings(inner, out),
        _ => {}
    }
}

/// Given a binding value, extract its `type:` annotation if it wraps an
/// operator definition (`Operator` node inside zero or more `Meta` layers).
fn extract_op_type_string(value: &RcExpr) -> Option<String> {
    match &*value.inner {
        Expr::Meta(_, inner, meta_block) => {
            // If the inner expression is (or contains) an Operator, extract
            // the type: string from this Meta block.
            if contains_operator(inner) {
                extract_type_str_from_block(meta_block).or_else(|| extract_op_type_string(inner))
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Returns `true` if `expr` is, or wraps (via Meta layers), an `Operator` node.
fn contains_operator(expr: &RcExpr) -> bool {
    match &*expr.inner {
        Expr::Operator(_, _, _, _) => true,
        Expr::Meta(_, inner, _) => contains_operator(inner),
        _ => false,
    }
}

/// Extract the value of the `type:` key from a block expression, if present.
fn extract_type_str_from_block(block_expr: &RcExpr) -> Option<String> {
    let block = match &*block_expr.inner {
        Expr::Block(_, b) => b,
        _ => return None,
    };
    let type_expr = block.get("type")?;
    extract_str_literal(type_expr)
}

fn extract_str_literal(expr: &RcExpr) -> Option<String> {
    match &*expr.inner {
        Expr::Literal(_, Primitive::Str(s)) => Some(s.clone()),
        // s"..." type-data literals are accepted as type annotation strings.
        Expr::Literal(_, Primitive::TypeData(s)) => Some(s.clone()),
        _ => None,
    }
}

type OpMeta = (Smid, Fixity, Precedence);
type Frame = HashMap<String, OpMeta>;

/// The entries of a declaration's metadata that the type checker reads, or
/// `None` if it has none.
///
/// Only an entry written as a string or `true` counts, since the checker
/// ignores any other. So what is kept names nothing that could be unresolved.
fn typing_metadata(meta: &RcExpr) -> Option<RcExpr> {
    filter_metadata(meta, is_typing_entry)
}

/// Whether the type checker reads this entry of a declaration's metadata.
fn is_typing_entry(key: &str, value: &RcExpr) -> bool {
    matches!(key, "type" | "type-def" | "result-def")
        && (extract_string_literal(value).is_some() || is_bool_true(value))
}

/// The entries of the metadata block `meta` to `keep`, or `None` if it is no
/// block or that leaves none.
fn filter_metadata(meta: &RcExpr, keep: impl Fn(&str, &RcExpr) -> bool) -> Option<RcExpr> {
    let Expr::Block(smid, block) = &*meta.inner else {
        return None;
    };
    let kept: BlockMap<RcExpr> = block
        .iter()
        .filter(|(key, value)| keep(key, value))
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect();
    (!kept.is_empty()).then(|| RcExpr::from(Expr::Block(*smid, kept)))
}

/// Whether `smid` is not a location in a user's file, but in a library that
/// comes with `eu`.
fn is_in_library(smid: Smid, source_map: &SourceMap) -> bool {
    source_map
        .source_info_for_smid(smid)
        .and_then(|info| info.file)
        .is_none_or(|file| !source_map.is_user_file(file))
}

/// Take the typing metadata off the library operators in the lets around the
/// program, once the type checker has read it.
///
/// A program that passes `+` as a value would otherwise go through the
/// metadata each time the operator is called.
pub fn drop_library_operator_types(expr: &RcExpr, source_map: &SourceMap) -> RcExpr {
    match &*expr.inner {
        Expr::Let(smid, scope, kind) => {
            let mut scope = scope.clone();
            for binding in &mut scope.pattern {
                if is_normal_identifier(&binding.name) {
                    continue;
                }
                while let Expr::Meta(smid, operator, meta) = &*binding.expr.inner {
                    if !is_in_library(*smid, source_map)
                        || typing_metadata(meta).as_ref() != Some(meta)
                    {
                        break;
                    }
                    binding.expr = operator.clone();
                }
            }
            scope.body = drop_library_operator_types(&scope.body, source_map);
            RcExpr::from(Expr::Let(*smid, scope, *kind))
        }
        Expr::Meta(smid, inner, meta) => RcExpr::from(Expr::Meta(
            *smid,
            drop_library_operator_types(inner, source_map),
            meta.clone(),
        )),
        _ => expr.clone(),
    }
}

/// Distribute maintains state as we traverse through the tree
/// accumulating correspondence between names and operator metadata
///
/// The scopes stay closed throughout: a variable that a let binds is matched
/// with the operator of its name as that let sees it. Opening each let and
/// closing it again would cost the size of everything in it, at every level.
#[derive(Default)]
pub struct Distributor {
    /// The operators of each name, outermost first, with how many scopes
    /// enclose its definition: 0 for the prelude's, and one more than the
    /// position of its let in `scopes` for the rest.
    operators: HashMap<String, Vec<(usize, OpMeta)>>,
    /// Whether each scope around the current expression is a let's, innermost
    /// last. The others are lambdas', which define no operators.
    scopes: Vec<bool>,
}

impl Distributor {
    /// If an expression defines an operator, strip off (and return)
    /// the operator metadata and expose the operator callable.
    ///
    /// An operator keeps the part of its metadata that the type checker reads
    /// (see [`typing_metadata`]), so the checker treats it as any other
    /// declaration. `meta` shows that part of a user's operator at run time
    /// unless the operator is inlined, as for a function; a library operator
    /// loses it after the check (see [`drop_library_operator_types`]). The rest
    /// goes, as it always has: evaluation must not see an `export:` or `tag:`
    /// it ignored before.
    fn expose_definition(&self, expr: RcExpr) -> (RcExpr, Option<OpMeta>) {
        match &*expr.inner {
            Expr::Meta(s, e, meta) => {
                let (e, m) = self.expose_definition(e.clone());
                if m.is_some() {
                    match typing_metadata(meta) {
                        Some(typing) => (RcExpr::from(Expr::Meta(*s, e, typing)), m),
                        _ => (e, m),
                    }
                } else {
                    (expr, None)
                }
            }
            Expr::Operator(s, f, p, _e) => (_e.clone(), Some((*s, *f, *p))),
            _ => (expr, None),
        }
    }

    /// Strip the operator metadata from a let's bindings and construct an
    /// environment frame to record them.
    ///
    /// This is shallow and does not recurse into bindings by itself.
    fn process_bindings(&self, bindings: &[CoreBinding<RcExpr>]) -> (Vec<RcExpr>, Frame) {
        let mut frame = Frame::new();
        let mut values = Vec::with_capacity(bindings.len());

        for binding in bindings {
            let (expr, op_meta) = self.expose_definition(binding.expr.clone());
            values.push(expr);
            if let Some(op_data) = op_meta {
                frame.insert(binding.name.clone(), op_data);
            }
        }

        (values, frame)
    }

    /// Bring the operators in `frame` into scope, returning their names.
    fn define(&mut self, frame: Frame) -> Vec<String> {
        let depth = self.scopes.len();
        let mut names = Vec::with_capacity(frame.len());
        for (name, op) in frame {
            names.push(name.clone());
            self.operators.entry(name).or_default().push((depth, op));
        }
        names
    }

    /// Take the operators last defined with these names out of scope.
    fn undefine(&mut self, names: Vec<String>) {
        for name in names {
            if let Some(ops) = self.operators.get_mut(&name) {
                ops.pop();
            }
        }
    }

    /// The operator `name`, as seen from inside the outermost `depth` scopes.
    fn operator(&self, name: &str, depth: usize) -> Option<&OpMeta> {
        let ops = self.operators.get(name)?;
        let (_, op) = ops.iter().rev().find(|(at, _)| *at <= depth)?;
        Some(op)
    }

    /// The operator a variable refers to, if it does.
    fn operator_for(&self, var: &Var) -> Option<&OpMeta> {
        match var {
            Var::Free(name) => self.operator(name, self.scopes.len()),
            Var::Bound(bv) => {
                let depth = self.scopes.len().checked_sub(bv.scope as usize)?;
                let is_let = depth.checked_sub(1).is_some_and(|i| self.scopes[i]);
                let name = bv.name.as_deref().filter(|_| is_let)?;
                self.operator(name, depth)
            }
        }
    }

    /// Distribute fixity and precedence data from definitions to call sites.
    pub fn dist(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        match &*expr.inner {
            Expr::Let(s, scope, t) => {
                let (values, ops) = self.process_bindings(&scope.pattern);

                self.scopes.push(true);
                let names = self.define(ops);

                let pattern = scope
                    .pattern
                    .iter()
                    .zip(values)
                    .map(|(b, value)| Ok(CoreBinding::new(b.name.clone(), self.dist(value)?)))
                    .collect::<Result<_, CoreError>>()?;
                let body = self.dist(scope.body.clone())?;

                self.undefine(names);
                self.scopes.pop();

                Ok(RcExpr::from(Expr::Let(*s, Scope { pattern, body }, *t)))
            }
            Expr::Lam(_, _, _) => {
                self.scopes.push(false);
                let ret = expr.try_walk(|x| self.dist(x.clone()));
                self.scopes.pop();
                ret
            }
            Expr::Var(call_smid, var) => {
                if let Some((def_smid, fixity, precedence)) = self.operator_for(var) {
                    // Prefer the call-site Smid (from the user's source) over the
                    // definition-site Smid (from the prelude) so that infix operator
                    // applications carry a source location pointing at the actual
                    // usage, not the operator's definition.
                    let smid = if call_smid.is_valid() {
                        *call_smid
                    } else {
                        *def_smid
                    };
                    Ok(RcExpr::from(Expr::Operator(
                        smid,
                        *fixity,
                        *precedence,
                        expr,
                    )))
                } else {
                    Ok(expr)
                }
            }
            _ => expr.try_walk(|x| self.dist(x.clone())),
        }
    }
}

#[cfg(test)]
pub mod tests {
    use super::acore::*;
    use super::*;
    use crate::core::binding::BoundVar;

    #[test]
    pub fn test_sample_1() {
        let plus = free("+");
        let minus = free("-");

        let expr = let_(
            vec![
                (plus.clone(), infixl(50, bif("FOO"))),
                (minus.clone(), infixl(50, bif("BAR"))),
            ],
            soup(vec![num(1), var(plus.clone()), num(2)]),
        );

        let expected = let_(
            vec![(plus.clone(), bif("FOO")), (minus, bif("BAR"))],
            soup(vec![num(1), infixl(50, var(plus)), num(2)]),
        );

        assert_eq!(distribute(expr).unwrap(), expected);
    }

    #[test]
    pub fn test_sample_2() {
        let plus = free("+");
        let minus = free("-");

        let expr = let_(
            vec![(plus.clone(), infixl(50, bif("FOO")))],
            let_(
                vec![(minus.clone(), infixl(50, bif("BAR")))],
                soup(vec![num(1), var(plus.clone()), num(2)]),
            ),
        );

        let expected = let_(
            vec![(plus.clone(), bif("FOO"))],
            let_(
                vec![(minus, bif("BAR"))],
                soup(vec![num(1), infixl(50, var(plus)), num(2)]),
            ),
        );

        assert_eq!(distribute(expr).unwrap(), expected);
    }

    #[test]
    pub fn test_sample_3() {
        let plus = free("+");
        let minus = free("-");

        let expr = let_(
            vec![
                (plus.clone(), infixl(50, bif("FOO"))),
                (minus.clone(), infixr(90, bif("BAR"))),
            ],
            soup(vec![num(1), var(minus.clone()), num(2)]),
        );

        let expected = let_(
            vec![(plus, bif("FOO")), (minus.clone(), bif("BAR"))],
            soup(vec![num(1), infixr(90, var(minus)), num(2)]),
        );

        assert_eq!(distribute(expr).unwrap(), expected);
    }

    #[test]
    fn library_operators_lose_their_types_and_others_keep_them() {
        let mut source_map = SourceMap::new();
        let user = source_map.add(0, codespan::Span::new(0, 1));
        let typed = |at: Smid| {
            let metadata = Expr::Block(
                Smid::default(),
                [("type".to_string(), str("any → any"))]
                    .into_iter()
                    .collect(),
            );
            RcExpr::from(Expr::Meta(at, num(1), RcExpr::from(metadata)))
        };
        let program = |library_operator: RcExpr| {
            let_(
                vec![
                    (free("+"), library_operator),
                    (free("f"), typed(Smid::default())),
                ],
                let_(vec![(free("-"), typed(user))], num(2)),
            )
        };
        assert_eq!(
            drop_library_operator_types(&program(typed(Smid::default())), &source_map),
            program(num(1))
        );
    }

    /// A variable is the operator that its name means where it is bound, and
    /// one bound by a lambda is none.
    #[test]
    fn an_operator_is_found_through_other_scopes() {
        let plus = || free("+");
        let uses = |op: fn(RcExpr) -> RcExpr| soup(vec![num(1), op(var(plus())), num(2)]);
        let program = |outer: RcExpr, inner: RcExpr, outer_use, inner_use| {
            let_(
                vec![(plus(), outer), (free("a"), uses(outer_use))],
                lam(
                    vec![free("x")],
                    let_(
                        vec![(free("b"), uses(outer_use))],
                        list(vec![
                            let_(vec![(plus(), inner)], uses(inner_use)),
                            lam(vec![plus()], uses(|v| v)),
                            uses(outer_use),
                        ]),
                    ),
                ),
            )
        };
        assert_eq!(
            distribute(program(
                infixl(50, bif("FOO")),
                infixr(90, bif("BAR")),
                |v| v,
                |v| v
            ))
            .unwrap(),
            program(bif("FOO"), bif("BAR"), |v| infixl(50, v), |v| infixr(90, v))
        );
    }

    /// A variable bound outside a let that defines an operator of the same name
    /// does not refer to that operator.
    #[test]
    fn a_shadowed_operator_keeps_its_fixity() {
        let outer = Expr::Var(
            Smid::default(),
            Var::Bound(BoundVar {
                scope: 1,
                binder: 0,
                name: Some(free("+")),
            }),
        );
        let inner_let = Scope {
            pattern: vec![CoreBinding::new(free("+"), infixr(90, bif("BAR")))],
            body: RcExpr::from(outer.clone()),
        };
        let program = Scope {
            pattern: vec![CoreBinding::new(free("+"), infixl(50, bif("FOO")))],
            body: RcExpr::from(Expr::Let(Smid::default(), inner_let, LetType::OtherLet)),
        };
        let program = RcExpr::from(Expr::Let(Smid::default(), program, LetType::OtherLet));

        let distributed = distribute(program).unwrap();
        let expected = infixl(50, RcExpr::from(outer));
        assert!(distributed.any_node(|e| *e == *expected.inner));
    }
}
