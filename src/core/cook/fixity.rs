//! Distribute fixity metadata from definition site to call site.
use crate::common::environment::SimpleEnvironment;
use crate::common::sourcemap::{Smid, SourceMap};
use crate::core::binding::Var;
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
#[cfg(not(target_arch = "wasm32"))]
pub fn distribute_with_prelude(
    expr: RcExpr,
    prelude_operators: &HashMap<String, crate::driver::unit_interface::OperatorInfo>,
) -> Result<RcExpr, CoreError> {
    let mut d = Distributor::default();
    let seed_frame: Frame = prelude_operators
        .iter()
        .map(|(name, info)| (name.clone(), (info.smid, info.fixity, info.precedence)))
        .collect();
    d.env.push(seed_frame);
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

type Binding = (String, RcExpr);
type OpMeta = (Smid, Fixity, Precedence);
type Frame = HashMap<String, OpMeta>;
type Env = SimpleEnvironment<String, OpMeta>;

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
#[derive(Default)]
pub struct Distributor {
    env: Env,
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

    /// Strip the operator metadata from bindings and construct an
    /// environment frame to record them.
    ///
    /// This is shallow and does not recurse into bindings by itself.
    fn process_bindings(&self, bindings: &[Binding]) -> (Vec<Binding>, Frame) {
        let mut frame = Frame::new();
        let mut rebound = Vec::new();

        for (name, value) in bindings {
            let (expr, op_meta) = self.expose_definition(value.clone());
            rebound.push((name.clone(), expr));
            if let Some(op_data) = op_meta {
                frame.insert(name.clone(), op_data);
            }
        }

        (rebound, frame)
    }

    /// Distribute fixity and precedence data from definitions to call sites.
    pub fn dist(&mut self, expr: RcExpr) -> Result<RcExpr, CoreError> {
        match &*expr.inner {
            Expr::Let(s, scope, t) => {
                // Open the scope fully (both binding values and body), mirroring
                // the original `scope.clone().unbind()` from the moniker API.
                // This is necessary so that `dist` can find operator free
                // variables inside binding values as well as in the body.
                let (open_bindings, body) = open_let_scope_full(scope);

                let (mut new_bindings, ops) = self.process_bindings(&open_bindings);

                self.env.push(ops);

                for (_, value) in &mut new_bindings {
                    *value = self.dist(value.clone())?;
                }

                // Re-close both the binding values and the body with
                // `close_let_scope` (equivalent to moniker's `Scope::new`).
                let ret = RcExpr::from(Expr::Let(
                    *s,
                    close_let_scope(new_bindings, self.dist(body)?),
                    *t,
                ));

                self.env.pop();

                Ok(ret)
            }
            Expr::Var(call_smid, Var::Free(name)) => {
                if let Some((def_smid, fixity, precedence)) = self.env.get(name) {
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
            _ => expr.walk_safe(&mut |x| self.dist(x)),
        }
    }
}

#[cfg(test)]
pub mod tests {
    use super::acore::*;
    use super::*;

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
}
