//! Post-check alias resolution for `Primitive::TypeData` values.
//!
//! After the type checker runs and builds the complete alias map (from
//! `type-def:` and `types:` metadata), this pass walks the core
//! expression tree and resolves any `Type::Var` references inside
//! `TypeData` strings that correspond to known aliases.
//!
//! Without this pass, s-strings like `s"Shape"` are parsed as
//! `Type::Var("Shape")` but never resolved — `to-data` projects them
//! as `[:t-var :Shape]` and `to-spec` treats them as `any?`, so
//! `match?` always returns true.

use std::collections::HashMap;

use crate::common::depth::{MAX_EXPANDED_TYPE_DEPTH, MAX_EXPANDED_TYPE_SIZE};
use crate::core::error::CoreError;
use crate::core::expr::{Expr, Primitive, RcExpr};
use crate::core::typecheck::parse::{parse_scheme, render_scheme, ParseError};
use crate::core::typecheck::types::Type;

use super::check::contains_var_named;

/// Walk `ty`, replacing every `Type::Var(name)` that appears in the alias
/// map with its registered concrete type.
///
/// An alias that names itself becomes a recursive `Type::Mu`.
///
/// It is an error for the result to be nested past [`MAX_EXPANDED_TYPE_DEPTH`],
/// too deep to check or to read again, or to have more than
/// [`MAX_EXPANDED_TYPE_SIZE`] parts: aliases that each name the next one twice
/// double the type at every step.
pub(super) fn resolve_aliases(
    ty: Type,
    aliases: &HashMap<String, Type>,
) -> Result<Type, ParseError> {
    resolve_part(ty, aliases, &mut Expansion::default(), 1)
}

/// How far the expansion of one type has got.
#[derive(Default)]
struct Expansion {
    /// The aliases being replaced: one met again stays a back-reference.
    resolving: Vec<String>,
    /// The parts of the type visited so far.
    size: usize,
}

/// Expand `ty`, which is at `level` in the whole type.
fn resolve_part(
    ty: Type,
    aliases: &HashMap<String, Type>,
    expansion: &mut Expansion,
    level: usize,
) -> Result<Type, ParseError> {
    expansion.size += 1;
    if expansion.size > MAX_EXPANDED_TYPE_SIZE {
        return Err(ParseError::expanded_too_large());
    }
    if level > MAX_EXPANDED_TYPE_DEPTH {
        return Err(ParseError::expanded_too_deep());
    }
    let mut below = |part: Type| resolve_part(part, aliases, expansion, level + 1);
    Ok(match ty {
        Type::Var(ref v, _) => {
            if let Some(alias_ty) = aliases.get(&v.0) {
                if expansion.resolving.contains(&v.0) {
                    // Cycle detected: return the bare Var as a back-reference.
                    return Ok(ty);
                }
                expansion.resolving.push(v.0.clone());
                let resolved = resolve_part(alias_ty.clone(), aliases, expansion, level)?;
                expansion.resolving.pop();
                if contains_var_named(&resolved, &v.0) {
                    Type::Mu(v.clone(), Box::new(resolved))
                } else {
                    resolved
                }
            } else {
                ty
            }
        }
        Type::App(f, x) => Type::App(Box::new(below(*f)?), Box::new(below(*x)?)),
        Type::Con(_) => ty,
        Type::Forall(binders, body) => Type::Forall(binders, Box::new(below(*body)?)),
        Type::Tuple(elems) => Type::Tuple(elems.into_iter().map(below).collect::<Result<_, _>>()?),
        Type::PrefixList { prefix, tail } => {
            let prefix = prefix
                .into_iter()
                .map(&mut below)
                .collect::<Result<_, _>>()?;
            Type::prefix_list(prefix, below(*tail)?)
        }
        Type::Function(a, b) => Type::Function(Box::new(below(*a)?), Box::new(below(*b)?)),
        Type::Record { fields, open, rows } => Type::Record {
            fields: fields
                .into_iter()
                .map(|(k, fp)| {
                    let resolved = below(fp.ty().clone())?;
                    Ok((k, fp.map_type(|_| resolved)))
                })
                .collect::<Result<_, _>>()?,
            open,
            rows,
        },
        Type::Union(variants) => {
            Type::Union(variants.into_iter().map(below).collect::<Result<_, _>>()?)
        }
        Type::Mu(x, body) => Type::Mu(x, Box::new(below(*body)?)),
        Type::Lam(x, body) => Type::Lam(x, Box::new(below(*body)?)),
        other => other,
    })
}

/// Walk the core expression tree, resolving aliases inside every
/// `Primitive::TypeData` value.
///
/// For each `TypeData(s)`:
/// 1. Parse `s` via `parse_scheme`
/// 2. Resolve aliases in the parsed type
/// 3. Re-render and replace with the resolved string
///
/// Nodes without `TypeData` are returned unchanged (sharing the `Rc`).
///
/// A type nested past [`MAX_EXPANDED_TYPE_DEPTH`] levels once resolved is an
/// error at its literal.
pub fn resolve_typedata_aliases(
    expr: &RcExpr,
    aliases: &HashMap<String, Type>,
) -> Result<RcExpr, CoreError> {
    if aliases.is_empty() {
        return Ok(expr.clone());
    }
    resolve_inner(expr, aliases)
}

fn resolve_inner(expr: &RcExpr, aliases: &HashMap<String, Type>) -> Result<RcExpr, CoreError> {
    match &*expr.inner {
        Expr::Literal(smid, Primitive::TypeData(s)) => {
            let Ok((ty, constraints)) = parse_scheme(s) else {
                return Ok(expr.clone());
            };
            let resolved = resolve_aliases(ty, aliases).map_err(|e| {
                CoreError::InvalidEmbedding(
                    format!("invalid type annotation: {}", e.message),
                    *smid,
                )
            })?;
            let new_s = render_scheme(&resolved, &constraints);
            Ok(if new_s != *s {
                RcExpr::from(Expr::Literal(*smid, Primitive::TypeData(new_s)))
            } else {
                expr.clone()
            })
        }
        _ => expr.walk_safe(&mut |e| resolve_inner(&e, aliases)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::sourcemap::Smid;
    use crate::core::typecheck::types::FieldPresence;

    /// `A0: "(A1, A1)"` and so on down to `A<steps>: "number"`.
    fn doubling_aliases(steps: usize) -> HashMap<String, Type> {
        let mut aliases: HashMap<String, Type> = (0..steps)
            .map(|i| {
                let next = format!("(A{0}, A{0})", i + 1);
                (format!("A{i}"), parse_scheme(&next).unwrap().0)
            })
            .collect();
        aliases.insert(format!("A{steps}"), Type::Number);
        aliases
    }

    #[test]
    fn aliases_that_double_the_type_have_a_limit() {
        let first = || parse_scheme("A0").unwrap().0;
        assert!(resolve_aliases(first(), &doubling_aliases(10)).is_ok());
        let error = resolve_aliases(first(), &doubling_aliases(20)).unwrap_err();
        assert!(error.message.contains("type too large"), "{error}");
    }

    #[test]
    fn resolves_alias_in_typedata() {
        // Build an alias map: Shape => {type: symbol, area: number}
        let mut aliases = HashMap::new();
        let shape_type = Type::Record {
            fields: vec![
                (
                    "type".to_string(),
                    FieldPresence::Required(Type::Con("symbol".to_string())),
                ),
                (
                    "area".to_string(),
                    FieldPresence::Required(Type::Con("number".to_string())),
                ),
            ]
            .into_iter()
            .collect(),
            open: false,
            rows: vec![],
        };
        aliases.insert("Shape".to_string(), shape_type);

        // Build a TypeData expression containing `s"Shape"`
        let expr = RcExpr::from(Expr::Literal(
            Smid::default(),
            Primitive::TypeData("Shape".to_string()),
        ));

        let resolved = resolve_typedata_aliases(&expr, &aliases).unwrap();

        // The resolved TypeData should no longer be "Shape"
        if let Expr::Literal(_, Primitive::TypeData(s)) = &*resolved.inner {
            assert!(
                !s.contains("Shape"),
                "expected alias to be resolved, got: {s}"
            );
            assert!(s.contains("type"), "expected record field 'type' in: {s}");
            assert!(s.contains("area"), "expected record field 'area' in: {s}");
        } else {
            panic!("expected Literal(TypeData(...))");
        }
    }

    #[test]
    fn leaves_non_alias_vars_unchanged() {
        let aliases = HashMap::new();
        let expr = RcExpr::from(Expr::Literal(
            Smid::default(),
            Primitive::TypeData("a".to_string()),
        ));

        let resolved = resolve_typedata_aliases(&expr, &aliases).unwrap();
        if let Expr::Literal(_, Primitive::TypeData(s)) = &*resolved.inner {
            assert_eq!(s, "a");
        } else {
            panic!("expected Literal(TypeData(...))");
        }
    }

    #[test]
    fn empty_aliases_is_noop() {
        let aliases = HashMap::new();
        let expr = RcExpr::from(Expr::Literal(
            Smid::default(),
            Primitive::TypeData("Shape".to_string()),
        ));

        let resolved = resolve_typedata_aliases(&expr, &aliases).unwrap();
        assert!(std::rc::Rc::ptr_eq(&resolved.inner, &expr.inner));
    }

    /// A type may go deeper than an annotation once its aliases are expanded,
    /// up to a limit that what reads it again allows for (eu-92f0m.11).
    #[test]
    fn refuses_a_type_too_deep_once_expanded() {
        std::thread::Builder::new()
            .stack_size(crate::common::depth::STACK_SIZE)
            .spawn(|| {
                let lists = |n: usize, of: &str| "[".repeat(n) + of + &"]".repeat(n);
                let foo = parse_scheme(&lists(999, "a → b?")).unwrap_err();
                assert!(foo.too_deep);
                // `Foo` has 999 levels and `Bar` 1,998.
                let aliases = HashMap::from([
                    ("Foo".to_string(), parse_scheme(&lists(998, "a")).unwrap().0),
                    (
                        "Bar".to_string(),
                        parse_scheme(&lists(999, "Foo")).unwrap().0,
                    ),
                ]);
                let resolve = |s: String| {
                    let literal = Expr::Literal(Smid::default(), Primitive::TypeData(s));
                    resolve_typedata_aliases(&RcExpr::from(literal), &aliases)
                };
                let deepest = resolve(lists(2, "Bar")).unwrap();
                let Expr::Literal(_, Primitive::TypeData(s)) = &*deepest.inner else {
                    panic!("expected Literal(TypeData(...))");
                };
                let ty = crate::core::typecheck::parse::parse_expanded_type(s).unwrap();
                assert_eq!(ty.levels(), MAX_EXPANDED_TYPE_DEPTH);
                let e = resolve(lists(3, "Bar")).unwrap_err().to_string();
                assert!(e.contains("more than 2000 levels"), "{e}");
            })
            .unwrap()
            .join()
            .unwrap();
    }
}
