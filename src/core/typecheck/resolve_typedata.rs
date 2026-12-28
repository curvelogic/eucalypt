//! Post-check alias resolution for `Primitive::TypeData` values.
//!
//! The type checker works out what the aliases in each type string (`s"…"`)
//! stand for, from the scope it is written in
//! (`check::resolve_type_strings`). Once pruning has decided which strings are
//! left, this pass puts the results in their place.
//!
//! Without this pass, s-strings like `s"Shape"` are parsed as
//! `Type::Var("Shape")` but never resolved — `to-data` projects them
//! as `[:t-var :Shape]` and `to-spec` treats them as `any?`, so
//! `match?` always returns true.

use std::collections::HashMap;

use crate::common::sourcemap::Smid;
use crate::core::error::CoreError;
use crate::core::expr::{Expr, Primitive, RcExpr};
use crate::core::typecheck::parse::{parse_scheme, render_scheme, ParseError};
use crate::core::typecheck::types::Type;

/// What the type strings that use an alias stand for, by location and text.
#[derive(Default)]
pub struct ResolvedTypeData(HashMap<(Smid, String), Result<String, ParseError>>);

impl ResolvedTypeData {
    pub fn new() -> Self {
        ResolvedTypeData::default()
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// Add the type string `text` at `smid`, if `resolve` changes its type.
    pub(super) fn add(
        &mut self,
        smid: Smid,
        text: &str,
        resolve: impl FnOnce(Type) -> Result<Type, ParseError>,
    ) {
        let Ok((ty, constraints)) = parse_scheme(text) else {
            return;
        };
        let resolved = resolve(ty).map(|ty| render_scheme(&ty, &constraints));
        if resolved.as_deref() != Ok(text) {
            self.0.insert((smid, text.to_string()), resolved);
        }
    }
}

/// Replace each `Primitive::TypeData` in `expr` that uses an alias with what it
/// stands for.
///
/// A type nested past [`MAX_EXPANDED_TYPE_DEPTH`] levels once resolved is an
/// error at its literal.
///
/// [`MAX_EXPANDED_TYPE_DEPTH`]: crate::common::depth::MAX_EXPANDED_TYPE_DEPTH
pub fn resolve_typedata_aliases(
    expr: &RcExpr,
    resolved: &ResolvedTypeData,
) -> Result<RcExpr, CoreError> {
    if resolved.is_empty() {
        return Ok(expr.clone());
    }
    match &*expr.inner {
        Expr::Literal(smid, Primitive::TypeData(text)) => {
            match resolved.0.get(&(*smid, text.clone())) {
                None => Ok(expr.clone()),
                Some(Ok(text)) => Ok(RcExpr::from(Expr::Literal(
                    *smid,
                    Primitive::TypeData(text.clone()),
                ))),
                Some(Err(e)) => Err(CoreError::InvalidEmbedding(
                    format!("invalid type annotation: {}", e.message),
                    *smid,
                )),
            }
        }
        _ => expr.walk_safe(&mut |e| resolve_typedata_aliases(&e, resolved)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::common::depth::MAX_EXPANDED_TYPE_DEPTH;
    use crate::core::typecheck::aliases::{AliasMap, AliasScopes};

    fn literal(text: &str) -> RcExpr {
        let text = text.to_string();
        RcExpr::from(Expr::Literal(Smid::default(), Primitive::TypeData(text)))
    }

    /// The type string `text` with the aliases in it resolved.
    fn resolve(text: &str, aliases: &AliasMap) -> Result<String, CoreError> {
        let scopes = AliasScopes::new(aliases);
        let mut resolved = ResolvedTypeData::new();
        resolved.add(Smid::default(), text, |ty| scopes.resolve(scopes.here(ty)));
        let expr = resolve_typedata_aliases(&literal(text), &resolved)?;
        match &*expr.inner {
            Expr::Literal(_, Primitive::TypeData(text)) => Ok(text.clone()),
            _ => panic!("expected Literal(TypeData(...))"),
        }
    }

    #[test]
    fn resolves_alias_in_typedata() {
        let text = "{area: number, type: symbol}";
        let shape = parse_scheme(text).unwrap().0;
        let aliases = AliasMap::from([("Shape".to_string(), shape)]);
        assert_eq!(resolve("[Shape]", &aliases).unwrap(), format!("[{text}]"));
    }

    #[test]
    fn leaves_non_alias_vars_unchanged() {
        let aliases = AliasMap::from([("Shape".to_string(), Type::Number)]);
        assert_eq!(resolve("a", &aliases).unwrap(), "a");
    }

    #[test]
    fn no_resolved_strings_is_noop() {
        let expr = literal("Shape");
        let resolved = resolve_typedata_aliases(&expr, &ResolvedTypeData::new()).unwrap();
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
                let aliases = AliasMap::from([
                    ("Foo".to_string(), parse_scheme(&lists(998, "a")).unwrap().0),
                    (
                        "Bar".to_string(),
                        parse_scheme(&lists(999, "Foo")).unwrap().0,
                    ),
                ]);
                let deepest = resolve(&lists(2, "Bar"), &aliases).unwrap();
                let ty = crate::core::typecheck::parse::parse_expanded_type(&deepest).unwrap();
                assert_eq!(ty.levels(), MAX_EXPANDED_TYPE_DEPTH);
                let e = resolve(&lists(3, "Bar"), &aliases).unwrap_err().to_string();
                assert!(e.contains("more than 2000 levels"), "{e}");
            })
            .unwrap()
            .join()
            .unwrap();
    }
}
