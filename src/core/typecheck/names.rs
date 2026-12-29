//! Names in type annotations that name no type.
//!
//! A type string may use the built-in types, the aliases that `types:`,
//! `type-def:` and `result-def:` declare, and type variables. Any other name is
//! most likely a misspelling, and since the checker takes a name it does not
//! know for a variable, which matches anything, it would switch checking off in
//! silence.
//!
//! The names declared are collected from the whole program, before pruning
//! drops the declarations that nothing evaluates; the names used, from what is
//! left to check.

use std::collections::{HashMap, HashSet};

use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::expr::{Expr, Primitive, RcExpr};
use crate::eval::error::suggest_similar;

use super::check::{extract_string_literal, for_each_types_entry, Checker};
use super::error::TypeWarning;
use super::parse::{parse_scheme_inferring, TYPE_KEYWORDS};
use super::types::Type;

/// The names of the type aliases that `expr` declares.
pub fn declared_type_names(expr: &RcExpr) -> HashSet<String> {
    let mut names = HashSet::new();
    for_each_part(expr, &mut |part| match &*part.inner {
        Expr::Meta(_, _, meta) => for_each_types_entry(meta, &mut |name, _| {
            names.insert(name.to_string());
        }),
        Expr::Let(_, scope, _) => {
            for b in &scope.pattern {
                names.extend(Checker::extract_type_def_name(&b.expr, &b.name));
                names.extend(Checker::extract_result_def_name(&b.expr, &b.name));
            }
        }
        _ => {}
    });
    names
}

/// A warning for each name in the type strings of `expr` that is neither a
/// built-in type, nor one of `declared`, nor a type variable.
pub fn unknown_type_names(expr: &RcExpr, declared: &HashSet<String>) -> Vec<TypeWarning> {
    let mut warnings = Vec::new();
    let mut seen = HashSet::new();
    let mut check = |value: &RcExpr| {
        // A string reached both as metadata and as a value is one string.
        if let Some(text) = extract_string_literal(value).filter(|_| seen.insert(value.smid())) {
            warnings.extend(unknown_names_in(&text, declared, value.smid()));
        }
    };
    for_each_part(expr, &mut |part| match &*part.inner {
        Expr::Literal(_, Primitive::TypeData(_)) => check(part),
        Expr::Meta(_, _, meta) => {
            for_each_types_entry(meta, &mut |_, value| check(value));
            if let Expr::Block(_, entries) = &*meta.inner {
                entries.get("type").into_iter().for_each(&mut check);
            }
        }
        _ => {}
    });
    warnings
}

fn unknown_names_in(text: &str, declared: &HashSet<String>, smid: Smid) -> Vec<TypeWarning> {
    // One that is not a type is reported where it is used as one.
    let text = text.strip_prefix('!').unwrap_or(text);
    let Ok((ty, constraints, _)) = parse_scheme_inferring(text) else {
        return Vec::new();
    };
    let mut uses = HashMap::new();
    let types = std::iter::once(&ty).chain(constraints.iter().flat_map(|c| &c.args));
    for ty in types {
        count_free_names(ty, &mut Vec::new(), &mut uses);
    }
    let mut unknown: Vec<_> = uses
        .into_iter()
        .filter(|(name, count)| !declared.contains(*name) && !may_be_variable(name, *count))
        .map(|(name, _)| name)
        .collect();
    unknown.sort_unstable();
    unknown
        .into_iter()
        .map(|name| unknown_name_warning(name, declared).at(smid))
        .collect()
}

/// Whether `name`, used `count` times in one type and bound by no `forall`, can
/// be meant for a type variable.
///
/// A variable of one letter may stand for "anything" where it is used once, as
/// `b` does in `a → b → a`; a longer name that relates nothing to anything is
/// more likely a misspelt type.
fn may_be_variable(name: &str, count: usize) -> bool {
    name.starts_with(|c: char| c.is_ascii_lowercase()) && (name.len() == 1 || count > 1)
}

fn unknown_name_warning(name: &str, declared: &HashSet<String>) -> TypeWarning {
    let mut known: Vec<String> = declared.iter().cloned().collect();
    known.extend(TYPE_KEYWORDS.iter().map(|k| k.to_string()));
    known.sort_unstable();
    let warning = TypeWarning::new(format!("unknown type '{name}'"));
    // Two slips in a short name leave little of it to go by.
    let max_distance = if name.chars().count() < 5 { 1 } else { 2 };
    let similar = suggest_similar(name, &known, 1, max_distance)
        .pop()
        .or_else(|| {
            // An abbreviation or a longer form, such as `num` or `boolean`.
            let mut longer = known.iter().filter(|k| name.len() > 2 && k.len() > 2);
            longer
                .find(|k| k.starts_with(name) || name.starts_with(k.as_str()))
                .cloned()
        });
    if let Some(similar) = similar {
        warning.with_note(format!("did you mean '{similar}'?"))
    } else if name.starts_with(|c: char| c.is_ascii_uppercase()) {
        warning.with_note("declare it with `types:`, `type-def:` or `result-def:`")
    } else {
        warning.with_note(format!(
            "to use '{name}' as a type variable once, write `forall {name}. …`"
        ))
    }
}

/// Count each use in `ty` of a name that no `forall` or recursive type in it
/// binds. Those `bound` are bound around `ty`.
fn count_free_names<'t>(
    ty: &'t Type,
    bound: &mut Vec<&'t str>,
    uses: &mut HashMap<&'t str, usize>,
) {
    let outer = bound.len();
    match ty {
        Type::Var(name, _) if !bound.contains(&name.0.as_str()) => {
            *uses.entry(&name.0).or_default() += 1;
        }
        Type::Forall(binders, _) => bound.extend(binders.iter().map(|(name, _)| name.0.as_str())),
        Type::Mu(name, _) | Type::Lam(name, _) => bound.push(&name.0),
        _ => {}
    }
    ty.for_each_child(&mut |child| count_free_names(child, bound, uses));
    bound.truncate(outer);
}

/// Call `f` on `expr` and on every expression in it, metadata included.
pub(super) fn for_each_part<'e>(expr: &'e RcExpr, f: &mut dyn FnMut(&'e RcExpr)) {
    f(expr);
    for_each_child(expr, &mut |child| for_each_part(child, f));
}

/// Call `f` on each expression directly inside `expr`, metadata included.
pub(super) fn for_each_child<'e>(expr: &'e RcExpr, f: &mut dyn FnMut(&'e RcExpr)) {
    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            for b in &scope.pattern {
                f(&b.expr);
            }
            f(&scope.body);
        }
        Expr::Lookup(_, object, _, fallback) => {
            f(object);
            if let Some(fallback) = fallback {
                f(fallback);
            }
        }
        Expr::List(_, items) | Expr::ArgTuple(_, items) | Expr::Soup(_, items, _) => {
            items.iter().for_each(f);
        }
        Expr::Block(_, entries) => entries.values().for_each(f),
        Expr::Meta(_, inner, meta) => {
            f(inner);
            f(meta);
        }
        Expr::Lam(_, _, scope) => f(&scope.body),
        Expr::App(_, function, args) => {
            f(function);
            args.iter().for_each(f);
        }
        Expr::Operator(_, _, _, body) => f(body),
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn unknown(text: &str) -> Vec<String> {
        let declared = HashSet::from(["Point".to_string()]);
        unknown_names_in(text, &declared, Smid::default())
            .into_iter()
            .map(|w| w.message)
            .collect()
    }

    #[test]
    fn suggestions_are_near_the_name() {
        let note = |name: &str| unknown_name_warning(name, &HashSet::new()).notes.join(" ");
        for (name, near) in [
            ("nubmer", "number"),
            ("boool", "bool"),
            ("num", "number"),
            ("boolean", "bool"),
        ] {
            assert!(note(name).contains(&format!("did you mean '{near}'?")));
        }
        for name in ["key", "Foo", "Nope"] {
            assert!(!note(name).contains("did you mean"), "{}", note(name));
        }
    }

    #[test]
    fn every_type_keyword_is_a_built_in_type() {
        for keyword in TYPE_KEYWORDS {
            assert!(
                !matches!(parse_scheme_inferring(keyword), Ok((Type::Var(_, _), _, _))),
                "'{keyword}' is not a built-in type"
            );
        }
    }

    #[test]
    fn known_names_and_variables_pass() {
        for text in [
            "number → string",
            "Point → [Point]",
            "a → b → a",
            "(key → val) → [key] → [val]",
            "forall item. item → number",
            "forall (m :: * → *). m a → m b",
            "!{x: Point, ..rest}",
            "<(a, a) => a → a",
            "number →",
        ] {
            assert_eq!(unknown(text), Vec::<String>::new(), "{text}");
        }
    }

    #[test]
    fn a_name_that_is_neither_is_unknown() {
        for (text, name) in [
            ("Pointt", "Pointt"),
            ("nubmer", "nubmer"),
            ("{x: T}", "T"),
            ("(forall item. item → item) → item", "item"),
        ] {
            assert_eq!(unknown(text), [format!("unknown type '{name}'")], "{text}");
        }
    }
}
