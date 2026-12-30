//! The signature that opens a doc string.
//!
//! A doc string may start with the form in which the binding is used and a
//! dash, as in `` `map(f, l)` - map function `f` over list `l`. `` It is the
//! only place that a point-free function or an alias of a built-in names its
//! parameters, so the reference shows it, and `eu doc --check` compares it
//! with the definition.

use super::extract::{collapse_whitespace, DocEntry, DocKind, OperatorPosition};
use crate::core::typecheck::{parse::parse_type, types::Type};
use crate::eval::intrinsics;

/// A doc string divided at the dash that follows its signature.
#[derive(Debug, PartialEq, Eq)]
pub struct DocSignature<'a> {
    /// The signature, without backticks
    pub form: &'a str,
    /// What follows the dash
    pub rest: &'a str,
}

/// The parameters of `name(a, b)` or, for a form with none, `None`.
type Params<'a> = Option<Vec<&'a str>>;

/// The signature at the start of `entry`'s doc string, if it has one.
///
/// What comes before a dash is a signature if it uses the name declared, or
/// if it has the shape of a call. So `` `true` - the constant `` on another
/// name is ordinary text, but `` `other(x)` - … `` is a signature, and wrong.
pub fn doc_signature(entry: &DocEntry) -> Option<DocSignature<'_>> {
    let doc = entry.doc.as_deref()?.trim_start();
    let quoted = doc.strip_prefix('`');
    let (form, rest) = match quoted {
        Some(quoted) => {
            let (form, rest) = quoted.split_once('`')?;
            (form, after_dash(rest)?)
        }
        None => split_at_dash(doc)?,
    };
    let form = form.trim();
    let shaped = match split_call(form) {
        Some((name, Some(_))) => is_name(name),
        Some((name, None)) => names(entry, name),
        None => false,
    };
    (shaped || uses_symbol(entry, form, quoted.is_some())).then_some(DocSignature { form, rest })
}

/// The first dash that has a space on either side, outside parentheses.
fn split_at_dash(text: &str) -> Option<(&str, &str)> {
    let mut depth = 0usize;
    for (i, c) in text.char_indices() {
        match c {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.saturating_sub(1),
            '\n' => return None,
            ' ' if depth == 0 => {
                if let Some(rest) = after_dash(&text[i..]) {
                    return Some((&text[..i], rest));
                }
            }
            _ => {}
        }
    }
    None
}

/// What follows a dash of any length with a space on either side.
fn after_dash(text: &str) -> Option<&str> {
    let text = text.strip_prefix(char::is_whitespace)?.trim_start();
    let text = text.strip_prefix(['-', '\u{2013}', '\u{2014}'])?;
    Some(text.strip_prefix(char::is_whitespace)?.trim_start())
}

/// Whether `text` is a name, perhaps qualified, and not a phrase.
fn is_name(text: &str) -> bool {
    !text.is_empty() && !text.contains(|c: char| c.is_whitespace() || "()[]{},`".contains(c))
}

/// Divide `name(a, b)` into its name and parameters.
fn split_call(form: &str) -> Option<(&str, Params<'_>)> {
    let Some((name, params)) = form.split_once('(') else {
        return Some((form, None));
    };
    let params = params.strip_suffix(')')?;
    let mut parts = Vec::new();
    let (mut depth, mut start) = (0usize, 0);
    for (i, c) in params.char_indices() {
        match c {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.checked_sub(1)?,
            ',' if depth == 0 => {
                parts.push(params[start..i].trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    if !params.trim().is_empty() {
        parts.push(params[start..].trim());
    }
    Some((name, Some(parts)))
}

/// Whether `name` is `entry`'s, with or without its namespace.
fn names(entry: &DocEntry, name: &str) -> bool {
    name == entry.name || name == entry.qualified_name()
}

/// Whether `form` uses the operator or the brackets that `entry` declares.
///
/// Text that is not `quoted` in backticks may be a sentence, so there the
/// operator must have just its operands beside it.
fn uses_symbol(entry: &DocEntry, form: &str, quoted: bool) -> bool {
    match &entry.kind {
        DocKind::Operator(op) if !quoted => {
            let words: Vec<&str> = form.split_whitespace().collect();
            match op.position {
                OperatorPosition::Binary => words.len() == 3 && words[1] == entry.name,
                OperatorPosition::Prefix => words.len() <= 2 && words[0].starts_with(&entry.name),
                OperatorPosition::Postfix => words.len() <= 2 && form.ends_with(&entry.name),
                OperatorPosition::Nullary => form == entry.name,
            }
        }
        DocKind::Operator(_) => form
            .split(|c: char| c.is_whitespace() || c == '(' || c == ')')
            .any(|word| {
                word == entry.name
                    || word.strip_prefix(entry.name.as_str()).is_some_and(is_name)
                    || word.strip_suffix(entry.name.as_str()).is_some_and(is_name)
            }),
        DocKind::Brackets => {
            let mut pair = entry.name.chars();
            pair.next().is_some_and(|open| form.starts_with(open))
                && pair.next_back().is_some_and(|close| form.ends_with(close))
        }
        _ => false,
    }
}

/// How `entry` is used: the signature its doc string gives, where that uses
/// its name and agrees with the definition, or else the head of its
/// declaration.
pub fn usage(entry: &DocEntry) -> String {
    let own = doc_signature(entry)
        .filter(|_| mismatch(entry).is_none())
        .map(|s| s.form);
    match &entry.kind {
        DocKind::Operator(op) => op.form.clone(),
        DocKind::Brackets => own.unwrap_or(&entry.name).to_string(),
        DocKind::Function { params } => match own.and_then(split_call) {
            Some((name, Some(given))) if names(entry, name) && given.len() >= params.len() => {
                call(&entry.name, &given)
            }
            _ => call(&entry.name, params),
        },
        DocKind::Property => match own.and_then(split_call) {
            Some((name, Some(given))) if names(entry, name) => call(&entry.name, &given),
            _ => entry.name.clone(),
        },
    }
}

/// `entry`'s doc string without the signature that it opens with, if that is
/// the one shown as its usage.
pub fn description(entry: &DocEntry) -> Option<String> {
    let doc = entry.doc.as_deref()?;
    match doc_signature(entry) {
        Some(DocSignature { rest, .. }) if mismatch(entry).is_none() => Some(capitalised(rest)),
        _ => Some(doc.to_string()),
    }
}

/// `text` with its first letter a capital.
pub fn capitalised(text: &str) -> String {
    let mut chars = text.chars();
    match chars.next() {
        Some(first) if first.is_lowercase() => first.to_uppercase().chain(chars).collect(),
        _ => text.to_string(),
    }
}

fn call<S: AsRef<str>>(name: &str, params: &[S]) -> String {
    if params.is_empty() {
        return name.to_string();
    }
    let params: Vec<&str> = params.iter().map(AsRef::as_ref).collect();
    format!("{name}({})", params.join(", "))
}

/// How the signature in `entry`'s doc string differs from its definition.
pub fn mismatch(entry: &DocEntry) -> Option<String> {
    let form = doc_signature(entry)?.form;
    let defined = match &entry.kind {
        DocKind::Brackets => return None,
        DocKind::Operator(op) => {
            // `!x` is `! x`, but `a b` is not `ab`.
            let squeezed = |text: &str| text.split_whitespace().collect::<String>();
            let bare = form
                .strip_prefix('(')
                .and_then(|f| f.strip_suffix(')'))
                .unwrap_or(form);
            let same = match op.position {
                OperatorPosition::Binary => {
                    collapse_whitespace(bare) == collapse_whitespace(&op.form)
                }
                _ => squeezed(bare) == squeezed(&op.form),
            };
            return (!same).then(|| format!("`{form}`, but it is defined as `{}`", op.form));
        }
        DocKind::Function { params } => Some(params),
        DocKind::Property => None,
    };
    let (name, given) = split_call(form)?;
    if !names(entry, name) {
        return Some(format!("`{form}`, but its name is `{}`", entry.name));
    }
    // A name alone says nothing of the parameters
    let given = given?;
    if let Some(params) = defined {
        let agree = given.len() >= params.len()
            && params
                .iter()
                .zip(&given)
                .all(|(param, given)| param.starts_with(['[', '{']) || param == given);
        if !agree {
            return Some(format!(
                "`{form}`, but it is defined as `{}`",
                call(&entry.name, params)
            ));
        }
    }
    let count = given.len();
    match arity(entry) {
        Some(Arity::Exactly(n)) if count != n => {
            Some(format!("`{form}`, but it takes {n} argument{}", plural(n)))
        }
        Some(Arity::AtMost(n)) if count > n => Some(format!(
            "`{form}`, but its type has {n} argument{}",
            plural(n)
        )),
        _ => None,
    }
}

fn plural(n: usize) -> &'static str {
    if n == 1 {
        ""
    } else {
        "s"
    }
}

/// How many arguments something takes.
enum Arity {
    Exactly(usize),
    /// Its result may be a function in turn, but no more than this is known.
    AtMost(usize),
}

/// What an alias of a built-in, or a type annotation, says of the arguments.
fn arity(entry: &DocEntry) -> Option<Arity> {
    let builtin = entry
        .alias_of
        .as_deref()
        .and_then(|name| name.strip_prefix("__"))
        .and_then(intrinsics::index);
    if let Some(index) = builtin {
        let arity = intrinsics::intrinsic(index).arity();
        return Some(match &entry.kind {
            // Its parameters come before those of the built-in it returns
            DocKind::Function { params } => Arity::AtMost(params.len() + arity),
            _ => Arity::Exactly(arity),
        });
    }
    type_arity(&parse_type(entry.type_annotation.as_deref()?).ok()?).map(Arity::AtMost)
}

/// The most arguments that a value of type `ty` takes, if the type says.
fn type_arity(ty: &Type) -> Option<usize> {
    match ty {
        Type::Forall(_, body) => type_arity(body),
        Type::Function(_, result) => Some(1 + type_arity(result)?),
        // Any of the variants may be the one meant
        Type::Union(variants) => variants
            .iter()
            .map(type_arity)
            .try_fold(0, |most, arity| Some(most.max(arity?))),
        // Each of these may be a function, or a block, which can be called
        Type::Any
        | Type::Top
        | Type::Var(..)
        | Type::Con(_)
        | Type::App(..)
        | Type::Record { .. } => None,
        _ => Some(0),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::driver::doc::extract_doc_entries;
    use crate::syntax::rowan::parse_unit;

    fn entry(source: &str) -> DocEntry {
        let parsed = parse_unit(source);
        assert!(parsed.errors().is_empty(), "{source}");
        extract_doc_entries(&parsed.tree()).remove(0)
    }

    fn check(source: &str) -> (String, Option<String>) {
        let entry = entry(source);
        (usage(&entry), mismatch(&entry))
    }

    #[test]
    fn a_signature_in_the_doc_string_names_the_parameters() {
        for (source, expected) in [
            ("` \"`f(x)` - doc.\"\nf: g", "f(x)"),
            ("` \"f(x) \u{2014} doc.\"\nf: g", "f(x)"),
            ("` \"`f(p?, l)` - doc.\"\nf(p?): g", "f(p?, l)"),
            ("` \"Doc - with a dash.\"\nf(x): x", "f(x)"),
            ("` \"`other` - is not a signature.\"\nf: g", "f"),
            ("` \"`l ++ r` - doc.\"\n(l ++ r): l", "l ++ r"),
            ("` \"`⌈n⌉` - doc.\"\n⌈[x]⌉: x", "⌈n⌉"),
            ("` \"`f` - doc.\"\nf(x): x", "f(x)"),
            ("` \"`f(pair, r)` - doc.\"\nf([a, b], r): a", "f(pair, r)"),
        ] {
            assert_eq!(check(source), (expected.to_string(), None), "{source}");
        }
    }

    #[test]
    fn a_signature_that_differs_is_a_mismatch() {
        for source in [
            // the order, the names, too few, and the wrong name
            "` \"`f(x, d)` - doc.\"\nf(d, x): d",
            "` \"`f(y)` - doc.\"\nf(x): x",
            "` \"`f(x)` - doc.\"\nf(x, y): x",
            "` \"`g(x)` - doc.\"\nf(x): x",
            "` \"`g(x)` - doc.\"\nf: h",
            // an operator's operands
            "` \"`a ++ b` - doc.\"\n(l ++ r): l",
            "` \"`!y` - doc.\"\n(! x): x",
            // the arity of a built-in, and of a type
            "` \"`f(a, b, c)` - doc.\"\nf: __CONS",
            "` { doc: \"`f(a, b)` - doc.\" type: s\"number → string\" }\nf: g",
        ] {
            let (shown, fault) = check(source);
            assert!(fault.is_some(), "{source}");
            // and the declaration is what is shown
            let head = source.rsplit('\n').next().unwrap();
            let head = head.split_once(": ").unwrap().0;
            let head = head
                .strip_prefix('(')
                .map_or(head, |head| head.trim_end_matches(')'));
            assert_eq!(shown, head, "{source}");
        }
    }

    #[test]
    fn a_result_that_may_be_a_function_leaves_the_arity_open() {
        for source in [
            "` { doc: \"`f(a, b)` - doc.\" type: s\"number → any\" }\nf: g",
            "` { doc: \"`f(a)` - doc.\" type: s\"number → number → string\" }\nf: g",
            "` \"`f(a, b)` - doc.\"\nf: __CONS",
            // a union, one variant of which is a function of two arguments
            "` { doc: \"`f(a, b)` - doc.\" type: s\"(number → number → bool) | (string → string → bool)\" }\nf(a, b): a < b",
            "` { doc: \"`f(a, b)` - doc.\" type: s\"number → number → bool | string → string → bool\" }\nf(a, b): a < b",
            "` { doc: \"`f(a)` - doc.\" type: s\"(number → number) | null\" }\nf: g",
            // a block can be called
            "` { doc: \"`f(e, b)` - doc.\" type: s\"string → block\" }\nf(e): { env: e }",
            "` { doc: \"`f(e, b)` - doc.\" type: s\"string → {env: string, ..}\" }\nf(e): { env: e }",
            // a comment is not part of a parameter
            "` \"`f(x, y)` - doc.\"\nf(x, # the first\n  y # the second\n  ): x",
            // parameters, and then those of the built-in that is returned
            "` \"`f(z, a, b)` - doc.\"\nf(z): __CONS",
            "` \"`f(z)` - doc.\"\nf(z): __NULL",
            // prose that has the operator in it
            "` \"Joins with ||||| and - optionally - more.\"\n(l ||||| r): l",
        ] {
            assert_eq!(check(source).1, None, "{source}");
        }
    }
}
