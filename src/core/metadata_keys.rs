//! The metadata that `eu` itself reads: its keys, the symbols that stand for
//! them, and the check for mistakes in either.
//!
//! [`KEYS`] is the only list of the keys. Whatever reads one while a file is
//! desugared does so through its [`MetadataKey`], and the check in
//! [`metadata_mistakes`] and the choice of what survives to run time both come
//! from the same entry. Any other key belongs to the user: it is kept as it
//! was written, and only a near miss of a key in the table is reported.
use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::binding::Var;
use crate::core::expr::*;
use crate::core::metadata::named_precedence;
use crate::core::typecheck::error::TypeWarning;
use crate::syntax::input::Input;

/// What a piece of metadata is attached to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MetadataSite {
    /// A declaration, after a backtick
    Declaration,
    /// A block, before its declarations
    Block,
    /// A file, before its declarations
    Unit,
}

/// A part of an entry in a metadata block, to give the location of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MetadataPart {
    Key,
    Value,
}

/// The values that a key can take.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ValueKind {
    /// Anything: whatever reads the key reports its own errors
    Any,
    /// A string
    Str,
    /// A string or a symbol
    Text,
    /// A string or a symbol, or a list of them
    Texts,
    /// `true` or `false`
    Bool,
    /// A type, as a string or an s-string
    TypeStr,
    /// `true` or a type
    TrueOrTypeStr,
    /// `true`, `false`, a string or a symbol
    BoolOrText,
    /// One of these names, as a symbol or a string
    Name(&'static [&'static str]),
    /// One of these symbols
    Symbol(&'static [&'static str]),
    /// An integer or the name of a precedence
    Precedence,
    /// An import, or a list of them
    Import,
    /// A block
    Block,
}

/// A metadata key that `eu` reads.
#[derive(Debug, PartialEq, Eq)]
pub struct MetadataKey {
    /// The key as it is written
    pub name: &'static str,
    /// Where it is read
    sites: &'static [MetadataSite],
    /// Whether it is used up by desugaring, and so removed from the metadata
    /// that a program can see. The value of such a key must be a literal,
    /// because nothing has been evaluated yet.
    desugar_only: bool,
    value: ValueKind,
    /// Sites where something else reports a wrong value
    unchecked: &'static [MetadataSite],
    /// Other names it is mistaken for that are not near misses
    mistaken_for: &'static [&'static str],
}

use MetadataSite::{Block, Declaration, Unit};

const DECLARATION: &[MetadataSite] = &[Declaration];
const UNIT: &[MetadataSite] = &[Unit];
const BLOCKS: &[MetadataSite] = &[Block, Unit];
const EVERYWHERE: &[MetadataSite] = &[Declaration, Block, Unit];

/// Entry for a key that desugaring uses up.
const fn desugar(
    name: &'static str,
    sites: &'static [MetadataSite],
    value: ValueKind,
) -> MetadataKey {
    MetadataKey {
        name,
        sites,
        desugar_only: true,
        value,
        unchecked: &[],
        mistaken_for: &[],
    }
}

/// Entry for a key that is still there after desugaring.
const fn kept(name: &'static str, sites: &'static [MetadataSite], value: ValueKind) -> MetadataKey {
    MetadataKey {
        name,
        sites,
        desugar_only: false,
        value,
        unchecked: &[],
        mistaken_for: &[],
    }
}

pub static ASSOCIATES: MetadataKey = MetadataKey {
    mistaken_for: &["fixity", "associativity"],
    ..desugar(
        "associates",
        DECLARATION,
        ValueKind::Name(&["left", "right"]),
    )
};
pub static PRECEDENCE: MetadataKey = desugar("precedence", DECLARATION, ValueKind::Precedence);
pub static TARGET: MetadataKey = desugar("target", DECLARATION, ValueKind::Text);
pub static FORMAT: MetadataKey = desugar("format", DECLARATION, ValueKind::Text);
pub static VERIFY: MetadataKey = desugar("verify", DECLARATION, ValueKind::Texts);
pub static EMBEDDING: MetadataKey = desugar("embedding", DECLARATION, ValueKind::Text);
pub static TRACE: MetadataKey = desugar(
    "trace",
    DECLARATION,
    ValueKind::Name(&["lazy", "strict", "exit", "strict-exit"]),
);
pub static DEPRECATED: MetadataKey = desugar("deprecated", DECLARATION, ValueKind::BoolOrText);
pub static REPLACED_BY: MetadataKey = desugar("replaced-by", DECLARATION, ValueKind::Text);
pub static BLAME: MetadataKey = desugar(
    "blame",
    DECLARATION,
    ValueKind::Name(&["transparent", "boundary"]),
);
pub static IMPORT: MetadataKey = MetadataKey {
    mistaken_for: &["imports"],
    ..desugar("import", EVERYWHERE, ValueKind::Import)
};
pub static PARSE_EMBED: MetadataKey = desugar("parse-embed", BLOCKS, ValueKind::Text);
pub static PRELUDE: MetadataKey = desugar("prelude", UNIT, ValueKind::Text);
pub static REQUIRES: MetadataKey = desugar("requires", UNIT, ValueKind::Str);
pub static DOC: MetadataKey = kept("doc", EVERYWHERE, ValueKind::Text);
pub static EXPORT: MetadataKey = kept(
    "export",
    DECLARATION,
    ValueKind::Symbol(&["normal", "suppress", "internal"]),
);
pub static TYPE: MetadataKey = kept("type", DECLARATION, ValueKind::TypeStr);
pub static TYPE_DEF: MetadataKey = kept("type-def", DECLARATION, ValueKind::TrueOrTypeStr);
pub static RESULT_DEF: MetadataKey = kept("result-def", DECLARATION, ValueKind::TrueOrTypeStr);
pub static TYPES: MetadataKey = kept("types", BLOCKS, ValueKind::Block);
pub static MONAD: MetadataKey = MetadataKey {
    // On a block it is the name of a namespace, and a name that is not a
    // namespace is an error.
    unchecked: &[Block],
    ..kept("monad", &[Declaration, Block], ValueKind::TrueOrTypeStr)
};
pub static TAG: MetadataKey = kept("tag", EVERYWHERE, ValueKind::Text);
pub static EXAMPLE: MetadataKey = kept("example", DECLARATION, ValueKind::Any);
pub static SEE_ALSO: MetadataKey = kept("see-also", DECLARATION, ValueKind::Any);
pub static TITLE: MetadataKey = kept("title", UNIT, ValueKind::Text);
pub static TEST_FORMATS: MetadataKey = kept("test-formats", UNIT, ValueKind::Texts);
pub static TEST_SHELL: MetadataKey = kept("test-shell", UNIT, ValueKind::Str);
pub static REQUIRES_IO: MetadataKey = kept("requires-io", &[Declaration, Unit], ValueKind::Bool);

/// Every metadata key that `eu` reads.
pub static KEYS: [&MetadataKey; 28] = [
    &ASSOCIATES,
    &PRECEDENCE,
    &TARGET,
    &FORMAT,
    &VERIFY,
    &EMBEDDING,
    &TRACE,
    &DEPRECATED,
    &REPLACED_BY,
    &BLAME,
    &IMPORT,
    &PARSE_EMBED,
    &PRELUDE,
    &REQUIRES,
    &DOC,
    &EXPORT,
    &TYPE,
    &TYPE_DEF,
    &RESULT_DEF,
    &TYPES,
    &MONAD,
    &TAG,
    &EXAMPLE,
    &SEE_ALSO,
    &TITLE,
    &TEST_FORMATS,
    &TEST_SHELL,
    &REQUIRES_IO,
];

impl MetadataKey {
    /// The value of this key in a metadata block.
    pub fn get<'a>(&self, block: &'a BlockMap<RcExpr>) -> Option<&'a RcExpr> {
        block.get(self.name)
    }

    /// Whether `value` is one that this key cannot have.
    ///
    /// A value still to be calculated is only a mistake for a key that
    /// desugaring reads, which it does before anything is calculated.
    fn rejects(&self, value: &RcExpr) -> bool {
        if !self.desugar_only && !is_constant(value) {
            return false;
        }
        let text: Option<String> = value.extract();
        let is_string = matches!(&*value.inner, Expr::Literal(_, Primitive::Str(_)));
        let is_type =
            is_string || matches!(&*value.inner, Expr::Literal(_, Primitive::TypeData(_)));
        let boolean = extract_bool(value);
        let accepted = match self.value {
            ValueKind::Any => true,
            ValueKind::Str => is_string,
            ValueKind::Text => text.is_some(),
            ValueKind::Texts => {
                let texts: Option<Vec<String>> = value.extract();
                texts.is_some()
            }
            ValueKind::Bool => boolean.is_some(),
            ValueKind::TypeStr => is_type,
            ValueKind::TrueOrTypeStr => boolean == Some(true) || is_type,
            ValueKind::BoolOrText => boolean.is_some() || text.is_some(),
            ValueKind::Name(names) => text.is_some_and(|t| names.contains(&t.as_str())),
            ValueKind::Symbol(names) => {
                !is_string && text.is_some_and(|t| names.contains(&t.as_str()))
            }
            ValueKind::Precedence => extract_precedence(value).is_some(),
            ValueKind::Import => {
                let inputs: Option<Vec<Input>> = value.extract();
                inputs.is_some()
            }
            ValueKind::Block => matches!(&*value.inner, Expr::Block(_, _) | Expr::Let(_, _, _)),
        };
        !accepted
    }

    /// What a value of this key must be, for a message.
    fn expected(&self) -> String {
        let symbols = |names: &[&str]| -> String {
            let quoted: Vec<String> = names.iter().map(|n| format!(":{n}")).collect();
            match quoted.split_last() {
                Some((last, rest)) if !rest.is_empty() => {
                    format!("{} or {last}", rest.join(", "))
                }
                _ => quoted.concat(),
            }
        };
        match self.value {
            ValueKind::Any => "a value".to_string(),
            ValueKind::Str => "a string".to_string(),
            ValueKind::Text => "a string or a symbol".to_string(),
            ValueKind::Texts => "a string or a symbol, or a list of them".to_string(),
            ValueKind::Bool => "true or false".to_string(),
            ValueKind::TypeStr => "a type, written as a string".to_string(),
            ValueKind::TrueOrTypeStr => "true or a string".to_string(),
            ValueKind::BoolOrText => "true, false, a string or a symbol".to_string(),
            ValueKind::Name(names) | ValueKind::Symbol(names) => symbols(names),
            ValueKind::Precedence => {
                "an integer or the name of a precedence, such as :sum".to_string()
            }
            ValueKind::Import => "an import, or a list of them".to_string(),
            ValueKind::Block => "a block".to_string(),
        }
    }
}

/// Whether desugaring uses up the key `name` at `site`, so that a program
/// cannot see it.
pub fn is_used_up(name: &str, site: MetadataSite) -> bool {
    KEYS.iter()
        .any(|k| k.desugar_only && k.name == name && k.sites.contains(&site))
}

/// Read `true` or `false`, which are names from the prelude until they are
/// evaluated. In the metadata of a unit, the prelude's bindings can be
/// wrapped round the name.
pub fn extract_bool(expr: &RcExpr) -> Option<bool> {
    match &*expr.inner {
        Expr::Var(_, Var::Free(name)) if name == "true" => Some(true),
        Expr::Var(_, Var::Free(name)) if name == "false" => Some(false),
        Expr::Intrinsic(_, name) if name == "TRUE" => Some(true),
        Expr::Intrinsic(_, name) if name == "FALSE" => Some(false),
        Expr::Let(_, _, _) => extract_bool(&expr.clone().instantiate_lets()),
        Expr::Meta(_, inner, _) => extract_bool(inner),
        _ => expr.extract(),
    }
}

/// Read an operator precedence, which is an integer or a name.
pub fn extract_precedence(expr: &RcExpr) -> Option<i32> {
    match &*expr.inner {
        Expr::Literal(_, Primitive::Num(n)) => n.as_i64().and_then(|n| i32::try_from(n).ok()),
        _ => expr.extract().and_then(named_precedence),
    }
}

/// The value that a symbol gives to the key it stands for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ShorthandValue {
    True,
    Symbol(&'static str),
    /// The declaration's own name
    OwnName,
}

/// The symbols that stand for a key and its value: `` ` :trace `` is
/// `` ` { trace: :lazy } ``. Before a declaration, any other symbol is the
/// name of a target.
static SHORTHANDS: [(&str, &MetadataKey, ShorthandValue); 9] = [
    ("suppress", &EXPORT, ShorthandValue::Symbol("suppress")),
    ("internal", &EXPORT, ShorthandValue::Symbol("internal")),
    ("trace", &TRACE, ShorthandValue::Symbol("lazy")),
    ("deprecated", &DEPRECATED, ShorthandValue::True),
    ("transparent", &BLAME, ShorthandValue::Symbol("transparent")),
    ("boundary", &BLAME, ShorthandValue::Symbol("boundary")),
    ("type-def", &TYPE_DEF, ShorthandValue::True),
    ("result-def", &RESULT_DEF, ShorthandValue::True),
    ("target", &TARGET, ShorthandValue::OwnName),
];

impl ShorthandValue {
    /// The value as it is written in a metadata block.
    pub fn source(&self, decl_name: &str) -> String {
        match self {
            ShorthandValue::True => "true".to_string(),
            ShorthandValue::Symbol(name) => format!(":{name}"),
            ShorthandValue::OwnName => format!(":{decl_name}"),
        }
    }
}

/// The key and value that a symbol stands for, if it is one of `eu`'s own.
pub fn shorthand(symbol: &str) -> Option<(&'static MetadataKey, ShorthandValue)> {
    SHORTHANDS
        .iter()
        .find(|(name, _, _)| *name == symbol)
        .map(|(_, key, value)| (*key, *value))
}

/// Whether an expression is a value as it stands, with nothing to calculate.
pub(crate) fn is_constant(expr: &RcExpr) -> bool {
    match &*expr.inner {
        Expr::Literal(_, _) | Expr::List(_, _) | Expr::Block(_, _) => true,
        Expr::Var(_, Var::Free(name)) => name == "null" || extract_bool(expr).is_some(),
        _ => false,
    }
}

/// Whether `written` is one slip of the finger from `known`: a letter added,
/// left out or changed, or two neighbours swapped.
///
/// A short name is one letter from many ordinary words, so it needs five
/// letters to match at all and eight to match with one changed: `track` is
/// not a mistake for `trace`, nor `expert` for `export`.
fn is_near_miss(written: &str, known: &str) -> bool {
    let known_chars: Vec<char> = known.chars().collect();
    let written_chars: Vec<char> = written.chars().collect();
    if written == known || known_chars.len() < 5 {
        return false;
    }
    let prefix = known_chars
        .iter()
        .zip(&written_chars)
        .take_while(|(k, w)| k == w)
        .count();
    let (k, w) = (&known_chars[prefix..], &written_chars[prefix..]);
    match (k, w) {
        // a plural is a word of its own, as in `examples`
        ([], ['s']) if known_chars.last() != Some(&'s') => false,
        // a letter added at the end, or left out there
        ([], [_]) | ([_], []) => true,
        ([k0, k1, k_rest @ ..], [w0, w1, w_rest @ ..])
            if k0 == w1 && k1 == w0 && k_rest == w_rest =>
        {
            true
        }
        ([_, k_rest @ ..], [_, w_rest @ ..]) if k_rest == w_rest => known_chars.len() >= 8,
        ([_, k_rest @ ..], w) if k_rest == w => true,
        (k, [_, w_rest @ ..]) if k == w_rest => true,
        _ => false,
    }
}

/// The key that `written` was probably meant to be, if it is not one that `eu`
/// reads anywhere.
fn near_miss_key(written: &str, site: MetadataSite) -> Option<&'static MetadataKey> {
    if KEYS.iter().any(|k| k.name == written) {
        return None;
    }
    KEYS.iter()
        .filter(|k| k.sites.contains(&site))
        .find(|k| k.mistaken_for.contains(&written) || is_near_miss(written, k.name))
        .copied()
}

/// Report the mistakes in one piece of metadata: a wrong value for a key that
/// `eu` reads, and a key or a symbol that is nearly one of its own.
///
/// `metadata` is the metadata after [`normalise_metadata`] and after
/// `read_metadata` has put its values in place. `written` is what it was
/// before that. `smid_of` gives the location of a key or its value.
///
/// [`normalise_metadata`]: crate::core::metadata::normalise_metadata
pub fn metadata_mistakes(
    metadata: &RcExpr,
    written: &RcExpr,
    site: MetadataSite,
    mut smid_of: impl FnMut(&str, MetadataPart) -> Option<Smid>,
) -> Vec<TypeWarning> {
    // A symbol at the start of a block can be a tag of the user's own, but
    // before a declaration it does something, whatever it is.
    if let (Expr::Literal(smid, Primitive::Sym(symbol)), Declaration) = (&*written.inner, site) {
        let near = SHORTHANDS
            .iter()
            .find(|(name, _, _)| is_near_miss(symbol, name));
        return match near {
            Some((name, _, _)) if shorthand(symbol).is_none() => {
                vec![TypeWarning::new(format!(
                    "metadata ':{symbol}' makes this a target called '{symbol}'"
                ))
                .at(*smid)
                .with_note(format!("did you mean ':{name}'?"))
                .with_note(format!(
                    "write '{{ target: :{symbol} }}' if you did mean a target"
                ))]
            }
            _ => vec![],
        };
    }

    let Expr::Block(_, entries) = &*metadata.inner else {
        return vec![];
    };
    let mut warnings = vec![];
    for (name, value) in entries.iter() {
        let known = KEYS
            .iter()
            .find(|k| k.name == name && k.sites.contains(&site));
        if let Some(key) = known {
            if !key.unchecked.contains(&site) && key.rejects(value) {
                let smid = smid_of(name, MetadataPart::Value).unwrap_or_else(|| value.smid());
                let mut warning =
                    TypeWarning::new(format!("wrong value for the metadata key '{name}'"))
                        .at(smid)
                        .with_note(format!("the value must be {}", key.expected()));
                if !is_constant(value) {
                    warning = warning.with_note(
                        "write the value itself: this key is read before anything is calculated",
                    );
                }
                warnings.push(warning);
            }
        } else if let Some(key) = near_miss_key(name, site) {
            warnings.push(
                TypeWarning::new(format!("the metadata key '{name}' means nothing to eu"))
                    .at(smid_of(name, MetadataPart::Key).unwrap_or_else(|| value.smid()))
                    .with_note(format!("did you mean '{}'?", key.name)),
            );
        }
    }
    warnings
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_key_is_listed_once() {
        for (i, key) in KEYS.iter().enumerate() {
            assert!(!KEYS[..i].iter().any(|k| k.name == key.name), "{key:?}");
            assert!(!key.sites.is_empty(), "{key:?}");
        }
    }

    #[test]
    fn no_key_or_symbol_is_a_near_miss_of_another() {
        for a in &KEYS {
            assert_eq!(near_miss_key(a.name, Declaration), None);
            assert_eq!(near_miss_key(a.name, Unit), None);
        }
        for (a, _, _) in &SHORTHANDS {
            for (b, _, _) in &SHORTHANDS {
                assert!(!is_near_miss(a, b), "{a} {b}");
            }
        }
    }

    #[test]
    fn values_out_of_range_or_unknown_are_not_read() {
        use crate::core::expr::acore;

        assert_eq!(extract_precedence(&acore::num(60)), Some(60));
        assert_eq!(extract_precedence(&acore::sym("sum")), Some(75));
        // 80 more than 2^32, which a cast to `i32` would make 80
        assert_eq!(extract_precedence(&acore::num(4_294_967_376_i64)), None);

        let fixity = |name| -> Option<Fixity> { acore::sym(name).extract() };
        assert_eq!(fixity("left"), Some(Fixity::InfixLeft));
        assert_eq!(fixity("right"), Some(Fixity::InfixRight));
        assert_eq!(fixity("lefft"), None);
    }

    #[test]
    fn near_misses() {
        for (written, known) in [
            ("supress", "suppress"),
            ("suppres", "suppress"),
            ("suppresss", "suppress"),
            ("surpress", "suppress"),
            ("usppress", "suppress"),
            ("typedef", "type-def"),
            ("depreciated", "deprecated"),
            ("traec", "trace"),
            ("trac", "trace"),
            ("xprecedence", "precedence"),
        ] {
            assert!(is_near_miss(written, known), "{written} {known}");
        }
        assert_eq!(near_miss_key("imports", Unit), Some(&IMPORT));
        for (written, known) in [
            ("suppress", "suppress"),
            ("track", "trace"),
            ("expert", "export"),
            ("docs", "doc"),
            ("examples", "example"),
            ("external", "internal"),
            ("", "trace"),
            ("t", "trace"),
            ("précédence", "precedence"),
        ] {
            assert!(!is_near_miss(written, known), "{written} {known}");
        }
    }
}
