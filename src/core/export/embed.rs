//! Export core as structure of eucalypt lists and blocks for
//! processing within eucalypt.
//!
//! The text written here is what `core::desugar::rowan_disembed` reads: the
//! two are held together by the round-trip property test below, and the
//! format is described in `docs/development/embed-format.md`.
use crate::core::anaphora::{PrefixAnaphorIncantation, BLOCK_ANAPHORA, EXPR_ANAPHORA};
use crate::core::binding::Var;
use crate::core::expr::*;
use crate::core::typecheck::parse::parse_scheme;
use crate::export::eu::{is_plain_name, number_literal, string_literal};
use crate::syntax::export::embed::Embed;
use crate::syntax::export::pretty;
use crate::syntax::rowan::{ast as rowan_ast, parse_expr};
use std::collections::HashSet;

/// Embed a representation of the core expression in an AST then
/// render as parse-embed unit.
///
/// The core emitted can be consumed by `parse-embed` functionality
/// which reads such a representation out of the AST to build core,
/// instead of using the normal translation process. The error says what part
/// of the expression cannot be written so.
pub fn quote_embed_core_unit(expr: &RcExpr) -> Result<String, String> {
    Ok(format!(
        "{{ parse-embed: :CORE }}

` {{ embedding: :core }}
CORE: {}
",
        pretty::express_unit(&embed_core(expr)?)
    ))
}

/// The word that a let of each kind but the ordinary one ends with
pub const LET_KINDS: [(&str, LetType); 4] = [
    ("block", LetType::DefaultBlockLet),
    ("destructure-block", LetType::DestructureBlockLet),
    ("destructure-list", LetType::DestructureListLet),
    ("unit-scope", LetType::UnitScopeLet),
];

/// The word for each fixity
pub const FIXITIES: [(&str, Fixity); 5] = [
    ("nullary", Fixity::Nullary),
    ("unary-prefix", Fixity::UnaryPrefix),
    ("unary-postfix", Fixity::UnaryPostfix),
    ("infix-left", Fixity::InfixLeft),
    ("infix-right", Fixity::InfixRight),
];

/// Nothing, or why some core cannot be written
type Written = Result<(), String>;

/// Writes core as the text of a tagged list.
///
/// A bound variable is a position in core and a name in the text, so the
/// writer keeps the names of the scopes it is inside. A name that is already
/// in use there would hide the variable that has it, so its binder is written
/// under another name.
struct CoreWriter {
    out: String,
    /// The names written for the binders of each enclosing scope
    scopes: Vec<Vec<String>>,
    /// Every name in use where the text now being written will be read
    in_use: HashSet<String>,
}

impl CoreWriter {
    /// Write `[:tag, …]`, with the items that `items` writes.
    fn tagged(&mut self, tag: &str, items: impl FnOnce(&mut Self) -> Written) -> Written {
        self.out.push_str("[:");
        self.out.push_str(tag);
        items(self)?;
        self.out.push(']');
        Ok(())
    }

    /// Write one more item of a tagged list.
    fn item(&mut self, text: &str) -> Written {
        self.out.push_str(", ");
        self.out.push_str(text);
        Ok(())
    }

    fn expr_item(&mut self, expr: &RcExpr) -> Written {
        self.item("")?;
        self.expr(expr)
    }

    fn expr_items(&mut self, exprs: &[RcExpr]) -> Written {
        exprs.iter().try_for_each(|e| self.expr_item(e))
    }

    /// Write the declarations of a block as `{ name: expr, … }`.
    ///
    /// A quoted name cannot hold a quote, so names with one are written as a
    /// list of pairs instead.
    fn declarations<'e>(
        &mut self,
        entries: impl Iterator<Item = (&'e String, &'e RcExpr)> + Clone,
    ) -> Written {
        let as_names = entries.clone().all(|(name, _)| !name.contains('\''));
        self.item(if as_names { "{" } else { "[" })?;
        for (i, (name, expr)) in entries.enumerate() {
            self.out.push_str(if i > 0 { ", " } else { " " });
            if as_names {
                self.out.push_str(&declared_name(name));
                self.out.push_str(": ");
                self.expr(expr)?;
            } else {
                self.out.push_str(&format!("[{}, ", literal_string(name)));
                self.expr(expr)?;
                self.out.push(']');
            }
        }
        self.out.push_str(if as_names { " }" } else { " ]" });
        Ok(())
    }

    /// Enter a scope that binds `names`, choosing the name to write for each.
    ///
    /// Returns what `leave` needs.
    fn enter<'n>(&mut self, names: impl Iterator<Item = &'n String>) -> Vec<String> {
        let mut written = vec![];
        for name in names {
            // Nor can a declaration's name hold a quote
            let base = name.replace('\'', "_");
            let mut chosen = base.clone();
            let mut n = 2;
            while !self.in_use.insert(chosen.clone()) {
                chosen = format!("{base}-{n}");
                n += 1;
            }
            written.push(chosen);
        }
        self.scopes.push(written.clone());
        written
    }

    fn leave(&mut self) {
        for name in self.scopes.pop().unwrap_or_default() {
            self.in_use.remove(&name);
        }
    }

    fn primitive(&mut self, primitive: &Primitive) -> Written {
        // A symbol with a quote in its name has no literal
        if let Primitive::Sym(s) = primitive {
            if s.contains('\'') {
                let name = literal_string(s);
                self.out
                    .push_str(&format!("[:c-app, [:c-bif, :SYM], [[:c-lit, {name}]]]"));
                return Ok(());
            }
        }
        let text = match primitive {
            Primitive::Sym(s) if is_plain_name(s) => format!(":{s}"),
            Primitive::Sym(s) => format!(":'{s}'"),
            Primitive::Str(s) => literal_string(s),
            Primitive::Num(n) => number_literal(n),
            Primitive::Bool(b) => b.to_string(),
            Primitive::Null => "null".to_string(),
            // Not every type has a literal: there are no escapes in one, and
            // `_` for a type to infer is allowed only in some metadata
            Primitive::TypeData(s) if s.contains('"') || parse_scheme(s).is_err() => {
                return self.tagged("c-type", |w| w.item(&literal_string(s)));
            }
            Primitive::TypeData(s) => format!("s\"{s}\""),
        };
        self.tagged("c-lit", |w| w.item(&text))
    }

    fn anaphor(
        &mut self,
        tag: &str,
        incantation: &PrefixAnaphorIncantation,
        anaphor: &Anaphor<crate::common::sourcemap::Smid, i32>,
    ) -> Written {
        let name = match anaphor {
            Anaphor::ExplicitNumbered(n) => incantation.with_number(*n),
            Anaphor::ExplicitAnonymous(_) => incantation.numberless(),
            Anaphor::Implicit(_, ImplicitAnaphorSide::Left) => "left".to_string(),
            Anaphor::Implicit(_, ImplicitAnaphorSide::Right) => "right".to_string(),
        };
        self.tagged(tag, |w| w.item(&literal_string(&name)))
    }

    fn expr(&mut self, expr: &RcExpr) -> Written {
        match &*expr.inner {
            Expr::Var(_, var) => {
                let name = match var {
                    Var::Free(name) => name.clone(),
                    Var::Bound(bound) => {
                        let depth = self.scopes.len().checked_sub(bound.scope as usize + 1);
                        depth
                            .and_then(|depth| self.scopes[depth].get(bound.binder as usize))
                            .ok_or("it holds a variable that nothing binds")?
                            .clone()
                    }
                };
                self.tagged("c-var", |w| w.item(&literal_string(&name)))
            }
            Expr::Literal(_, primitive) => self.primitive(primitive),
            Expr::Name(_, name) => self.tagged("c-name", |w| w.item(&literal_string(name))),
            // It takes the number of a file that this process has open
            Expr::Intrinsic(_, name) if name == "PRODUCER_NEXT" => Err(
                "it reads a stream import, and the text would hold neither the stream nor the \
                 name of its file"
                    .to_string(),
            ),
            Expr::Intrinsic(_, name) => {
                self.tagged("c-bif", |w| w.item(&format!(":{}", declared_name(name))))
            }
            Expr::List(_, items) => self.tagged("c-list", |w| w.expr_items(items)),
            Expr::App(_, func, args) => self.tagged("c-app", |w| {
                w.expr_item(func)?;
                w.item("[")?;
                for (i, arg) in args.iter().enumerate() {
                    if i > 0 {
                        w.out.push_str(", ");
                    }
                    w.expr(arg)?;
                }
                w.out.push(']');
                Ok(())
            }),
            Expr::Soup(_, items, false) => self.tagged("c-soup", |w| w.expr_items(items)),
            Expr::Soup(_, items, true) => self.tagged("c-bracket-soup", |w| w.expr_items(items)),
            Expr::ArgTuple(_, args) => self.tagged("c-args", |w| w.expr_items(args)),
            Expr::Meta(_, expr, meta) => self.tagged("c-meta", |w| {
                w.expr_item(expr)?;
                w.expr_item(meta)
            }),
            Expr::Lookup(_, obj, key, fallback) => self.tagged("c-lookup", |w| {
                w.expr_item(obj)?;
                w.item(&literal_string(key))?;
                fallback.iter().try_for_each(|fb| w.expr_item(fb))
            }),
            Expr::Operator(_, fixity, precedence, expr) => self.tagged("c-op", |w| {
                let (word, _) = FIXITIES
                    .iter()
                    .find(|(_, f)| f == fixity)
                    .ok_or("it holds an operator with no fixity")?;
                w.item(&format!(":{word}"))?;
                w.item(&precedence.to_string())?;
                w.expr_item(expr)
            }),
            Expr::BlockAnaphor(_, a) => self.anaphor("c-bk-ana", &BLOCK_ANAPHORA, a),
            Expr::ExprAnaphor(_, a) => self.anaphor("c-ex-ana", &EXPR_ANAPHORA, a),
            Expr::ErrUnresolved(_, name) => {
                self.tagged("e-unresolved", |w| w.item(&literal_string(name)))
            }
            Expr::ErrRedeclaration(_, name) => {
                self.tagged("e-redeclaration", |w| w.item(&literal_string(name)))
            }
            Expr::ErrEliminated => self.tagged("e-eliminated", |_| Ok(())),
            Expr::ErrPseudoDot => self.tagged("e-pseudodot", |_| Ok(())),
            Expr::ErrPseudoCall => self.tagged("e-pseudocall", |_| Ok(())),
            Expr::ErrPseudoCat => self.tagged("e-pseudocat", |_| Ok(())),
            Expr::Let(_, scope, kind) => self.tagged("c-let", |w| {
                let names = w.enter(scope.pattern.iter().map(|b| &b.name));
                w.declarations(names.iter().zip(scope.pattern.iter().map(|b| &b.expr)))?;
                w.expr_item(&scope.body)?;
                w.leave();
                match LET_KINDS.iter().find(|(_, k)| k == kind) {
                    Some((word, _)) => w.item(&format!(":{word}")),
                    None => Ok(()),
                }
            }),
            Expr::Lam(_, inline, scope) => self.tagged("c-lam", |w| {
                let names = w.enter(scope.pattern.iter());
                let params: Vec<String> = names.iter().map(|n| literal_string(n)).collect();
                w.item(&format!("[{}]", params.join(", ")))?;
                w.expr_item(&scope.body)?;
                w.leave();
                if *inline {
                    w.item(":inline")?;
                }
                Ok(())
            }),
            Expr::Block(_, entries) => self.tagged("c-block", |w| w.declarations(entries.iter())),
        }
    }
}

/// `name` as it is written where it is declared, quoted if need be.
fn declared_name(name: &str) -> String {
    if is_plain_name(name) {
        name.to_string()
    } else {
        format!("'{name}'")
    }
}

/// A string literal, and not a string pattern, that is read as `s`.
fn literal_string(s: &str) -> String {
    string_literal(s, false)
}

/// Collect the names of the free variables of `expr`.
fn free_names(expr: &RcExpr, names: &mut HashSet<String>) {
    if let Expr::Var(_, Var::Free(name)) = &*expr.inner {
        names.insert(name.clone());
    }
    let _ = expr.try_walk_safe::<(), _>(&mut |child| {
        free_names(child, names);
        Ok(child.clone())
    });
}

/// Represent `expr` as a tagged list, or say why it cannot be.
fn embed_core(expr: &RcExpr) -> Result<rowan_ast::Soup, String> {
    let mut in_use = HashSet::new();
    free_names(expr, &mut in_use);
    let mut writer = CoreWriter {
        out: String::new(),
        scopes: vec![],
        in_use,
    };
    writer.expr(expr)?;
    let parsed = parse_expr(&writer.out);
    match parsed.errors().first() {
        Some(error) => Err(format!("its text would not be read back: {error}")),
        None => Ok(parsed.tree()),
    }
}

impl Embed for RcExpr {
    fn embed(&self) -> Option<rowan_ast::Soup> {
        embed_core(self).ok()
    }
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::common::sourcemap::Smid;
    use crate::core::binding::{BoundVar, CoreBinding, Scope};
    use crate::core::desugar::{
        desugarable::Desugarable, rowan_disembed::core_from_rowan_embedding, Desugarer,
    };
    use crate::core::error::CoreError;
    use crate::syntax::export::pretty;

    /// The eucalypt source `expr` is embedded as.
    fn embedded(expr: CoreExpr) -> String {
        pretty::express(&RcExpr::from(expr).embed().expect("an embedding"))
    }

    #[test]
    pub fn test_simple_embedding() {
        assert_eq!(
            embedded((*acore::name("test").inner).clone()),
            r#"[:c-name, "test"]"#
        );
    }

    #[test]
    pub fn test_intrinsic_embedding() {
        let expr = CoreExpr::Intrinsic(Smid::default(), "ADD".to_string());
        assert_eq!(embedded(expr), "[:c-bif, :ADD]");
    }

    #[test]
    pub fn test_literal_embedding() {
        for (literal, expected) in [
            (Primitive::Bool(true), "[:c-lit, true]"),
            (Primitive::Null, "[:c-lit, null]"),
            (Primitive::Num(42.into()), "[:c-lit, 42]"),
            (Primitive::Str("a b".to_string()), r#"[:c-lit, "a b"]"#),
            (Primitive::Sym("k".to_string()), "[:c-lit, :k]"),
        ] {
            assert_eq!(
                embedded(CoreExpr::Literal(Smid::default(), literal)),
                expected
            );
        }
    }

    #[test]
    pub fn test_error_markers() {
        for (marker, expected) in [
            (CoreExpr::ErrEliminated, "[:e-eliminated]"),
            (CoreExpr::ErrPseudoDot, "[:e-pseudodot]"),
            (CoreExpr::ErrPseudoCall, "[:e-pseudocall]"),
            (CoreExpr::ErrPseudoCat, "[:e-pseudocat]"),
        ] {
            assert_eq!(embedded(marker), expected);
        }
    }

    #[test]
    pub fn test_let_embedding() {
        let expr = acore::let_(vec![(free("x"), acore::num(42))], acore::bif("HEAD"));
        assert_eq!(
            embedded((*expr.inner).clone()),
            "[:c-let, { x: [:c-lit, 42] }, [:c-bif, :HEAD]]"
        );
    }

    #[test]
    pub fn test_lam_embedding() {
        let x = free("x");
        let y = free("y");
        let body = acore::app(
            acore::bif("ADD"),
            vec![acore::var(x.clone()), acore::var(y.clone())],
        );
        let expr = acore::lam(vec![x, y], body);
        assert_eq!(
            embedded((*expr.inner).clone()),
            r#"[:c-lam, ["x", "y"], [:c-app, [:c-bif, :ADD], [[:c-var, "x"], [:c-var, "y"]]]]"#
        );
    }

    #[test]
    pub fn test_block_embedding() {
        let expr = acore::block(vec![
            ("x".to_string(), acore::num(1)),
            ("y".to_string(), acore::num(2)),
        ]);
        assert_eq!(
            embedded((*expr.inner).clone()),
            "[:c-block, { x: [:c-lit, 1], y: [:c-lit, 2] }]"
        );
    }

    #[test]
    pub fn test_nested_let_embedding() {
        let inner = acore::let_(vec![(free("y"), acore::num(2))], acore::bif("TAIL"));
        let expr = acore::let_(vec![(free("x"), acore::num(1))], inner);
        assert_eq!(
            embedded((*expr.inner).clone()),
            "[:c-let, { x: [:c-lit, 1] }, [:c-let, { y: [:c-lit, 2] }, [:c-bif, :TAIL]]]"
        );
    }

    /// Everything about `expr` that embedding it should keep: all but
    /// positions in the source and the names of bound variables.
    fn shape(expr: &RcExpr) -> String {
        let all = |exprs: &[RcExpr]| exprs.iter().map(shape).collect::<Vec<_>>().join(" ");
        match &*expr.inner {
            Expr::Var(_, Var::Free(name)) => format!("free {name:?}"),
            Expr::Var(_, Var::Bound(b)) => format!("bound {}.{}", b.scope, b.binder),
            Expr::Literal(_, p) => format!("{p:?}"),
            Expr::App(_, f, xs) => match (&*f.inner, xs.iter().map(|x| &*x.inner).next()) {
                // How a symbol with a quote in its name is written
                (Expr::Intrinsic(_, sym), Some(Expr::Literal(_, Primitive::Str(s))))
                    if sym == "SYM" =>
                {
                    format!("{:?}", Primitive::Sym(s.clone()))
                }
                _ => format!("app({} to {})", shape(f), all(xs)),
            },
            Expr::Let(_, scope, kind) => {
                let bound: Vec<RcExpr> = scope.pattern.iter().map(|b| b.expr.clone()).collect();
                format!("let {kind:?} ({} in {})", all(&bound), shape(&scope.body))
            }
            Expr::Lam(_, inline, scope) => {
                let arity = scope.pattern.len();
                format!("lam {inline} {arity} ({})", shape(&scope.body))
            }
            Expr::Block(_, entries) => {
                let entries: Vec<String> = entries
                    .iter()
                    .map(|(k, v)| format!("{k:?}: {}", shape(v)))
                    .collect();
                format!("{{{}}}", entries.join(", "))
            }
            Expr::Lookup(_, e, key, fb) => {
                let fb: Vec<RcExpr> = fb.iter().cloned().collect();
                format!("lookup({} {key:?} {})", shape(e), all(&fb))
            }
            Expr::List(_, xs) => format!("list({})", all(xs)),
            Expr::ArgTuple(_, xs) => format!("args({})", all(xs)),
            Expr::Soup(_, xs, in_brackets) => format!("soup {in_brackets} ({})", all(xs)),
            Expr::Meta(_, e, m) => format!("meta({} {})", shape(e), shape(m)),
            Expr::Operator(_, f, p, e) => format!("op {f:?} {p} ({})", shape(e)),
            Expr::BlockAnaphor(_, a) => format!("block anaphor {}", anaphor_shape(a)),
            Expr::ExprAnaphor(_, a) => format!("anaphor {}", anaphor_shape(a)),
            Expr::Name(_, name) => format!("name {name:?}"),
            Expr::Intrinsic(_, name) => format!("intrinsic {name:?}"),
            Expr::ErrUnresolved(_, name) => format!("unresolved {name:?}"),
            Expr::ErrRedeclaration(_, name) => format!("redeclared {name:?}"),
            other => format!("{other:?}"),
        }
    }

    fn anaphor_shape(anaphor: &Anaphor<Smid, i32>) -> String {
        match anaphor {
            Anaphor::ExplicitAnonymous(_) => "unnumbered".to_string(),
            Anaphor::ExplicitNumbered(n) => n.to_string(),
            Anaphor::Implicit(_, side) => format!("{side:?}"),
        }
    }

    struct Embedded(rowan_ast::Soup);

    impl Desugarable for Embedded {
        fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
            core_from_rowan_embedding(desugarer, &self.0)
        }
    }

    /// Read back what `expr` is embedded as.
    fn read_back(expr: &RcExpr) -> Result<RcExpr, String> {
        use crate::common::sourcemap::SourceMap;
        use std::collections::HashMap;

        let soup = expr.embed().ok_or("not embedded")?;
        let contents = HashMap::new();
        let mut source_map = SourceMap::new();
        let mut desugarer = Desugarer::new(&contents, &mut source_map);
        let mut free = HashSet::new();
        free_names(expr, &mut free);
        desugarer.env_mut().push_keys(free);
        desugarer
            .translate_simple(0, &Embedded(soup.clone()))
            .map_err(|e| format!("{e}\n{}", pretty::express_unit(&soup)))
    }

    /// Names are read as different variables even when a scope reuses a name
    /// that an enclosing one, or a free variable, has.
    #[test]
    pub fn shadowed_variables_read_back() {
        // let x = 1 in fn(x) [outer x, inner x, free x]
        let x = || "x".to_string();
        let bound = |scope| {
            let (binder, name) = (0, Some(x()));
            RcExpr::from(Expr::Var(
                Smid::default(),
                Var::Bound(BoundVar {
                    scope,
                    binder,
                    name,
                }),
            ))
        };
        let inner = RcExpr::from(Expr::Lam(
            Smid::default(),
            false,
            Scope {
                pattern: vec![x()],
                body: acore::list(vec![bound(1), bound(0), acore::var(x())]),
            },
        ));
        let outer = RcExpr::from(Expr::Let(
            Smid::default(),
            Scope {
                pattern: vec![CoreBinding::new(x(), acore::num(1))],
                body: inner,
            },
            LetType::OtherLet,
        ));
        assert_eq!(shape(&read_back(&outer).unwrap()), shape(&outer));
    }

    /// Read core from the text of a tagged list.
    fn read(text: &str) -> Result<RcExpr, CoreError> {
        use crate::common::sourcemap::SourceMap;
        use std::collections::HashMap;

        let contents = HashMap::new();
        let mut source_map = SourceMap::new();
        Desugarer::new(&contents, &mut source_map)
            .translate_simple(0, &Embedded(parse_expr(text).tree()))
    }

    /// The fallback of a lookup may be a variable that nothing binds, but any
    /// other fault in one is reported.
    #[test]
    pub fn lookup_fallbacks() {
        let lookup = |fallback: &str| read(&format!(r#"[:c-lookup, [:c-list], "x", {fallback}]"#));
        assert_eq!(
            shape(&lookup(r#"[:c-var, "x"]"#).unwrap()),
            shape(&acore::lookup(
                acore::list(vec![]),
                "x",
                Some(acore::var("x".to_string()))
            ))
        );
        for bad in [
            r#"[:c-list, [:c-var, "x"]]"#,
            "[:c-var]",
            "[:c-var, 1]",
            "[:c-oops]",
            "1",
        ] {
            assert!(lookup(bad).is_err(), "{bad}");
        }
    }

    #[cfg(not(target_arch = "wasm32"))] // proptest is not built for WASM
    mod round_trip {
        use super::*;
        use proptest::prelude::*;

        const TEXT: &str = "[a{}\"'\\\\\n\t\u{1}\u{85} é:]{0,6}";

        /// Give every binder one of a few names, so that scopes reuse them.
        fn reuse_names(expr: RcExpr, next: &mut usize) -> RcExpr {
            const NAMES: [&str; 5] = ["x", "a b", "it's", "+", "true"];
            let name = |i: usize| NAMES[(*next + i) % NAMES.len()].to_string();
            let renamed = match &*expr.inner {
                Expr::Let(s, scope, kind) => {
                    let mut scope = scope.clone();
                    for (i, b) in scope.pattern.iter_mut().enumerate() {
                        b.name = name(i);
                    }
                    RcExpr::from(Expr::Let(*s, scope, *kind))
                }
                Expr::Lam(s, inline, scope) => {
                    let mut scope = scope.clone();
                    for (i, p) in scope.pattern.iter_mut().enumerate() {
                        *p = name(i);
                    }
                    RcExpr::from(Expr::Lam(*s, *inline, scope))
                }
                _ => expr,
            };
            *next += 1;
            renamed
                .walk_safe::<(), _>(&mut |e| Ok(reuse_names(e, next)))
                .unwrap()
        }

        fn variable() -> impl Strategy<Value = String> {
            prop_oneof!["[a-d]", Just("x".to_string()), Just("a b".to_string())]
        }

        fn leaf() -> impl Strategy<Value = RcExpr> {
            let s = Smid::default();
            let literal = move |p| RcExpr::from(Expr::Literal(s, p));
            let anaphor = prop_oneof![
                Just(Anaphor::ExplicitAnonymous(s)),
                (0..9).prop_map(Anaphor::ExplicitNumbered),
                Just(Anaphor::Implicit(s, ImplicitAnaphorSide::Left)),
                Just(Anaphor::Implicit(s, ImplicitAnaphorSide::Right)),
            ];
            prop_oneof![
                6 => variable().prop_map(acore::var),
                1 => any::<i64>().prop_map(move |n| literal(Primitive::Num(n.into()))),
                1 => any::<f64>().prop_filter_map("finite", serde_json::Number::from_f64)
                    .prop_map(move |n| literal(Primitive::Num(n))),
                2 => TEXT.prop_map(move |t| literal(Primitive::Str(t))),
                2 => TEXT.prop_map(move |t| literal(Primitive::Sym(t))),
                1 => "[a-z_{}:, →\"]{0,8}".prop_map(move |t| literal(Primitive::TypeData(t))),
                1 => any::<bool>().prop_map(move |b| literal(Primitive::Bool(b))),
                1 => Just(literal(Primitive::Null)),
                1 => TEXT.prop_map(acore::name),
                1 => "[A-Z]{1,3}(\\.[A-Z]{2})?".prop_map(acore::bif),
                1 => anaphor.clone().prop_map(move |a| RcExpr::from(Expr::BlockAnaphor(s, a))),
                1 => anaphor.prop_map(move |a| RcExpr::from(Expr::ExprAnaphor(s, a))),
                1 => TEXT.prop_map(move |t| RcExpr::from(Expr::ErrUnresolved(s, t))),
                1 => TEXT.prop_map(move |t| RcExpr::from(Expr::ErrRedeclaration(s, t))),
                1 => prop_oneof![
                    Just(Expr::ErrEliminated),
                    Just(Expr::ErrPseudoDot),
                    Just(Expr::ErrPseudoCall),
                    Just(Expr::ErrPseudoCat),
                ].prop_map(RcExpr::from),
            ]
        }

        fn expression() -> impl Strategy<Value = RcExpr> {
            let s = Smid::default();
            let names = || proptest::collection::btree_set("[a-d]", 0..3);
            leaf().prop_recursive(5, 40, 4, move |inner| {
                let some = || proptest::collection::vec(inner.clone(), 0..4);
                let kind = prop_oneof![
                    Just(LetType::DefaultBlockLet),
                    Just(LetType::OtherLet),
                    Just(LetType::DestructureBlockLet),
                    Just(LetType::DestructureListLet),
                    Just(LetType::UnitScopeLet),
                ];
                let fixity = prop_oneof![
                    Just(Fixity::Nullary),
                    Just(Fixity::UnaryPrefix),
                    Just(Fixity::UnaryPostfix),
                    Just(Fixity::InfixLeft),
                    Just(Fixity::InfixRight),
                ];
                prop_oneof![
                    some().prop_map(acore::list),
                    some().prop_map(acore::arg_tuple),
                    (some(), any::<bool>())
                        .prop_map(move |(xs, b)| RcExpr::from(Expr::Soup(s, xs, b))),
                    (inner.clone(), some()).prop_map(|(f, xs)| acore::app(f, xs)),
                    (inner.clone(), inner.clone()).prop_map(|(e, m)| acore::meta(e, m)),
                    (inner.clone(), TEXT, proptest::option::of(inner.clone()))
                        .prop_map(|(e, key, fb)| acore::lookup(e, &key, fb)),
                    (fixity, 0..100, inner.clone()).prop_map(|(f, p, e)| acore::op(f, p, e)),
                    proptest::collection::vec((TEXT, inner.clone()), 0..4).prop_map(acore::block),
                    (names(), inner.clone(), any::<bool>()).prop_map(|(names, body, inline)| {
                        let names = names.into_iter().collect();
                        if inline {
                            acore::inline(names, body)
                        } else {
                            acore::lam(names, body)
                        }
                    }),
                    (names(), some(), inner.clone(), kind).prop_map(
                        move |(names, values, body, kind)| {
                            let bindings = names.into_iter().zip(values).collect();
                            match &*acore::let_(bindings, body).inner {
                                Expr::Let(_, scope, _) => {
                                    RcExpr::from(Expr::Let(s, scope.clone(), kind))
                                }
                                _ => unreachable!(),
                            }
                        }
                    ),
                ]
            })
        }

        proptest! {
            /// What is written is read back as the same expression.
            #[test]
            fn embedded_core_reads_back(expr in expression()) {
                let expr = reuse_names(expr, &mut 0);
                let read = read_back(&expr).map_err(TestCaseError::fail)?;
                prop_assert_eq!(shape(&read), shape(&expr));
            }
        }
    }
}
