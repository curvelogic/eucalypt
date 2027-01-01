//! Desugarable implementations for Rowan AST elements
//!
//! This mirrors the logic in ast.rs but uses Rowan's method-based API
//! instead of direct pattern matching on data structures.

use super::{
    desugarable::{Desugarable, ReservedName},
    desugarer::{BracketPair, Desugarer, MonadSpec},
    pattern::{bind_params, hidden_names, is_hidden_name, parse_pattern, Destructuring, Pattern},
    rowan_disembed::core_from_rowan_embedding,
};
use crate::core::desugar::literal::written_text;
use crate::core::metadata::{
    normalise_metadata, strip_desugar_phase_metadata, DesugarPhaseBlockMetadata,
    DesugarPhaseDeclarationMetadata, ReadMetadata, TraceSpec,
};
use crate::core::metadata_keys::{
    extract_bool, metadata_mistakes, MetadataKey, MetadataPart, MetadataSite, ASSOCIATES, MONAD,
    PRECEDENCE, RESULT_DEF, TARGET, TYPE, TYPE_DEF,
};
use crate::core::typecheck::error::{comparison_not_declaration_note, TypeWarning};
use crate::{
    common::{
        depth::MAX_EXPRESSION_DEPTH,
        sourcemap::{HasSmid, Smid},
    },
    core::{
        anaphora::{numbered_anaphor, BLOCK_ANAPHORA, EXPR_ANAPHORA},
        binding::{BoundVar, Scope, Var},
        error::{CoreError, RepeatedIn},
        expr::*,
        rt,
        transform::dynamise,
        typecheck::parse::{parse_scheme, parse_scheme_inferring, render_scheme},
    },
    syntax::rowan::{
        ast::{self as rowan_ast, AstToken, Element, HasSoup},
        kind::{SyntaxKind, SyntaxNode},
        lex,
    },
};
use codespan::{ByteIndex, Span};
use rowan::{ast::AstNode, TextRange};
use std::collections::HashMap;

/// Convert a TextRange to a Span
pub(super) fn text_range_to_span(range: TextRange) -> Span {
    let start = ByteIndex(range.start().into());
    let end = ByteIndex(range.end().into());
    Span::new(start, end)
}

/// Span of a declaration, excluding any leading backtick metadata.
///
/// A `Declaration` node's own `text_range` runs from the start of its
/// leading `DECL_META` (if present) through the end of its body, so minting
/// a Smid directly from `decl.syntax().text_range()` makes any diagnostic
/// built from that Smid report the declaration's doc comment as its source
/// location instead of the declaration itself. Starting the span at the
/// declaration head (falling back to the full range when there is no head,
/// which should not normally happen) keeps the end position — and hence
/// anything measuring the declaration's extent — unchanged while excluding
/// the metadata (eu-1tkk.7.7).
/// Whether a declaration's metadata block registers a `result-def` alias:
/// its `result-def:` is a string or `true`.  Only then may its `type:` end
/// in `→ _` (eu-7c6er).  The type checker applies the same rule to the
/// desugared block.
pub fn block_defines_result(block: &rowan_ast::Block) -> bool {
    block.declarations().any(|d| {
        let is_result_def = d.head().is_some_and(|head| {
            matches!(head.classify_declaration(),
                     rowan_ast::DeclarationKind::Property(prop) if prop.value() == "result-def")
        });
        is_result_def
            && d.body().and_then(|b| b.soup()).is_some_and(|soup| {
                let elems: Vec<rowan_ast::Element> = soup.elements().collect();
                match elems.as_slice() {
                    [rowan_ast::Element::Lit(lit)] => {
                        lit.value().is_some_and(|v| v.string_value().is_some())
                    }
                    [only] => only.syntax().text() == "true",
                    _ => false,
                }
            })
    })
}

fn declaration_span_excluding_metadata(decl: &rowan_ast::Declaration) -> Span {
    let full = text_range_to_span(decl.syntax().text_range());
    match decl.head() {
        Some(head) => {
            let start = ByteIndex(head.syntax().text_range().start().into());
            Span::new(start, full.end())
        }
        None => full,
    }
}

/// Return type of `desugar_declaration_body_with_patterns`:
/// `(body_expr, lambda_param_names, lambda_param_vars)`
type PatternBodyResult = (RcExpr, Vec<String>, Vec<String>);

/// The block inside a bracket pair declaration head (`{}` in `⟦{}⟧`).
fn bracket_block_parameter(bracket: &rowan_ast::BracketExpr) -> Option<rowan_ast::Block> {
    bracket.soup()?.elements().find_map(|e| match e {
        rowan_ast::Element::Block(b) => Some(b),
        _ => None,
    })
}

/// Desugar a function body with support for destructuring parameter patterns.
///
/// For simple parameter patterns, this behaves like `desugar_declaration_body`.
/// For a block or list pattern, a synthetic parameter is the lambda binder,
/// and let bindings for the names in the pattern go around the body (see
/// [`super::pattern`]).
///
/// Returns `(body_expr, lambda_param_names, lambda_param_vars)`.
fn desugar_declaration_body_with_patterns(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
    patterns: &[Pattern],
    span: Span,
) -> Result<PatternBodyResult, CoreError> {
    let (lambda_param_names, matches) = bind_params(patterns);

    // The names in the patterns, with those of the parameters, all in one frame
    let all_env_names: Vec<String> = lambda_param_names
        .iter()
        .chain(matches.iter().flat_map(|m| m.names()))
        .cloned()
        .collect();
    if !all_env_names.is_empty() {
        desugarer.env_mut().push_keys(all_env_names.iter().cloned());
    }

    // Collect the variables of the names while they are in the environment
    let all_env_vars: HashMap<String, String> = all_env_names
        .iter()
        .map(|name| (name.clone(), desugarer.env().get(name).unwrap().clone()))
        .collect();
    let lambda_param_vars: Vec<String> = lambda_param_names
        .iter()
        .map(|name| all_env_vars[name].clone())
        .collect();

    // Desugar body with all names in scope
    let mut body = if let Some(body_node) = decl.body() {
        if let Some(body_soup) = body_node.soup() {
            body_soup.desugar(desugarer)?
        } else {
            return Err(CoreError::InvalidEmbedding(
                "empty declaration body".to_string(),
                desugarer.new_smid(span),
            ));
        }
    } else {
        return Err(CoreError::InvalidEmbedding(
            "missing declaration body".to_string(),
            desugarer.new_smid(span),
        ));
    };

    // Apply varify to convert Name expressions to Var expressions
    body = desugarer.varify(body);

    // Pop environment frame
    if !all_env_names.is_empty() {
        desugarer.env_mut().pop();
    }

    // Wrap the body in a let for each match, the first outermost: a later
    // one can take apart a value that an earlier one binds.
    for m in matches.iter().rev() {
        let smid = desugarer.new_smid(span);
        let value = core::var(smid, all_env_vars[&m.value].clone());
        let bindings = m
            .bindings(&value, |_| smid)
            .into_iter()
            .map(|(name, expr)| (all_env_vars[&name].clone(), expr))
            .collect();
        body = RcExpr::from(Expr::Let(smid, close_let_scope(bindings, body), m.let_type));
    }

    Ok((body, lambda_param_names, lambda_param_vars))
}

/// Literals desugar into core Primitives
impl Desugarable for rowan_ast::Literal {
    fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        let span = text_range_to_span(self.syntax().text_range());

        if let Some(value) = self.value() {
            let primitive = match value {
                rowan_ast::LiteralValue::Sym(sym) => {
                    if let Some(s) = sym.value() {
                        Primitive::Sym(s.to_string())
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid symbol literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::Str(s) => {
                    if let Some(text) = s.value() {
                        Primitive::Str(text.to_string())
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid string literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::CStr(s) => {
                    if let Some(raw_text) = s.raw_value() {
                        // Process escape sequences for c-strings
                        use super::escape;
                        match escape::process_escapes(raw_text) {
                            Ok(processed) => Primitive::Str(processed),
                            Err(e) => {
                                return Err(CoreError::InvalidEmbedding(
                                    format!("invalid c-string escape: {}", e),
                                    desugarer.new_smid(span),
                                ));
                            }
                        }
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid c-string literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::RawStr(s) => {
                    // Raw strings are literal - no escape processing
                    if let Some(text) = s.value() {
                        Primitive::Str(text.to_string())
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid raw string literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::TStr(s) => {
                    // ZDT literal desugars to ZDT.PARSE(normalized_content)
                    if let Some(content) = s.value() {
                        let smid = desugarer.new_smid(span);
                        let normalized = lex::normalize_zdt_for_parse(content);
                        return Ok(core::app(
                            smid,
                            core::bif(smid, "ZDT.PARSE"),
                            vec![core::str(smid, normalized)],
                        ));
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid ZDT literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::SStr(s) => {
                    if let Some(text) = s.value() {
                        // Validate at compile time; store canonical (re-rendered) form.
                        // Uses parse_scheme to handle the full type-DSL including
                        // operator constraints (e.g. `>(a, a) => a → a → a`).
                        // `_` as a final return type is accepted only in the
                        // metadata of a `result-def` binding, whose `type:`
                        // the checker reads (eu-7c6er).
                        let parsed = if desugarer.allow_infer_typedata {
                            parse_scheme_inferring(text)
                        } else {
                            parse_scheme(text).map(|(ty, cs)| (ty, cs, false))
                        };
                        match parsed {
                            // A string with an inferred return keeps its source
                            // text: the canonical form would render `_` as `any`.
                            Ok((_, _, true)) => Primitive::TypeData(text.trim().to_string()),
                            Ok((ty, constraints, _)) => {
                                Primitive::TypeData(render_scheme(&ty, &constraints))
                            }
                            Err(e) => {
                                return Err(CoreError::InvalidEmbedding(
                                    format!("invalid type annotation: {e}"),
                                    desugarer.new_smid(span),
                                ));
                            }
                        }
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid type-data literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
                rowan_ast::LiteralValue::Num(n) => {
                    if let Some(num) = n.value() {
                        Primitive::Num(num)
                    } else {
                        return Err(CoreError::InvalidEmbedding(
                            "invalid number literal".to_string(),
                            desugarer.new_smid(span),
                        ));
                    }
                }
            };
            Ok(RcExpr::from(Expr::Literal(
                desugarer.new_smid(span),
                primitive,
            )))
        } else {
            Err(CoreError::InvalidEmbedding(
                "malformed literal".to_string(),
                desugarer.new_smid(span),
            ))
        }
    }
}

/// Extract the monad metadata value from a declaration's backtick metadata.
///
/// Returns:
/// - `None` — no `monad:` field in the metadata
/// - `Some(None)` — `monad: true` (untyped, backward compatible)
/// - `Some(Some(type_str))` — `monad: "[a]"` or similar (typed)
///
/// This is used to detect monad namespace declarations such as:
/// ```eucalypt
/// ` { monad: true }
/// let: monad(…)
///
/// ` { monad: "[a]" }
/// for: monad(…)
/// ```
fn extract_monad_meta(decl: &rowan_ast::Declaration) -> Option<Option<String>> {
    let Element::Block(meta_block) = decl.meta()?.soup()?.unwrapped_singleton()? else {
        return None;
    };
    let value = meta_block
        .declarations()
        .find(|inner| declaration_key(inner).as_deref() == Some(MONAD.name))?
        .body()?
        .soup()?
        .unwrapped_singleton()?;
    match &value {
        Element::Name(name) if name.identifier()?.text() == "true" => Some(None),
        // monad: s"{value: a}"
        Element::Lit(lit) if matches!(lit.value(), Some(rowan_ast::LiteralValue::SStr(_))) => {
            match lit.value()? {
                rowan_ast::LiteralValue::SStr(s) => Some(Some(s.value()?.to_string())),
                _ => None,
            }
        }
        // monad: "[a]", or any other kind of string
        text => written_text(text).map(Some),
    }
}

/// Extract a MonadSpec from a desugared block body used in a bracket pair definition.
///
/// Expects the body to be a desugared block like:
/// ```eucalypt
/// { :monad bind: rand-bind  return: rand-return }
/// { :monad namespace: maybe }
/// ```
/// The desugared form is `Expr::Let(bindings, body)`.
/// Returns `Some(MonadSpec)` if a valid spec is found.
fn extract_monad_spec_from_body(
    body: &RcExpr,
    smid: Smid,
    pair_name: Option<&str>,
) -> Result<Option<super::desugarer::MonadSpec>, CoreError> {
    use super::desugarer::MonadSpec;
    let has_monad_marker = has_monad_block_metadata(body);
    let spec = find_monad_spec_in_bindings(body);
    match (has_monad_marker, spec) {
        (true, Some(spec)) => Ok(Some(spec)),
        (true, None) => {
            // Monad marker present but bind/return not extractable as names
            // (e.g. inline function definitions).  If we have a pair name,
            // fall back to treating the bracket pair itself as a namespace —
            // its body block has bind and return as fields.
            if let Some(name) = pair_name {
                Ok(Some(MonadSpec::Namespace(name.to_string())))
            } else {
                Ok(None)
            }
        }
        (
            false,
            Some(MonadSpec::Explicit {
                bind_name,
                return_name,
            }),
        ) => Err(CoreError::MonadSpecMissingMarker(
            bind_name,
            return_name,
            smid,
        )),
        (false, Some(MonadSpec::Namespace(_))) => Ok(None),
        (false, None) => Ok(None),
    }
}

/// Check whether a desugared block body has `:monad` block metadata.
fn has_monad_block_metadata(expr: &RcExpr) -> bool {
    match &*expr.inner {
        Expr::Meta(_, inner, meta) => {
            if matches!(&*meta.inner, Expr::Literal(_, Primitive::Sym(s)) if s == "monad") {
                true
            } else {
                has_monad_block_metadata(inner)
            }
        }
        _ => false,
    }
}

/// Find a MonadSpec from the let-bindings of a desugared block.
///
/// Handles both explicit (bind + return keys) and namespace (namespace key) forms.
fn find_monad_spec_in_bindings(expr: &RcExpr) -> Option<super::desugarer::MonadSpec> {
    use super::desugarer::MonadSpec;
    use crate::core::metadata::extract_function_name_from_expr;
    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            let bindings = scope.pattern.clone();
            let mut bind_name = None;
            let mut return_name = None;
            let mut namespace = None;
            for b in &bindings {
                let val = extract_function_name_from_expr(&b.expr);
                match b.name.as_str() {
                    "bind" => bind_name = val,
                    "return" => return_name = val,
                    "namespace" => namespace = val,
                    _ => {}
                }
            }
            if let Some(ns) = namespace {
                Some(MonadSpec::Namespace(ns))
            } else if let (Some(b), Some(r)) = (bind_name, return_name) {
                Some(MonadSpec::Explicit {
                    bind_name: b,
                    return_name: r,
                })
            } else {
                None
            }
        }
        Expr::Meta(_, inner, _) => find_monad_spec_in_bindings(inner),
        _ => None,
    }
}

/// The value of a declaration that is one name, symbol or other literal, as it
/// is written but for a symbol's `:`.
fn word_value(decl: &rowan_ast::Declaration) -> Option<String> {
    match decl.body()?.soup()?.unwrapped_singleton()? {
        Element::Lit(lit) => {
            let text = lit.syntax().text().to_string();
            Some(text.strip_prefix(':').unwrap_or(&text).to_string())
        }
        Element::Name(name) => name.identifier().map(|id| id.value().to_string()),
        _ => None,
    }
}

/// Where the declaration of the bracket pair `name` has the functions of its
/// monad: in the block that `namespace:` names, or in its own. `None` if its
/// block is not marked `:monad`.
fn bracket_monad_namespace(decl: &rowan_ast::Declaration, name: &str) -> Option<String> {
    let Element::Block(block) = decl.body()?.soup()?.unwrapped_singleton()? else {
        return None;
    };
    let Element::Lit(mark) = block.meta()?.soup()?.unwrapped_singleton()? else {
        return None;
    };
    if mark.syntax().text() != ":monad" {
        return None;
    }
    let named = block
        .declarations()
        .find(|d| declaration_key(d).as_deref() == Some("namespace"))
        .and_then(|d| word_value(&d));
    Some(named.map_or_else(
        || name.to_string(),
        |named| named.trim_matches('"').to_string(),
    ))
}

/// Extract a MonadSpec from the raw rowan AST metadata of a regular block element.
///
/// Handles these block metadata forms:
/// 1. `:name` — bare symbol, treated as namespace reference
/// 2. `{ monad: name }` — block with `monad` key, treated as namespace reference
/// 3. `{ :monad namespace: name }` — :monad-tagged block with `namespace` key
/// 4. `{ :monad bind: f return: r }` — :monad-tagged block with explicit bind/return
///
/// Returns `None` if no monadic metadata is detected.
///
/// Forms 3 and 4 say outright that the block is monadic, so it is an error if
/// they do not then name the monad.
fn extract_block_monad_spec_from_raw(
    block: &rowan_ast::Block,
    desugarer: &mut Desugarer,
) -> Result<Option<super::desugarer::MonadSpec>, CoreError> {
    use super::desugarer::MonadSpec;

    let Some(soup) = block.meta().and_then(|meta| meta.soup()) else {
        return Ok(None);
    };
    let elements: Vec<rowan_ast::Element> = soup.elements().collect();

    // Form 1: bare symbol `:name` — namespace reference
    if elements.len() == 1 {
        if let rowan_ast::Element::Lit(lit) = &elements[0] {
            let text = lit.syntax().text().to_string();
            if let Some(name) = text.strip_prefix(':') {
                // Exclude known non-monad desugar-phase metadata symbols
                if !matches!(name, "main" | "suppress") {
                    return Ok(Some(MonadSpec::Namespace(name.to_string())));
                }
            }
        }
    }

    // Forms 2, 3, 4: metadata is a block expression
    if let Some(rowan_ast::Element::Block(meta_block)) = elements.first() {
        let mut monad_key: Option<String> = None;
        let mut namespace_val: Option<String> = None;
        let mut bind_val: Option<String> = None;
        let mut return_val: Option<String> = None;
        let mut has_monad_marker = false;

        // Check for :monad marker in meta_block's own metadata
        if let Some(meta_meta) = meta_block.meta() {
            if let Some(meta_soup) = meta_meta.soup() {
                let meta_elems: Vec<rowan_ast::Element> = meta_soup.elements().collect();
                if meta_elems.len() == 1 {
                    if let rowan_ast::Element::Lit(lit) = &meta_elems[0] {
                        if lit.syntax().text() == ":monad" {
                            has_monad_marker = true;
                        }
                    }
                }
            }
        }

        // Read declarations from the meta_block
        for decl in meta_block.declarations() {
            if let Some(head) = decl.head() {
                if let rowan_ast::DeclarationKind::Property(prop) = head.classify_declaration() {
                    let key = prop.value().to_string();
                    let val = word_value(&decl);
                    match key.as_str() {
                        "monad" => monad_key = val,
                        "namespace" => namespace_val = val,
                        "bind" => bind_val = val,
                        "return" => return_val = val,
                        _ => {}
                    }
                }
            }
        }

        // Form 2: `{ monad: name }` — namespace reference via `monad` key (no :monad marker)
        if !has_monad_marker {
            if let Some(ns) = monad_key {
                return Ok(Some(MonadSpec::Namespace(ns)));
            }
            return Ok(None);
        }

        // Forms 3 and 4: has :monad marker
        if let Some(ns) = namespace_val {
            return Ok(Some(MonadSpec::Namespace(ns)));
        }
        if let (Some(b), Some(r)) = (bind_val, return_val) {
            return Ok(Some(MonadSpec::Explicit {
                bind_name: b,
                return_name: r,
            }));
        }
        let smid = desugarer.new_smid(text_range_to_span(meta_block.syntax().text_range()));
        return Err(CoreError::MonadNotNamed(smid));
    }

    Ok(None)
}

/// Desugar a slice of soup elements forming a (possibly dot-chained) return
/// expression for a monadic block.
///
/// Handles:
/// - A single element: `name`, `(expr)`, a literal, etc.
/// - A dot chain: `name . field` or `name . field . subfield`
///
/// For a dot chain, the primary element is desugared first, then each
/// consecutive `. name` pair is applied as a `Lookup` on the result.
/// This allows `{ :io r: cmd }.r.stdout` to desugar the return
/// expression as `r.stdout` (i.e., `Lookup(Lookup(var(r), "stdout"), ...)`)
/// rather than leaving `.stdout` outside the `io.return` wrapper.
///
/// The bind names introduced by the enclosing monadic block must already be
/// in scope in `desugarer` when this function is called.
fn desugar_return_chain(
    elements: &[Element],
    smid: Smid,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    if elements.is_empty() {
        return Err(CoreError::InvalidEmbedding(
            "empty monadic return expression".to_string(),
            smid,
        ));
    }
    // Desugar the primary expression (first element).
    let primary = elements[0].desugar(desugarer)?;
    let mut result = desugarer.varify(primary);

    // Walk the rest: expected pairs of (`.` operator, name).
    let mut i = 1;
    while i + 1 < elements.len() {
        let is_dot = elements[i]
            .as_operator_identifier()
            .map(|op| op.text() == ".")
            .unwrap_or(false);
        if !is_dot {
            break;
        }
        let field_span = text_range_to_span(elements[i + 1].syntax().text_range());
        let field_smid = desugarer.new_smid(field_span);
        match &elements[i + 1] {
            Element::Name(name_elem) => {
                if let Some(id) = name_elem.identifier() {
                    let field = id.value().to_string();
                    result = core::lookup(field_smid, result, &field, None);
                } else {
                    break;
                }
            }
            _ => break,
        }
        i += 2;
    }

    Ok(result)
}

/// Wrap a binding value expression with `__type_hint` metadata when the
/// monad declares a wrapper type, enabling the type checker to verify
/// binding values against the monadic type.
fn wrap_with_type_hint(value: RcExpr, monad_type: Option<&str>, smid: Smid) -> RcExpr {
    if let Some(type_str) = monad_type {
        let hint = core::str(smid, type_str);
        let meta = core::block(smid, [("__type_hint".to_string(), hint)]);
        core::meta(smid, value, meta)
    } else {
        value
    }
}

/// Look up the monadic wrapper type for a given spec and optional pair name.
///
/// For namespace specs, uses the namespace name.  For bracket pair explicit
/// specs, uses the provided `pair_name`.  Returns an owned `String` to avoid
/// borrow conflicts with subsequent mutable desugarer calls.
fn lookup_monad_type(
    spec: &super::desugarer::MonadSpec,
    pair_name: Option<&str>,
    desugarer: &Desugarer,
) -> Option<String> {
    match spec {
        super::desugarer::MonadSpec::Namespace(ns) => {
            desugarer.monad_type(ns).map(|s| s.to_string())
        }
        super::desugarer::MonadSpec::Explicit { .. } => {
            pair_name.and_then(|name| desugarer.monad_type(name).map(|s| s.to_string()))
        }
    }
}

/// The levels that a monadic block adds, apart from its binds: the `let` around
/// them.
const BLOCK_LEVELS: usize = 1;

/// The levels that the bind for `decl`, in a monadic block, adds: a call, the
/// lambda that holds the rest of the block, and a `let` for each block or list
/// pattern in the head.
fn bind_level_count(decl: &rowan_ast::Declaration) -> usize {
    let kind = decl.head().map(|head| head.classify_declaration());
    let lets = match kind {
        Some(rowan_ast::DeclarationKind::Destructure(pattern)) => pattern
            .syntax()
            .descendants()
            .filter(|n| matches!(n.kind(), SyntaxKind::LIST | SyntaxKind::BLOCK))
            .count(),
        _ => 0,
    };
    2 + lets
}

/// Check that the chain of binds a monadic block desugars to, each nested in
/// a lambda inside the one before, stays within [`MAX_EXPRESSION_DEPTH`],
/// counting those of the monadic blocks it is in.
///
/// This cannot wait for the check on the whole expression before cooking:
/// building the chain recurses over what is inside it.
fn check_bind_chain_depth(
    decls: &[rowan_ast::Declaration],
    desugarer: &mut Desugarer,
) -> Result<(), CoreError> {
    let mut levels = desugarer.bind_levels() + BLOCK_LEVELS;
    for decl in decls {
        levels += bind_level_count(decl);
        if levels > MAX_EXPRESSION_DEPTH {
            let span = declaration_span_excluding_metadata(decl);
            return Err(CoreError::NestedTooDeeply(desugarer.new_smid(span)));
        }
    }
    Ok(())
}

/// Desugar a monadic block using a monad spec.
///
/// Given a list of declarations `a: ma  b: mb`, a return element slice, and a
/// monad spec, produces:
/// ```text
/// bind(ma, λa. bind(mb, λb. return(return_expr)))
/// ```
/// For namespace specs (`MonadSpec::Namespace("ns")`), emits lookup expressions:
/// ```text
/// ns.bind(ma, λa. ns.bind(mb, λb. ns.return(return_expr)))
/// ```
///
/// This is the body of a `let` with no bindings, which makes the block anaphora
/// in the monadic block its own, as those in a plain block are.
///
/// All declarations are desugared as monadic bind steps,
/// with each declaration name becoming a lambda parameter.
/// The return expression (from `.expr` after the block) is wrapped in `return`.
fn desugar_monadic_block(
    smid: Smid,
    decls: Vec<rowan_ast::Declaration>,
    return_elems: &[Element],
    spec: &super::desugarer::MonadSpec,
    monad_type: Option<&str>,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    desugar_bind_chain(smid, decls, spec, monad_type, desugarer, |_, desugarer| {
        desugar_return_chain(return_elems, smid, desugarer)
    })
}

/// Desugar a monadic block with implicit return semantics (no `.expr`).
///
/// Like `desugar_monadic_block`, but synthesises the return expression as a
/// block of all non-underscore bind names:
///
/// ```text
/// { :io r: cmd }   →   io.bind(cmd, λr. io.return({ r: r }))
/// ```
///
/// Bind names that are exactly `"_"` are excluded from the return block.
/// If all names are `"_"`, an empty block `{}` is returned instead.
fn desugar_monadic_block_implicit(
    smid: Smid,
    decls: Vec<rowan_ast::Declaration>,
    spec: &super::desugarer::MonadSpec,
    monad_type: Option<&str>,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    desugar_bind_chain(
        smid,
        decls,
        spec,
        monad_type,
        desugarer,
        |steps, desugarer| {
            let results = steps.iter().flat_map(|step| step.results(smid, desugarer));
            Ok(implicit_return_block(smid, results.collect()))
        },
    )
}

/// The block that a monadic block returns if it does not say what to: each
/// name with its value, given as an expression where the block is.
///
/// A bare `Expr::Block({a: a})` compiles to a letrec whose bindings shadow
/// the names outside, which makes `{a: a}` refer to itself. `core::let_` and
/// `core::default_let` do too, because `close_let_scope` closes the values
/// over the names of the let.
///
/// So the `let` and the block in it are built by hand: the values of the
/// `let` are not closed over its names, and the block reads its bindings
/// through bound variables (scope 0).
fn implicit_return_block(smid: Smid, results: Vec<(String, RcExpr)>) -> RcExpr {
    if results.is_empty() {
        return core::block(smid, std::iter::empty::<(String, RcExpr)>());
    }
    let body_block = core::block(
        smid,
        results.iter().enumerate().map(|(i, (name, _))| {
            let bound = Var::Bound(BoundVar {
                scope: 0,
                binder: i as u32,
                name: Some(name.clone()),
            });
            (name.clone(), RcExpr::from(Expr::Var(smid, bound)))
        }),
    );
    let let_bindings: Vec<CoreBinding<RcExpr>> = results
        .into_iter()
        .map(|(name, value)| CoreBinding::new(name, value))
        .collect();
    RcExpr::from(Expr::Let(
        smid,
        Scope {
            pattern: let_bindings,
            body: body_block,
        },
        LetType::OtherLet,
    ))
}

/// The bind for one declaration of a monadic block
struct BindStep {
    /// The parameter of the lambda that holds the rest of the block
    param: String,
    /// How the parameter is taken apart, if the head is a pattern
    destructuring: Option<Destructuring>,
    /// The monadic value
    value: RcExpr,
    smid: Smid,
}

impl BindStep {
    /// The names that it binds, but for `_`, and their values.
    ///
    /// A name from a pattern is read from the parameter again, and not from
    /// the `let` that has the name in the rest of the block: a later pass can
    /// open that `let`, and the name would then be taken for the one in the
    /// `let` of the implicit return.
    fn results(&self, smid: Smid, desugarer: &mut Desugarer) -> Vec<(String, RcExpr)> {
        let mut results = match &self.destructuring {
            Some(destructuring) => destructuring.bindings(desugarer),
            None => vec![(self.param.clone(), core::var(smid, self.param.clone()))],
        };
        results.retain(|(name, _)| name != "_" && !is_hidden_name(name));
        results
    }
}

/// Desugar the declarations of a monadic block as a chain of binds, around
/// the expression that `return_expr` gives, for which all their names are in
/// scope.
fn desugar_bind_chain(
    smid: Smid,
    decls: Vec<rowan_ast::Declaration>,
    spec: &super::desugarer::MonadSpec,
    monad_type: Option<&str>,
    desugarer: &mut Desugarer,
    return_expr: impl FnOnce(&[BindStep], &mut Desugarer) -> Result<RcExpr, CoreError>,
) -> Result<RcExpr, CoreError> {
    if decls.is_empty() {
        return Err(CoreError::EmptyMonadicBlock(smid));
    }
    check_bind_chain_depth(&decls, desugarer)?;
    let names = check_monadic_declarations(&decls, desugarer)?;
    let outer_levels = desugarer.bind_levels();

    // Push all the names before desugaring any body, so that later bodies can
    // refer to earlier names.
    desugarer.env_mut().push_keys(names);

    // Each step has the smid of its own name, so that the lambdas in the
    // chain have distinct source locations that match the token positions
    // used by inlay hint lookups.
    let mut steps: Vec<BindStep> = Vec::with_capacity(decls.len());
    let mut hidden = hidden_names();
    let mut levels = outer_levels + BLOCK_LEVELS;
    for decl in &decls {
        desugarer.set_bind_levels(levels);
        levels += bind_level_count(decl);
        let destructuring = Destructuring::of(decl, &mut hidden, desugarer)?;
        let param = match &destructuring {
            Some(destructuring) => destructuring.value.clone(),
            None => extract_declaration_name(decl)?,
        };
        let span =
            name_identifier_span(decl).unwrap_or_else(|| declaration_span_excluding_metadata(decl));
        let value = match decl.body().map(|body| body.soup()) {
            Some(Some(soup)) => {
                let expr = soup.desugar(desugarer)?;
                desugarer.varify(expr)
            }
            missing => {
                desugarer.env_mut().pop();
                let what = if missing.is_some() {
                    "empty"
                } else {
                    "missing"
                };
                return Err(CoreError::InvalidEmbedding(
                    format!("{what} monadic block declaration body"),
                    desugarer.new_smid(span),
                ));
            }
        };
        let smid = desugarer.new_smid(span);
        steps.push(BindStep {
            param,
            destructuring,
            value: wrap_with_type_hint(value, monad_type, smid),
            smid,
        });
    }

    desugarer.set_bind_levels(levels);
    let return_expr = return_expr(&steps, desugarer)?;
    desugarer.set_bind_levels(outer_levels);
    desugarer.env_mut().pop();
    desugarer.end_block_brackets(desugarer.bracket_scope());

    // For an Explicit spec: call bind_name(value, lambda) and return_name(expr)
    // For a Namespace spec: call ns.bind(value, lambda) and ns.return(expr)
    use super::desugarer::MonadSpec;
    let mut result = match spec {
        MonadSpec::Explicit { return_name, .. } => {
            let return_fn = desugarer.varify(RcExpr::from(Expr::Name(smid, return_name.clone())));
            RcExpr::from(Expr::App(smid, return_fn, vec![return_expr]))
        }
        MonadSpec::Namespace(ns) => {
            let ns_var = desugarer.varify(RcExpr::from(Expr::Name(smid, ns.clone())));
            core::app(
                smid,
                core::lookup(smid, ns_var, "return", None),
                vec![return_expr],
            )
        }
    };

    // The last bind is the innermost.
    for step in steps.into_iter().rev() {
        if let Some(destructuring) = step.destructuring {
            result = destructuring.wrap(result, desugarer);
        }
        let lambda = core::lam(step.smid, vec![step.param], result);
        result = match spec {
            MonadSpec::Explicit { bind_name, .. } => {
                let bind_fn = desugarer.varify(RcExpr::from(Expr::Name(smid, bind_name.clone())));
                RcExpr::from(Expr::App(smid, bind_fn, vec![step.value, lambda]))
            }
            MonadSpec::Namespace(ns) => {
                let ns_var = desugarer.varify(RcExpr::from(Expr::Name(smid, ns.clone())));
                core::app(
                    smid,
                    core::lookup(smid, ns_var, "bind", None),
                    vec![step.value, lambda],
                )
            }
        };
    }

    // A plain block is a `let`, which is where cooking makes a block with
    // block anaphora a function. This `let` binds nothing, and is there so that
    // the anaphora in a monadic block are its own in the same way.
    Ok(core::let_(smid, vec![], result))
}

/// Element (equivalent to Expression) desugaring
impl Desugarable for Element {
    fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        match self {
            Element::Lit(lit) => lit.desugar(desugarer),
            Element::Block(ref block) => {
                // Check for monadic block with implicit return (no following .expr).
                // When a block is desugared as a single-element soup, we must apply
                // the same implicit-return logic as desugar_rowan_soup's Block path.
                if let Some(spec) = extract_block_monad_spec_from_raw(block, desugarer)? {
                    let ns_registered = if let super::desugarer::MonadSpec::Namespace(ref ns) = spec
                    {
                        desugarer.monad_namespace_spec(ns).is_some()
                    } else {
                        true
                    };
                    if ns_registered {
                        let span = text_range_to_span(block.syntax().text_range());
                        let smid = desugarer.new_smid(span);
                        let block_decls: Vec<rowan_ast::Declaration> =
                            block.declarations().collect();
                        let mt = lookup_monad_type(&spec, None, desugarer);
                        return desugar_monadic_block_implicit(
                            smid,
                            block_decls,
                            &spec,
                            mt.as_deref(),
                            desugarer,
                        );
                    }
                }
                block.desugar(desugarer)
            }
            Element::List(list) => {
                let span = text_range_to_span(list.syntax().text_range());
                let items: Result<Vec<RcExpr>, CoreError> = list
                    .items()
                    .map(|soup| {
                        // Always desugar through the soup path so that anaphora
                        // in list items are handled by cook_soup's
                        // fill_gaps/wrap_lambda logic.
                        //
                        // Wrap bare ExprAnaphor results in Soup so the cooker
                        // calls cook_soup on them and can wrap a lambda.
                        let expr = soup.desugar(desugarer)?;
                        let expr = ensure_anaphor_in_soup(expr);
                        // Apply varify to convert Name expressions to Var expressions
                        Ok(desugarer.varify(expr))
                    })
                    .collect();

                Ok(RcExpr::from(Expr::List(desugarer.new_smid(span), items?)))
            }
            Element::ParenExpr(paren) => {
                // ParenExpr contains a soup
                if let Some(soup) = paren.soup() {
                    soup.desugar(desugarer)
                } else {
                    let span = text_range_to_span(paren.syntax().text_range());
                    Err(CoreError::InvalidEmbedding(
                        "empty parentheses".to_string(),
                        desugarer.new_smid(span),
                    ))
                }
            }
            Element::Name(name) => {
                let span = text_range_to_span(name.syntax().text_range());
                if let Some(id) = name.identifier() {
                    desugar_rowan_name(span, &id, desugarer)
                } else {
                    Err(CoreError::InvalidEmbedding(
                        "invalid name".to_string(),
                        desugarer.new_smid(span),
                    ))
                }
            }
            Element::StringPattern(pattern) => {
                let span = text_range_to_span(pattern.syntax().text_range());
                desugar_rowan_string_pattern(
                    span,
                    pattern.chunks(),
                    StringPatternMode::Plain,
                    desugarer,
                )
            }
            Element::CStringPattern(pattern) => {
                let span = text_range_to_span(pattern.syntax().text_range());
                desugar_rowan_string_pattern(
                    span,
                    pattern.chunks(),
                    StringPatternMode::CString,
                    desugarer,
                )
            }
            Element::RawStringPattern(pattern) => {
                let span = text_range_to_span(pattern.syntax().text_range());
                desugar_rowan_string_pattern(
                    span,
                    pattern.chunks(),
                    StringPatternMode::Raw,
                    desugarer,
                )
            }
            Element::BracketExpr(bracket) => {
                let span = text_range_to_span(bracket.syntax().text_range());
                let smid = desugarer.new_smid(span);

                let pair_name = bracket.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket expression missing bracket characters".to_string(),
                        smid,
                    )
                })?;

                // If this bracket pair is registered as a monad, soup content is an error.
                // The colon heuristic found no ':' and parsed as BRACKET_EXPR, but monad
                // brackets require 'name: value' declarations.
                if desugarer.monad_spec(&pair_name).is_some() {
                    return Err(CoreError::SoupContentInMonadBracket(pair_name, smid));
                }

                // Idiot brackets: desugar inner soup with bracket flag.
                //
                // Uses desugar_rowan_soup_bracket which processes elements
                // normally (grouping calls, resolving lookups) but produces
                // Soup with bracket=true.  The cook phase will then split
                // at catenation boundaries and collect items into a List.
                let inner = if let Some(soup) = bracket.soup() {
                    let elements: Vec<Element> = soup.elements().collect();
                    desugar_rowan_soup_bracket(span, elements, desugarer)?
                } else {
                    return Err(CoreError::InvalidEmbedding(
                        "empty bracket expression".to_string(),
                        smid,
                    ));
                };

                let bracket_fn_name = RcExpr::from(Expr::Name(smid, pair_name.clone()));
                let bracket_fn = desugarer.varify(bracket_fn_name);
                let app = RcExpr::from(Expr::App(smid, bracket_fn, vec![inner]));

                // Inject a type hint for lens path brackets (‹›).
                //
                // ‹ :items 0 :meta › desugars to a composed lens over
                // at-lenses (Lens({..}, any)) and ix-lenses (Lens([any], any)).
                // The result is always a Lens, so we attach a general
                // Lens(any, any) hint to guide the type checker without
                // having to re-infer through the foldr(∘, identity)
                // implementation.
                if pair_name == "\u{2039}\u{203A}" {
                    let hint = core::str(smid, "Lens(any, any)");
                    let meta = core::block(smid, [("__type_hint".to_string(), hint)]);
                    Ok(core::meta(smid, app, meta))
                } else {
                    Ok(app)
                }
            }
            Element::BracketBlock(bracket) => {
                // BracketBlock element appearing in isolation (single-element soup, no .expr).
                // Use implicit return: synthesise { k1: k1, k2: k2, … } from bind names,
                // excluding any underscore-prefixed names.
                let span = text_range_to_span(self.syntax().text_range());
                let smid = desugarer.new_smid(span);

                let pair_name = bracket.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket block missing bracket pair name".to_string(),
                        smid,
                    )
                })?;

                let spec = desugarer
                    .monad_spec(&pair_name)
                    .cloned()
                    .ok_or_else(|| CoreError::NoMonadSpec(pair_name.clone(), smid))?;

                let bracket_decls: Vec<rowan_ast::Declaration> = bracket.declarations().collect();
                let mt = lookup_monad_type(&spec, Some(&pair_name), desugarer);
                desugar_monadic_block_implicit(smid, bracket_decls, &spec, mt.as_deref(), desugarer)
            }
            Element::ApplyTuple(tuple) => {
                let span = text_range_to_span(tuple.syntax().text_range());
                let args: Result<Vec<RcExpr>, CoreError> = tuple
                    .items()
                    .map(|soup| {
                        // Always desugar through the soup path so that anaphora
                        // in args (e.g. `map(_)`, `filter(_ > 0)`) are handled
                        // by cook_soup's fill_gaps/wrap_lambda logic.
                        //
                        // Additionally, if the result is a bare ExprAnaphor (from a
                        // single-element soup like `(_)` or just `_`), we wrap it in
                        // Expr::Soup so the cooker sees a Soup and calls cook_soup,
                        // which is where fill_gaps and lambda-wrapping happen.
                        // Without this, a bare `_` in `f(_)` would bypass cook_soup
                        // and become an orphaned free variable.
                        let expr = soup.desugar(desugarer)?;
                        let expr = ensure_anaphor_in_soup(expr);
                        // Apply varify to convert Name expressions to Var expressions
                        Ok(desugarer.varify(expr))
                    })
                    .collect();

                Ok(RcExpr::from(Expr::ArgTuple(
                    desugarer.new_smid(span),
                    args?,
                )))
            }
        }
    }
}

/// Rowan equivalent of DeclarationComponents for extracting declaration information
struct RowanDeclarationComponents {
    pub span: Span,
    pub name: String,
    pub args: Vec<String>,
    pub body: RcExpr,
    pub arg_vars: Vec<String>,
    pub is_operator: bool,
    pub fixity: Option<crate::core::expr::Fixity>,
}

/// Helper to desugar declaration body with arguments in scope
/// Returns the desugared body and the var names for the arguments
fn desugar_declaration_body(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
    args: &[String],
    span: Span,
) -> Result<(RcExpr, Vec<String>), CoreError> {
    // Push args to environment if any and collect the FreeVars
    let arg_vars = if !args.is_empty() {
        desugarer.env_mut().push_keys(args.iter().cloned());
        // Get the FreeVars that were created
        args.iter()
            .map(|name| desugarer.env().get(name).unwrap().clone())
            .collect()
    } else {
        Vec::new()
    };

    // Desugar body
    let mut body = if let Some(body) = decl.body() {
        if let Some(body_soup) = body.soup() {
            body_soup.desugar(desugarer)?
        } else {
            return Err(CoreError::InvalidEmbedding(
                "empty declaration body".to_string(),
                desugarer.new_smid(span),
            ));
        }
    } else {
        return Err(CoreError::InvalidEmbedding(
            "missing declaration body".to_string(),
            desugarer.new_smid(span),
        ));
    };

    // Apply varify to convert Name expressions to Var expressions
    body = desugarer.varify(body);

    // Pop args from environment if any
    if !args.is_empty() {
        desugarer.env_mut().pop();
    }

    Ok((body, arg_vars))
}

/// Desugar the metadata of a declaration, just as it is written.
fn desugar_declaration_metadata(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
) -> Result<Option<RcExpr>, CoreError> {
    let Some(soup) = decl.meta().and_then(|meta| meta.soup()) else {
        return Ok(None);
    };
    let defines_result = matches!(
        soup.elements().next(),
        Some(rowan_ast::Element::Block(b)) if block_defines_result(&b)
    );
    desugarer.allow_infer_typedata = defines_result;
    let desugared = soup.desugar(desugarer);
    desugarer.allow_infer_typedata = false;
    desugared.map(Some)
}

/// Extract declaration components from a Rowan Declaration
fn extract_rowan_declaration_components(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
) -> Result<RowanDeclarationComponents, CoreError> {
    let span = declaration_span_excluding_metadata(decl);

    // Extract head information (name, args, operator status) BEFORE body
    // so we can push args to environment for body desugaring
    if let Some(head) = decl.head() {
        let kind = head.classify_declaration();

        match kind {
            rowan_ast::DeclarationKind::Property(prop) => {
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &[], span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: prop.value().to_string(),
                    args: vec![],
                    body,
                    arg_vars,
                    is_operator: false,
                    fixity: None,
                })
            }
            rowan_ast::DeclarationKind::Function(func, args_tuple) => {
                // Parse each argument into a Pattern (simple name or
                // destructuring pattern). Fall back to simple name extraction
                // for any arg that doesn't parse as a pattern (shouldn't
                // happen after Task 2 validation, but be defensive).
                let patterns: Vec<Pattern> = args_tuple
                    .items()
                    .filter_map(|soup| parse_pattern(&soup, desugarer).transpose())
                    .collect::<Result<Vec<_>, _>>()?;
                let parameters = args_tuple.items().map(|soup| soup.syntax().clone());
                check_distinct_parameters(parameters, desugarer)?;

                // If all patterns are Simple (no destructuring), use the
                // existing fast path so as not to disturb existing behaviour.
                let all_simple = patterns.iter().all(|p| matches!(p, Pattern::Simple(_)));

                if all_simple {
                    let arg_names: Vec<String> = patterns
                        .into_iter()
                        .map(|p| match p {
                            Pattern::Simple(n) => n.text,
                            _ => unreachable!(),
                        })
                        .collect();
                    let (body, arg_vars) =
                        desugar_declaration_body(decl, desugarer, &arg_names, span)?;
                    Ok(RowanDeclarationComponents {
                        span,
                        name: func.value().to_string(),
                        args: arg_names,
                        body,
                        arg_vars,
                        is_operator: false,
                        fixity: None,
                    })
                } else {
                    // At least one destructuring pattern — use pattern-aware
                    // desugaring which injects synthetic params and let bindings.
                    let (body, lambda_param_names, lambda_param_vars) =
                        desugar_declaration_body_with_patterns(decl, desugarer, &patterns, span)?;
                    Ok(RowanDeclarationComponents {
                        span,
                        name: func.value().to_string(),
                        args: lambda_param_names,
                        body,
                        arg_vars: lambda_param_vars,
                        is_operator: false,
                        fixity: None,
                    })
                }
            }
            rowan_ast::DeclarationKind::Prefix(_, op, arg) => {
                let args = vec![arg.value().to_string()];
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &args, span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: op.text().to_string(),
                    args,
                    body,
                    arg_vars,
                    is_operator: true,
                    fixity: Some(crate::core::expr::Fixity::UnaryPrefix),
                })
            }
            rowan_ast::DeclarationKind::Postfix(_, arg, op) => {
                let args = vec![arg.value().to_string()];
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &args, span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: op.text().to_string(),
                    args,
                    body,
                    arg_vars,
                    is_operator: true,
                    fixity: Some(crate::core::expr::Fixity::UnaryPostfix),
                })
            }
            rowan_ast::DeclarationKind::Binary(_, left, op, right) => {
                let args = vec![left.value().to_string(), right.value().to_string()];
                let parameters = [&left, &right]
                    .into_iter()
                    .filter(|id| id.value() != "_")
                    .map(|id| (id.value().to_string(), id.syntax().text_range()));
                check_distinct(parameters, RepeatedIn::Parameters, desugarer)?;
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &args, span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: op.text().to_string(),
                    args,
                    body,
                    arg_vars,
                    is_operator: true,
                    fixity: None,
                })
            }
            rowan_ast::DeclarationKind::Nullary(_, op) => {
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &[], span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: op.text().to_string(),
                    args: vec![],
                    body,
                    arg_vars,
                    is_operator: true,
                    fixity: Some(crate::core::expr::Fixity::Nullary),
                })
            }
            rowan_ast::DeclarationKind::BracketPair(_, bracket_expr, param_soup) => {
                let pair_name = bracket_expr.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket pair declaration has no bracket pair name".to_string(),
                        desugarer.new_smid(span),
                    )
                })?;
                // Parse the bracket parameter as a pattern (simple name,
                // list destructuring, or block destructuring)
                let pattern = parse_pattern(&param_soup, desugarer)?.ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "invalid bracket parameter pattern".to_string(),
                        desugarer.new_smid(span),
                    )
                })?;

                check_distinct_parameters([param_soup.syntax().clone()], desugarer)?;
                let (body, args, arg_vars) =
                    desugar_declaration_body_with_patterns(decl, desugarer, &[pattern], span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: pair_name,
                    args,
                    body,
                    arg_vars,
                    is_operator: false,
                    fixity: None,
                })
            }
            rowan_ast::DeclarationKind::BracketBlockDef(_, bracket_expr) => {
                let pair_name = bracket_expr.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket block definition has no bracket pair name".to_string(),
                        desugarer.new_smid(span),
                    )
                })?;
                // Only an empty block `⟦{}⟧` marks a monadic bracket pair.  A
                // block with content (`⟦{m}⟧`) reads as a block pattern, which
                // cannot bind: the argument is always a list.  Report it rather
                // than silently dropping the content.
                if let Some(block) = bracket_block_parameter(&bracket_expr) {
                    if block.syntax().children().next().is_some() {
                        let smid =
                            desugarer.new_smid(text_range_to_span(block.syntax().text_range()));
                        return Err(CoreError::BracketPairBlockParameter(smid));
                    }
                }
                // No formal args — the body is the monad spec block.
                let (body, arg_vars) = desugar_declaration_body(decl, desugarer, &[], span)?;

                Ok(RowanDeclarationComponents {
                    span,
                    name: pair_name,
                    args: vec![],
                    body,
                    arg_vars,
                    is_operator: false,
                    fixity: None,
                })
            }
            // One that takes a value apart is dealt with before this.
            rowan_ast::DeclarationKind::Destructure(_)
            | rowan_ast::DeclarationKind::MalformedHead(_) => Err(CoreError::InvalidEmbedding(
                "malformed declaration head".to_string(),
                desugarer.new_smid(span),
            )),
        }
    } else {
        Err(CoreError::InvalidEmbedding(
            "missing declaration head".to_string(),
            desugarer.new_smid(span),
        ))
    }
}

/// Translate special operator names (".") to operators but all other
/// names to Expr::Name for further analysis
fn desugar_rowan_name(
    span: Span,
    id: &rowan_ast::Identifier,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    match id {
        rowan_ast::Identifier::OperatorIdentifier(op) => {
            let name = op.text();
            if name == "." {
                Ok(RcExpr::from(ops::dot()))
            } else {
                Ok(RcExpr::from(Expr::Name(
                    desugarer.new_smid(span),
                    name.to_string(),
                )))
            }
        }
        rowan_ast::Identifier::NormalIdentifier(normal) => {
            // Use the parent Identifier's name() method to properly extract name content (strips quotes)
            let full_id = rowan_ast::Identifier::NormalIdentifier(normal.clone());
            let name = full_id.name().unwrap_or("");
            if name.starts_with("__") && name.chars().nth(2).is_some_and(|c| c.is_uppercase()) {
                Ok(RcExpr::from(Expr::Intrinsic(
                    desugarer.new_smid(span),
                    name[2..].to_string(),
                )))
            } else if BLOCK_ANAPHORA.is_anaphor(name) {
                let smid = desugarer.new_smid(span);
                Ok(RcExpr::from(Expr::BlockAnaphor(
                    smid,
                    BLOCK_ANAPHORA.to_explicit_anaphor(smid, name)?,
                )))
            } else if EXPR_ANAPHORA.is_anaphor(name) {
                let smid = desugarer.new_smid(span);
                Ok(RcExpr::from(Expr::ExprAnaphor(
                    smid,
                    EXPR_ANAPHORA.to_explicit_anaphor(smid, name)?,
                )))
            } else {
                Ok(RcExpr::from(Expr::Name(
                    desugarer.new_smid(span),
                    name.to_string(),
                )))
            }
        }
    }
}

/// Mode for string pattern processing
#[derive(Clone, Copy, PartialEq, Eq)]
enum StringPatternMode {
    /// Plain string - no backslash escape processing
    Plain,
    /// C-string - process backslash escape sequences
    CString,
    /// Raw string - no backslash escape processing (same as plain)
    Raw,
}

/// Desugar string pattern directly from Rowan AST
fn desugar_rowan_string_pattern(
    span: Span,
    chunks: rowan_ast::AstChildren<rowan_ast::StringChunk>,
    mode: StringPatternMode,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    // Desugar chunks directly without converting to legacy AST
    let mut translated_chunks = Vec::new();

    for chunk in chunks {
        let chunk_expr = match chunk {
            rowan_ast::StringChunk::LiteralContent(content) => {
                if let Some(text) = content.value() {
                    let chunk_span = text_range_to_span(content.syntax().text_range());
                    // Process escapes for c-strings
                    let processed_text = if mode == StringPatternMode::CString {
                        use super::escape;
                        match escape::process_escapes(&text) {
                            Ok(processed) => processed,
                            Err(e) => {
                                return Err(CoreError::InvalidEmbedding(
                                    format!("invalid c-string escape: {}", e),
                                    desugarer.new_smid(chunk_span),
                                ));
                            }
                        }
                    } else {
                        text.to_string()
                    };
                    RcExpr::from(Expr::Literal(
                        desugarer.new_smid(chunk_span),
                        Primitive::Str(processed_text),
                    ))
                } else {
                    RcExpr::from(Expr::Literal(
                        desugarer.new_smid(span),
                        Primitive::Str("".to_string()),
                    ))
                }
            }
            rowan_ast::StringChunk::Interpolation(interp) => {
                let chunk_span = text_range_to_span(interp.syntax().text_range());

                // Extract target expression using the exact same approach as legacy AST
                let mut target_expr = if let Some(soup) = interp.soup() {
                    // Extract names from the soup (equivalent to Vec<Name> in legacy AST)
                    let elements: Vec<_> = soup.elements().collect();
                    let names: Vec<_> = elements
                        .iter()
                        .filter_map(|elem| match elem {
                            rowan_ast::Element::Name(name) => {
                                // Exclude dots - they're parsed as names but aren't actual identifiers
                                if name.syntax().text() == "." {
                                    None
                                } else {
                                    Some(name)
                                }
                            }
                            _ => None,
                        })
                        .collect();

                    // Apply the exact legacy algorithm for InterpolationTarget::Reference
                    let smid = desugarer.new_smid(chunk_span);
                    if names.is_empty() {
                        return Err(CoreError::InvalidStringInterpolation(smid));
                    } else if names.len() == 1 {
                        // Single name case: just desugar the name and varify it
                        let name = &names[0];
                        let name_text = name
                            .identifier()
                            .map(|id| id.value().to_string())
                            .unwrap_or_else(|| name.syntax().text().to_string());
                        let name_expr = core::name(smid, name_text);
                        desugarer.varify(name_expr)
                    } else {
                        // Multiple names case: build [name, dot, name, dot, name] soup
                        let mut v = Vec::new();
                        let mut items: Vec<_> = names.to_vec();

                        // Process from end to beginning, just like legacy AST
                        while items.len() > 1 {
                            let name = items.pop().unwrap();
                            let name_text = name
                                .identifier()
                                .map(|id| id.value().to_string())
                                .unwrap_or_else(|| name.syntax().text().to_string());
                            v.push(core::name(smid, name_text));
                            v.push(acore::dot());
                        }

                        // Add the final name (the first one in the original order)
                        if let Some(final_name) = items.pop() {
                            let final_name_text = final_name
                                .identifier()
                                .map(|id| id.value().to_string())
                                .unwrap_or_else(|| final_name.syntax().text().to_string());
                            let name_expr = core::name(smid, final_name_text);
                            v.push(desugarer.varify(name_expr));
                        }

                        // Reverse the entire vector, just like legacy AST
                        v.reverse();
                        core::soup(smid, v)
                    }
                } else if let Some(target_token) = interp.target() {
                    if let Some(target_text) = target_token.value() {
                        if target_text.is_empty() {
                            // Empty {} means anonymous positional parameter
                            let smid = desugarer.new_smid(chunk_span);
                            let fv = desugarer
                                .add_pending_string_anaphor(Anaphor::ExplicitAnonymous(smid));
                            core::var(smid, fv)
                        } else if let Ok(num) = target_text.parse::<i32>() {
                            // Numeric index like {0}, {1}, {2}
                            let smid = desugarer.new_smid(chunk_span);
                            let fv =
                                desugarer.add_pending_string_anaphor(numbered_anaphor(smid, num)?);
                            core::var(smid, fv)
                        } else if !target_text.is_empty()
                            && target_text.bytes().all(|b| b.is_ascii_digit())
                        {
                            // An index too large even for an `i32`
                            return Err(CoreError::AnaphorNumberOutOfRange(
                                desugarer.new_smid(chunk_span),
                                target_text.to_string(),
                            ));
                        } else {
                            // Variable reference like {name}
                            core::var(desugarer.new_smid(chunk_span), desugarer.var(&target_text))
                        }
                    } else {
                        // No value means anonymous positional parameter
                        let smid = desugarer.new_smid(chunk_span);
                        let fv =
                            desugarer.add_pending_string_anaphor(Anaphor::ExplicitAnonymous(smid));
                        core::var(smid, fv)
                    }
                } else {
                    // No target means anonymous positional parameter
                    let smid = desugarer.new_smid(chunk_span);
                    let fv = desugarer.add_pending_string_anaphor(Anaphor::ExplicitAnonymous(smid));
                    core::var(smid, fv)
                };

                // Apply format spec if present
                if let Some(format_spec) = interp.format_spec() {
                    if let Some(format) = format_spec.value() {
                        if !format.is_empty() {
                            if format.as_bytes()[0] as char == '%' {
                                target_expr =
                                    acore::app(rt::fmt(), vec![target_expr, acore::str(format)]);
                            } else {
                                let smid = desugarer.new_smid(chunk_span);
                                target_expr = acore::app(
                                    core::var(smid, desugarer.var(&format)),
                                    vec![target_expr],
                                );
                            }
                        }
                    }
                }

                // Apply default string conversion for interpolated expressions
                acore::app(rt::str(), vec![target_expr])
            }
            rowan_ast::StringChunk::EscapedOpen(_) => {
                // Escaped {{ becomes literal {
                let chunk_span = text_range_to_span(chunk.syntax().text_range());
                RcExpr::from(Expr::Literal(
                    desugarer.new_smid(chunk_span),
                    Primitive::Str("{".to_string()),
                ))
            }
            rowan_ast::StringChunk::EscapedClose(_) => {
                // Escaped }} becomes literal }
                let chunk_span = text_range_to_span(chunk.syntax().text_range());
                RcExpr::from(Expr::Literal(
                    desugarer.new_smid(chunk_span),
                    Primitive::Str("}".to_string()),
                ))
            }
        };
        translated_chunks.push(chunk_expr);
    }

    let smid = desugarer.new_smid(span);

    // Text alone, with `{{` or `}}` in it, is a string like any other. So
    // metadata, which is read before anything is evaluated, can hold it.
    let text: Option<String> = translated_chunks
        .iter()
        .map(|chunk| match &*chunk.inner {
            Expr::Literal(_, Primitive::Str(text)) => Some(text.as_str()),
            _ => None,
        })
        .collect();
    if let Some(text) = text {
        return Ok(core::str(smid, text));
    }

    // Create the final string expression using JOIN intrinsic
    let mut expr = core::app(
        smid,
        rt::join(),
        vec![core::list(smid, translated_chunks), acore::str("")],
    );

    // If there are any anaphora wrap into a lambda
    if desugarer.has_pending_string_anaphora() {
        use crate::core::anaphora;
        use crate::core::transform::succ;
        let binders = anaphora::to_binding_pattern(desugarer.pending_string_anaphora())?;
        desugarer.clear_pending_string_anaphora();
        expr = core::lam(expr.smid(), binders, succ::succ(&expr));
    }

    Ok(expr)
}

/// The names that the imports at or below `syntax` are imported under.
fn import_names(syntax: &SyntaxNode) -> Vec<String> {
    // An import that cannot be read is reported when the file is loaded.
    crate::syntax::import::scrape_imports(syntax)
        .unwrap_or_default()
        .into_iter()
        .filter_map(|import| import.name().clone())
        .collect()
}

/// The unquoted names at or below `syntax` that begin with `λ`, which 0.18
/// reserves for lambdas.
///
/// A name in a string (`"{λ}"`) is not among them: it cannot be quoted, and
/// stays as it is.
fn names_with_lambda(syntax: &SyntaxNode) -> Vec<ReservedName> {
    let mut names: Vec<ReservedName> = Vec::new();
    for token in syntax
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
    {
        if token.kind() != SyntaxKind::UNQUOTED_IDENTIFIER
            || !lex::is_reserved_for_lambda(token.text())
        {
            continue;
        }
        let takes_arguments = token.next_token().is_some_and(|next| {
            matches!(
                next.kind(),
                SyntaxKind::OPEN_PAREN_APPLY
                    | SyntaxKind::OPEN_SQUARE_APPLY
                    | SyntaxKind::OPEN_BRACE_APPLY
            )
        });
        match names.iter_mut().find(|known| known.name == token.text()) {
            Some(known) => known.takes_arguments |= takes_arguments,
            None => names.push(ReservedName {
                name: token.text().to_string(),
                span: text_range_to_span(token.text_range()),
                takes_arguments,
            }),
        }
    }
    names
}

/// Soup desugaring
impl Desugarable for rowan_ast::Soup {
    fn bound_names(&self) -> Vec<String> {
        import_names(self.syntax())
    }

    fn reserved_names(&self) -> Vec<ReservedName> {
        names_with_lambda(self.syntax())
    }

    fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        let span = text_range_to_span(self.syntax().text_range());
        let elements: Vec<Element> = self.elements().collect();

        // An empty element list means the soup contained only ERROR_STOWAWAYS
        // nodes (all were parse errors).  Return a sentinel so downstream
        // phases can continue rather than panicking on an empty soup.
        if elements.is_empty() {
            return Ok(RcExpr::from(Expr::ErrEliminated));
        }

        // If there's only one element, desugar it and apply variable resolution
        if elements.len() == 1 {
            let expr = elements[0].desugar(desugarer)?;
            // Apply varify to ensure Name expressions become Var expressions
            Ok(desugarer.varify(expr))
        } else {
            // Multiple elements - desugar as operator soup
            desugar_rowan_soup(span, elements, desugarer)
        }
    }
}

/// Ensure a bare `ExprAnaphor` is wrapped in an `Expr::Soup` so that the
/// cooker's `cook_soup` is called on it and can wrap a lambda around it.
///
/// When a single-element soup (e.g. `(_)` or bare `_`) is desugared, the
/// `Soup::desugar` fast-path returns the element directly without wrapping it
/// in an `Expr::Soup`. The cooker only calls `cook_soup` (where `fill_gaps`
/// and lambda-wrapping happen) when it encounters `Expr::Soup` nodes. A bare
/// `ExprAnaphor` outside a `Soup` hits `cook_expr_anaphor` instead, which
/// records the anaphor but never produces the wrapping lambda.
///
/// This helper is used when desugaring `ApplyTuple` args and list items so
/// that `map(_)` and `[_]` work correctly.
fn ensure_anaphor_in_soup(expr: RcExpr) -> RcExpr {
    if matches!(&*expr.inner, crate::core::expr::Expr::ExprAnaphor(_, _)) {
        let smid = expr.smid();
        RcExpr::from(crate::core::expr::Expr::Soup(smid, vec![expr], false))
    } else {
        expr
    }
}

/// Desugar operator soup - mirrors the logic from ast.rs
fn desugar_rowan_soup(
    span: Span,
    elements: Vec<Element>,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    desugar_rowan_soup_inner(span, elements, desugarer, false)
}

fn desugar_rowan_soup_bracket(
    span: Span,
    elements: Vec<Element>,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    desugar_rowan_soup_inner(span, elements, desugarer, true)
}

/// Whether an element is a block, in parentheses or not.
fn is_block(element: &Element) -> bool {
    match element {
        Element::Block(_) => true,
        Element::ParenExpr(paren) => paren
            .soup()
            .and_then(|soup| soup.unwrapped_singleton())
            .is_some_and(|only| matches!(only, Element::Block(_))),
        _ => false,
    }
}

fn desugar_rowan_soup_inner(
    span: Span,
    elements: Vec<Element>,
    desugarer: &mut Desugarer,
    bracket: bool,
) -> Result<RcExpr, CoreError> {
    // Define PendingLookup enum locally since we removed the legacy AST module
    #[derive(Debug, Clone, PartialEq)]
    enum PendingLookup {
        None,
        Static,
        Dynamic,
    }

    let mut soup: Vec<RcExpr> = Vec::with_capacity(elements.len() * 2);
    let mut lookup = PendingLookup::None;

    // The names of a block are in scope in what follows its dot, as in
    // `{ a: 1 }.(a + 1)`, so its bracket pairs are too: the pairs for the next
    // element, if it is such a one, and those to go back to after it.
    let mut pairs_after_dot = None;
    let mut outer_pairs = None;

    let mut idx = 0;
    while idx < elements.len() {
        if let Some(outer) = outer_pairs.take() {
            desugarer.leave_bracket_scope(outer);
        }
        if let Some(pairs) = pairs_after_dot.take() {
            outer_pairs = Some(desugarer.bracket_scope());
            desugarer.leave_bracket_scope(pairs);
        }

        // Check for BracketBlock — needs lookahead to consume the return expr
        if let Element::BracketBlock(ref bracket) = elements[idx] {
            let bracket_span = text_range_to_span(bracket.syntax().text_range());
            let smid = desugarer.new_smid(bracket_span);

            let pair_name = bracket.bracket_pair_name().ok_or_else(|| {
                CoreError::InvalidEmbedding(
                    "bracket block missing bracket pair name".to_string(),
                    smid,
                )
            })?;

            // Look up the monad spec first.
            let spec = desugarer
                .monad_spec(&pair_name)
                .cloned()
                .ok_or_else(|| CoreError::NoMonadSpec(pair_name.clone(), smid))?;

            // Check for an explicit `.expr` return expression following the block.
            // Collect all consecutive `.name` continuations so that
            // `⟦ r: cmd ⟧.r.field` desugars to
            // `bind(cmd, λ(r). return(r.field))`.
            let has_dot_return = idx + 3 <= elements.len() && {
                let dot_elem = &elements[idx + 1];
                dot_elem
                    .as_operator_identifier()
                    .map(|op| op.text() == ".")
                    .unwrap_or(false)
            };

            let bracket_decls: Vec<rowan_ast::Declaration> = bracket.declarations().collect();
            let mt = lookup_monad_type(&spec, Some(&pair_name), desugarer);

            let monadic_expr = if has_dot_return {
                // Explicit .expr — consume ONE return expression.
                // Further `.` operations are separate lookups
                // (left-associative).
                let ret_start = idx + 2;
                let ret_end = ret_start + 1;
                idx = ret_end;
                desugar_monadic_block(
                    smid,
                    bracket_decls,
                    &elements[ret_start..ret_end],
                    &spec,
                    mt.as_deref(),
                    desugarer,
                )?
            } else {
                // Implicit return — synthesise { k1: k1, k2: k2, … } from bind names.
                idx += 1;
                desugar_monadic_block_implicit(
                    smid,
                    bracket_decls,
                    &spec,
                    mt.as_deref(),
                    desugarer,
                )?
            };

            soup.push(monadic_expr);
            continue;
        }

        // Check for Block element with monadic metadata.
        //
        // When the monadic block is in generalised lookup position
        // (preceded by `.`), it is desugared with implicit return and
        // fed into the lookup handler — the LHS block's bindings are
        // visible inside the monadic block.
        //
        // When standalone (not preceded by `.`):
        // - If followed by `.expr`, desugar with explicit return
        // - Otherwise use implicit return if the namespace is registered
        if let Element::Block(ref block) = elements[idx] {
            if let Some(spec) = extract_block_monad_spec_from_raw(block, desugarer)? {
                let block_span = text_range_to_span(block.syntax().text_range());
                let smid = desugarer.new_smid(block_span);

                let ns_registered = if let super::desugarer::MonadSpec::Namespace(ref ns) = spec {
                    desugarer.monad_namespace_spec(ns).is_some()
                } else {
                    true
                };

                // In lookup position: desugar with implicit return
                // and fall through to the generalised lookup handler.
                if lookup != PendingLookup::None && ns_registered {
                    idx += 1;
                    let block_decls: Vec<rowan_ast::Declaration> = block.declarations().collect();
                    let mt = lookup_monad_type(&spec, None, desugarer);
                    let monadic_expr = desugar_monadic_block_implicit(
                        smid,
                        block_decls,
                        &spec,
                        mt.as_deref(),
                        desugarer,
                    )?;

                    // Feed into the generalised lookup handler
                    if lookup == PendingLookup::Dynamic {
                        soup.push(dynamise::dynamise(&monadic_expr));
                    } else if lookup == PendingLookup::Static {
                        soup.pop(); // remove dot
                        if let Some(dlet) = soup.pop() {
                            let rebodied = dlet.rebody(monadic_expr);
                            let fixed = match &*rebodied.inner {
                                Expr::Let(s, scope, LetType::DefaultBlockLet) => {
                                    RcExpr::from(Expr::Let(*s, scope.clone(), LetType::OtherLet))
                                }
                                _ => rebodied,
                            };
                            soup.push(fixed);
                        } else {
                            // UNREACHABLE in practice: PendingLookup::Static is
                            // set in the Expr::Operator arm only when
                            // `top.inner.is_default_let()` is true, so the
                            // soup is guaranteed to hold [..., block_let, dot].
                            // The first pop() removes the dot; the second pop()
                            // must find the block_let. This guard converts the
                            // former panic into a structured error in case a
                            // future code change breaks the invariant.
                            return Err(CoreError::InternalCompilerError(
                                smid,
                                "static monadic lookup: expected block let on soup stack"
                                    .to_string(),
                            ));
                        }
                    }
                    lookup = PendingLookup::None;
                    continue;
                }

                let has_dot_return = idx + 3 <= elements.len() && {
                    let dot_elem = &elements[idx + 1];
                    dot_elem
                        .as_operator_identifier()
                        .map(|op| op.text() == ".")
                        .unwrap_or(false)
                };

                let mt = lookup_monad_type(&spec, None, desugarer);

                if has_dot_return {
                    // Explicit .expr — consume ONE return expression.
                    //
                    // The return expression is the single element
                    // after the first dot.  Any further `.` operations
                    // are separate lookups on the monadic result
                    // (left-associative).
                    let ret_start = idx + 2;
                    let ret_end = ret_start + 1;
                    idx = ret_end;
                    let block_decls: Vec<rowan_ast::Declaration> = block.declarations().collect();
                    let monadic_expr = desugar_monadic_block(
                        smid,
                        block_decls,
                        &elements[ret_start..ret_end],
                        &spec,
                        mt.as_deref(),
                        desugarer,
                    )?;
                    soup.push(monadic_expr);
                    continue;
                } else if ns_registered {
                    // No .expr, standalone — use implicit return.
                    idx += 1;
                    let block_decls: Vec<rowan_ast::Declaration> = block.declarations().collect();
                    let monadic_expr = desugar_monadic_block_implicit(
                        smid,
                        block_decls,
                        &spec,
                        mt.as_deref(),
                        desugarer,
                    )?;
                    soup.push(monadic_expr);
                    continue;
                }
                // Namespace not registered — fall through to normal block desugaring.
            }
        }

        idx += 1;
        let expr = elements[idx - 1].desugar(desugarer)?;
        let top: Option<RcExpr> = soup.last().cloned();

        match &*expr.inner {
            // Insert explicit call ops
            Expr::ArgTuple(_, _) => {
                soup.push(RcExpr::from(ops::call()));
                soup.push(expr.clone());
            }
            // Initial name in lookup chains must become a var
            Expr::Name(s, ref n) => {
                if lookup == PendingLookup::Static {
                    // Simple lookup (.name) on a static block literal.
                    //
                    // Emit a Lookup node restricted to the block's
                    // own bindings.  Outer scope must NOT be
                    // consulted — `.name` is key lookup, not scope
                    // resolution.
                    soup.pop(); // remove dot
                    if let Some(dlet) = soup.pop() {
                        soup.push(core::lookup(*s, dlet, n, None));
                    } else {
                        // UNREACHABLE in practice: see comment on the monadic
                        // block branch above — the soup invariant guarantees
                        // [..., block_let, dot] when lookup == Static.
                        return Err(CoreError::InternalCompilerError(
                            *s,
                            "static name lookup: expected block let on soup stack".to_string(),
                        ));
                    }
                    lookup = PendingLookup::None;
                } else if lookup == PendingLookup::Dynamic {
                    // simple dynamic lookup
                    soup.push(expr.clone());
                    lookup = PendingLookup::None;
                } else {
                    soup.push(core::var(*s, desugarer.var(n)))
                }
            }
            Expr::Operator(s, _, _, ref body) => {
                // If we're propagating a dot, we must classify it first
                if body.inner.is_pseudodot() {
                    if idx >= 2 && is_block(&elements[idx - 2]) {
                        pairs_after_dot = Some(desugarer.last_block_brackets());
                    }
                    if soup.is_empty() {
                        soup.push(RcExpr::from(Expr::ExprAnaphor(
                            *s,
                            Anaphor::Implicit(*s, ImplicitAnaphorSide::Left),
                        )));
                        lookup = PendingLookup::Dynamic;
                    } else if top.unwrap().inner.is_default_let() {
                        lookup = PendingLookup::Static;
                    } else {
                        lookup = PendingLookup::Dynamic;
                    }
                }
                soup.push(expr.clone());
            }
            _ => {
                if lookup == PendingLookup::Dynamic {
                    soup.push(dynamise::dynamise(&expr));
                    lookup = PendingLookup::None;
                } else if lookup == PendingLookup::Static {
                    soup.pop();
                    if let Some(dlet) = soup.pop() {
                        let rebodied = dlet.rebody(expr.clone());
                        // Convert to OtherLet to prevent subsequent static lookups
                        let fixed_rebodied = match &*rebodied.inner {
                            Expr::Let(smid, scope, LetType::DefaultBlockLet) => {
                                RcExpr::from(Expr::Let(*smid, scope.clone(), LetType::OtherLet))
                            }
                            _ => rebodied,
                        };
                        soup.push(fixed_rebodied);
                    } else {
                        // UNREACHABLE in practice: see comment on the monadic
                        // block branch above — the soup invariant guarantees
                        // [..., block_let, dot] when lookup == Static.
                        return Err(CoreError::InternalCompilerError(
                            expr.smid(),
                            "static lookup: expected block let on soup stack".to_string(),
                        ));
                    }
                    lookup = PendingLookup::None;
                } else {
                    soup.push(expr.clone());
                }
            }
        }
    }

    if let Some(outer) = outer_pairs {
        desugarer.leave_bracket_scope(outer);
    }

    // Optimise away the soup wrapping in cases where it is definitely
    // not needed but leave vars for cooking phase (in case of sections).
    // For bracket content, always wrap so the cook phase produces a List.
    if soup.len() == 1 && !bracket {
        match &*soup.first().unwrap().inner {
            Expr::Var(_, _) => Ok(RcExpr::from(Expr::Soup(
                desugarer.new_smid(span),
                soup,
                bracket,
            ))),
            _ => Ok(soup.first().unwrap().clone()),
        }
    } else {
        Ok(RcExpr::from(Expr::Soup(
            desugarer.new_smid(span),
            soup,
            bracket,
        )))
    }
}

/// Get the span of a declaration's name identifier token, excluding
/// leading trivia.  This ensures the Smid position matches the token
/// position used by LSP inlay hint lookups.
fn name_identifier_span(decl: &rowan_ast::Declaration) -> Option<Span> {
    let head = decl.head()?;
    match head.classify_declaration() {
        rowan_ast::DeclarationKind::Property(id) => {
            Some(text_range_to_span(id.syntax().text_range()))
        }
        rowan_ast::DeclarationKind::Function(id, _) => {
            Some(text_range_to_span(id.syntax().text_range()))
        }
        _ => None,
    }
}

/// Operators of the inline assertion family (`lib/prelude.eu`,
/// "Assertions"), whose failures a test target's verdict reports.
const ASSERTION_OPERATORS: [&str; 6] = ["//=", "//=?", "//!", "//=!", "//=>", "//=?>"];

/// Whether a declaration's body carries test checks: a `RESULT`
/// identifier (the key `lib/test.eu` takes a target's verdict from) or
/// an inline assertion operator.
///
/// The tester uses this to report a target whose checks would never
/// gate because it is not auto-run. It is syntactic: checks reached
/// only through a reference to another declaration are not seen.
fn declaration_has_checks(decl: &rowan_ast::Declaration) -> bool {
    use crate::syntax::rowan::kind::SyntaxKind;
    decl.body().is_some_and(|body| {
        body.syntax()
            .descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .any(|t| match t.kind() {
                SyntaxKind::UNQUOTED_IDENTIFIER => t.text() == "RESULT",
                SyntaxKind::OPERATOR_IDENTIFIER => ASSERTION_OPERATORS.contains(&t.text()),
                _ => false,
            })
    })
}

/// Extract just the declaration name without desugaring body
fn extract_declaration_name(decl: &rowan_ast::Declaration) -> Result<String, CoreError> {
    if let Some(head) = decl.head() {
        let kind = head.classify_declaration();
        match kind {
            rowan_ast::DeclarationKind::Property(prop) => Ok(prop.value().to_string()),
            rowan_ast::DeclarationKind::Function(func, _) => Ok(func.value().to_string()),
            rowan_ast::DeclarationKind::Prefix(_, op, _) => Ok(op.text().to_string()),
            rowan_ast::DeclarationKind::Postfix(_, _, op) => Ok(op.text().to_string()),
            rowan_ast::DeclarationKind::Binary(_, _, op, _) => Ok(op.text().to_string()),
            rowan_ast::DeclarationKind::Nullary(_, op) => Ok(op.text().to_string()),
            rowan_ast::DeclarationKind::BracketPair(_, bracket_expr, _) => {
                bracket_expr.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket pair declaration has no bracket pair name".to_string(),
                        Smid::default(),
                    )
                })
            }
            rowan_ast::DeclarationKind::BracketBlockDef(_, bracket_expr) => {
                bracket_expr.bracket_pair_name().ok_or_else(|| {
                    CoreError::InvalidEmbedding(
                        "bracket block definition has no bracket pair name".to_string(),
                        Smid::default(),
                    )
                })
            }
            // One that takes a value apart is dealt with before this.
            rowan_ast::DeclarationKind::Destructure(_)
            | rowan_ast::DeclarationKind::MalformedHead(_) => Err(CoreError::InvalidEmbedding(
                "malformed declaration head".to_string(),
                Smid::default(),
            )),
        }
    } else {
        Err(CoreError::InvalidEmbedding(
            "missing declaration head".to_string(),
            Smid::default(),
        ))
    }
}

/// Where `elements` are, from the start of the first to the end of the last.
fn extent(elements: &[Element]) -> Option<rowan::TextRange> {
    let first = elements.first()?.syntax().text_range();
    let last = elements.last()?.syntax().text_range();
    Some(first.cover(last))
}

/// Where `key` is written in the metadata `soup`.
fn metadata_key_span(soup: &rowan_ast::Soup, key: &str) -> Option<Span> {
    let Some(Element::Block(block)) = soup.unwrapped_singleton() else {
        return None;
    };
    let decl = block
        .declarations()
        .find(|decl| declaration_key(decl).as_deref() == Some(key))?;
    name_identifier_span(&decl)
}

/// Where `key` is written in the metadata `soup`, or all of it if the key is
/// only implied, as `:main` implies `target`.
fn metadata_key_or_soup_span(soup: &rowan_ast::Soup, key: &str) -> Span {
    metadata_key_span(soup, key).unwrap_or_else(|| {
        let elements: Vec<Element> = soup.elements().collect();
        text_range_to_span(extent(&elements).unwrap_or(soup.syntax().text_range()))
    })
}

/// Record a warning for each mistake in one piece of metadata.
///
/// `metadata` is `written`, from `soup`, once its values have been read.
fn check_metadata(
    metadata: &RcExpr,
    written: &RcExpr,
    soup: &rowan_ast::Soup,
    site: MetadataSite,
    desugarer: &mut Desugarer,
) {
    let block = match soup.unwrapped_singleton() {
        Some(Element::Block(block)) => Some(block),
        _ => None,
    };
    let warnings = metadata_mistakes(metadata, written, site, |key, part| {
        let decl = block
            .as_ref()?
            .declarations()
            .find(|decl| declaration_key(decl).as_deref() == Some(key))?;
        let span = match part {
            MetadataPart::Key => name_identifier_span(&decl)?,
            MetadataPart::Value => {
                let elements: Vec<Element> = decl.body()?.soup()?.elements().collect();
                text_range_to_span(extent(&elements)?)
            }
        };
        Some(desugarer.new_smid(span))
    });
    desugarer.record_warnings(warnings);
}

/// Whether `element` is metadata by itself: a block, a string or a symbol.
fn is_metadata_element(element: &Element) -> bool {
    match element {
        Element::Lit(lit) => matches!(
            lit.value(),
            None | Some(
                rowan_ast::LiteralValue::Sym(_)
                    | rowan_ast::LiteralValue::Str(_)
                    | rowan_ast::LiteralValue::CStr(_)
                    | rowan_ast::LiteralValue::RawStr(_)
            )
        ),
        _ => matches!(
            element,
            Element::Block(_)
                | Element::StringPattern(_)
                | Element::CStringPattern(_)
                | Element::RawStringPattern(_)
        ),
    }
}

/// The head of a declaration, `size` or `f(…)`, that `elements` give with `=`
/// in place of `:`, and where the `=` is. The declaration's metadata, or that
/// of the file or block, may come first.
fn declaration_with_equals(elements: &[Element]) -> Option<(String, TextRange)> {
    let elements = match elements {
        [first, rest @ ..] if is_metadata_element(first) => rest,
        _ => elements,
    };
    let (name, params, equals) = match elements {
        [name, Element::ApplyTuple(_), equals, ..] => (name, "(…)", equals),
        [name, equals, ..] => (name, "", equals),
        _ => return None,
    };
    let name = name.as_normal_identifier()?;
    equals
        .as_operator_identifier()
        .filter(|op| op.text() == "=")?;
    Some((
        format!("{}{params}", name.value()),
        equals.syntax().text_range(),
    ))
}

/// Record a warning for an expression before the declarations of a file or
/// block that is not metadata in any form that `eu` reads: a block, a string
/// or a symbol.
///
/// It is no error. The grammar lets metadata be any expression, a catenation
/// among them, and `meta` shows its value. But most often it was meant as a
/// declaration (`count = 3`), a result (`[1, 2] map(inc)`) or a second block
/// of metadata, and then what was written is lost.
fn check_leading_expression(
    soup: &rowan_ast::Soup,
    place: &str,
    has_declarations: bool,
    desugarer: &mut Desugarer,
) {
    let elements = soup.unwrapped_elements();
    if elements.is_empty() || matches!(elements.as_slice(), [e] if is_metadata_element(e)) {
        return;
    }

    let Some(range) = extent(&elements) else {
        return;
    };

    // In parentheses, a comparison is meant as one.
    let as_written: Vec<Element> = soup.elements().collect();
    let all_blocks = elements.iter().all(|e| matches!(e, Element::Block(_)));
    let mut warning = if let Some((head, equals)) = declaration_with_equals(&as_written) {
        TypeWarning::new(format!(
            "'{head} = …' declares nothing: at the start of a {place} it is taken as metadata"
        ))
        .at(desugarer.new_smid(text_range_to_span(equals)))
        .with_note(comparison_not_declaration_note(&head))
    } else if all_blocks {
        TypeWarning::new(format!(
            "more than one block at the start of a {place}: eu reads none of them as metadata"
        ))
        .at(desugarer.new_smid(text_range_to_span(range)))
        .with_note(
            "blocks side by side are one expression; put all the keys in a single block, \
             such as '{ import: [\"a.eu\", \"b.eu\"] doc: \"…\" }'",
        )
    } else {
        TypeWarning::new(format!(
            "the expression at the start of this {place} is taken as metadata, not as content"
        ))
        .at(desugarer.new_smid(text_range_to_span(range)))
    };
    if !has_declarations {
        warning = warning.with_note(format!(
            "this {place} has no declarations, so its value is {{}}; \
             to give it content, name the value, as in 'result: …'"
        ));
    }
    desugarer.record_warnings([warning]);
}

/// The value of a declaration whose metadata has `embedding:`, read from its
/// body as it is written.
fn desugar_embedded_body(
    decl: &rowan_ast::Declaration,
    embedding: &str,
    span: Span,
    desugarer: &mut Desugarer,
) -> Result<RcExpr, CoreError> {
    if embedding != "core" {
        return Err(CoreError::UnknownEmbedding(embedding.to_string()));
    }
    match decl.body().map(|body| body.soup()) {
        Some(Some(soup)) => core_from_rowan_embedding(desugarer, &soup),
        missing => {
            let what = if missing.is_some() {
                "empty"
            } else {
                "missing"
            };
            Err(CoreError::InvalidEmbedding(
                format!("{what} declaration body in core embedding"),
                desugarer.new_smid(span),
            ))
        }
    }
}

/// Wrap the value of the declaration `name` in the calls that trace it.
///
///   entry-only  →  TRACE_ENTRY(name, arg_pairs, is_strict, body)
///   entry+exit  →  TRACE_ENTRY(name, arg_pairs, is_strict, TRACE_EXIT(name, body, is_strict))
///
/// TRACE_ENTRY fires first (it is the outer call) then returns its 4th arg.
/// For entry+exit mode the 4th arg is TRACE_EXIT(…), which fires when the
/// result is forced.  This guarantees entry is always logged before exit.
fn wrap_in_trace(
    mut expr: RcExpr,
    spec: &TraceSpec,
    smid: Smid,
    name: &str,
    args: &[String],
) -> RcExpr {
    let name_str = core::str(smid, name);

    // Build the arg-pairs list: ["arg1", arg1, "arg2", arg2, ...]
    let arg_pairs: Vec<RcExpr> = args
        .iter()
        .flat_map(|arg_name| [core::str(smid, arg_name), core::var(smid, arg_name.clone())])
        .collect();
    let arg_pairs_list = core::list(smid, arg_pairs);

    let is_strict = matches!(spec, TraceSpec::Strict | TraceSpec::StrictExit);
    let with_exit = matches!(spec, TraceSpec::Exit | TraceSpec::StrictExit);
    let strict_bool = core::bool_(smid, is_strict);

    // For entry+exit: wrap body in TRACE_EXIT first, then wrap in TRACE_ENTRY.
    if with_exit {
        expr = core::app(
            smid,
            core::bif(smid, "TRACE_EXIT"),
            vec![name_str.clone(), expr, strict_bool.clone()],
        );
    }

    // TRACE_ENTRY(name, arg_pairs, is_strict, body_or_exit_wrapped_body)
    core::app(
        smid,
        core::bif(smid, "TRACE_ENTRY"),
        vec![name_str, arg_pairs_list, strict_bool, expr],
    )
}

/// The metadata keys that say something about one value, or give one name, and
/// so cannot be shared by the names in a pattern.
static ONE_NAME_KEYS: [&MetadataKey; 4] = [&TARGET, &PRECEDENCE, &ASSOCIATES, &MONAD];

/// The metadata keys that describe the value that a pattern takes apart, and
/// not each of the names it binds.
static WHOLE_VALUE_KEYS: [&MetadataKey; 3] = [&TYPE, &TYPE_DEF, &RESULT_DEF];

/// Report metadata that cannot apply to a declaration with a pattern for its
/// head: a key for a single name, or a type alias to be called after the
/// declaration, which has no name of its own.
fn check_destructuring_metadata(
    entries: &BlockMap<RcExpr>,
    soup: &rowan_ast::Soup,
    desugarer: &mut Desugarer,
) -> Result<(), CoreError> {
    let is_own_name = |key: &MetadataKey| {
        [TYPE_DEF.name, RESULT_DEF.name].contains(&key.name)
            && key.get(entries).and_then(extract_bool) == Some(true)
    };
    let misplaced = ONE_NAME_KEYS
        .iter()
        .find(|key| key.get(entries).is_some())
        .or_else(|| WHOLE_VALUE_KEYS.iter().find(|key| is_own_name(key)));
    let Some(key) = misplaced else {
        return Ok(());
    };
    let smid = desugarer.new_smid(metadata_key_or_soup_span(soup, key.name));
    Err(CoreError::MetadataNeedsOneName(smid, key.name.to_string()))
}

/// Desugar a declaration whose head is a pattern: a hidden binding for the
/// value, so that it is evaluated once at most, and one for each name.
///
/// The metadata goes to every name, except for what describes the whole value.
fn desugar_destructuring(
    decl: &rowan_ast::Declaration,
    pattern: &Destructuring,
    desugarer: &mut Desugarer,
) -> Result<Vec<(String, RcExpr)>, CoreError> {
    let span = declaration_span_excluding_metadata(decl);

    // What is inside the value belongs to a declaration with no name: call it
    // by its pattern.
    let head = decl.head().map(|h| h.syntax().text().to_string());
    desugarer.push_pattern(head.unwrap_or_default().trim());

    let written = desugar_declaration_metadata(decl, desugarer)?;
    let mut metadata = written.as_ref().map(|m| normalise_metadata(m, Some("")));
    let spec: DesugarPhaseDeclarationMetadata = metadata
        .as_mut()
        .and_then(|m| m.read_metadata().ok())
        .unwrap_or_default();
    let soup = decl.meta().and_then(|meta| meta.soup());
    if let (Some(metadata), Some(written), Some(soup)) = (&metadata, &written, &soup) {
        check_metadata(
            metadata,
            written,
            soup,
            MetadataSite::Declaration,
            desugarer,
        );
        if let Expr::Block(_, entries) = &*metadata.inner {
            check_destructuring_metadata(entries, soup, desugarer)?;
        }
    }

    let outer_brackets = desugarer.bracket_scope();
    let imports = match spec.imports {
        Some(inputs) => {
            let import_smid = desugarer.new_smid(span);
            desugarer.translate_inner_imports(import_smid, inputs)?
        }
        None => Vec::new(),
    };
    let mut value = match &spec.embedding {
        Some(embedding) => desugar_embedded_body(decl, embedding, span, desugarer)?,
        None => desugar_declaration_body(decl, desugarer, &[], span)?.0,
    };
    desugarer.leave_bracket_scope(outer_brackets);
    let (for_value, for_names) = match &metadata {
        Some(m) => split_metadata(m, |key| WHOLE_VALUE_KEYS.iter().any(|k| k.name == key)),
        None => (None, None),
    };
    if let Some(m) = for_value {
        value = RcExpr::from(Expr::Meta(desugarer.new_smid(span), value, m));
    }
    value = imports
        .iter()
        .rfold(value, |acc, import| import.rebody(acc));
    desugarer.pop_pattern();

    let mut bindings = vec![(pattern.value.clone(), value)];
    for (name, mut expr) in pattern.bindings(desugarer) {
        if !is_hidden_name(&name) {
            desugarer.push(&name);
            if let (Some(doc), true) = (&spec.doc, desugarer.in_base_file()) {
                desugarer.record_doc(doc.clone(), &name, vec![]);
            }
            if let Some(deprecated) = &spec.deprecated {
                desugarer.record_deprecation(&name, deprecated.clone());
            }
            if let Some(blame) = spec.blame {
                desugarer.record_blame(&name, blame);
            }
            let smid = written_smid(&expr);
            if let Some(trace) = &spec.trace {
                expr = wrap_in_trace(expr, trace, smid, &name, &[]);
            }
            if let Some(m) = &for_names {
                expr = RcExpr::from(Expr::Meta(smid, expr, m.clone()));
            }
            desugarer.pop();
        }
        bindings.push((name, expr));
    }
    Ok(bindings)
}

/// Divide metadata in two: the entries that `is_for_value` picks, and the rest
/// of what a program can see. Metadata that is not a block is all in the rest.
fn split_metadata(
    metadata: &RcExpr,
    is_for_value: impl Fn(&str) -> bool,
) -> (Option<RcExpr>, Option<RcExpr>) {
    let kept = strip_desugar_phase_metadata(metadata, MetadataSite::Declaration);
    match &*kept.inner {
        Expr::ErrEliminated => (None, None),
        Expr::Block(smid, entries) => {
            let part = |wanted: bool| {
                let part: BlockMap<RcExpr> = entries
                    .iter()
                    .filter(|(key, _)| is_for_value(key) == wanted)
                    .map(|(key, value)| (key.clone(), value.clone()))
                    .collect();
                (!part.is_empty()).then(|| RcExpr::from(Expr::Block(*smid, part)))
            };
            (part(true), part(false))
        }
        _ => (None, Some(kept)),
    }
}

/// Convert Rowan declaration to binding for let expression
fn rowan_declaration_to_binding(
    decl: &rowan_ast::Declaration,
    desugarer: &mut Desugarer,
) -> Result<(String, RcExpr), CoreError> {
    // Extract declaration name first and push to stack before body desugaring
    let name = extract_declaration_name(decl)?;

    // Register monad namespace BEFORE desugaring body so that subsequent
    // monadic blocks in the same file can find the spec.  Only register at
    // the top level (stack empty before push) to avoid spurious registrations
    // from nested declarations.
    if desugarer.is_top_level() {
        if let Some(monad_type) = extract_monad_meta(decl) {
            let spec = super::desugarer::MonadSpec::Namespace(name.clone());
            desugarer.register_monad_namespace(name.clone(), spec);
            if let Some(type_str) = monad_type {
                desugarer.register_monad_type(name.clone(), type_str);
            }
        }
    }

    desugarer.push(&name);

    // Process metadata for desugar-phase information
    let (core_meta, metadata) = match desugar_declaration_metadata(decl, desugarer)? {
        Some(m) => {
            let mut core_meta = normalise_metadata(&m, Some(&name));
            let metadata: DesugarPhaseDeclarationMetadata =
                core_meta.read_metadata().unwrap_or_default();
            if let Some(soup) = decl.meta().and_then(|meta| meta.soup()) {
                check_metadata(&core_meta, &m, &soup, MetadataSite::Declaration, desugarer);
            }
            (Some(core_meta), metadata)
        }
        None => {
            let metadata = DesugarPhaseDeclarationMetadata::default();
            (None, metadata)
        }
    };

    // Handle imports before the body, which can use the bracket pairs in them
    let outer_brackets = desugarer.bracket_scope();
    let imports = match metadata.imports {
        Some(inputs) => {
            let span = declaration_span_excluding_metadata(decl);
            let import_smid = desugarer.new_smid(span);
            desugarer.translate_inner_imports(import_smid, inputs)?
        }
        None => Vec::new(),
    };
    let components = extract_rowan_declaration_components(decl, desugarer)?;
    desugarer.leave_bracket_scope(outer_brackets);

    // Handle documentation if in base file
    if let Some(doc) = &metadata.doc {
        if desugarer.in_base_file() {
            desugarer.record_doc(doc.clone(), &components.name, components.args.clone());
        }
    }

    // Handle deprecation metadata
    if let Some(spec) = metadata.deprecated {
        desugarer.record_deprecation(&components.name, spec);
    }

    // Handle blame classification (eu-1tkk.7.11) — recorded via the
    // desugarer's side channel, not wired into codegen. See
    // `Desugarer::record_blame`'s doc comment for why: `blame` is
    // consumed at Phase 2 trace-classification time, not compile time.
    if let Some(spec) = metadata.blame {
        desugarer.record_blame(&components.name, spec);
    }

    // Handle target metadata
    if let Some(target) = &metadata.target {
        if desugarer.in_value_taken_apart() {
            let soup = decl.meta().and_then(|meta| meta.soup());
            let span = soup.map_or(components.span, |soup| {
                metadata_key_or_soup_span(&soup, TARGET.name)
            });
            return Err(CoreError::TargetOutOfReach(desugarer.new_smid(span)));
        }
        desugarer.record_target(
            target.to_string(),
            metadata.doc.unwrap_or_default(),
            metadata.format,
            metadata.validations.unwrap_or_default(),
            declaration_has_checks(decl),
            metadata.requires_io,
        );
    }

    // Register monad spec from BracketBlockDef body (new-style: ⟦{}⟧: { :monad bind: f return: r })
    // The body is a block with :monad block metadata and bind/return declarations.
    if let Some(head) = decl.head() {
        if matches!(
            head.classify_declaration(),
            rowan_ast::DeclarationKind::BracketBlockDef(_, _)
        ) {
            let spec_smid = desugarer.new_smid(components.span);
            let spec =
                extract_monad_spec_from_body(&components.body, spec_smid, Some(&components.name))?;
            // The wrapper type is in the metadata of the declaration.
            let wrapper = extract_monad_meta(decl).flatten();
            let pair = spec.map_or(BracketPair::Function, |spec| BracketPair::Monad {
                spec,
                wrapper,
            });
            desugarer.declare_bracket_pair(components.name.clone(), pair);
        }
    }

    // Note: argument names were already resolved during body desugaring
    // We need to get the original FreeVars that were used, not create new ones

    // Desugar the body expression
    let mut expr = match &metadata.embedding {
        Some(embedding) => desugar_embedded_body(decl, embedding, components.span, desugarer)?,
        // Body is already desugared and variable resolution was done during soup processing
        None => components.body,
    };

    // Wrap body in trace calls if trace metadata was specified.
    //
    // The wrapping happens BEFORE lambda creation so that the
    // `__TRACE_ENTRY` call sits inside the lambda body and has access
    // to the argument values via the free variable references that will
    // be bound when the lambda closes over them.
    if let Some(ref trace_spec) = metadata.trace {
        let smid = desugarer.new_smid(components.span);
        expr = wrap_in_trace(expr, trace_spec, smid, &components.name, &components.args);
    }

    // Wrap in lambda if there are arguments
    if !components.args.is_empty() {
        expr = core::lam(
            desugarer.new_annotated_smid(components.span, &components.name),
            components.arg_vars,
            expr.clone(),
        );
    }

    // Wrap in operator if this is an operator declaration
    if components.is_operator {
        expr = RcExpr::from(Expr::Operator(
            desugarer.new_smid(components.span),
            components
                .fixity
                .or(metadata.fixity)
                .unwrap_or(Fixity::InfixLeft),
            metadata
                .precedence
                .unwrap_or(crate::core::metadata::DEFAULT_PRECEDENCE),
            expr.clone(),
        ));
    }

    // Attach metadata if present
    if let Some(m) = core_meta {
        let stripped_meta = strip_desugar_phase_metadata(&m, MetadataSite::Declaration);
        if !matches!(&*stripped_meta.inner, Expr::ErrEliminated) {
            expr = RcExpr::from(Expr::Meta(
                desugarer.new_smid(components.span),
                expr,
                stripped_meta,
            ));
        }
    }

    // Get the declared variable from environment
    let declared_var = desugarer
        .env()
        .get(&components.name)
        .expect("declaration var should have been prepared in block")
        .clone();

    // Embed in imports if required
    expr = imports.iter().rfold(expr, |acc, import| import.rebody(acc));

    let ret = (declared_var, expr);

    // Note: Don't pop the environment here - it's shared across all declarations
    // The caller (Unit or Block) will pop it after processing all declarations
    desugarer.pop();
    Ok(ret)
}

/// The key a block or unit declaration binds: its property or function
/// name, its operator symbol or its bracket pair name.  `None` for a
/// declaration with a malformed head or no head, and for one that takes a
/// value apart, which can bind any number of names (see [`declared_names`]).
fn declaration_key(decl: &rowan_ast::Declaration) -> Option<String> {
    let head = decl.head()?;
    match head.classify_declaration() {
        rowan_ast::DeclarationKind::Property(prop) => Some(prop.value().to_string()),
        rowan_ast::DeclarationKind::Function(func, _) => Some(func.value().to_string()),
        rowan_ast::DeclarationKind::Prefix(_, op, _) => Some(op.text().to_string()),
        rowan_ast::DeclarationKind::Postfix(_, _, op) => Some(op.text().to_string()),
        rowan_ast::DeclarationKind::Binary(_, _, op, _) => Some(op.text().to_string()),
        rowan_ast::DeclarationKind::Nullary(_, op) => Some(op.text().to_string()),
        rowan_ast::DeclarationKind::BracketPair(_, bracket_expr, _) => {
            bracket_expr.bracket_pair_name()
        }
        rowan_ast::DeclarationKind::BracketBlockDef(_, bracket_expr) => {
            bracket_expr.bracket_pair_name()
        }
        rowan_ast::DeclarationKind::Destructure(_)
        | rowan_ast::DeclarationKind::MalformedHead(_) => None,
    }
}

/// The names that a declaration binds, and where each is written: its key,
/// or, if it takes a value apart, every name in the pattern.
fn declared_names(decl: &rowan_ast::Declaration) -> Vec<(String, TextRange)> {
    match decl.head().map(|head| head.classify_declaration()) {
        Some(rowan_ast::DeclarationKind::Destructure(pattern)) => {
            rowan_ast::pattern_names(pattern.syntax())
                .map(|name| (name.value().to_string(), name.syntax().text_range()))
                .collect()
        }
        _ => declaration_key(decl)
            .map(|key| (key, head_range(decl)))
            .into_iter()
            .collect(),
    }
}

/// The range of a declaration's head, or of the whole if it has none.
fn head_range(decl: &rowan_ast::Declaration) -> TextRange {
    decl.head()
        .map(|h| h.syntax().text_range())
        .unwrap_or_else(|| decl.syntax().text_range())
}

/// Check that no name is there twice. `names` are in source order.
///
/// This has to be done here, while both are still in the syntax: later there
/// is one name in a scope or a block, and the other is out of reach.
fn check_distinct(
    names: impl IntoIterator<Item = (String, TextRange)>,
    place: RepeatedIn,
    desugarer: &mut Desugarer,
) -> Result<(), CoreError> {
    let mut seen: HashMap<String, TextRange> = HashMap::new();
    for (name, range) in names {
        if let Some(first) = seen.get(&name) {
            let first = desugarer.new_smid(text_range_to_span(*first));
            let smid = desugarer.new_smid(text_range_to_span(range));
            return Err(CoreError::RepeatedName(smid, first, name, place));
        }
        seen.insert(name, range);
    }
    Ok(())
}

/// The keys of one block or file, checked to be declared once each.
///
/// A key that a merge (`<<`) overrides is in another block, and is no repeat.
fn distinct_keys(
    declarations: impl Iterator<Item = rowan_ast::Declaration>,
    desugarer: &mut Desugarer,
) -> Result<Vec<String>, CoreError> {
    let names: Vec<_> = declarations.flat_map(|d| declared_names(&d)).collect();
    let keys = names.iter().map(|(name, _)| name.clone()).collect();
    check_distinct(names, RepeatedIn::Block, desugarer)?;
    Ok(keys)
}

/// Bring the bracket pairs that `declarations` declare into scope, in all of
/// the block or file.
fn declare_bracket_pairs(
    declarations: impl Iterator<Item = rowan_ast::Declaration>,
    desugarer: &mut Desugarer,
) {
    for decl in declarations {
        let Some(head) = decl.head() else {
            continue;
        };
        match head.classify_declaration() {
            rowan_ast::DeclarationKind::BracketPair(_, pair, _) => {
                if let Some(name) = pair.bracket_pair_name() {
                    desugarer.declare_bracket_pair(name, BracketPair::Function);
                }
            }
            // Its monad is read when its turn comes. Until then, its functions
            // can be had by the name of the block that holds them.
            rowan_ast::DeclarationKind::BracketBlockDef(_, pair) => {
                if let Some(name) = pair.bracket_pair_name() {
                    let pair = match bracket_monad_namespace(&decl, &name) {
                        Some(namespace) => BracketPair::Monad {
                            spec: MonadSpec::Namespace(namespace),
                            wrapper: extract_monad_meta(&decl).flatten(),
                        },
                        None => BracketPair::Function,
                    };
                    desugarer.declare_bracket_pair(name, pair);
                }
            }
            _ => {}
        }
    }
}

/// Desugar the declarations of one block or file to the bindings of a `let`.
/// Those that are not keys have hidden names (see [`is_hidden_name`]).
fn desugar_declarations(
    declarations: impl Iterator<Item = rowan_ast::Declaration> + Clone,
    desugarer: &mut Desugarer,
) -> Result<Vec<(String, RcExpr)>, CoreError> {
    declare_bracket_pairs(declarations.clone(), desugarer);
    let mut hidden = hidden_names();
    let mut bindings = Vec::new();
    for decl in declarations {
        match Destructuring::of(&decl, &mut hidden, desugarer)? {
            Some(pattern) => bindings.extend(desugar_destructuring(&decl, &pattern, desugarer)?),
            None => bindings.push(rowan_declaration_to_binding(&decl, desugarer)?),
        }
    }
    Ok(bindings)
}

/// The content of a block or file with these bindings: each key, and a
/// reference to the binding for it.
///
/// Internal bindings (export: :internal) are left out, so that they are
/// invisible to importers and to rendered output (M2), as are hidden ones.
/// They remain in the let scope so that sibling bindings can still use them.
fn block_content(bindings: &[(String, RcExpr)]) -> BlockMap<RcExpr> {
    bindings
        .iter()
        .filter(|(name, expr)| !is_hidden_name(name) && !has_internal_export(expr))
        .map(|(name, expr)| (name.clone(), core::var(written_smid(expr), name.clone())))
        .collect()
}

/// Check that each parameter in `patterns`, which have been read as parameter
/// patterns, has a name of its own. `_` is no name, and can be repeated.
fn check_distinct_parameters(
    patterns: impl IntoIterator<Item = SyntaxNode>,
    desugarer: &mut Desugarer,
) -> Result<(), CoreError> {
    let names: Vec<_> = patterns
        .into_iter()
        .flat_map(|pattern| rowan_ast::pattern_names(&pattern).collect::<Vec<_>>())
        .map(|name| (name.value().to_string(), name.syntax().text_range()))
        .collect();
    check_distinct(names, RepeatedIn::Parameters, desugarer)
}

/// Check the declarations of a monadic block. Each is a step whose result has
/// the name for the steps after it, so it can have no parameters, and a name
/// used twice would hide the first result. `_` is for a result not wanted.
///
/// Returns the names that they bind, in order.
fn check_monadic_declarations(
    decls: &[rowan_ast::Declaration],
    desugarer: &mut Desugarer,
) -> Result<Vec<String>, CoreError> {
    let mut names = vec![];
    for decl in decls {
        if let Some(name) = declaration_key(decl) {
            let kind = decl.head().map(|head| head.classify_declaration());
            if !matches!(kind, Some(rowan_ast::DeclarationKind::Property(_))) {
                let smid = desugarer.new_smid(text_range_to_span(head_range(decl)));
                return Err(CoreError::FunctionInMonadicBlock(smid, name));
            }
        }
        names.extend(declared_names(decl));
    }
    names.retain(|(name, _)| name != "_");
    let in_order = names.iter().map(|(name, _)| name.clone()).collect();
    check_distinct(names, RepeatedIn::MonadicBlock, desugarer)?;
    Ok(in_order)
}

/// Block desugaring - proper implementation following legacy architecture
impl Desugarable for rowan_ast::Block {
    fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        let span = text_range_to_span(self.syntax().text_range());

        // Transform metadata for attachment later
        let leading = self.meta().and_then(|meta| meta.soup());
        let written = leading
            .as_ref()
            .map(|soup| soup.desugar(desugarer))
            .transpose()?;
        let mut metadata = written.as_ref().map(|m| normalise_metadata(m, None));

        // Extract block metadata for desugar-phase processing
        let block_meta: DesugarPhaseBlockMetadata = match metadata {
            Some(ref mut concrete_meta) => concrete_meta.read_metadata().unwrap_or_default(),
            None => DesugarPhaseBlockMetadata::default(),
        };
        if let (Some(soup), Some(written), Some(metadata)) = (&leading, &written, &metadata) {
            check_metadata(metadata, written, soup, MetadataSite::Block, desugarer);
            let has_declarations = self.declarations().next().is_some();
            check_leading_expression(soup, "block", has_declarations, desugarer);
        }

        let outer_brackets = desugarer.bracket_scope();

        // Handle imports
        let imports = match (block_meta.imports, metadata.as_ref()) {
            (Some(inputs), Some(meta)) => desugarer.translate_inner_imports(meta.smid(), inputs)?,
            _ => Vec::new(),
        };

        // Collect declaration names for environment
        let keys = distinct_keys(self.declarations(), desugarer)?;

        desugarer.env_mut().push_keys(keys);

        // Convert declarations to bindings
        let bindings = desugar_declarations(self.declarations(), desugarer)?;

        // Create block body mapping names to variables.
        let body_elements = block_content(&bindings);

        // Create body - check for parse-embed override
        let body = if let Some(embed_key) = block_meta.parse_embed {
            let fv_opt = desugarer.env().get(&embed_key).cloned();
            match fv_opt {
                Some(fv) => core::var(desugarer.new_smid(span), fv),
                None => {
                    let meta_smid = metadata.as_ref().map(|m| m.smid()).unwrap_or_default();
                    RcExpr::from(Expr::ErrUnresolved(meta_smid, embed_key))
                }
            }
        } else {
            RcExpr::from(Expr::Block(desugarer.new_smid(span), body_elements))
        };

        // Create let expression with bindings
        let mut expr = RcExpr::from(Expr::Let(
            desugarer.new_smid(span),
            close_let_scope(bindings, body),
            LetType::DefaultBlockLet,
        ));

        // Attach metadata if present
        if let Some(m) = metadata {
            let stripped_meta = strip_desugar_phase_metadata(&m, MetadataSite::Block);
            if !matches!(&*stripped_meta.inner, Expr::ErrEliminated) {
                expr = RcExpr::from(Expr::Meta(desugarer.new_smid(span), expr, stripped_meta));
            }
        }

        // Embed in imports if required
        expr = imports.iter().rfold(expr, |acc, import| import.rebody(acc));

        desugarer.env_mut().pop();
        desugarer.end_block_brackets(outer_brackets);
        Ok(expr)
    }
}

/// Return true if the raw metadata soup of a `Unit` begins with a block-like
/// element (`Block`, `BracketBlock`, or `ParenExpr`).
///
/// Used to distinguish genuine bare-expression evaluands such as
/// `{ :io r: cmd }.(r.stdout)` (first element: Block) from erroneous
/// assignment-style declarations like `result = 42` (first element: Name).
fn unit_meta_starts_with_block(unit: &rowan_ast::Unit) -> bool {
    unit.meta()
        .and_then(|m| m.soup())
        .and_then(|s| s.elements().next())
        .map(|e| {
            matches!(
                e,
                rowan_ast::Element::Block(_)
                    | rowan_ast::Element::BracketBlock(_)
                    | rowan_ast::Element::ParenExpr(_)
            )
        })
        .unwrap_or(false)
}

/// Unit desugaring - proper implementation following legacy architecture
impl Desugarable for rowan_ast::Unit {
    fn bound_names(&self) -> Vec<String> {
        let mut names = import_names(self.syntax());
        names.extend(
            self.declarations()
                .flat_map(|d| declared_names(&d))
                .map(|(name, _)| name),
        );
        names
    }

    fn reserved_names(&self) -> Vec<ReservedName> {
        names_with_lambda(self.syntax())
    }

    fn desugar(&self, desugarer: &mut Desugarer) -> Result<RcExpr, CoreError> {
        let span = text_range_to_span(self.syntax().text_range());

        // Transform metadata for attachment later
        let leading = self.meta().and_then(|meta| meta.soup());
        let written = leading
            .as_ref()
            .map(|soup| soup.desugar(desugarer))
            .transpose()?;
        let mut metadata = written.as_ref().map(|m| normalise_metadata(m, None));

        // Extract unit metadata for desugar-phase processing
        let unit_meta: DesugarPhaseBlockMetadata = match metadata {
            Some(ref mut concrete_meta) => concrete_meta.read_metadata().unwrap_or_default(),
            None => DesugarPhaseBlockMetadata::default(),
        };
        if let (Some(soup), Some(written), Some(metadata)) = (&leading, &written, &metadata) {
            check_metadata(metadata, written, soup, MetadataSite::Unit, desugarer);
        }

        // Check version constraint
        if let Some(ref constraint_str) = unit_meta.requires {
            let smid = metadata.as_ref().map_or(Smid::default(), |m| m.smid());
            let req = semver::VersionReq::parse(constraint_str).map_err(|e| {
                CoreError::InvalidVersionConstraint(smid, constraint_str.clone(), e.to_string())
            })?;
            let version_str = env!("CARGO_PKG_VERSION");
            let version = semver::Version::parse(version_str).expect("valid CARGO_PKG_VERSION");
            if !req.matches(&version) {
                return Err(CoreError::VersionRequirementFailed(
                    smid,
                    version.to_string(),
                    constraint_str.clone(),
                ));
            }
        }

        // Handle imports
        let imports = match (unit_meta.imports, metadata.as_ref()) {
            (Some(inputs), Some(meta)) => desugarer.translate_unit_imports(meta.smid(), inputs)?,
            _ => Vec::new(),
        };

        // Collect declaration names for environment
        let keys = distinct_keys(self.declarations(), desugarer)?;

        desugarer.bind_unit_names(keys.iter().cloned());
        desugarer.env_mut().push_keys(keys);

        // Convert declarations to bindings
        let bindings = desugar_declarations(self.declarations(), desugarer)?;
        desugarer.note_unit_bindings(&bindings);

        // Create unit body mapping names to variables.
        let body_elements = block_content(&bindings);

        // Remember whether there are any declarations before body_elements is moved.
        let has_no_declarations = body_elements.is_empty();
        // With nothing beside it, `{ … }.(…)` is what the file evaluates to.
        let may_be_evaluand = has_no_declarations && unit_meta_starts_with_block(self);
        if let (Some(soup), false) = (&leading, may_be_evaluand) {
            let has_declarations = self.declarations().next().is_some();
            check_leading_expression(soup, "file", has_declarations, desugarer);
        }

        // Create body - check for parse-embed override
        let body = if let Some(embed_key) = unit_meta.parse_embed {
            let fv_opt = desugarer.env().get(&embed_key).cloned();
            match fv_opt {
                Some(fv) => core::var(desugarer.new_smid(span), fv),
                None => {
                    let meta_smid = metadata.as_ref().map(|m| m.smid()).unwrap_or_default();
                    RcExpr::from(Expr::ErrUnresolved(meta_smid, embed_key))
                }
            }
        } else {
            RcExpr::from(Expr::Block(desugarer.new_smid(span), body_elements))
        };

        // Create let expression with bindings
        let mut expr = RcExpr::from(Expr::Let(
            desugarer.new_smid(span),
            close_let_scope(bindings, body),
            LetType::DefaultBlockLet,
        ));

        // Attach metadata if present.
        //
        // Special case: when a file contains only a bare block-dot expression
        // (no declarations) and the raw metadata soup starts with a block-like
        // element, use that expression directly as the unit body.  This allows
        // single-expression files such as
        //
        //   { :io result: io.shell("echo hello") }.(result.stdout)
        //
        // to behave like an `-e` evaluand.  The raw-element check restricts
        // this path to soups that start with `{`, `[`, or `(`, excluding
        // assignment-style mistakes like `result = 42` whose first element is
        // a name.
        if let Some(m) = metadata {
            let stripped_meta = strip_desugar_phase_metadata(&m, MetadataSite::Unit);
            if !matches!(&*stripped_meta.inner, Expr::ErrEliminated) {
                let is_bare_expression =
                    may_be_evaluand && !matches!(&*stripped_meta.inner, Expr::Block(_, _));
                if is_bare_expression {
                    expr = RcExpr::from(Expr::Let(
                        desugarer.new_smid(span),
                        close_let_scope(vec![], stripped_meta),
                        LetType::DefaultBlockLet,
                    ));
                } else {
                    expr = RcExpr::from(Expr::Meta(desugarer.new_smid(span), expr, stripped_meta));
                }
            }
        }

        // Embed in imports if required
        expr = imports.iter().rfold(expr, |acc, import| import.rebody(acc));

        desugarer.env_mut().pop();
        Ok(expr)
    }
}
