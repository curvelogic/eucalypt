//! Errors encountered during desugaring to and processing core
use crate::common::depth::MAX_EXPRESSION_DEPTH;
use crate::common::sourcemap::SourceMap;
use crate::common::sourcemap::{HasSmid, Smid};
use crate::core::anaphora::MAX_ANAPHOR_NUMBER;
use crate::syntax::input::Input;
use codespan_reporting::diagnostic::{Diagnostic, Label};
use std::fmt;
use thiserror::Error;

#[derive(Eq, PartialEq, Debug, Clone, Error)]
pub enum CoreError {
    #[error("invalid metadata")]
    InvalidMetadataDesugarPhase(Smid),
    #[error("unknown embedding: {0}")]
    UnknownEmbedding(String),
    #[error("invalid embedding - {0}")]
    InvalidEmbedding(String, Smid),
    #[error("no parsed AST found for input {0}")]
    NoParsedAstFor(Box<Input>),
    #[error("'{1}' is imported as a stream more than once")]
    StreamImportedAgain(Smid, String),
    /// Operators and brackets build a tree higher than
    /// [`MAX_EXPRESSION_DEPTH`].
    #[error("expression nested too deeply: more than {MAX_EXPRESSION_DEPTH} levels")]
    NestedTooDeeply(Smid),
    #[error("too few operands available for operator")]
    TooFewOperands(Smid),
    /// Anaphora of different kinds ('_', '_0', sections) were mixed in one expression.
    ///
    /// The three anaphora kinds are:
    /// - *Numberless*: `_` — one anonymous parameter per use
    /// - *Numbered*: `_0`, `_1`, `_2`, … — creates explicitly-indexed parameters
    /// - *Section*: `(+ 1)`, `(< 5)` — creates an operator section
    #[error(
        "mixed anaphora: cannot use '_', '_0'/'_N', and section expressions in the same expression"
    )]
    MixedAnaphora(Smid),
    /// A numbered anaphor whose number is no parameter's: `_300`. The
    /// string is the number as written.
    #[error("anaphor number {1} is out of range: the highest is {MAX_ANAPHOR_NUMBER}")]
    AnaphorNumberOutOfRange(Smid, String),
    #[error("found temporary pseudo-operators remaining in evaluand")]
    UneliminatedPseudoOperators,
    #[error("found operator soup within unresolved precedence")]
    UneliminatedSoup(Smid),
    #[error("found eliminated code markers remaining in evaluand")]
    UnprunedEliminations,
    #[error("unresolved variable: {1}")]
    UnresolvedVariable(Smid, String),
    #[error("variable redeclared: {1}")]
    RedeclaredVariable(Smid, String),
    /// A name declared a second time in one block, parameter list or monadic
    /// block: the later one, the first one and the name.
    #[error("{3} '{2}'")]
    RepeatedName(Smid, Smid, String, RepeatedIn),
    /// Each declaration in a monadic block is a step, not a definition.
    #[error("'{1}' has parameters, but a monadic block holds only 'name: action' steps")]
    FunctionInMonadicBlock(Smid, String),
    /// A metadata key for a single name, on a declaration that takes a value
    /// apart (`{x y}: e`).
    #[error("'{1}' metadata cannot apply to a declaration that takes a value apart")]
    MetadataNeedsOneName(Smid, String),
    /// A target inside a value that a declaration takes apart, where no name
    /// leads to it.
    #[error("a target cannot be inside a value that its declaration takes apart")]
    TargetOutOfReach(Smid),
    /// `{ :monad … }` before a block, without a namespace or a bind and a
    /// return that are plain names.
    #[error("no monad is named here: 'bind' and 'return' must each be a single name")]
    MonadNotNamed(Smid),
    /// A block with a block anaphor of its own in another with its own: the
    /// inner anaphor and one of the outer block's.
    #[error("a block with its own '•' cannot be inside another block with its own")]
    NestedBlockAnaphora(Smid, Smid),
    #[error("empty merge")]
    EmptyMerge(),
    #[error("merge base was not valid for merge")]
    InvalidMergeBase(),
    #[error("target '{0}' not found\n  help: use 'eu list-targets' to see available targets")]
    TargetNotFound(String),
    #[error("target {0} could not be referenced")]
    BadTarget(String),
    #[error("block-style content inside non-monad bracket pair '{0}' — this bracket accepts expressions, not declarations")]
    NoMonadSpec(String, Smid),
    /// Expression content (no colons) was used inside a monad bracket pair that
    /// requires declarations.  The colon heuristic parsed it as a soup bracket,
    /// but the bracket is registered as a monad.
    #[error("expression content inside monad bracket '{0}' — this bracket requires declarations ('name: value' bindings)")]
    SoupContentInMonadBracket(String, Smid),
    #[error("monadic block must contain at least one declaration")]
    EmptyMonadicBlock(Smid),
    #[error("bracket block definition body must be marked with ':monad' — use '{{ :monad bind: {0} return: {1} }}'")]
    MonadSpecMissingMarker(String, String, Smid),
    /// An implicit anaphor was required to fill adjacent operators but no
    /// source location was available to attach to it.  This typically
    /// happens when operators in a metadata block key use dot notation
    /// (e.g. `` ` { x.y: val } ``) which is not valid eucalypt syntax.
    #[error("invalid block key: dotted names are not allowed as block keys")]
    NoSmidForImplicitAnaphor,
    /// The body of a string interpolation `{...}` could not be parsed as
    /// a valid variable reference or dotted path.  This typically happens
    /// when braces that should be literal are not escaped (use `{{` / `}}`).
    #[error("invalid string interpolation")]
    InvalidStringInterpolation(Smid),
    /// An internal compiler error — a variable references a binding that
    /// was eliminated during dead code elimination.
    #[error("internal compiler error: {1}")]
    InternalCompilerError(Smid, String),
    /// A binding whose value is trivially self-referential in a way that is
    /// *always* divergent:
    ///
    /// - **direct**: `x: x`
    /// - **function/operator position**: `x: x(...)`, `x: a x b`
    ///
    /// Argument-position self-reference (e.g. `ones: cons(1, ones)`) is NOT
    /// flagged — that is legitimate lazy / fixpoint usage.
    #[error("binding '{1}' refers to itself — this will always diverge")]
    TrivialSelfAssignment(Smid, String),
    #[error("eucalypt version {1} does not satisfy requires: \"{2}\"")]
    VersionRequirementFailed(Smid, String, String),
    #[error("invalid version constraint in requires: \"{1}\": {2}")]
    InvalidVersionConstraint(Smid, String, String),
    /// An expression of the form `name = value` was detected, which looks like
    /// an assignment from another language.  Eucalypt uses `:` for declarations.
    #[error("assignment-style syntax: '{1} = ...' is not a valid eucalypt declaration")]
    AssignmentStyleDeclaration(Smid, String),
    /// Content in a block parameter pattern that is not a field: after a
    /// `field: pattern` declaration, a block pattern may only list further
    /// shorthand field names or declarations (e.g. `{x: a, y}`).
    #[error("unexpected content in block pattern")]
    InvalidBlockPatternContent(Smid),
    /// A `field: pattern` declaration in a block pattern whose body is not
    /// a single name, list pattern or block pattern (`{k: [a, b]  m}`,
    /// `{k: 3}`).  Most often a missing comma has run the next field
    /// into the body.
    #[error("block pattern field '{1}' does not bind a name, list or block pattern")]
    InvalidBlockPatternField(Smid, String),
    /// A non-empty block as the parameter of a bracket pair declaration
    /// (`⟦{m}⟧: m`, `⟦{x}⟧: { :monad … }`).  A bracket pair's argument is
    /// always a list, so a block pattern cannot bind there, and only an
    /// empty block `⟦{}⟧` marks a monadic bracket pair.
    #[error("a block in a bracket pair declaration head must be empty")]
    BracketPairBlockParameter(Smid),
}

impl HasSmid for CoreError {
    fn smid(&self) -> Smid {
        use self::CoreError::*;

        match *self {
            InvalidMetadataDesugarPhase(s) => s,
            InvalidEmbedding(_, s) => s,
            StreamImportedAgain(s, _) => s,
            NestedTooDeeply(s) => s,
            TooFewOperands(s) => s,
            MixedAnaphora(s) => s,
            AnaphorNumberOutOfRange(s, _) => s,
            UnresolvedVariable(s, _) => s,
            RedeclaredVariable(s, _) => s,
            RepeatedName(s, _, _, _) => s,
            FunctionInMonadicBlock(s, _) => s,
            MetadataNeedsOneName(s, _) => s,
            TargetOutOfReach(s) => s,
            MonadNotNamed(s) => s,
            NestedBlockAnaphora(s, _) => s,
            NoMonadSpec(_, s) => s,
            SoupContentInMonadBracket(_, s) => s,
            EmptyMonadicBlock(s) => s,
            MonadSpecMissingMarker(_, _, s) => s,
            InvalidStringInterpolation(s) => s,
            InternalCompilerError(s, _) => s,
            TrivialSelfAssignment(s, _) => s,
            VersionRequirementFailed(s, _, _) => s,
            InvalidVersionConstraint(s, _, _) => s,
            AssignmentStyleDeclaration(s, _) => s,
            InvalidBlockPatternContent(s) => s,
            InvalidBlockPatternField(s, _) => s,
            BracketPairBlockParameter(s) => s,
            _ => Smid::default(),
        }
    }
}

/// Where a name is repeated, for [`CoreError::RepeatedName`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RepeatedIn {
    /// A block or a file
    Block,
    Parameters,
    MonadicBlock,
}

impl fmt::Display for RepeatedIn {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            RepeatedIn::Block => "duplicate key in block:",
            RepeatedIn::Parameters => "duplicate parameter",
            RepeatedIn::MonadicBlock => "duplicate name in monadic block:",
        })
    }
}

/// Add a label for a second place that an error is about.
fn with_related(
    mut diagnostic: Diagnostic<usize>,
    source_map: &SourceMap,
    smid: Smid,
    message: &str,
) -> Diagnostic<usize> {
    if let Some((file, span)) = source_map
        .source_info_for_smid(smid)
        .and_then(|info| info.file.zip(info.span))
    {
        let label = Label::secondary(file, span).with_message(message);
        diagnostic.labels.push(label);
    }
    diagnostic
}

impl CoreError {
    pub fn to_diagnostic(&self, source_map: &SourceMap) -> Diagnostic<usize> {
        match self {
            CoreError::MixedAnaphora(_) => source_map.diagnostic(self).with_notes(vec![
                "there are three kinds of expression anaphora and they cannot be mixed".to_string(),
                "unnumbered '_' (one parameter per use), numbered '_0', '_1', … (parameters at explicit positions), \
                 and sections like (+ 1) each create a different kind of anonymous function"
                    .to_string(),
                "use one kind consistently: e.g. `_0 > _1` not `_0 > _`".to_string(),
            ]),
            CoreError::RepeatedName(_, first, _, place) => {
                let note = match place {
                    RepeatedIn::Block => "remove or rename one of the declarations; to override a key, merge a second block: `{ x: 1 } << { x: 2 }`",
                    RepeatedIn::Parameters => "give each parameter a name of its own, or `_` if it is not used",
                    RepeatedIn::MonadicBlock => "give each step a name of its own, or `_` if its result is not used",
                };
                let diagnostic = source_map.diagnostic(self).with_notes(vec![note.to_string()]);
                with_related(diagnostic, source_map, *first, "first declared here")
            }
            CoreError::FunctionInMonadicBlock(_, name) => {
                source_map.diagnostic(self).with_notes(vec![format!(
                    "declare '{name}' outside the block"
                )])
            }
            CoreError::TargetOutOfReach(_) => source_map.diagnostic(self).with_notes(vec![
                "a target is run by the names that lead to it; declare the whole value under a \
                 name, and take that apart: `pair: …  [a, b]: pair`"
                    .to_string(),
            ]),
            CoreError::MetadataNeedsOneName(_, key) => {
                let mut notes = vec![
                    "this metadata is for one name; declare the whole value under a name, put \
                     the metadata there, and take that apart: `` ` {…} pair: …  [a, b]: pair ``"
                        .to_string(),
                ];
                if key == "target" {
                    notes.insert(
                        0,
                        "a symbol that is no other metadata, such as `` ` :main ``, is the name \
                         of a target"
                            .to_string(),
                    );
                }
                source_map.diagnostic(self).with_notes(notes)
            }
            CoreError::MonadNotNamed(_) => source_map.diagnostic(self).with_notes(vec![
                "for a monad in a namespace, write `{ :monad namespace: for }`, or just `:for`"
                    .to_string(),
                "otherwise declare the functions first, and name them: \
                 `{ :monad bind: my-bind return: my-return }`"
                    .to_string(),
            ]),
            CoreError::NestedBlockAnaphora(_, outer) => {
                let diagnostic = source_map.diagnostic(self).with_notes(vec![
                    "each `•` makes a function of the block it is in, and which block that is \
                     would not be clear"
                        .to_string(),
                    "write one of the blocks as a named function: `f(y): { y: y }`".to_string(),
                ]);
                with_related(diagnostic, source_map, *outer, "the outer block's own")
            }
            CoreError::AnaphorNumberOutOfRange(..) => source_map.diagnostic(self).with_notes(vec![
                "a numbered anaphor makes a function with a parameter for every number up to \
                 its own, so `_2` alone makes a function of three parameters"
                    .to_string(),
            ]),
            CoreError::InvalidMergeBase() => source_map.diagnostic(self).with_notes(vec![
                "some input formats (csv, text, etc.) that read as lists need to be assigned names"
                    .to_string(),
                "perhaps you need to name one or more of your inputs (<name>=<input>)".to_string(),
            ]),
            CoreError::NoSmidForImplicitAnaphor => source_map.diagnostic(self).with_notes(vec![
                "block keys must be simple names (e.g. `x`), not dotted paths (e.g. `x.y`)".to_string(),
                "example of valid metadata: `` ` { x: val } `` — use 'x', not 'x.y' as the key".to_string(),
                "if you need nested metadata, use nested blocks: `` ` { x: { y: val } } ``".to_string(),
            ]),
            CoreError::InvalidStringInterpolation(_) => {
                source_map.diagnostic(self).with_notes(vec![
                    "the content between { and } was not a valid variable name or dotted path"
                        .to_string(),
                    "if you want a literal brace in a string, escape it by doubling: {{ and }}"
                        .to_string(),
                ])
            }
            CoreError::NoMonadSpec(pair_name, _) => source_map.diagnostic(self).with_notes(vec![
                format!(
                    "'{}' is an expression bracket — it accepts soup expressions, not 'name: value' declarations",
                    pair_name
                ),
                "the ':' inside the brackets triggered block-mode parsing".to_string(),
                format!(
                    "to pass a block literal as content, wrap it: '{} {{key: value}} {}'",
                    pair_name.chars().next().unwrap_or('?'),
                    pair_name.chars().last().unwrap_or('?')
                ),
                format!(
                    "to declare a monad bracket: '{}{{}}{}': {{ :monad bind(m, f): f(m)  return(a): a }}",
                    pair_name.chars().next().unwrap_or('?'),
                    pair_name.chars().last().unwrap_or('?')
                ),
            ]),
            CoreError::SoupContentInMonadBracket(pair_name, _) => {
                source_map.diagnostic(self).with_notes(vec![
                    format!(
                        "'{}' is a monad bracket — its content must contain at least one 'name: value' binding",
                        pair_name
                    ),
                    "no ':' colon was found inside the brackets, so the content was parsed as expressions".to_string(),
                    format!(
                        "example: '{} x: expr {}'.x, or '{} x: e1  y: x + 1 {}'.y",
                        pair_name.chars().next().unwrap_or('?'),
                        pair_name.chars().last().unwrap_or('?'),
                        pair_name.chars().next().unwrap_or('?'),
                        pair_name.chars().last().unwrap_or('?')
                    ),
                    format!(
                        "to use expression content, declare without '{{}}': '{} x {}': x",
                        pair_name.chars().next().unwrap_or('?'),
                        pair_name.chars().last().unwrap_or('?')
                    ),
                ])
            }
            CoreError::TrivialSelfAssignment(_, name) => {
                source_map.diagnostic(self).with_notes(vec![
                    format!("the binding `{name}: {name}` (or `{name}: {name}(…)`) always loops"),
                    "if you want a lazy fixpoint, put the self-reference in argument position: e.g. `ones: cons(1, ones)`".to_string(),
                ])
            }
            CoreError::AssignmentStyleDeclaration(_, name) => {
                source_map.diagnostic(self).with_notes(vec![
                    format!(
                        "eucalypt uses ':' for declarations, not '='; \
                         write '{name}: <value>' instead of '{name} = <value>'"
                    ),
                ])
            }
            CoreError::InvalidBlockPatternContent(_) => {
                source_map.diagnostic(self).with_notes(vec![
                    "a block pattern holds only fields: shorthand names (`x`) and \
                     `field: pattern` declarations (`x: a`, `x: [a, b]`, `x: {a b}`)"
                        .to_string(),
                    "literals, other expressions and function or operator declarations \
                     cannot appear in a block pattern"
                        .to_string(),
                ])
            }
            CoreError::InvalidBlockPatternField(_, name) => {
                source_map.diagnostic(self).with_notes(vec![
                    format!(
                        "after '{name}:' a block pattern expects a name (`{name}: v`), \
                         a list pattern (`{name}: [a, b]`) or a block pattern (`{name}: {{a b}}`)"
                    ),
                    "if the next field ran into this one, a comma may be missing: \
                     write `{k: [a, b], m}`, not `{k: [a, b]  m}`"
                        .to_string(),
                ])
            }
            CoreError::BracketPairBlockParameter(_) => {
                source_map.diagnostic(self).with_notes(vec![
                    "a bracket pair always receives its items as a list, so its \
                     parameter is a name (`⟦ xs ⟧`) or a list pattern (`⟦ [x, y] ⟧`), \
                     not a block pattern"
                        .to_string(),
                    "to destructure a single block item, put the block pattern in a \
                     list pattern: `⟦ [{m}] ⟧: m`"
                        .to_string(),
                    "an empty block `⟦{}⟧: { :monad … }` declares a monadic bracket pair"
                        .to_string(),
                ])
            }
            CoreError::VersionRequirementFailed(_, version, constraint) => {
                source_map.diagnostic(self).with_notes(vec![
                    format!("this file requires eucalypt {constraint} but the current version is {version}"),
                    "update the eucalypt binary, or relax the requires: constraint".to_string(),
                ])
            }
            CoreError::StreamImportedAgain(..) => source_map.diagnostic(self).with_notes(vec![
                "it can be read only once, so each import would get only some of its rows"
                    .to_string(),
                "import it, or the file that imports it, once, in the metadata of the whole file"
                    .to_string(),
            ]),
            _ => source_map.diagnostic(self),
        }
    }
}
