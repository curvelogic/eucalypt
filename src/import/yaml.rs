//! Import YAML and transform into core syntax
use crate::core::{desugar::Desugarer, expr::*};
use crate::import::error::SourceError;
use crate::import::{nesting, saturating_byte_index, stand_ins::StandIns};
use crate::{
    common::sourcemap::{HasSmid, Smid, SourceMap},
    syntax::{error::ParserError, parser},
};
use chrono::{DateTime, FixedOffset, NaiveDate, NaiveDateTime};
use codespan::{ByteIndex, ByteOffset, Span};
use codespan_reporting::files::SimpleFiles;
use granit_parser::{ErrorKind, Event, Marker, Parser, ScalarStyle, Tag as ParsedTag};
use lazy_static::lazy_static;
use regex::{Regex, RegexSet};
use std::str::FromStr;
use std::{collections::HashMap, iter};

/// Read the YAML into a core expression
///
/// Use `source_map` to create new SMIDs and `file_id` for error reporting.
///
/// When `data_only` is `true`, `!eu` tags produce plain string literals rather
/// than evaluating eucalypt expressions, and timestamps are returned as strings.
/// This must be set when parsing untrusted input (e.g. shell command output).
pub fn read_yaml<'smap>(
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
    text: &'smap str,
    data_only: bool,
) -> Result<RcExpr, SourceError> {
    read_yaml_part(files, source_map, file_id, text, data_only, &mut 0)
}

/// Read one of several YAML texts that make up a file. `aliased` is how many
/// values the aliases of the file have stood for so far, and is brought up to
/// date.
pub fn read_yaml_part<'smap>(
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
    text: &'smap str,
    data_only: bool,
    aliased: &mut usize,
) -> Result<RcExpr, SourceError> {
    let source = StandIns::new(text);
    let mut receiver = Receiver::new(files, source_map, file_id, &source, data_only);
    receiver.aliased = *aliased;
    let options = granit_parser::options! {
        block_scalar_eof_without_line_feed: true,
        flow_nesting_limit: PARSER_NESTING_LIMIT,
        // The receiver has the limit for these
        block_nesting_limit: usize::MAX,
    };
    let mut documents = 0;
    // Take events one by one, as `Parser::load` recurses for each level of
    // nesting.
    for event in Parser::new_from_str_with_options(source.text(), options) {
        let (event, span) = event.map_err(|scan_error| {
            let marker = scan_error.marker();
            let i = byte_index(&source, *marker);
            let rest = text.get(i.to_usize()..).unwrap_or_default();
            let at_end = rest.trim().is_empty();
            let what = match scan_error.kind() {
                // The parser says this of any value that is missing
                ErrorKind::UnexpectedEofFlowSequence
                | ErrorKind::UnexpectedEofFlowMapping
                | ErrorKind::UnexpectedEofImplicitFlowMapping
                | ErrorKind::UnexpectedEofBlockSequence
                | ErrorKind::UnexpectedEofBlockMapping
                    if !at_end =>
                {
                    "while parsing a node, did not find expected node content".to_string()
                }
                kind => kind.to_string(),
            };
            let message = match scan_error.kind() {
                ErrorKind::RecursionLimitExceeded => format!(
                    "nested too deeply: the YAML and JSON parser allows {PARSER_NESTING_LIMIT} \
                     levels"
                ),
                _ => format!(
                    "{what} at line {} column {}",
                    marker.line(),
                    marker.col() + 1
                ),
            };
            SourceError::InvalidYaml(message, file_id, Span::new(i, i))
        })?;
        let marker = span.start;
        if matches!(event, Event::DocumentStart { .. }) {
            documents += 1;
        }
        // Only one document can be the value of a file.
        if documents > 1 {
            // An error in the first document comes first.
            if receiver.error.is_none() {
                let i = byte_index(&source, marker);
                receiver.error = Some(SourceError::InvalidYaml(
                    "there is more than one document (each begins with `---`), and eucalypt \
                     reads only one from a file"
                        .to_string(),
                    file_id,
                    Span::new(i, i),
                ));
            }
            break;
        }
        receiver.on_event(event, marker);
    }
    *aliased = receiver.aliased;

    // Check for deferred errors (e.g., undefined alias)
    if let Some(err) = receiver.error {
        return Err(err);
    }

    Ok(receiver.core())
}

/// The tag that keeps a value out of the output.
const SUPPRESS: &str = "eu::suppress";

/// Annotate `expr` so that it is left out of the output.
fn suppress(smid: Smid, expr: RcExpr) -> RcExpr {
    let metadata = iter::once(("export".to_string(), acore::sym("suppress")));
    core::meta(smid, expr, acore::block(metadata))
}

/// The most levels of `[…]` and `{…}` that the parser reads. Other lists and
/// blocks may nest up to [`nesting::LIMIT`].
const PARSER_NESTING_LIMIT: usize = 255;

/// The most values a file's aliases and merges may stand for. An alias costs what
/// its anchor holds, so aliases of aliases multiply: a few hundred bytes can
/// stand for more values than any machine could hold.
pub const MAX_ALIASED_VALUES: usize = 1_000_000;

/// The entries of a block being accumulated: in order, with a position for
/// each key, so that a key costs the same however many came before it.
#[derive(Default)]
pub struct Entries {
    /// An entry that a later one replaced is `None`.
    slots: Vec<Option<(String, RcExpr)>>,
    positions: HashMap<String, usize>,
}

impl Entries {
    /// Add an entry at the end, in place of any with the same key.
    fn insert(&mut self, key: String, value: RcExpr) {
        if let Some(replaced) = self.positions.insert(key.clone(), self.slots.len()) {
            self.slots[replaced] = None;
        }
        self.slots.push(Some((key, value)));
    }

    fn contains(&self, key: &str) -> bool {
        self.positions.contains_key(key)
    }

    fn iter(&self) -> impl Iterator<Item = &(String, RcExpr)> {
        self.slots.iter().flatten()
    }

    fn into_vec(self) -> Vec<(String, RcExpr)> {
        self.slots.into_iter().flatten().collect()
    }
}

/// The value that `expr` annotates, if `!eu::suppress` hides it.
fn unsuppressed(mut expr: &RcExpr) -> &RcExpr {
    while let Expr::Meta(_, value, _) = &*expr.inner {
        expr = value;
    }
    expr
}

/// How many values the entries of the block `expr` hold, or those of each block
/// if it is a list of them, as a merge takes them in. Stops counting at
/// `enough`.
fn entries_size(expr: &RcExpr, enough: usize) -> usize {
    fn sum<'a>(values: impl Iterator<Item = &'a RcExpr>, enough: usize) -> usize {
        values.fold(0, |total, value| match total < enough {
            true => total + size(value, enough - total),
            false => total,
        })
    }
    fn size(value: &RcExpr, enough: usize) -> usize {
        match &*value.inner {
            Expr::List(_, items) => 1 + sum(items.iter(), enough),
            _ => 1 + entries_size(value, enough),
        }
    }
    match &*unsuppressed(expr).inner {
        Expr::Let(_, scope, LetType::DefaultBlockLet) => {
            sum(scope.pattern.iter().map(|b| &b.expr), enough)
        }
        Expr::List(_, blocks) => blocks.iter().fold(0, |total, block| match total < enough {
            true => total + 1 + entries_size(block, enough - total),
            false => total,
        }),
        _ => 0,
    }
}

/// An anchored value.
#[derive(Clone)]
struct Anchor {
    expr: RcExpr,
    /// How deep it nests
    depth: usize,
    /// How many values it holds, itself included
    size: usize,
}

/// Parse event handler for accumulating core expression
struct Receiver<'smap> {
    stack: Vec<Expectation>,
    /// For each list or block in `stack`, how deep what it holds so far nests
    depths: Vec<usize>,
    /// For each list or block in `stack`, how many values it holds so far,
    /// itself included and an alias counted as all that its anchor holds
    sizes: Vec<usize>,
    /// For each list or block in `stack`, whether its tag keeps it out of the
    /// output
    suppressed: Vec<bool>,
    /// How many values the file's aliases and merges have stood for so far
    aliased: usize,
    files: &'smap mut SimpleFiles<String, String>,
    file_id: usize,
    source_map: &'smap mut SourceMap,
    /// The text being read
    source: &'smap StandIns<'smap>,
    /// Map from anchor IDs to what they name (for alias support)
    anchors: HashMap<usize, Anchor>,
    /// The location to report for each `!eu` value, by its expression's own
    embedded: HashMap<Smid, Smid>,
    /// Error encountered during parsing (deferred because on_event can't return Result)
    error: Option<SourceError>,
    /// When true, suppress all code-execution paths (`!eu` tags, timestamps as ZDT)
    data_only: bool,
}

impl<'smap> Receiver<'smap> {
    /// Create a blank parse event receiver for file with id `file_id`
    pub fn new(
        files: &'smap mut SimpleFiles<String, String>,
        source_map: &'smap mut SourceMap,
        file_id: usize,
        source: &'smap StandIns<'smap>,
        data_only: bool,
    ) -> Self {
        Receiver {
            files,
            stack: Vec::new(),
            depths: Vec::new(),
            sizes: Vec::new(),
            aliased: 0,
            file_id,
            source_map,
            source,
            anchors: HashMap::new(),
            suppressed: Vec::new(),
            embedded: HashMap::new(),
            error: None,
            data_only,
        }
    }

    /// Retrieve the parsed core expression
    pub fn core(&self) -> RcExpr {
        if let Some(Expectation::Value(expr)) = self.stack.last() {
            expr.clone()
        } else {
            acore::block(iter::empty())
        }
    }

    fn byte_index(&self, marker: Marker) -> ByteIndex {
        byte_index(self.source, marker)
    }

    /// Mint a new smid for the specified span
    pub fn new_smid(&mut self, span: Span) -> Smid {
        self.source_map.add(self.file_id, span)
    }

    /// Start accumulating a list or block, unless it nests too deeply:
    /// completing a block recurses over all that is in it.
    fn open(&mut self, accumulation: Expectation, tag: Option<&ParsedTag>, marker: Marker) {
        if self.check_depth(1, marker) {
            self.stack.push(accumulation);
            self.depths.push(0);
            self.sizes.push(1);
            self.suppressed
                .push(tag.is_some_and(|t| t.suffix() == SUPPRESS));
        }
    }

    /// Whether a value that nests `depth` deep may come next. If not, record
    /// the error.
    fn check_depth(&mut self, depth: usize, marker: Marker) -> bool {
        let fits = self.stack.len() + depth <= nesting::LIMIT;
        if !fits {
            let i = self.byte_index(marker);
            self.error = Some(SourceError::NestedTooDeeply(
                nesting::LIMIT,
                self.file_id,
                Span::new(i, i),
            ));
        }
        fits
    }

    /// Count `size` more values that aliases or merges stand for. If there are now too
    /// many, record the error.
    fn check_aliased(&mut self, size: usize, at: ByteIndex) -> bool {
        self.aliased = self.aliased.saturating_add(size);
        let fits = self.aliased <= MAX_ALIASED_VALUES;
        if !fits {
            self.error = Some(SourceError::InvalidYaml(
                format!("aliases and merges stand for more than {MAX_ALIASED_VALUES} values"),
                self.file_id,
                Span::new(at, at),
            ));
        }
        fits
    }

    /// The block being accumulated, if what comes next is merged into it.
    fn merging(&self) -> Option<ByteIndex> {
        match self.stack.last() {
            Some(Expectation::OddBlockAccumulation(off, _, key, _)) if key == "<<" => Some(*off),
            _ => None,
        }
    }

    /// How much deeper the block or list being accumulated is for taking in
    /// `expr`, which nests `depth` deep. A merge takes in only the entries of
    /// a block, or of each block in a list.
    fn depth_added(&self, expr: &RcExpr, depth: usize) -> usize {
        match self.merging() {
            Some(_) => {
                let outside_entries = match &*unsuppressed(expr).inner {
                    Expr::List(..) => 2,
                    _ => 1,
                };
                depth.saturating_sub(outside_entries)
            }
            None => depth,
        }
    }

    /// Feed a value that nests `depth` deep and holds `size` values.
    fn feed_nested(&mut self, expr: RcExpr, depth: usize, size: usize) {
        // A merge copies the entries, whether or not it names an alias.
        let size = match self.merging() {
            Some(block) => {
                let size = entries_size(&expr, MAX_ALIASED_VALUES + 1);
                if !self.check_aliased(size, block) {
                    return;
                }
                size
            }
            None => size,
        };
        if let Some(total) = self.sizes.last_mut() {
            *total += size;
        }
        let depth = self.depth_added(&expr, depth);
        if let Some(deepest) = self.depths.last_mut() {
            *deepest = depth.max(*deepest);
        }
        self.feed(expr);
    }

    /// Feed the list or mapping that has just ended.
    ///
    /// `!eu::suppress` hides it only where it is written, not where an alias
    /// repeats it. A merge takes the entries of a hidden mapping as they are.
    fn feed_collection(&mut self, smid: Smid, expr: RcExpr, depth: usize, size: usize) {
        let expr = match self.suppressed.pop() {
            Some(true) => suppress(smid, expr),
            _ => expr,
        };
        self.feed_nested(expr, depth, size);
    }

    /// Complete the currently accumulating list
    fn complete_list(&mut self, end: ByteIndex) {
        if let Some(Expectation::ListAccumulation(start, items, anchor_id)) = self.stack.pop() {
            let smid = self.new_smid(Span::new(start, end));
            let expr = core::list(smid, items);
            let depth = 1 + self.depths.pop().unwrap_or(0);
            let size = self.sizes.pop().unwrap_or(1);
            // Store in anchors map if it was anchored
            if let Some(id) = anchor_id {
                let expr = expr.clone();
                self.anchors.insert(id, Anchor { expr, depth, size });
            }
            self.feed_collection(smid, expr, depth, size);
        } else {
            self.unbalanced_event("end of sequence", end);
        }
    }

    /// Complete the currently accumulating block
    fn complete_block(&mut self, end: ByteIndex) {
        if let Some(Expectation::EvenBlockAccumulation(start, entries, anchor_id)) =
            self.stack.pop()
        {
            let smid = self.new_smid(Span::new(start, end));

            let kvs = entries
                .iter()
                .map(|(k, v)| {
                    (
                        k.clone(),
                        v.substs_free(&|n| {
                            if entries.contains(n) {
                                Some(core::var(Smid::default(), n.to_string()))
                            } else {
                                None
                            }
                        }),
                    )
                })
                .collect();
            let expr = core::default_let_located(smid, kvs, |value| {
                self.embedded
                    .get(&value.smid())
                    .copied()
                    .unwrap_or_default()
            });
            let depth = 1 + self.depths.pop().unwrap_or(0);
            let size = self.sizes.pop().unwrap_or(1);
            // Store in anchors map if it was anchored
            if let Some(id) = anchor_id {
                let expr = expr.clone();
                self.anchors.insert(id, Anchor { expr, depth, size });
            }
            self.feed_collection(smid, expr, depth, size);
        } else {
            self.unbalanced_event("end of mapping", end);
        }
    }

    /// Record an error for an event that does not close the construct
    /// being accumulated. The YAML parser's event stream should never do
    /// this; if it does, report it rather than abort.
    fn unbalanced_event(&mut self, what: &str, at: ByteIndex) {
        self.error = Some(SourceError::InvalidYaml(
            format!("unexpected {what} in YAML event stream"),
            self.file_id,
            Span::new(at, at),
        ));
    }

    /// Feed a converted value into whatever the current expectation is
    pub fn feed(&mut self, expr: RcExpr) {
        if let Some(expectation) = self.stack.pop() {
            // Check for merge key handling
            let new_expectation = match expectation {
                Expectation::OddBlockAccumulation(off, entries, key, anchor_id) if key == "<<" => {
                    match self.handle_merge(expr, off, entries, anchor_id) {
                        Ok(new_exp) => new_exp,
                        Err(err) => {
                            self.error = Some(err);
                            return;
                        }
                    }
                }
                other => match other.feed(expr, self.file_id) {
                    Ok(new_exp) => new_exp,
                    Err(err) => {
                        self.error = Some(err);
                        return;
                    }
                },
            };
            self.stack.push(new_expectation);
        } else {
            // done
            self.stack.push(Expectation::Value(expr));
        }
    }

    /// Handle YAML merge key (<<) by extracting entries from the merge value
    fn handle_merge(
        &self,
        expr: RcExpr,
        off: ByteIndex,
        mut entries: Entries,
        anchor_id: Option<usize>,
    ) -> Result<Expectation, SourceError> {
        // Extract entries to merge, using block offset for error reporting
        let value_span = Span::new(off, off);
        let merge_entries = self.extract_merge_entries(&expr, value_span)?;

        // Merge: add entries that don't already exist (explicit keys override merged ones)
        for (key, value) in merge_entries {
            if !entries.contains(&key) {
                entries.insert(key, value);
            }
        }

        Ok(Expectation::EvenBlockAccumulation(off, entries, anchor_id))
    }

    /// Extract key-value entries from an expression for merge key handling
    ///
    /// Returns entries from a mapping, or from each mapping in a list.
    /// Returns an error if the expression is not a valid merge target.
    /// The `error_span` is used to report the location of errors.
    fn extract_merge_entries(
        &self,
        expr: &RcExpr,
        error_span: Span,
    ) -> Result<Vec<(String, RcExpr)>, SourceError> {
        match &*unsuppressed(expr).inner {
            Expr::Let(_, scope, LetType::DefaultBlockLet) => {
                let entries: Vec<(String, RcExpr)> = scope
                    .pattern
                    .iter()
                    .map(|b| (b.name.clone(), b.expr.clone()))
                    .collect();
                Ok(entries)
            }
            Expr::List(_, items) => {
                // For multiple merge (<<: [*a, *b]), merge in order
                // Later items in the list override earlier ones
                let mut all_entries = Entries::default();
                for item in items {
                    let item_entries = self.extract_merge_entries(item, error_span)?;
                    for (key, value) in item_entries {
                        all_entries.insert(key, value);
                    }
                }
                Ok(all_entries.into_vec())
            }
            _ => {
                // Invalid merge target - must be a mapping or list of mappings
                // Get span from the expression's source map entry
                let span = self
                    .source_map
                    .source_info(expr)
                    .and_then(|info| info.span)
                    .unwrap_or(error_span);
                Err(SourceError::InvalidYaml(
                    "merge key value must be a mapping or list of mappings".to_string(),
                    self.file_id,
                    span,
                ))
            }
        }
    }

    /// Convert a scalar from its text representation informed by tags
    /// if available
    pub fn convert_scalar(
        &mut self,
        byte_index: ByteIndex,
        text: String,
        style: ScalarStyle,
        _anchor_id: usize,
        tag: Option<&ParsedTag>,
    ) -> Result<RcExpr, SourceError> {
        let span = Span::new(byte_index, byte_index);
        let smid = self.new_smid(span);

        let tag = tag.and_then(Tag::from_parsed).unwrap_or_else(|| {
            if let ScalarStyle::Plain { .. } = style {
                infer_tag_for_plain_scalar(&text)
            } else {
                Tag::Str
            }
        });

        match tag {
            Tag::Null => Ok(core::null(smid)),
            Tag::Bool => Ok(core::bool_(smid, parse_bool(&text))),
            Tag::Str => Ok(core::str(smid, text)),
            Tag::Int | Tag::Float => match parse_yaml_number(&text, &tag) {
                Ok(n) => Ok(core::num(smid, n)),
                Err(NumberError::TooLarge) => {
                    Err(SourceError::IntegerTooLarge(text, self.file_id, span))
                }
                Err(NumberError::Invalid) => Err(SourceError::InvalidNumber(
                    describe_number(&text),
                    self.file_id,
                    span,
                )),
            },
            Tag::Timestamp => {
                if self.data_only {
                    // In data-only mode, return timestamps as plain strings
                    Ok(core::str(smid, text))
                } else {
                    // Convert timestamp to ZDT expression via ZDT.PARSE
                    // Normalize space separator to T for ZDT.PARSE compatibility
                    let normalized = normalize_timestamp(&text);
                    Ok(core::app(
                        smid,
                        core::bif(smid, "ZDT.PARSE"),
                        vec![core::str(smid, normalized)],
                    ))
                }
            }
            Tag::General(_, content) => match content.as_ref() {
                "eu" if !self.data_only => {
                    let expr = self.parse_eu(text)?;
                    let written = self.source_map.add_embedded(self.file_id, span);
                    self.embedded.insert(expr.smid(), written);
                    Ok(expr)
                }
                "eu::fn" if !self.data_only => self.parse_eu_fn(text),
                "eu" | "eu::fn" => {
                    // In data-only mode, treat !eu and !eu::fn as plain strings
                    Ok(core::str(smid, text))
                }
                SUPPRESS => Ok(suppress(smid, core::str(smid, text))),
                t => Ok(core::meta(
                    smid,
                    core::str(smid, text),
                    acore::block(iter::once(("tag".to_string(), acore::str(format!("!{t}"))))),
                )),
            },
        }
    }

    pub fn convert_key_scalar(
        &mut self,
        byte_index: ByteIndex,
        text: String,
    ) -> Result<RcExpr, SourceError> {
        let span = Span::new(byte_index, byte_index);
        let smid = self.new_smid(span);
        Ok(core::sym(smid, text))
    }

    /// Parse eucalypt expression embedded in YAML source
    pub fn parse_eu(&mut self, text: String) -> Result<RcExpr, SourceError> {
        let span = Span::new(ByteIndex(0), ByteIndex(0) + ByteOffset::from_str_len(&text));
        let file_id = self.files.add(format!("yaml:[{text}]"), text);
        let (ast, parse_errors) = parser::parse_expression(self.files, file_id);
        if !parse_errors.is_empty() {
            return Err(SourceError::EmbeddedParserError(
                ParserError::ParseErrors(file_id, parse_errors),
                file_id,
                span,
            ));
        }

        let content = HashMap::new();
        let mut desugarer = Desugarer::new(&content, self.source_map);
        desugarer
            .translate_simple(file_id, &ast)
            .map_err(|c| SourceError::EmbeddedCoreError(c, file_id, span))
    }

    /// Parse eucalypt expression embedded in YAML source
    pub fn parse_eu_fn(&mut self, text: String) -> Result<RcExpr, SourceError> {
        let span = Span::new(ByteIndex(0), ByteIndex(0) + ByteOffset::from_str_len(&text));
        let file_id = self.files.add(format!("yaml:[{text}]"), text);
        let (head, body) = parser::parse_embedded_lambda(self.files, file_id)
            .map_err(|p| SourceError::EmbeddedParserError(p, file_id, span))?;

        let content = HashMap::new();
        let mut desugarer = Desugarer::new(&content, self.source_map);

        let lam_body = desugarer
            .translate_simple(file_id, &body)
            .map_err(|c| SourceError::EmbeddedCoreError(c, file_id, span))?;

        // Extract parameter names from the Rowan ApplyTuple
        let mut param_names: Vec<String> = Vec::new();
        for item in head.items() {
            // Each item in the ApplyTuple should be a single identifier
            let elements: Vec<_> = item.elements().collect();
            if let [crate::syntax::rowan::ast::Element::Name(name)] = elements.as_slice() {
                if let Some(identifier) = name.identifier() {
                    if let Some(param_name) = identifier.name() {
                        param_names.push(param_name.to_string());
                    }
                }
            }
        }

        let lam_body = lam_body.substs_free(&|n| {
            if param_names.contains(&n.to_string()) {
                Some(core::var(Smid::default(), n.to_string()))
            } else {
                None
            }
        });

        let core = acore::lam(param_names, lam_body);
        Ok(core)
    }
}

/// Represent core conversion state and what we're expecting next
pub enum Expectation {
    Value(RcExpr),
    /// List accumulation: (start_index, items, optional_anchor_id)
    ListAccumulation(ByteIndex, Vec<RcExpr>, Option<usize>),
    /// Block accumulation (even state = waiting for key): (start_index, entries, optional_anchor_id)
    EvenBlockAccumulation(ByteIndex, Entries, Option<usize>),
    /// Block accumulation (odd state = waiting for value): (start_index, entries, key, optional_anchor_id)
    OddBlockAccumulation(ByteIndex, Entries, String, Option<usize>),
}

impl Expectation {
    pub fn new_list(i: ByteIndex, anchor_id: Option<usize>) -> Self {
        Expectation::ListAccumulation(i, Vec::new(), anchor_id)
    }

    pub fn new_block(i: ByteIndex, anchor_id: Option<usize>) -> Self {
        Expectation::EvenBlockAccumulation(i, Entries::default(), anchor_id)
    }

    pub fn feed(self, expr: RcExpr, file_id: usize) -> Result<Expectation, SourceError> {
        match self {
            Expectation::ListAccumulation(off, mut items, anchor_id) => {
                items.push(expr);
                Ok(Expectation::ListAccumulation(off, items, anchor_id))
            }
            Expectation::EvenBlockAccumulation(off, entries, anchor_id) => {
                let key = if let Expr::Literal(_, prim) = &*expr.inner {
                    match prim {
                        Primitive::Str(s) => s.clone(),
                        Primitive::Sym(s) => s.clone(),
                        _ => {
                            return Err(SourceError::InvalidBlockKey(
                                format!("YAML mapping keys must be strings; got {:?}", prim),
                                file_id,
                                Span::new(off, off),
                            ))
                        }
                    }
                } else {
                    return Err(SourceError::InvalidBlockKey(
                        "YAML mapping keys must be string literals".to_string(),
                        file_id,
                        Span::new(off, off),
                    ));
                };
                Ok(Expectation::OddBlockAccumulation(
                    off, entries, key, anchor_id,
                ))
            }
            Expectation::OddBlockAccumulation(off, mut entries, key, anchor_id) => {
                // A later key overrides an earlier or merged one
                entries.insert(key, expr);
                Ok(Expectation::EvenBlockAccumulation(off, entries, anchor_id))
            }
            _ => Ok(Expectation::Value(expr)),
        }
    }
}

/// Where in the original text `marker` is. Text read from a string always has
/// the offset in bytes.
fn byte_index(source: &StandIns, marker: Marker) -> ByteIndex {
    let offset = marker.byte_offset().unwrap_or(marker.index());
    saturating_byte_index(source.original_offset(offset))
}

impl Receiver<'_> {
    fn on_event(&mut self, event: Event, marker: Marker) {
        // Skip processing if we already have an error
        if self.error.is_some() {
            return;
        }

        match event {
            Event::Alias { anchor_id, .. } => {
                // Look up the anchored expression and feed it
                if let Some(Anchor { expr, depth, size }) = self.anchors.get(&anchor_id).cloned() {
                    if self.check_depth(self.depth_added(&expr, depth), marker)
                        && (self.merging().is_some()
                            || self.check_aliased(size, self.byte_index(marker)))
                    {
                        self.feed_nested(expr, depth, size);
                    }
                } else {
                    // Record error for undefined alias
                    let i = self.byte_index(marker);
                    self.error = Some(SourceError::InvalidYaml(
                        format!("undefined alias for anchor {anchor_id}"),
                        self.file_id,
                        Span::new(i, i),
                    ));
                }
            }
            Event::Scalar {
                value,
                style,
                anchor_id,
                tag,
                ..
            } => {
                let text = self.source.restore(value);
                if matches!(
                    self.stack.last(),
                    Some(Expectation::EvenBlockAccumulation(..))
                ) {
                    // A key left out, as in `: 1`, comes as `~`
                    match self.convert_key_scalar(self.byte_index(marker), text) {
                        Ok(key) => self.feed(key),
                        Err(err) => {
                            self.error = Some(err);
                        }
                    }
                } else {
                    match self.convert_scalar(
                        self.byte_index(marker),
                        text,
                        style,
                        anchor_id,
                        tag.as_deref(),
                    ) {
                        Ok(value) => {
                            // Store in anchors map if this scalar was anchored.
                            // The parser uses anchor_id > 0 to indicate an anchored element; 0 means not anchored.
                            if anchor_id > 0 {
                                let anchor = Anchor {
                                    expr: value.clone(),
                                    depth: 0,
                                    size: 1,
                                };
                                self.anchors.insert(anchor_id, anchor);
                            }
                            self.feed_nested(value, 0, 1);
                        }
                        Err(err) => {
                            self.error = Some(err);
                        }
                    }
                }
            }
            Event::SequenceStart { anchor_id, tag, .. } => {
                // anchor_id > 0 indicates an anchored element
                let anchor = if anchor_id > 0 { Some(anchor_id) } else { None };
                self.open(
                    Expectation::new_list(self.byte_index(marker), anchor),
                    tag.as_deref(),
                    marker,
                );
            }
            Event::SequenceEnd { .. } => {
                self.complete_list(self.byte_index(marker));
            }
            Event::MappingStart { anchor_id, tag, .. } => {
                // anchor_id > 0 indicates an anchored element
                let anchor = if anchor_id > 0 { Some(anchor_id) } else { None };
                self.open(
                    Expectation::new_block(self.byte_index(marker), anchor),
                    tag.as_deref(),
                    marker,
                );
            }
            Event::MappingEnd { .. } => {
                self.complete_block(self.byte_index(marker));
            }
            // The starts and ends of the stream and of documents
            _ => {}
        }
    }
}

/// YAML tags
#[derive(Debug, PartialEq, Eq)]
pub enum Tag {
    Null,
    Bool,
    Int,
    Float,
    Str,
    Timestamp,
    General(String, String),
}

impl Tag {
    /// The tag that the parser gives a scalar, unless it is one of YAML's own
    /// with no special reading here.
    fn from_parsed(tag: &ParsedTag) -> Option<Self> {
        if tag.handle() != "tag:yaml.org,2002:" {
            return Some(Tag::General(
                tag.handle().to_string(),
                tag.suffix().to_string(),
            ));
        }
        match tag.suffix() {
            "null" => Some(Tag::Null),
            "bool" => Some(Tag::Bool),
            "int" => Some(Tag::Int),
            "float" => Some(Tag::Float),
            "str" => Some(Tag::Str),
            _ => None,
        }
    }
}

/// A core-schema float with digits (no `.inf` or `.nan`, which a number
/// cannot hold). Shared by tag inference and `!!float` parsing, so the two
/// cannot drift apart.
const YAML_FLOAT_REGEX: &str = r"^[-+]?(\.[0-9]+|[0-9]+(\.[0-9]*)?)([eE][-+]?[0-9]+)?$";

lazy_static! {
    /// Compiled regex set for YAML scalar tag inference.
    /// Compiled once and reused for all plain scalar processing.
    static ref YAML_SCALAR_PATTERNS: RegexSet = RegexSet::new([
        r"^[nN]ull$",
        r"^NULL$",
        r"^~$",
        r"^$",
        r"^[tT]rue$",
        r"^[fF]alse$",
        r"^(TRUE|FALSE)$",
        r"^[-+]?[0-9]+$",
        r"^0o[0-7]+$",
        r"^0x[0-9a-fA-F]+$",
        YAML_FLOAT_REGEX,
        r"^[-+]?(\.inf|\.Inf|\.INF)$",
        r"^(\.nan|\.NaN|\.NAN)$",
    ])
    .expect("YAML scalar patterns should compile");

    /// [`YAML_FLOAT_REGEX`], compiled for `!!float` parsing.
    static ref YAML_FLOAT_PATTERN: Regex =
        Regex::new(YAML_FLOAT_REGEX).expect("YAML float pattern should compile");

    /// Compiled regex for YAML timestamp detection.
    /// Compiled once and reused for all plain scalar processing.
    static ref YAML_TIMESTAMP_PATTERN: Regex =
        Regex::new(r"^\d{4}-\d{2}-\d{2}([T ]\d{2}:\d{2}:\d{2}(\.\d+)?(Z|[+-]\d{2}(:\d{2})?)?)?$")
            .expect("YAML timestamp pattern should compile");
}

/// If tags aren't explicit, infer from value
fn infer_tag_for_plain_scalar(text: &str) -> Tag {
    if let Some(first_match) = YAML_SCALAR_PATTERNS.matches(text).into_iter().min() {
        match first_match {
            0..=3 => Tag::Null,
            4..=6 => Tag::Bool,
            7..=9 => Tag::Int,
            10..=12 => Tag::Float,
            _ => Tag::Str,
        }
    } else if is_timestamp(text) {
        Tag::Timestamp
    } else {
        Tag::Str
    }
}

/// Parse a scalar resolved as an int or float, by the YAML 1.2 core
/// schema: a decimal int may have a sign and leading zeros (`07` and `-07`
/// are 7 and -7, not octal), `0o` and `0x` prefix octal and hexadecimal
/// ints, and a float may omit digits either side of its point (`.5`, `1.`)
/// or carry a `+` sign. Anything else falls back to the JSON number rule,
/// which an explicit `!!int 3.5` or `!!float 7` still uses.
/// An int beyond the u64 range is an error, not a rounded float.
fn parse_yaml_number(text: &str, tag: &Tag) -> Result<serde_json::Number, NumberError> {
    if *tag == Tag::Int {
        if let Some(n) = parse_yaml_int(text) {
            return n;
        }
    }
    if let Ok(n) = serde_json::Number::from_str(text) {
        return Ok(n);
    }
    if *tag == Tag::Float && YAML_FLOAT_PATTERN.is_match(text) {
        return text
            .parse::<f64>()
            .ok()
            .and_then(serde_json::Number::from_f64)
            .ok_or(NumberError::Invalid);
    }
    Err(NumberError::Invalid)
}

/// `text` as an error about a number should show it.
fn describe_number(text: &str) -> String {
    match text
        .trim_start_matches(['+', '-'])
        .to_ascii_lowercase()
        .as_str()
    {
        ".inf" | ".nan" => format!("{text}: a eucalypt number cannot be infinite or NaN"),
        _ => text.to_string(),
    }
}

/// Why the text of an int or float scalar is not a number.
#[derive(Debug, PartialEq, Eq)]
enum NumberError {
    /// Not a number, or not a finite one.
    Invalid,
    /// An int that fits neither an i64 nor a u64.
    TooLarge,
}

/// Parse a core-schema int (`[-+]?[0-9]+`, `0o[0-7]+`, `0x[0-9a-fA-F]+`)
/// exactly: an i64 when it fits, else a u64, else an error. `None` for any
/// other text.
fn parse_yaml_int(text: &str) -> Option<Result<serde_json::Number, NumberError>> {
    // `from_str_radix` accepts a leading sign, which the core schema does
    // not allow after a prefix (`0x+1F`), so check every digit first.
    let (digits, radix, negative) = if let Some(oct) = text.strip_prefix("0o") {
        (oct, 8, false)
    } else if let Some(hex) = text.strip_prefix("0x") {
        (hex, 16, false)
    } else {
        match text.as_bytes().first()? {
            b'-' => (&text[1..], 10, true),
            b'+' => (&text[1..], 10, false),
            _ => (text, 10, false),
        }
    };
    if digits.is_empty() || !digits.chars().all(|c| c.is_digit(radix)) {
        return None;
    }
    // Valid digits fail to parse only when there are too many of them.
    let value = u64::from_str_radix(digits, radix).ok().and_then(|m| {
        if negative {
            0_i64.checked_sub_unsigned(m).map(Into::into)
        } else {
            Some(m.into())
        }
    });
    Some(value.ok_or(NumberError::TooLarge))
}

/// Check if text looks like a YAML timestamp and can be parsed
///
/// Supported formats:
/// - Date only: 2023-01-15 (midnight UTC)
/// - ISO 8601 UTC: 2023-01-15T10:30:00Z
/// - ISO 8601 offset: 2023-01-15T10:30:00+05:00
/// - Space separator: 2023-01-15 10:30:00 (UTC)
/// - Fractional seconds: 2023-01-15T10:30:00.123456Z
fn is_timestamp(text: &str) -> bool {
    if !YAML_TIMESTAMP_PATTERN.is_match(text) {
        return false;
    }

    // Validate by attempting to parse with chrono
    parse_timestamp(text).is_some()
}

/// Normalize a YAML timestamp for ZDT.PARSE
///
/// Converts space-separated timestamps to T-separated ones and ensures
/// timestamps without timezone get 'Z' appended for UTC.
fn normalize_timestamp(text: &str) -> String {
    // Replace space separator with T (YAML allows "2023-01-15 10:30:00")
    let normalized = if text.contains(' ') && !text.contains('T') {
        text.replacen(' ', "T", 1)
    } else {
        text.to_string()
    };

    // If there's a time component but no timezone, append Z for UTC
    if let Some(t_pos) = normalized.find('T') {
        let after_t = &normalized[t_pos..];
        // Check for existing timezone: Z, +offset, or -offset (after T)
        if !after_t.ends_with('Z') && !after_t.contains('+') && !after_t.contains('-') {
            return format!("{normalized}Z");
        }
    }

    normalized
}

/// Parse a YAML timestamp string into a DateTime
///
/// Returns None if the timestamp is invalid (e.g., invalid date components)
fn parse_timestamp(text: &str) -> Option<DateTime<FixedOffset>> {
    // Try full RFC3339 format (2023-01-15T10:30:00Z or 2023-01-15T10:30:00+05:00)
    if let Ok(dt) = DateTime::parse_from_rfc3339(text) {
        return Some(dt);
    }

    // Try RFC3339 with space separator (2023-01-15 10:30:00Z)
    if let Ok(dt) = DateTime::parse_from_str(text, "%Y-%m-%d %H:%M:%S%:z") {
        return Some(dt);
    }
    if let Ok(dt) = DateTime::parse_from_str(text, "%Y-%m-%d %H:%M:%SZ") {
        return Some(DateTime::from_naive_utc_and_offset(
            dt.naive_utc(),
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    // Try NaiveDateTime with T separator (2023-01-15T10:30:00) - assume UTC
    if let Ok(ndt) = NaiveDateTime::parse_from_str(text, "%Y-%m-%dT%H:%M:%S") {
        return Some(DateTime::from_naive_utc_and_offset(
            ndt,
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    // Try NaiveDateTime with T separator and fractional seconds
    if let Ok(ndt) = NaiveDateTime::parse_from_str(text, "%Y-%m-%dT%H:%M:%S%.f") {
        return Some(DateTime::from_naive_utc_and_offset(
            ndt,
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    // Try NaiveDateTime with space separator (2023-01-15 10:30:00) - assume UTC
    if let Ok(ndt) = NaiveDateTime::parse_from_str(text, "%Y-%m-%d %H:%M:%S") {
        return Some(DateTime::from_naive_utc_and_offset(
            ndt,
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    // Try NaiveDateTime with space separator and fractional seconds
    if let Ok(ndt) = NaiveDateTime::parse_from_str(text, "%Y-%m-%d %H:%M:%S%.f") {
        return Some(DateTime::from_naive_utc_and_offset(
            ndt,
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    // Try date-only format (2023-01-15) - midnight UTC
    if let Ok(nd) = NaiveDate::parse_from_str(text, "%Y-%m-%d") {
        let ndt = nd.and_hms_opt(0, 0, 0)?;
        return Some(DateTime::from_naive_utc_and_offset(
            ndt,
            FixedOffset::east_opt(0).unwrap(),
        ));
    }

    None
}

fn parse_bool(text: &str) -> bool {
    matches!(text, "TRUE" | "True" | "true")
}

#[cfg(test)]
pub mod tests {
    use super::*;
    use crate::core::expr::acore;
    use crate::core::expr::tests::smid_strip;
    use codespan_reporting::files::SimpleFiles;
    use std::iter;

    fn parse(text: &str) -> RcExpr {
        smid_strip(try_parse(text).expect("YAML parse failed"))
    }

    fn try_parse(text: &str) -> Result<RcExpr, SourceError> {
        let mut sm = SourceMap::new();
        let mut files = SimpleFiles::new();
        let file_id = files.add("test.yaml".to_string(), text.to_string());
        read_yaml(&mut files, &mut sm, file_id, text, false)
    }

    #[test]
    fn locations_count_bytes_and_not_characters() {
        let at = |text: &str| match try_parse(text) {
            Err(SourceError::InvalidYaml(_, _, span))
            | Err(SourceError::InvalidNumber(_, _, span)) => span.start().to_usize(),
            other => panic!("{other:?}"),
        };
        let wide = format!("a: {}\n", "é".repeat(300));
        for (text, fault) in [
            (format!("{wide}b: .inf"), ".inf"),
            (format!("{wide}b: *none"), "*none"),
            (format!("{wide}---\nb: 1"), "---"),
            (format!("b: 1\nc: .inf\n{wide}"), ".inf"),
        ] {
            assert_eq!(at(&text), text.find(fault).unwrap(), "{fault}");
        }
        assert_eq!(at(&format!("{wide}b: [")), wide.len() + 3);
    }

    /// `levels` anchored lists, each of nine aliases to the one before.
    fn nested_aliases(levels: usize) -> String {
        let mut text = "a0: &a0 x\n".to_string();
        for i in 1..=levels {
            let items = vec![format!("*a{}", i - 1); 9].join(", ");
            text += &format!("a{i}: &a{i} [{items}]\n");
        }
        text
    }

    #[test]
    fn aliases_of_aliases_have_a_limit() {
        // The last list of five levels stands for 66,430 values.
        try_parse(&nested_aliases(5)).unwrap();
        for levels in [7, 60] {
            let err = try_parse(&nested_aliases(levels)).unwrap_err();
            assert!(
                err.to_string().contains("more than 1000000 values"),
                "{err}"
            );
        }
    }

    #[test]
    fn the_alias_limit_counts_every_value_an_alias_stands_for() {
        // Each alias stands for 1,000 values: a list of a block of a key's
        // value, and 997 more.
        let text = |aliases: usize| {
            let items = "1, ".repeat(997);
            let aliases = "*a, ".repeat(aliases);
            format!("a: &a [{items}{{b: 1}}]\nc: [{aliases}]\n")
        };
        try_parse(&text(1_000)).unwrap();
        assert!(try_parse(&text(1_001)).is_err());
        // A merge stands for the values of the entries it takes in.
        let merges = |merges: usize| {
            let items = "1, ".repeat(999);
            let merges = "{<<: *a}, ".repeat(merges);
            format!("a: &a {{b: [{items}]}}\nc: [{merges}]\n")
        };
        try_parse(&merges(1_000)).unwrap();
        assert!(try_parse(&merges(1_001)).is_err());
        // Hiding a value makes no difference.
        let hidden = |merges_: usize| merges(merges_).replace("b: [", "b: !eu::suppress [");
        try_parse(&hidden(1_000)).unwrap();
        assert!(try_parse(&hidden(1_001)).is_err());
        // Values with no alias are not limited.
        try_parse(&format!("[{}]", "1, ".repeat(1_000_001))).unwrap();
    }

    #[test]
    fn a_repeated_key_moves_to_the_end() {
        let block = |kvs: &[(&str, i64)]| {
            acore::default_let((kvs.iter().map(|(k, v)| (k.to_string(), acore::num(*v)))).collect())
        };
        assert_eq!(parse("{a: 1, b: 2, a: 3}"), block(&[("b", 2), ("a", 3)]));
        assert_eq!(
            parse("{a: 1, <<: {a: 5, c: 6}, b: 2}"),
            block(&[("a", 1), ("c", 6), ("b", 2)])
        );
        assert_eq!(
            parse("<<: [{a: 1, b: 2}, {a: 3}]"),
            block(&[("b", 2), ("a", 3)])
        );
    }

    /// Eight times the keys take about eight times as long. A search of the
    /// keys before for each one makes that 64.
    #[test]
    fn a_mapping_takes_time_in_proportion_to_its_keys() {
        let time = |keys: usize| {
            let entries: Vec<String> = (0..keys).map(|i| format!("\"key{i}\": {i}")).collect();
            let text = format!("{{{}}}", entries.join(", "));
            let start = std::time::Instant::now();
            try_parse(&text).unwrap();
            start.elapsed()
        };
        let (few, many) = (time(4_000), time(32_000));
        assert!(many < few * 24, "4,000: {few:?}, 32,000: {many:?}");
    }

    const SAMPLE1: &str = "
hello: !blah world
x: y
z: !!int 1234232353
";

    #[test]
    fn a_block_scalar_at_the_end_of_the_text_has_only_its_own_line_breaks() {
        for (text, value) in [
            ("|\n  x", "x"),
            ("|\n  x\n", "x\n"),
            ("|\r\n  x", "x"),
            ("|+\n  x", "x"),
            ("|+\n  x\n\n", "x\n\n"),
            ("|-\n  x\n", "x"),
            (">\n  x\n  y", "x y"),
            ("|2\n    x\n  é", "  x\né"),
            // Spaces at the end
            ("|\n  x\n  ", "x\n"),
            ("|\n  x\n ", "x\n"),
            ("|\n  x\n   ", "x\n "),
            ("|\n  x\n\n  ", "x\n"),
            // A comment or `...` after the scalar, or in it
            ("|\n  x\n# x", "x\n"),
            ("|\n  x\n # x", "x\n"),
            ("|\n  # x", "# x"),
            ("|\n  x\n...", "x\n"),
            ("|\n  ...", "..."),
            ("|+\n  x\n\n# c\n  ", "x\n\n"),
            ("|\n  # x\n# c\n  # x", "# x\n"),
            ("|\n  x\n   \n# c\n   ", "x\n \n"),
            // No content
            ("|", ""),
            ("|\n", ""),
            ("|\r\n", ""),
            ("|\n\n\n", ""),
            ("|\n  ", ""),
            ("|+\n", ""),
            ("|+\r\n", ""),
            ("|+\n\n", "\n"),
            (">+\r\n\r\n", "\n"),
        ] {
            assert_eq!(parse(text), acore::str(value), "{text:?}");
        }
        let nested = acore::list(vec![acore::list(vec![acore::str("x\ny")])]);
        assert_eq!(parse("- - |\n    x\n    y"), nested);
        // One that is not the last value
        for text in ["- |\n  - x\n- x", "- |\n  - x\n  \n- x"] {
            let expected = acore::list(vec![acore::str("- x\n"), acore::str("x")]);
            assert_eq!(parse(text), expected, "{text:?}");
        }
    }

    #[test]
    fn json_may_be_indented_with_tabs() {
        let expected = parse("[1, {\"a\": [2]}]");
        for text in [
            "\t[1, {\"a\": [2]}]",
            "[\n\t1,\n\t{\n\t\t\"a\": [\n\t\t\t2\n\t\t]\n\t}\n]\n\t",
        ] {
            assert_eq!(parse(text), expected, "{text:?}");
        }
    }

    #[test]
    fn a_tab_may_come_before_a_value() {
        assert_eq!(parse("{\"a\":\t1}"), parse("{\"a\": 1}"));
        assert_eq!(parse("a:\tfoo\n"), parse("a: foo\n"));
        assert_eq!(parse("a: \"x:\ty\""), parse("a: \"x:\\ty\""));
    }

    /// The closing bracket may be at the indentation of the key, as in many
    /// configuration files.
    #[test]
    fn a_list_or_block_in_brackets_may_go_on_over_lines() {
        let expected = parse("x: {a: ['1'], b: {c: \"1\"}}");
        for text in [
            "x:\n  a: [\n    '1'\n  ]\n  b: {\n    \"c\": \"1\"\n  }\n",
            "x:\n  a: [\n    '1',\n  ]\n  b: {\n    c: \"1\" # c\n  }\n",
            "x:\n  a: [\n  '1'\n  ]\n  b: {\n  c: \"1\"\n  }\n",
        ] {
            assert_eq!(parse(text), expected, "{text:?}");
        }
    }

    /// Text of more than one byte a character, in each style, does not
    /// disturb what comes after it.
    #[test]
    fn positions_after_text_that_is_not_ascii_are_right() {
        let long = "é".repeat(60);
        for text in [
            format!("a: |\n  {long}\n"),
            format!("a: >\n  {long}\n"),
            format!("a: \"{long}\\n\"\n"),
        ] {
            let hidden = parse(&format!("{text}b: !eu::suppress\n  c: 1\nd:\n  e: 1\n"));
            let expected = parse(&format!(
                "a: \"{long}\\n\"\nb: !eu::suppress {{c: 1}}\nd: {{e: 1}}"
            ));
            assert_eq!(hidden, expected, "{text:?}");
            let bad = format!("{text}b: 99999999999999999999\n");
            let at = bad.find("9999").map(|i| ByteIndex(i as u32));
            match try_parse(&bad) {
                Err(SourceError::IntegerTooLarge(_, _, span)) => assert_eq!(Some(span.start()), at),
                other => panic!("{other:?}"),
            }
        }
    }

    #[test]
    fn an_unknown_anchor_after_a_block_scalar_is_an_error() {
        match try_parse("- |\n  é\n- *zz\n- 1") {
            Err(SourceError::InvalidYaml(message, _, _)) => assert_eq!(
                message,
                "while parsing node, found unknown anchor at line 3 column 3"
            ),
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn a_key_left_out_is_a_null() {
        assert_eq!(parse(": 1"), parse("\"~\": 1"));
        assert_ne!(parse("\"\": 1"), parse("\"~\": 1"));
    }

    #[test]
    pub fn test_sample() {
        let parsed = parse(SAMPLE1);
        let expected = acore::default_let(vec![
            (
                free("hello"),
                acore::meta(
                    acore::str("world"),
                    acore::block(iter::once(("tag".to_string(), acore::str("!blah")))),
                ),
            ),
            (free("x"), acore::str("y")),
            (free("z"), acore::num(1234232353_u64)),
        ]);

        assert_eq!(bound(parsed), bound(expected));
    }

    #[test]
    pub fn test_accepts_empty_input() {
        assert_eq!(bound(parse("")), bound(acore::block(iter::empty())));
    }

    #[test]
    pub fn test_parses_key_value() {
        assert_eq!(
            parse("a: !!int 1234"),
            acore::default_let(vec![(free("a"), acore::num(1234))])
        );
    }

    #[test]
    pub fn test_parses_json_data() {
        assert_eq!(
            parse(" { a: [1, 2, 3], b: {x: \"y\"} } "),
            acore::default_let(vec![
                (
                    free("a"),
                    acore::list(vec![acore::num(1), acore::num(2), acore::num(3)])
                ),
                (
                    free("b"),
                    acore::default_let(vec![(free("x"), acore::str("y"))])
                )
            ])
        );
    }

    #[test]
    pub fn test_parses_bools() {
        let sample = "a: true\nb: True\nc: TRUE\nd: false\ne: False\nf: FALSE ";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (free("a"), acore::bool_(true)),
                (free("b"), acore::bool_(true)),
                (free("c"), acore::bool_(true)),
                (free("d"), acore::bool_(false)),
                (free("e"), acore::bool_(false)),
                (free("f"), acore::bool_(false))
            ])
        );
    }

    #[test]
    pub fn test_resolves_unknown_tags() {
        assert_eq!(infer_tag_for_plain_scalar("null"), Tag::Null);
        assert_eq!(infer_tag_for_plain_scalar("Null"), Tag::Null);
        assert_eq!(infer_tag_for_plain_scalar("NULL"), Tag::Null);
        assert_eq!(infer_tag_for_plain_scalar("nULL"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar(""), Tag::Null);
        assert_eq!(infer_tag_for_plain_scalar("true"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("True"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("TRUE"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("tRUE"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("false"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("False"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("FALSE"), Tag::Bool);
        assert_eq!(infer_tag_for_plain_scalar("fALSE"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("0"), Tag::Int);
        assert_eq!(infer_tag_for_plain_scalar("0o7"), Tag::Int);
        assert_eq!(infer_tag_for_plain_scalar("0x3A"), Tag::Int);
        assert_eq!(infer_tag_for_plain_scalar("-19"), Tag::Int);
        assert_eq!(infer_tag_for_plain_scalar("0."), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar("-0.0"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar(".5"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar("+12e03"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar("-2E+05"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar(".inf"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar("-.Inf"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar("+.INF"), Tag::Float);
        assert_eq!(infer_tag_for_plain_scalar(".NAN"), Tag::Float);
    }

    // Timestamp detection tests

    #[test]
    pub fn test_detects_timestamps() {
        // Date only
        assert_eq!(infer_tag_for_plain_scalar("2023-01-15"), Tag::Timestamp);
        assert_eq!(infer_tag_for_plain_scalar("1999-12-31"), Tag::Timestamp);

        // ISO 8601 UTC
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T10:30:00Z"),
            Tag::Timestamp
        );
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T00:00:00Z"),
            Tag::Timestamp
        );

        // ISO 8601 with offset
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T10:30:00+05:00"),
            Tag::Timestamp
        );
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T10:30:00-08:00"),
            Tag::Timestamp
        );

        // Space separator (UTC)
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15 10:30:00"),
            Tag::Timestamp
        );

        // Fractional seconds
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T10:30:00.123Z"),
            Tag::Timestamp
        );
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15T10:30:00.123456Z"),
            Tag::Timestamp
        );
        assert_eq!(
            infer_tag_for_plain_scalar("2023-01-15 10:30:00.5"),
            Tag::Timestamp
        );
    }

    #[test]
    pub fn test_invalid_timestamps_fall_back_to_string() {
        // Invalid dates fall back to string
        assert_eq!(infer_tag_for_plain_scalar("2023-13-45"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("2023-02-30"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("2023-00-01"), Tag::Str);

        // Invalid times fall back to string
        assert_eq!(infer_tag_for_plain_scalar("2023-01-15T25:00:00Z"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("2023-01-15T10:60:00Z"), Tag::Str);

        // Not matching timestamp pattern at all
        assert_eq!(infer_tag_for_plain_scalar("not-a-timestamp"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("2023/01/15"), Tag::Str);
        assert_eq!(infer_tag_for_plain_scalar("15-01-2023"), Tag::Str);
    }

    #[test]
    pub fn test_parses_timestamp_yaml() {
        // Parsing YAML with timestamps should produce ZDT.PARSE calls
        let parsed = parse("ts: 2023-01-15T10:30:00Z");
        // We can't easily compare the full AST because ZDT.PARSE is a BIF call,
        // but we can verify it parses without error and produces a block
        assert!(matches!(
            &*parsed.inner,
            Expr::Let(_, _, LetType::DefaultBlockLet)
        ));
    }

    #[test]
    pub fn test_quoted_timestamps_remain_strings() {
        // Quoted strings should remain strings, not be converted to timestamps
        let parsed = parse(r#"ts: "2023-01-15T10:30:00Z""#);
        let expected = acore::default_let(vec![(free("ts"), acore::str("2023-01-15T10:30:00Z"))]);
        assert_eq!(bound(parsed), bound(expected));
    }

    #[test]
    pub fn test_normalize_timestamp() {
        // Space separator gets converted to T
        assert_eq!(
            normalize_timestamp("2023-01-15 10:30:00"),
            "2023-01-15T10:30:00Z"
        );

        // T separator preserved
        assert_eq!(
            normalize_timestamp("2023-01-15T10:30:00"),
            "2023-01-15T10:30:00Z"
        );

        // Already has timezone - no changes
        assert_eq!(
            normalize_timestamp("2023-01-15T10:30:00Z"),
            "2023-01-15T10:30:00Z"
        );
        assert_eq!(
            normalize_timestamp("2023-01-15T10:30:00+05:00"),
            "2023-01-15T10:30:00+05:00"
        );

        // Date only - no changes (no time component)
        assert_eq!(normalize_timestamp("2023-01-15"), "2023-01-15");

        // Fractional seconds with space
        assert_eq!(
            normalize_timestamp("2023-01-15 10:30:00.123"),
            "2023-01-15T10:30:00.123Z"
        );
    }

    // Anchor and alias tests

    #[test]
    pub fn test_anchor_alias_with_number() {
        let sample = "value: &val 42\nref: *val";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (free("value"), acore::num(42)),
                (free("ref"), acore::num(42))
            ])
        );
    }

    #[test]
    pub fn test_anchor_alias_with_list() {
        let sample = "items: &items [1, 2, 3]\ncopy: *items";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("items"),
                    acore::list(vec![acore::num(1), acore::num(2), acore::num(3)])
                ),
                (
                    free("copy"),
                    acore::list(vec![acore::num(1), acore::num(2), acore::num(3)])
                )
            ])
        );
    }

    #[test]
    pub fn test_anchor_alias_with_mapping() {
        let sample = "base: &base\n  x: 1\n  y: 2\nref: *base";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("base"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(2))
                    ])
                ),
                (
                    free("ref"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(2))
                    ])
                )
            ])
        );
    }

    #[test]
    pub fn test_multiple_aliases_same_anchor() {
        let sample = "source: &src hello\na: *src\nb: *src";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (free("source"), acore::str("hello")),
                (free("a"), acore::str("hello")),
                (free("b"), acore::str("hello"))
            ])
        );
    }

    #[test]
    pub fn test_undefined_alias_error() {
        let sample = "value: *undefined";
        let result = try_parse(sample);
        assert!(result.is_err(), "Expected error for undefined alias");
        let err = result.unwrap_err();
        match err {
            SourceError::InvalidYaml(msg, _, _) => {
                // The parser reports "unknown anchor" for undefined aliases
                assert!(
                    msg.contains("unknown anchor") || msg.contains("undefined alias"),
                    "Expected 'unknown anchor' or 'undefined alias' in error message, got: {msg}"
                );
            }
            _ => panic!("Expected InvalidYaml error, got: {err:?}"),
        }
    }

    #[test]
    pub fn test_nested_anchors() {
        // Anchor within an anchored structure
        let sample = "outer: &outer\n  inner: &inner 42\nref_outer: *outer\nref_inner: *inner";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("outer"),
                    acore::default_let(vec![(free("inner"), acore::num(42))])
                ),
                (
                    free("ref_outer"),
                    acore::default_let(vec![(free("inner"), acore::num(42))])
                ),
                (free("ref_inner"), acore::num(42))
            ])
        );
    }

    #[test]
    pub fn test_alias_in_list() {
        let sample = "name: &n Alice\npeople: [*n, Bob, *n]";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (free("name"), acore::str("Alice")),
                (
                    free("people"),
                    acore::list(vec![
                        acore::str("Alice"),
                        acore::str("Bob"),
                        acore::str("Alice")
                    ])
                )
            ])
        );
    }

    // Merge key tests

    #[test]
    pub fn test_merge_key_single() {
        // Single merge: <<: *alias
        let sample = "base: &base\n  x: 1\n  y: 2\nderived:\n  <<: *base\n  z: 3";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("base"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(2))
                    ])
                ),
                (
                    free("derived"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(2)),
                        (free("z"), acore::num(3))
                    ])
                )
            ])
        );
    }

    #[test]
    pub fn test_merge_key_override() {
        // Later keys override merged values
        let sample = "base: &base\n  x: 1\n  y: 2\nderived:\n  <<: *base\n  y: 99";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("base"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(2))
                    ])
                ),
                (
                    free("derived"),
                    acore::default_let(vec![
                        (free("x"), acore::num(1)),
                        (free("y"), acore::num(99))
                    ])
                )
            ])
        );
    }

    #[test]
    pub fn test_merge_key_explicit_before() {
        // Explicit keys before merge also override
        let sample = "base: &base\n  x: 1\nderived:\n  x: 99\n  <<: *base";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("base"),
                    acore::default_let(vec![(free("x"), acore::num(1))])
                ),
                (
                    free("derived"),
                    acore::default_let(vec![(free("x"), acore::num(99))])
                )
            ])
        );
    }

    #[test]
    pub fn test_merge_key_multiple() {
        // Multiple merge: <<: [*a, *b] - merge in order, later overrides earlier
        let sample = "a: &a\n  x: 1\nb: &b\n  x: 2\n  y: 3\nderived:\n  <<: [*a, *b]\n  z: 4";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![
                (
                    free("a"),
                    acore::default_let(vec![(free("x"), acore::num(1))])
                ),
                (
                    free("b"),
                    acore::default_let(vec![
                        (free("x"), acore::num(2)),
                        (free("y"), acore::num(3))
                    ])
                ),
                (
                    free("derived"),
                    acore::default_let(vec![
                        (free("x"), acore::num(2)), // from *b, overrides *a
                        (free("y"), acore::num(3)),
                        (free("z"), acore::num(4))
                    ])
                )
            ])
        );
    }

    #[test]
    pub fn test_merge_key_inline() {
        // Inline merge: <<: {key: value}
        let sample = "derived:\n  <<: {x: 1, y: 2}\n  z: 3";
        assert_eq!(
            parse(sample),
            acore::default_let(vec![(
                free("derived"),
                acore::default_let(vec![
                    (free("x"), acore::num(1)),
                    (free("y"), acore::num(2)),
                    (free("z"), acore::num(3))
                ])
            )])
        );
    }

    #[test]
    pub fn test_merge_key_invalid_target_error() {
        // Invalid merge target (non-mapping) should produce an error
        let sample = "derived:\n  <<: 42";
        let result = try_parse(sample);
        assert!(result.is_err(), "Expected error for invalid merge target");
        let err = result.unwrap_err();
        match err {
            SourceError::InvalidYaml(msg, _, span) => {
                assert!(
                    msg.contains("mapping"),
                    "Expected error about mapping, got: {msg}"
                );
                // Verify span points to the actual problematic location, not (0,0)
                // The value "42" starts at position 15 in "derived:\n  <<: 42"
                assert!(
                    span.start() != ByteIndex(0) || span.end() != ByteIndex(0),
                    "Span should not be (0,0), got: {:?}",
                    span
                );
            }
            _ => panic!("Expected InvalidYaml error, got: {err:?}"),
        }
    }

    #[test]
    pub fn test_core_schema_ints_and_floats() {
        let int = |t: &str| parse_yaml_number(t, &Tag::Int).ok();
        let float = |t: &str| parse_yaml_number(t, &Tag::Float).ok();
        assert_eq!(int("07"), Some(7.into()));
        assert_eq!(int("08"), Some(8.into()));
        assert_eq!(int("-07"), Some((-7).into()));
        assert_eq!(int("+7"), Some(7.into()));
        assert_eq!(int("0o17"), Some(15.into()));
        assert_eq!(int("0x1F"), Some(31.into()));
        assert_eq!(int("-9223372036854775808"), Some(i64::MIN.into()));
        assert_eq!(int("018446744073709551615"), Some(u64::MAX.into()));
        assert_eq!(int("0x"), None);
        assert_eq!(int("0o8"), None);
        // No sign after a prefix (`from_str_radix` alone would accept it).
        assert_eq!(int("0x+1F"), None);
        assert_eq!(int("0o+17"), None);
        assert_eq!(int("0x-1F"), None);
        // An int that fits in neither an i64 nor a u64 is an error.
        for text in [
            "18446744073709551616",
            "-9223372036854775809",
            "0x10000000000000000",
            "0o2000000000000000000000",
            &"9".repeat(60),
        ] {
            let read = parse_yaml_number(text, &Tag::Int);
            assert_eq!(read, Err(NumberError::TooLarge), "{text}");
        }
        assert!(float("18446744073709551616").unwrap().is_f64());
        assert_eq!(int("3.5"), serde_json::Number::from_f64(3.5));
        assert_eq!(float(".5"), serde_json::Number::from_f64(0.5));
        assert_eq!(float("1."), serde_json::Number::from_f64(1.0));
        assert_eq!(float("+12e03"), serde_json::Number::from_f64(12000.0));
        assert_eq!(float(".inf"), None);
        assert_eq!(float(".nan"), None);
        // Plain `07` reads as the int 7; quoted it stays a string.
        assert_eq!(
            bound(parse("a: 07")),
            bound(acore::default_let(vec![(free("a"), acore::num(7_u64))]))
        );
        assert_eq!(
            bound(parse("a: \"07\"")),
            bound(acore::default_let(vec![(free("a"), acore::str("07"))]))
        );
    }

    #[test]
    pub fn test_invalid_number_scalar_produces_error() {
        // Invalid numbers (like incomplete hex literals) should produce an
        // InvalidNumber error rather than panicking
        let sample = "value: !!int 0x";
        let result = try_parse(sample);
        assert!(result.is_err(), "Expected error for invalid number scalar");
        let err = result.unwrap_err();
        match err {
            SourceError::InvalidNumber(text, _, _) => {
                assert_eq!(text, "0x", "Expected '0x' in error, got: {text}");
            }
            _ => panic!("Expected InvalidNumber error, got: {err:?}"),
        }
    }

    /// An end-of-sequence or end-of-mapping event with nothing open to
    /// close must be reported as an error, not abort the process.
    #[test]
    pub fn test_unbalanced_end_events_are_errors_not_panics() {
        for list in [true, false] {
            let mut sm = SourceMap::new();
            let mut files = SimpleFiles::new();
            let file_id = files.add("test.yaml".to_string(), String::new());
            let source = StandIns::new("");
            let mut receiver = Receiver::new(&mut files, &mut sm, file_id, &source, false);
            if list {
                receiver.complete_list(ByteIndex(0));
            } else {
                receiver.complete_block(ByteIndex(0));
            }
            assert!(
                matches!(receiver.error, Some(SourceError::InvalidYaml(..))),
                "expected an InvalidYaml error, got {:?}",
                receiver.error
            );
        }
    }

    /// A mismatched end event (a mapping end while a sequence is open)
    /// is also an error.
    #[test]
    pub fn test_mismatched_end_event_is_an_error() {
        let mut sm = SourceMap::new();
        let mut files = SimpleFiles::new();
        let file_id = files.add("test.yaml".to_string(), String::new());
        let source = StandIns::new("");
        let mut receiver = Receiver::new(&mut files, &mut sm, file_id, &source, false);
        receiver
            .stack
            .push(Expectation::new_list(ByteIndex(0), None));
        receiver.complete_block(ByteIndex(1));
        assert!(matches!(receiver.error, Some(SourceError::InvalidYaml(..))));
    }

    /// JSON allows U+007F and the characters after it in a string, and the
    /// others have always been read.
    #[test]
    fn control_characters_are_read_as_they_are() {
        for c in "\u{1}\u{1b}\u{7f}\u{83}\u{9f}\u{fffe}\u{ffff}".chars() {
            let text = format!("x{c}é\u{e000}\u{e001}");
            let expected = acore::list(vec![acore::str(&text)]);
            let escaped = format!("x{c}é\\ue000\\ue001");
            for source in [
                format!("[\"{text}\"]"),
                format!("[\"{escaped}\"]"),
                format!("- {text}"),
                format!("- |-\n  {text}"),
            ] {
                assert_eq!(parse(&source), expected, "{source:?}");
            }
            assert_eq!(
                parse(&format!("{{\"{text}\": 1}}")),
                parse(&format!("? {text}\n: 1"))
            );
            let bad = format!("[\"{text}\", 99999999999999999999]");
            match try_parse(&bad) {
                Err(SourceError::IntegerTooLarge(_, _, span)) => {
                    assert_eq!(Some(span.start().to_usize()), bad.find('9'))
                }
                other => panic!("{other:?}"),
            }
        }
    }

    #[test]
    fn a_missing_value_is_not_called_the_end_of_the_text() {
        for (text, column) in [("[1,,2]", 4), ("[,]", 2), ("a: ,x", 4), ("{\"a\": 1,,}", 9)] {
            let err = try_parse(text).unwrap_err().to_string();
            let expected = format!("did not find expected node content at line 1 column {column}");
            assert!(err.ends_with(&expected), "{err}");
        }
    }

    /// The parser's own limit is for brackets alone.
    #[test]
    fn indented_lists_and_blocks_may_nest_deeper_than_those_in_brackets() {
        let depth = PARSER_NESTING_LIMIT + 1;
        let blocks: String = (0..depth)
            .map(|i| format!("{}a:\n", " ".repeat(i)))
            .collect();
        for text in [format!("{}x", "- ".repeat(depth)), blocks] {
            assert!(try_parse(&text).is_ok(), "{text:.20}");
        }
        let brackets = |n: usize| format!("{}{}", "[".repeat(n), "]".repeat(n));
        assert!(try_parse(&brackets(depth - 1)).is_ok());
        let err = try_parse(&brackets(depth)).unwrap_err().to_string();
        assert!(err.contains("allows 255 levels"), "{err}");
    }

    /// eu-szq54: an alias nests what its anchor names, however shallow the
    /// text is, so it counts towards the limit.
    #[test]
    pub fn test_aliases_count_towards_nesting() {
        let limit = nesting::LIMIT;
        let lists = |depth: usize| {
            let steps = nesting::steps_of_aliases(depth);
            let lines = steps.iter().map(|step| format!("- {step}\n"));
            lines.collect::<String>()
        };
        // The outer list is a level too.
        assert!(try_parse(&lists(limit - 1)).is_ok());
        assert!(matches!(
            try_parse(&lists(limit)),
            Err(SourceError::NestedTooDeeply(..))
        ));

        // A merge takes in the entries, not the block that holds them.
        for list in [false, true] {
            let mut text = "- &b {y: 1}\n- &a0 {x: 1}\n".to_string();
            for i in 1..=limit {
                let last = format!("*a{}", i - 1);
                let merged = if list { format!("[{last}, *b]") } else { last };
                text.push_str(&format!("- &a{i} {{<<: {merged}}}\n"));
            }
            assert!(try_parse(&text).is_ok(), "list: {list}");
        }
    }
}
