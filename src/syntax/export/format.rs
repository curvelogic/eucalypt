//! Source code formatter for Eucalypt
//!
//! Provides formatting capabilities with two modes:
//!
//! - **Conservative mode** (`reformat: false`): Fixes whitespace violations
//!   (e.g., tabs to spaces, trailing whitespace) while preserving the overall
//!   structure and formatting decisions of the original code. Note that this
//!   mode does not break long lines - the `line_width` setting is not used.
//!   Line endings are normalized to LF, except inside strings, where they are
//!   part of the value.
//!
//! - **Full reformat mode** (`reformat: true`): Generates canonical output
//!   from scratch using the pretty printer. Uses `line_width` for breaking
//!   decisions and applies consistent formatting rules.
//!
//! In either mode the result is parsed again and compared with the original
//! before it is returned: see [`FormatError::WouldChange`].

use crate::common::prettify::{concat_rc, intersperse_rc};
use crate::syntax::rowan::ast::{self as rowan_ast, AstToken, HasSoup};
use crate::syntax::rowan::kind::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken};
use crate::syntax::rowan::{parse_expr, parse_unit, ParseError};
use pretty::RcDoc;
use rowan::ast::AstNode;
use rowan::{NodeOrToken, TextRange, WalkEvent};
use thiserror::Error;

/// Why source could not be formatted
#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub enum FormatError {
    /// The source does not parse
    #[error("{}", .0.iter().map(|e| e.to_string()).collect::<Vec<_>>().join(", "))]
    Parse(Vec<ParseError>),
    /// The formatted text would not be the same program with the same
    /// comments, so it is withheld. This is a fault in the formatter. The
    /// range is the first place in the source that would change.
    #[error("formatting would change more than the layout here, so nothing was changed")]
    WouldChange { range: TextRange },
    /// The formatted text could not be rendered
    #[error("cannot render the formatted text: {0}")]
    Render(String),
}

/// Something formatting must keep, as listed by [`content`].
#[derive(Debug, PartialEq, Eq)]
enum Content {
    Start(SyntaxKind),
    Finish(SyntaxKind),
    Token(SyntaxKind, String),
}

/// What formatting `root` must keep, each with its range in the source: the
/// nodes and tokens in order, then the comments in order.
///
/// Nodes count as well as tokens, so that a token cannot move from one
/// expression to another unnoticed. Three things are left out:
///
/// - whitespace, and any node that holds nothing else;
/// - a comma directly between the declarations of a block or unit, which is an
///   optional separator (reformatting adds it to a one-line block and drops it
///   elsewhere). Where such a comma has a meaning, as before a shorthand field
///   in a block pattern, losing it changes the nodes around it;
/// - the unit itself, so a declaration can be compared on its own.
fn content(root: &SyntaxNode) -> Vec<(Content, TextRange)> {
    let mut code: Vec<(Content, TextRange)> = Vec::new();
    let mut comments = Vec::new();
    for event in root.preorder_with_tokens() {
        match event {
            WalkEvent::Enter(NodeOrToken::Node(n)) if n.kind() != SyntaxKind::UNIT => {
                code.push((Content::Start(n.kind()), n.text_range()));
            }
            WalkEvent::Leave(NodeOrToken::Node(n)) if n.kind() != SyntaxKind::UNIT => {
                if matches!(code.last(), Some((Content::Start(_), _))) {
                    code.pop();
                } else {
                    let end = TextRange::empty(n.text_range().end());
                    code.push((Content::Finish(n.kind()), end));
                }
            }
            WalkEvent::Enter(NodeOrToken::Token(t)) => match t.kind() {
                SyntaxKind::WHITESPACE => {}
                SyntaxKind::COMMENT => {
                    comments.push((Content::Token(t.kind(), comment_text(&t)), t.text_range()))
                }
                SyntaxKind::COMMA if separates_declarations(&t) => {}
                kind => code.push((Content::Token(kind, t.text().to_string()), t.text_range())),
            },
            _ => {}
        }
    }
    code.append(&mut comments);
    code
}

fn separates_declarations(comma: &SyntaxToken) -> bool {
    comma.parent().is_some_and(|p| {
        matches!(
            p.kind(),
            SyntaxKind::UNIT | SyntaxKind::BLOCK | SyntaxKind::BRACKET_BLOCK
        )
    })
}

/// Check that `formatted`, the tree of the formatted text, has the content of
/// `original`.
fn check_unchanged(original: &SyntaxNode, formatted: &SyntaxNode) -> Result<(), FormatError> {
    let before = content(original);
    let after = content(formatted);
    let same = before
        .iter()
        .zip(&after)
        .take_while(|((a, _), (b, _))| a == b)
        .count();
    if same == before.len() && same == after.len() {
        return Ok(());
    }
    let range = before.get(same).map_or_else(
        || TextRange::empty(original.text_range().end()),
        |(_, range)| *range,
    );
    Err(FormatError::WouldChange { range })
}

/// The text of a comment, without the whitespace at its end (a carriage return
/// in a file with CRLF line endings, for one).
fn comment_text(comment: &SyntaxToken) -> String {
    comment.text().trim_end().to_string()
}

/// The line breaks in whitespace. A carriage return on its own is one, as it
/// is for `normalize_whitespace`.
fn line_breaks(ws: &str) -> usize {
    ws.matches('\n').count() + ws.matches('\r').count() - ws.matches("\r\n").count()
}

/// The comments between a declaration (or unit metadata) and the next one.
struct Comments {
    /// Those that belong to what comes before them, as text to add to its end:
    /// one on the line where it ends, and lines that continue that one
    before: String,
    /// The others, each with whether a blank line follows it. They may be about
    /// what comes next, or stand alone.
    after: Vec<(String, bool)>,
}

/// The formatted parts of a declaration, each formatted once and shared
/// between the single-line and multi-line layouts.
#[derive(Clone)]
struct DeclParts {
    meta: Option<RcDoc<'static, ()>>,
    head: RcDoc<'static, ()>,
    body: Option<RcDoc<'static, ()>>,
}

impl DeclParts {
    /// `head: body`, without metadata (single-line block layout).
    fn into_inline(self) -> RcDoc<'static, ()> {
        let doc = self.head.append(RcDoc::text(": "));
        match self.body {
            Some(body) => doc.append(body),
            None => doc,
        }
    }

    /// Metadata on its own line, then `head: body`.
    fn into_multi_line(self) -> RcDoc<'static, ()> {
        let mut doc = RcDoc::nil();
        if let Some(meta) = self.meta {
            doc = doc.append(meta).append(RcDoc::hardline());
        }
        doc = doc.append(self.head).append(RcDoc::text(":"));
        match self.body {
            Some(body) => doc.append(RcDoc::space()).append(body),
            None => doc,
        }
    }
}

/// An expression in a list or argument tuple, with the comma or colon after it.
type SeparatedItem = (RcDoc<'static, ()>, Option<SyntaxKind>);

/// Configuration for the formatter
#[derive(Debug, Clone)]
pub struct FormatterConfig {
    /// Target line width for breaking
    pub line_width: usize,
    /// Indent size in spaces
    pub indent_size: usize,
    /// Use full reformatting mode instead of conservative
    pub reformat: bool,
}

impl Default for FormatterConfig {
    fn default() -> Self {
        Self {
            line_width: 80,
            indent_size: 2,
            reformat: false,
        }
    }
}

impl FormatterConfig {
    pub fn new(line_width: usize, indent_size: usize, reformat: bool) -> Self {
        Self {
            line_width,
            indent_size: indent_size.max(1),
            reformat,
        }
    }
}

/// Maximum number of declarations for single-line block formatting.
/// Blocks with more declarations than this always use multi-line format.
const MAX_SINGLE_LINE_DECLS: usize = 3;

/// Columns kept free after a single-line block or list, for the
/// separator or closing bracket that may follow it on the line.
const SINGLE_LINE_RESERVE: usize = 1;

/// The main formatter struct
pub struct Formatter {
    config: FormatterConfig,
    /// Sorted start offsets of every comment token in the unit being
    /// formatted, so "does this node contain a comment?" is a binary
    /// search rather than a subtree walk (which would be quadratic in
    /// nesting depth).
    comment_starts: std::cell::RefCell<Vec<rowan::TextSize>>,
}

impl Formatter {
    pub fn new(config: FormatterConfig) -> Self {
        Self {
            config,
            comment_starts: std::cell::RefCell::new(Vec::new()),
        }
    }

    /// Record the comment positions of the tree rooted at `root`.
    fn index_comments(&self, root: &SyntaxNode) {
        let mut starts: Vec<_> = root
            .descendants_with_tokens()
            .filter_map(|e| e.into_token())
            .filter(|t| t.kind() == SyntaxKind::COMMENT)
            .map(|t| t.text_range().start())
            .collect();
        starts.sort();
        *self.comment_starts.borrow_mut() = starts;
    }

    /// Does `node` contain a comment token anywhere inside it?
    fn contains_comment(&self, node: &SyntaxNode) -> bool {
        let range = node.text_range();
        let starts = self.comment_starts.borrow();
        let i = starts.partition_point(|s| *s < range.start());
        starts.get(i).is_some_and(|s| *s < range.end())
    }

    /// Source text of `node` with whitespace violations fixed but layout
    /// and comments untouched. Used instead of re-laying-out a node that
    /// contains comments, which the pretty printer cannot place (it would
    /// silently drop them).
    fn verbatim_with_comments(&self, node: &SyntaxNode) -> RcDoc<'static, ()> {
        // Trivia at the edges of a node (a trailing blank line after unit
        // metadata, say) belongs to the layout around it: keeping it would
        // add blank lines on every pass.
        let mut text = String::new();
        let mut col = 0;
        self.process_node_conservative(node, &mut text, &mut col);
        RcDoc::text(text.trim().to_string())
    }

    /// Format a Unit (top-level file)
    pub fn format_unit(&self, unit: &rowan_ast::Unit) -> Result<String, FormatError> {
        let result = self.lay_out_unit(unit)?;
        check_unchanged(unit.syntax(), &parse_unit(&result).syntax_node())?;
        Ok(result)
    }

    /// The text of [`Self::format_unit`], not yet checked against the original
    fn lay_out_unit(&self, unit: &rowan_ast::Unit) -> Result<String, FormatError> {
        self.index_comments(unit.syntax());
        let doc = self.format_unit_doc(unit);
        let mut result = self.render_doc(doc)?;
        // Ensure trailing newline
        if !result.is_empty() && !result.ends_with('\n') {
            result.push('\n');
        }
        Ok(result)
    }

    /// Format a single top-level declaration.
    ///
    /// Returns the formatted text for the declaration (without trailing
    /// newline). Used by range formatting to reformat individual
    /// declarations rather than the entire file.
    pub fn format_declaration(&self, decl: &rowan_ast::Declaration) -> Result<String, FormatError> {
        self.index_comments(&Self::root_of(decl.syntax()));
        let doc = if self.config.reformat {
            self.reformat_declaration(decl)
        } else {
            self.fix_whitespace_violations(decl.syntax())
        };
        let result = self.render_doc(doc)?;
        check_unchanged(decl.syntax(), &parse_unit(&result).syntax_node())?;
        Ok(result)
    }

    /// Format a Soup (expression)
    pub fn format_soup(&self, soup: &rowan_ast::Soup) -> Result<String, FormatError> {
        self.index_comments(&Self::root_of(soup.syntax()));
        let doc = self.format_soup_doc(soup);
        let result = self.render_doc(doc)?;
        check_unchanged(soup.syntax(), &parse_expr(&result).syntax_node())?;
        Ok(result)
    }

    fn root_of(node: &SyntaxNode) -> SyntaxNode {
        node.ancestors().last().unwrap_or_else(|| node.clone())
    }

    /// Render a document to string
    fn render_doc(&self, doc: RcDoc<'static, ()>) -> Result<String, FormatError> {
        let mut w = Vec::new();
        doc.render(self.config.line_width, &mut w)
            .map_err(|e| FormatError::Render(e.to_string()))?;
        String::from_utf8(w).map_err(|e| FormatError::Render(e.to_string()))
    }

    /// Format a Unit to a Doc
    fn format_unit_doc(&self, unit: &rowan_ast::Unit) -> RcDoc<'static, ()> {
        if self.config.reformat {
            self.reformat_unit(unit)
        } else {
            self.conservative_format_unit(unit)
        }
    }

    /// Format a Soup to a Doc
    fn format_soup_doc(&self, soup: &rowan_ast::Soup) -> RcDoc<'static, ()> {
        if self.config.reformat {
            self.reformat_soup(soup)
        } else {
            self.conservative_format_soup(soup)
        }
    }

    // ========================================================================
    // Full Reformatting Mode
    // ========================================================================

    /// Extract leading comments (including shebang) from a syntax node
    fn extract_leading_comments(&self, node: &SyntaxNode) -> Vec<String> {
        let mut comments = Vec::new();
        for child in node.children_with_tokens() {
            match child {
                rowan::NodeOrToken::Token(t) => {
                    if t.kind() == SyntaxKind::COMMENT {
                        comments.push(comment_text(&t));
                    } else if t.kind() != SyntaxKind::WHITESPACE {
                        // Stop at first non-trivia token
                        break;
                    }
                }
                rowan::NodeOrToken::Node(_) => {
                    // Stop at first node (declarations, metadata, etc.)
                    break;
                }
            }
        }
        comments
    }

    /// Sort the comments among `siblings`, up to the next node.
    ///
    /// A comment directly below one at the end of a line continues it if it is
    /// indented further than the line that `element`, the thing before them,
    /// starts on:
    ///
    /// ```text
    /// a: 1  # a note on a
    ///       # and the rest of it
    /// # about b
    /// b: 2
    /// ```
    fn sort_comments(
        &self,
        siblings: impl Iterator<Item = SyntaxElement>,
        element: &SyntaxElement,
    ) -> Comments {
        let mut found = Comments {
            before: String::new(),
            after: Vec::new(),
        };
        // Since the last comment, if any: the last whitespace, and the line
        // breaks in all of it
        let mut gap = String::new();
        let mut breaks = 0;
        // Found only once a comment needs it: a line can hold any number of
        // declarations, but only its last has a comment at its end.
        let mut indent = None;
        for token in siblings.map_while(|s| s.into_token()) {
            match token.kind() {
                SyntaxKind::WHITESPACE => {
                    let n = line_breaks(token.text());
                    breaks += n;
                    if n > 1 {
                        if let Some(last) = found.after.last_mut() {
                            last.1 = true;
                        }
                    }
                    gap = self.normalize_whitespace(token.text(), 0);
                }
                SyntaxKind::COMMENT => {
                    let continues = !found.before.is_empty()
                        && breaks == 1
                        && gap.starts_with('\n')
                        && gap.len() - 1 > *indent.get_or_insert_with(|| self.line_indent(element));
                    if found.after.is_empty() && (breaks == 0 || continues) {
                        if gap.is_empty() {
                            gap.push(' ');
                        }
                        found.before.push_str(&gap);
                        found.before.push_str(&comment_text(&token));
                    } else {
                        found.after.push((comment_text(&token), false));
                    }
                    gap.clear();
                    breaks = 0;
                }
                // A comma between declarations
                _ => {}
            }
        }
        found
    }

    /// The indentation of the line that `element` starts on.
    fn line_indent(&self, element: &SyntaxElement) -> usize {
        let first = match element {
            NodeOrToken::Node(n) => n.first_token(),
            NodeOrToken::Token(t) => Some(t.clone()),
        };
        let mut prev = first.and_then(|t| t.prev_token());
        while let Some(t) = prev {
            prev = t.prev_token();
            if t.kind() == SyntaxKind::WHITESPACE && (line_breaks(t.text()) > 0 || prev.is_none()) {
                let ws = self.normalize_whitespace(t.text(), 0);
                return ws.rsplit('\n').next().map_or(0, str::len);
            }
            // The line starts inside a string
            if t.kind() != SyntaxKind::WHITESPACE && line_breaks(t.text()) > 0 {
                return 0;
            }
        }
        0
    }

    fn reformat_unit(&self, unit: &rowan_ast::Unit) -> RcDoc<'static, ()> {
        if Self::holds_unknown_child(unit.syntax()) {
            return self.verbatim_with_comments(unit.syntax());
        }

        // Joined as a balanced tree at the end: a unit can hold any number of
        // declarations and comments (eu-sll1u).
        let mut docs = Vec::new();

        // Preserve leading comments (including shebang) as a single header block
        let leading_comments = self.extract_leading_comments(unit.syntax());
        if !leading_comments.is_empty() {
            for comment in &leading_comments {
                docs.push(RcDoc::text(comment.clone()));
                docs.push(RcDoc::hardline());
            }
            // Add blank line after leading comments section
            docs.push(RcDoc::hardline());
        }

        // Handle metadata if present
        if let Some(meta) = unit.meta() {
            // The parser puts comments that follow the metadata (up to the
            // first declaration) inside the metadata soup. Emit them as
            // comments of the declaration, not as part of the metadata.
            let (meta_doc, comments) = self.split_meta_trailing_comments(&meta);
            docs.push(meta_doc);
            docs.push(RcDoc::text(comments.before));
            docs.push(RcDoc::hardline());
            docs.push(RcDoc::hardline());
            for (comment, blank_after) in comments.after {
                docs.push(RcDoc::text(comment));
                docs.push(RcDoc::hardline());
                if blank_after {
                    docs.push(RcDoc::hardline());
                }
            }
        }

        // Format each declaration with the comments that belong to it.
        //
        // Comments before the first declaration are already emitted: as the
        // header by extract_leading_comments, or, after unit metadata, by
        // split_meta_trailing_comments.
        let mut leading: Vec<(String, bool)> = Vec::new();
        for (i, decl) in unit.declarations().enumerate() {
            if i > 0 {
                // Blank line between declarations
                docs.push(RcDoc::hardline());
                docs.push(RcDoc::hardline());
            }
            for (comment, blank_after) in leading {
                docs.push(RcDoc::text(comment));
                docs.push(RcDoc::hardline());
                if blank_after {
                    docs.push(RcDoc::hardline());
                }
            }

            docs.push(self.reformat_declaration(&decl));
            let element = NodeOrToken::Node(decl.syntax().clone());
            let siblings = std::iter::successors(decl.syntax().next_sibling_or_token(), |s| {
                s.next_sibling_or_token()
            });
            let comments = self.sort_comments(siblings, &element);
            docs.push(RcDoc::text(comments.before));
            leading = comments.after;
        }

        // Comments after the last declaration belong to no declaration.
        for (comment, _) in leading {
            docs.push(RcDoc::hardline());
            docs.push(RcDoc::text(comment));
        }

        concat_rc(docs)
    }

    /// Unit metadata, split from the comments that trail it inside its soup.
    fn split_meta_trailing_comments(
        &self,
        meta: &rowan_ast::BlockMetadata,
    ) -> (RcDoc<'static, ()>, Comments) {
        let none = Comments {
            before: String::new(),
            after: Vec::new(),
        };
        let Some(soup) = meta.soup() else {
            return (RcDoc::nil(), none);
        };
        let children: Vec<_> = soup.syntax().children_with_tokens().collect();
        // The metadata itself ends at the last child that is not trivia
        let end = children
            .iter()
            .rposition(|c| !c.kind().is_trivial())
            .map_or(0, |last| last + 1);
        let trailing = &children[end..];
        if end == 0 || trailing.iter().all(|c| c.kind() != SyntaxKind::COMMENT) {
            return (self.reformat_block_metadata(meta), none);
        }
        let comments = self.sort_comments(trailing.iter().cloned(), &children[end - 1]);

        let mut text = String::new();
        let mut col = 0;
        for c in &children[..end] {
            match c {
                rowan::NodeOrToken::Node(n) => {
                    self.process_node_conservative(n, &mut text, &mut col)
                }
                rowan::NodeOrToken::Token(t) => {
                    self.process_token_conservative(t, &mut text, &mut col)
                }
            }
        }
        (RcDoc::text(text.trim().to_string()), comments)
    }

    fn reformat_declaration(&self, decl: &rowan_ast::Declaration) -> RcDoc<'static, ()> {
        if self.contains_comment(decl.syntax()) {
            return self.verbatim_with_comments(decl.syntax());
        }
        self.declaration_parts(decl).into_multi_line()
    }

    /// Format each part of a declaration once, so a caller choosing
    /// between layouts does not format the body twice (which would make
    /// nested blocks exponential).
    fn declaration_parts(&self, decl: &rowan_ast::Declaration) -> DeclParts {
        DeclParts {
            meta: decl.meta().map(|m| self.reformat_decl_metadata(&m)),
            head: decl
                .head()
                .map(|h| self.reformat_decl_head(&h))
                .unwrap_or_else(RcDoc::nil),
            body: decl
                .body()
                .and_then(|b| b.soup())
                .map(|soup| self.reformat_soup(&soup)),
        }
    }

    fn reformat_decl_head(&self, head: &rowan_ast::DeclarationHead) -> RcDoc<'static, ()> {
        if let rowan_ast::DeclarationKind::Destructure(pattern) = head.classify_declaration() {
            return self.reformat_element(&pattern);
        }
        let docs = head.syntax().children().map(|child| {
            // `(x + y)` and the like. A bracket pair is written as it stands.
            if let Some(pe) = rowan_ast::ParenExpr::cast(child.clone()) {
                self.reformat_paren_expr(&pe)
            } else if let Some(at) = rowan_ast::ApplyTuple::cast(child.clone()) {
                self.reformat_apply_tuple(&at)
            } else {
                self.verbatim_with_comments(&child)
            }
        });
        concat_rc(docs)
    }

    /// Lay out an expression on one line, with the spacing of the source.
    ///
    /// What an operator is (prefix, postfix, binary) is not known here, and the
    /// spacing is what tells a reader. So a gap is always kept, as one space:
    /// two operators, or an operator and a name, may not be the same tokens
    /// without it. A gap is only added, and never beside a dot or inside a
    /// call, nor on the tight side of an operator that has a gap on its other
    /// side (`x + -y`).
    fn reformat_soup(&self, soup: &rowan_ast::Soup) -> RcDoc<'static, ()> {
        if self.contains_comment(soup.syntax()) {
            return self.verbatim_with_comments(soup.syntax());
        }

        /// What decides the space beside an item
        #[derive(Clone, Copy, PartialEq)]
        enum Item {
            Dot,
            Operator,
            Call,
            Comma,
            Operand,
        }
        // Each item with whether whitespace comes before it
        let mut items: Vec<(Item, bool, RcDoc<'static, ()>)> = Vec::new();
        let mut gap = false;
        for child in soup.syntax().children_with_tokens() {
            let (item, doc) = match child {
                NodeOrToken::Token(t) => match t.kind() {
                    SyntaxKind::WHITESPACE => {
                        gap = true;
                        continue;
                    }
                    // Written by `reformat_decl_metadata`
                    SyntaxKind::BACKTICK => continue,
                    // Between the names of a `{x, y}` block pattern
                    SyntaxKind::COMMA => (Item::Comma, RcDoc::text(",")),
                    _ => return self.verbatim_with_comments(soup.syntax()),
                },
                NodeOrToken::Node(n) => {
                    let Some(elem) = rowan_ast::Element::cast(n) else {
                        return self.verbatim_with_comments(soup.syntax());
                    };
                    let item = match elem.as_operator_identifier() {
                        Some(op) if op.syntax().text() == "." => Item::Dot,
                        Some(_) => Item::Operator,
                        None if matches!(elem, rowan_ast::Element::ApplyTuple(_)) => Item::Call,
                        None => Item::Operand,
                    };
                    (item, self.reformat_element(&elem))
                }
            };
            items.push((item, gap && !items.is_empty(), doc));
            gap = false;
        }

        // An operator with an operand written tight on each side: `1+2`
        let tight_binary = |i: usize| {
            let operand = |i: usize| matches!(items[i].0, Item::Operand | Item::Call);
            items[i].0 == Item::Operator
                && i > 0
                && i + 1 < items.len()
                && !items[i].1
                && !items[i + 1].1
                && operand(i - 1)
                && operand(i + 1)
        };

        let mut docs = Vec::new();
        for (i, (item, gap, doc)) in items.iter().enumerate() {
            let space = i > 0
                && match (items[i - 1].0, *item) {
                    (_, Item::Comma) => false,
                    (Item::Comma, _) => true,
                    _ if *gap => true,
                    (_, Item::Call) | (Item::Dot, _) | (_, Item::Dot) => false,
                    (Item::Operator, _) => tight_binary(i - 1),
                    (_, Item::Operator) => tight_binary(i),
                    _ => true,
                };
            if space {
                docs.push(RcDoc::space());
            }
            docs.push(doc.clone());
        }
        concat_rc(docs)
    }

    fn reformat_element(&self, elem: &rowan_ast::Element) -> RcDoc<'static, ()> {
        match elem {
            rowan_ast::Element::Lit(lit) => self.reformat_literal(lit),
            rowan_ast::Element::Block(block) => self.reformat_block(block),
            rowan_ast::Element::List(list) => self.reformat_list(list),
            rowan_ast::Element::ParenExpr(pe) => self.reformat_paren_expr(pe),
            rowan_ast::Element::Name(name) => self.reformat_name(name),
            rowan_ast::Element::StringPattern(sp) => self.reformat_string_pattern(sp),
            rowan_ast::Element::CStringPattern(csp) => {
                // For now, preserve c-string patterns as-is
                RcDoc::text(csp.syntax().text().to_string())
            }
            rowan_ast::Element::RawStringPattern(rsp) => {
                // For now, preserve raw string patterns as-is
                RcDoc::text(rsp.syntax().text().to_string())
            }
            rowan_ast::Element::ApplyTuple(at) => self.reformat_apply_tuple(at),
            rowan_ast::Element::BracketExpr(be) => {
                // Preserve bracket expressions as-is from source text
                self.verbatim_with_comments(be.syntax())
            }
            rowan_ast::Element::BracketBlock(bb) => {
                // Preserve bracket blocks as-is from source text
                self.verbatim_with_comments(bb.syntax())
            }
        }
    }

    fn reformat_literal(&self, lit: &rowan_ast::Literal) -> RcDoc<'static, ()> {
        // Literals are preserved as-is
        RcDoc::text(lit.syntax().text().to_string())
    }

    fn reformat_name(&self, name: &rowan_ast::Name) -> RcDoc<'static, ()> {
        RcDoc::text(name.syntax().text().to_string())
    }

    /// Whether a block or unit holds something other than metadata and
    /// declarations, such as the shorthand field `m` in the block pattern
    /// `{k: kk, m}`, which laying out only those would lose.
    fn holds_unknown_child(node: &SyntaxNode) -> bool {
        node.children()
            .any(|n| !matches!(n.kind(), SyntaxKind::BLOCK_META | SyntaxKind::DECLARATION))
    }

    fn reformat_block(&self, block: &rowan_ast::Block) -> RcDoc<'static, ()> {
        if self.contains_comment(block.syntax()) || Self::holds_unknown_child(block.syntax()) {
            return self.verbatim_with_comments(block.syntax());
        }
        let decls: Vec<_> = block.declarations().collect();
        let meta = block.meta().map(|m| self.reformat_block_metadata(&m));

        if decls.is_empty() {
            // A block with only metadata (e.g. the `{x y}` shorthand) keeps it.
            return match meta {
                Some(meta) => RcDoc::text("{ ").append(meta).append(RcDoc::text(" }")),
                None => RcDoc::text("{ }"),
            };
        }

        let parts: Vec<_> = decls.iter().map(|d| self.declaration_parts(d)).collect();

        // Cheap structural checks first. Declaration metadata is only
        // emitted in the multi-line layout.
        let may_single_line = decls.len() <= MAX_SINGLE_LINE_DECLS
            && !self.has_nested_block(block)
            && parts.iter().all(|p| p.meta.is_none());

        if may_single_line {
            // Single line: { meta a: 1, b: 2 }
            let mut docs = vec![RcDoc::text("{ ")];
            if let Some(meta) = meta.clone() {
                docs.push(meta);
                docs.push(RcDoc::space());
            }
            for (i, part) in parts.iter().cloned().enumerate() {
                if i > 0 {
                    docs.push(RcDoc::text(", "));
                }
                docs.push(part.into_inline());
            }
            docs.push(RcDoc::text(" }"));
            let multi = self.multi_line_block(meta, parts);
            return self.fit_or_break(concat_rc(docs), multi);
        }

        self.multi_line_block(meta, parts)
    }

    /// `{`, then the metadata and each declaration on a line of its own,
    /// indented, then `}`.
    fn multi_line_block(
        &self,
        meta: Option<RcDoc<'static, ()>>,
        parts: Vec<DeclParts>,
    ) -> RcDoc<'static, ()> {
        let indent = self.config.indent_size;
        let mut inner_docs = Vec::new();
        if let Some(meta) = meta {
            inner_docs.push(meta);
        }
        inner_docs.extend(parts.into_iter().map(DeclParts::into_multi_line));

        let inner = intersperse_rc(inner_docs, RcDoc::hardline());

        // Nest includes the leading hardline so first line gets indented too
        RcDoc::text("{")
            .append(RcDoc::hardline().append(inner).nest(indent as isize))
            .append(RcDoc::hardline())
            .append(RcDoc::text("}"))
    }

    /// `flat` where it fits on its line, else `multi`.
    ///
    /// The choice is made when the document is rendered, from the column
    /// `flat` would start at, so a block or list nested well into a line is
    /// measured against the room actually left. Only the construct's own
    /// extent is measured (plus a column for a following separator): the
    /// text around it on the line cannot be broken, so breaking the
    /// construct because of it would not shorten the line. Nor is it
    /// broken when the indentation of its items would already reach the
    /// width: that would only add lines that do not fit either.
    ///
    /// `flat` is measured once here; documents are reference counted, so
    /// handing either layout out on each render is cheap. Any single-line
    /// choices inside `flat` are consistent with it: a construct that fits
    /// leaves room for everything inside it.
    fn fit_or_break(
        &self,
        flat: RcDoc<'static, ()>,
        multi: RcDoc<'static, ()>,
    ) -> RcDoc<'static, ()> {
        let width = self.flat_width(&flat);
        if width == usize::MAX {
            return multi;
        }
        let limit = self.config.line_width;
        let indent = self.config.indent_size;
        RcDoc::column(move |col| {
            let fits = col
                .saturating_add(width)
                .saturating_add(SINGLE_LINE_RESERVE)
                <= limit;
            let (flat, multi) = (flat.clone(), multi.clone());
            RcDoc::nesting(move |ind| {
                if fits || ind.saturating_add(indent) >= limit {
                    flat.clone()
                } else {
                    multi.clone()
                }
            })
        })
    }

    fn reformat_list(&self, list: &rowan_ast::List) -> RcDoc<'static, ()> {
        if self.contains_comment(list.syntax()) {
            return self.verbatim_with_comments(list.syntax());
        }
        let Some(items) = self.separated_items(list.syntax()) else {
            return self.verbatim_with_comments(list.syntax());
        };

        if items.is_empty() {
            return RcDoc::text("[]");
        }

        // Single line: [a, b, c]
        let flat = RcDoc::text("[")
            .append(Self::on_one_line(&items))
            .append(RcDoc::text("]"));

        // Cons patterns, `[x : xs]` or `[a, b : rest]`, stay on one line.
        if list.is_cons_pattern() {
            return flat;
        }

        // Multi-line - same pattern as blocks for consistent indentation
        let indent = self.config.indent_size;
        let docs = items.into_iter().map(|(doc, sep)| match sep {
            Some(_) => doc.append(RcDoc::text(",")),
            None => doc,
        });
        let inner = intersperse_rc(docs, RcDoc::hardline());
        let multi = RcDoc::text("[")
            .append(RcDoc::hardline().append(inner).nest(indent as isize))
            .append(RcDoc::hardline())
            .append(RcDoc::text("]"));

        self.fit_or_break(flat, multi)
    }

    /// The expressions in a list or argument tuple, each with the comma or
    /// colon after it. `None` if it holds anything else, or an empty
    /// expression.
    fn separated_items(&self, node: &SyntaxNode) -> Option<Vec<SeparatedItem>> {
        let mut items: Vec<SeparatedItem> = Vec::new();
        for child in node.children_with_tokens() {
            match child {
                NodeOrToken::Node(n) => {
                    let soup = rowan_ast::Soup::cast(n)?;
                    soup.elements().next()?;
                    items.push((self.reformat_soup(&soup), None));
                }
                NodeOrToken::Token(t)
                    if matches!(t.kind(), SyntaxKind::COMMA | SyntaxKind::COLON) =>
                {
                    let (_, sep) = items.last_mut()?;
                    if sep.replace(t.kind()).is_some() {
                        return None;
                    }
                }
                NodeOrToken::Token(_) => {}
            }
        }
        Some(items)
    }

    /// `a, b : c`
    fn on_one_line(items: &[SeparatedItem]) -> RcDoc<'static, ()> {
        let mut docs = Vec::new();
        for (i, (doc, sep)) in items.iter().enumerate() {
            docs.push(doc.clone());
            let last = i + 1 == items.len();
            docs.push(match sep {
                Some(SyntaxKind::COLON) => RcDoc::text(" : "),
                Some(_) if last => RcDoc::text(","),
                Some(_) => RcDoc::text(", "),
                None => RcDoc::nil(),
            });
        }
        concat_rc(docs)
    }

    fn reformat_paren_expr(&self, pe: &rowan_ast::ParenExpr) -> RcDoc<'static, ()> {
        if self.contains_comment(pe.syntax()) {
            return self.verbatim_with_comments(pe.syntax());
        }
        let inner = pe
            .soup()
            .map(|s| self.reformat_soup(&s))
            .unwrap_or_else(RcDoc::nil);
        RcDoc::text("(").append(inner).append(RcDoc::text(")"))
    }

    fn reformat_apply_tuple(&self, at: &rowan_ast::ApplyTuple) -> RcDoc<'static, ()> {
        if self.contains_comment(at.syntax()) {
            return self.verbatim_with_comments(at.syntax());
        }
        // Juxtaposed apply sugar: `f{...}` and `f[...]` must be preserved as such,
        // as must shorthand patterns like `{x y}` in it.
        if at.is_block_apply() || at.is_list_apply() {
            return self.verbatim_with_comments(at.syntax());
        }

        match self.separated_items(at.syntax()) {
            Some(items) => RcDoc::text("(")
                .append(Self::on_one_line(&items))
                .append(RcDoc::text(")")),
            None => self.verbatim_with_comments(at.syntax()),
        }
    }

    fn reformat_string_pattern(&self, sp: &rowan_ast::StringPattern) -> RcDoc<'static, ()> {
        // String patterns are preserved as-is
        RcDoc::text(sp.syntax().text().to_string())
    }

    /// Block (and unit) metadata is a bare expression before the first
    /// declaration — unlike declaration metadata it has no backtick, so
    /// emitting one would turn it into metadata on the next declaration.
    fn reformat_block_metadata(&self, meta: &rowan_ast::BlockMetadata) -> RcDoc<'static, ()> {
        if let Some(soup) = meta.soup() {
            self.reformat_soup(&soup)
        } else {
            RcDoc::nil()
        }
    }

    fn reformat_decl_metadata(&self, meta: &rowan_ast::DeclarationMetadata) -> RcDoc<'static, ()> {
        if let Some(soup) = meta.soup() {
            RcDoc::text("` ").append(self.reformat_soup(&soup))
        } else {
            RcDoc::nil()
        }
    }

    // ========================================================================
    // Conservative Mode
    // ========================================================================

    fn conservative_format_unit(&self, unit: &rowan_ast::Unit) -> RcDoc<'static, ()> {
        // In conservative mode, we preserve structure but fix violations
        self.fix_whitespace_violations(unit.syntax())
    }

    fn conservative_format_soup(&self, soup: &rowan_ast::Soup) -> RcDoc<'static, ()> {
        self.fix_whitespace_violations(soup.syntax())
    }

    /// Fix whitespace violations in a syntax node
    fn fix_whitespace_violations(&self, node: &SyntaxNode) -> RcDoc<'static, ()> {
        let mut result = String::new();
        let mut line_col: usize = 0;
        self.process_node_conservative(node, &mut result, &mut line_col);
        RcDoc::text(result)
    }

    fn process_node_conservative(
        &self,
        node: &SyntaxNode,
        result: &mut String,
        line_col: &mut usize,
    ) {
        for child in node.children_with_tokens() {
            match child {
                rowan::NodeOrToken::Node(n) => {
                    self.process_node_conservative(&n, result, line_col);
                }
                rowan::NodeOrToken::Token(t) => {
                    self.process_token_conservative(&t, result, line_col);
                }
            }
        }
    }

    fn process_token_conservative(
        &self,
        token: &SyntaxToken,
        result: &mut String,
        line_col: &mut usize,
    ) {
        let text = token.text();
        let kind = token.kind();

        match kind {
            SyntaxKind::WHITESPACE if Self::in_interpolation(token) => {
                // Whitespace inside a string interpolation (target or format
                // spec) is part of the string's meaning: keep it byte for byte.
                for c in text.chars() {
                    if c == '\n' {
                        *line_col = 0;
                    } else {
                        *line_col += 1;
                    }
                }
                result.push_str(text);
            }
            SyntaxKind::COMMENT => {
                let comment = comment_text(token);
                *line_col += comment.chars().count();
                result.push_str(&comment);
            }
            SyntaxKind::WHITESPACE => {
                // Convert tabs to spaces and strip whitespace at line ends
                let mut normalized = self.normalize_whitespace(text, *line_col);
                if token.next_token().is_none() {
                    // The end of the text is the end of its last line
                    trim_line_end(&mut normalized);
                }
                // Update line_col based on normalized output
                for c in normalized.chars() {
                    if c == '\n' {
                        *line_col = 0;
                    } else {
                        *line_col += 1;
                    }
                }
                result.push_str(&normalized);
            }
            SyntaxKind::COLON => {
                // Colon preserved as-is; spacing is handled by surrounding whitespace tokens
                result.push_str(text);
                *line_col += text.len();
            }
            SyntaxKind::COMMA => {
                // Comma preserved as-is; spacing is handled by surrounding whitespace tokens
                result.push_str(text);
                *line_col += text.len();
            }
            _ => {
                // Update line_col tracking
                for c in text.chars() {
                    if c == '\n' {
                        *line_col = 0;
                    } else {
                        *line_col += 1;
                    }
                }
                result.push_str(text);
            }
        }
    }

    fn in_interpolation(token: &SyntaxToken) -> bool {
        token
            .parent_ancestors()
            .any(|n| n.kind() == SyntaxKind::STRING_INTERPOLATION)
    }

    /// Normalize whitespace: convert tabs to spaces while preserving alignment,
    /// and drop whitespace at the end of a line
    /// line_col is the column position at the start of this whitespace token
    fn normalize_whitespace(&self, ws: &str, line_col: usize) -> String {
        let mut result = String::new();
        let mut col = line_col;

        // Standard tab width for alignment preservation
        const TAB_WIDTH: usize = 8;

        let mut chars = ws.chars().peekable();
        while let Some(c) = chars.next() {
            match c {
                // Line endings become LF: CR LF, and a CR on its own, which
                // may be all that separates two declarations
                '\r' if chars.peek() == Some(&'\n') => {}
                '\n' | '\r' => {
                    trim_line_end(&mut result);
                    result.push('\n');
                    col = 0;
                }
                '\t' => {
                    // Convert tab to spaces (align to standard 8-character tab stops)
                    // This preserves the alignment intent of the original author
                    let next_tab_stop = ((col / TAB_WIDTH) + 1) * TAB_WIDTH;
                    let spaces = next_tab_stop - col;
                    for _ in 0..spaces {
                        result.push(' ');
                    }
                    col = next_tab_stop;
                }
                ' ' => {
                    result.push(' ');
                    col += 1;
                }
                _ => {
                    result.push(c);
                    col += 1;
                }
            }
        }

        // In conservative mode, we preserve whitespace structure to maintain alignment.
        // Within a line only tabs are converted, keeping the overall spacing intent.

        result
    }

    // ========================================================================
    // Helper Methods
    // ========================================================================

    /// Width of `doc` laid out on one line: the length of its formatted
    /// text, or `usize::MAX` if it contains a line break.
    ///
    /// Layout decisions are made on the formatted text rather than the
    /// original source, so they depend only on the syntax tree and a
    /// second pass makes the same decisions (idempotence).
    fn flat_width(&self, doc: &RcDoc<'static, ()>) -> usize {
        // Rendering stops as soon as the text passes the line width or
        // contains a break, so the cost of a layout decision is bounded by
        // the line width rather than by the size of the subtree (deeply
        // nested input would otherwise be quadratic).
        struct Capped {
            buf: Vec<u8>,
            cap: usize,
        }
        impl std::io::Write for Capped {
            fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
                if bytes.contains(&b'\n') || self.buf.len() + bytes.len() > self.cap {
                    return Err(std::io::Error::other("too wide"));
                }
                self.buf.extend_from_slice(bytes);
                Ok(bytes.len())
            }
            fn flush(&mut self) -> std::io::Result<()> {
                Ok(())
            }
        }
        // Bytes bound characters from above, so this never cuts a fitting
        // layout short.
        let mut out = Capped {
            buf: Vec::new(),
            cap: self.config.line_width.saturating_mul(4).max(1),
        };
        if doc.render(usize::MAX, &mut out).is_err() {
            return usize::MAX;
        }
        match String::from_utf8(out.buf) {
            // Display width, as the renderer measures columns.
            Ok(text) => unicode_width::UnicodeWidthStr::width(text.as_str()),
            _ => usize::MAX,
        }
    }

    fn has_nested_block(&self, block: &rowan_ast::Block) -> bool {
        // Block metadata can nest a block at any depth (`{ f({a: 1}) a: 1 }`).
        let meta_has_block = block.meta().is_some_and(|m| {
            m.syntax()
                .descendants()
                .any(|n| n.kind() == SyntaxKind::BLOCK)
        });
        if meta_has_block {
            return true;
        }
        for decl in block.declarations() {
            if let Some(body) = decl.body() {
                if let Some(soup) = body.soup() {
                    for elem in soup.elements() {
                        if matches!(elem, rowan_ast::Element::Block(_)) {
                            return true;
                        }
                    }
                }
            }
        }
        false
    }
}

/// Remove the whitespace at the end of the last line of `text`.
fn trim_line_end(text: &mut String) {
    let end = text.trim_end_matches(|c: char| c != '\n' && c.is_whitespace());
    text.truncate(end.len());
}

/// Format a source file
pub fn format_source(source: &str, config: &FormatterConfig) -> Result<String, FormatError> {
    let parsed = parse_unit(source);
    if !parsed.errors().is_empty() {
        return Err(FormatError::Parse(parsed.errors().clone()));
    }

    let unit = parsed.tree();
    let formatter = Formatter::new(config.clone());
    formatter.format_unit(&unit)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_normalize_whitespace_tabs() {
        let config = FormatterConfig::default();
        let formatter = Formatter::new(config);

        // Tab at column 0 -> 8 spaces (standard tab width)
        let result = formatter.normalize_whitespace("\t", 0);
        assert_eq!(result, "        ");

        // Space then tab at column 0: space puts us at col 1, tab aligns to col 8
        let result = formatter.normalize_whitespace(" \t", 0);
        assert_eq!(result, "        "); // 1 space + 7 more = 8 total

        // Tab at column 1 -> 7 spaces to reach next tab stop (col 8)
        let result = formatter.normalize_whitespace("\t", 1);
        assert_eq!(result, "       ");

        // Tab at column 8 (already at tab stop) -> 8 spaces to reach col 16
        let result = formatter.normalize_whitespace("\t", 8);
        assert_eq!(result, "        ");

        // Tab at column 3 -> 5 spaces to reach next tab stop (col 8)
        let result = formatter.normalize_whitespace("\t", 3);
        assert_eq!(result, "     ");
    }

    #[test]
    fn test_normalize_whitespace_preserves_spaces() {
        let config = FormatterConfig::default();
        let formatter = Formatter::new(config);

        // Conservative mode preserves spaces to maintain alignment
        let result = formatter.normalize_whitespace("     ", 0);
        assert_eq!(result, "     ");

        // Mixed tabs and spaces: tab expanded (to 8), then spaces preserved
        let result = formatter.normalize_whitespace("\t    ", 0);
        assert_eq!(result, "            "); // 8 (from tab) + 4 spaces = 12 spaces
    }

    /// Format `source` and check that the result is `expected`, and that
    /// formatting it again changes nothing.
    fn assert_formats(reformat: bool, source: &str, expected: &str) {
        let config = FormatterConfig::new(80, 2, reformat);
        assert_eq!(
            format_source(source, &config).as_deref(),
            Ok(expected),
            "formatting {source:?}"
        );
        assert_eq!(
            format_source(expected, &config).as_deref(),
            Ok(expected),
            "formatting {source:?} a second time"
        );
    }

    fn assert_reformats(cases: &[(&str, &str)]) {
        for (source, expected) in cases {
            assert_formats(true, source, expected);
        }
    }

    fn assert_kept(sources: &[&str]) {
        for source in sources {
            assert_formats(true, source, source);
        }
    }

    // ---- Conservative mode ----

    #[test]
    fn conservative_mode_keeps_the_layout() {
        for source in [
            "x:  1\ny:2\n",
            "obj: {\n    a: 1, b: 2\n}\n",
            "x: 1\n\n\n\ny: 2\n",
            "a: x ! - - y # c\n# d\n",
            "f({k: kk, m}): [kk, m]\n",
        ] {
            assert_formats(false, source, source);
        }
        assert_formats(
            false,
            "obj: {\n\ta:\t1\n}",
            "obj: {\n        a:      1\n}\n",
        );
    }

    #[test]
    fn conservative_mode_strips_trailing_whitespace() {
        assert_formats(
            false,
            "a: 1  \n  \nb: 2 # c \t\nc: {  \n  d: 1\t\n}  \n  ",
            "a: 1\n\nb: 2 # c\nc: {\n  d: 1\n}\n",
        );
        // In a string it is part of the value.
        assert_formats(false, "a: \"x  \ny\"\n", "a: \"x  \ny\"\n");
    }

    #[test]
    fn line_endings_become_lf_outside_strings() {
        for reformat in [false, true] {
            assert_formats(
                reformat,
                "a: \"x\r\ny\" # c\r\n\r\n# d\r\nb: 2\r\n",
                "a: \"x\r\ny\" # c\n\n# d\nb: 2\n",
            );
            // A carriage return alone may be all that parts two declarations.
            assert_formats(reformat, "a: x\r\rb: 2\n", "a: x\n\nb: 2\n");
        }
    }

    // ---- Reformat mode ----

    #[test]
    fn layout_of_blocks_and_lists() {
        assert_reformats(&[
            ("x:1\n", "x: 1\n"),
            ("e: {}\n", "e: { }\n"),
            ("e: [ ]\n", "e: []\n"),
            ("xs: [1,2 , 3]\n", "xs: [1, 2, 3]\n"),
            ("o: {a:1}\n", "o: { a: 1 }\n"),
            ("données: { é : 42 }\n", "données: { é: 42 }\n"),
            ("a: { b: { c: 1 } }\n", "a: {\n  b: { c: 1 }\n}\n"),
            // The commas between declarations are optional, and follow the
            // layout.
            ("a: 1, b: 2\n\n\n\nc: 3   \n", "a: 1\n\nb: 2\n\nc: 3\n"),
            ("x: { a: 1 b: 2, }\n", "x: { a: 1, b: 2 }\n"),
            (
                "x: { a: 1, b: 2, c: 3, d: 4 }\n",
                "x: {\n  a: 1\n  b: 2\n  c: 3\n  d: 4\n}\n",
            ),
        ]);
    }

    #[test]
    fn trailing_commas_are_kept() {
        assert_reformats(&[
            ("xs: [1,2,]\n", "xs: [1, 2,]\n"),
            ("y: f(1,2,)\n", "y: f(1, 2,)\n"),
            (
                "xs: [\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\", \"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\",]\n",
                "xs: [\n  \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\n  \"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\",\n]\n",
            ),
        ]);
    }

    #[test]
    fn operators_keep_the_spaces_beside_them() {
        // Without the space, neighbours can become one token: `!--`, `∅+∅`,
        // the number `1.`.
        assert_kept(&[
            "a: x ! - - y\n",
            "a: ∅ + ∅\n",
            "a: 99 ∈ ∅\n",
            "a: x + ∅\n",
            "a: 1 . b\n",
            "a: x . y\n",
            "a: x ! + y\n",
            "a: x !\n",
            "f: (+ 1)\n",
            "f: (1 +)\n",
        ]);
        assert_reformats(&[("a: x  !   -\n  - y\n", "a: x ! - - y\n")]);
    }

    #[test]
    fn unary_operators_stay_beside_their_operand() {
        assert_kept(&[
            "a: b - -c\n",
            "a: -b\n",
            "a: x ✓ + ¬y\n",
            "a: (x)! + y\n",
            "a: f(¬x, ¬y)\n",
        ]);
    }

    #[test]
    fn tight_binary_operators_gain_spaces() {
        assert_reformats(&[
            ("a: 1+2*3\n", "a: 1 + 2 * 3\n"),
            ("a: f(x)+g(y)\n", "a: f(x) + g(y)\n"),
            ("a: x.y+z.w\n", "a: x.y + z.w\n"),
            ("a: !x+y\n", "a: !x + y\n"),
        ]);
    }

    #[test]
    fn operator_heads_keep_their_spacing() {
        assert_kept(&[
            "(- x): x\n",
            "(¬x): x\n",
            "(x !): x\n",
            "(x✓): x\n",
            "(∅): 1\n",
            "(⟦ x ⟧): x\n",
            "⟦ x ⟧: x\n",
        ]);
        assert_reformats(&[("( x+y ): 1\n", "(x + y): 1\n")]);
    }

    #[test]
    fn block_patterns_keep_their_shorthand_names() {
        assert_kept(&[
            "f({k: kk, m}): [kk, m]\n",
            "f({a, b: c, d}): [a, c, d]\n",
            "f{k: kk, m}: [kk, m]\n",
            "f({ x, y }): x\n",
            "f({ x y }): x\n",
        ]);
    }

    #[test]
    fn a_pattern_head_is_spaced_as_the_same_parameter_is() {
        assert_kept(&[
            "[a, b]: r\n",
            "[h : t]: r\n",
            "[a, b : t]: r\n",
            "{ x y }: r\n",
            "{ x, y: [a, _] }: r\n",
            "{y: b, x}: r\n",
            "[ # why\n  a, b]: r\n",
            "` :suppress\n[a, b]: r\n",
            "f[a, b]: r\n",
        ]);
        assert_reformats(&[
            ("[a,b]: r\n", "[a, b]: r\n"),
            ("{x   y}: r\n", "{ x y }: r\n"),
            ("c: { [a,b]: r, {x}: s }\n", "c: { [a, b]: r, { x }: s }\n"),
        ]);
    }

    #[test]
    fn comments_stay_on_their_line() {
        assert_kept(&[
            "a: 1 # trailing\n\nb: 2\n",
            "a: 1  # one\n\n# about b\nb: 2 # two\n# last\n",
            "{ :m } # meta\n\n# about a\na: 1\n",
        ]);
        assert_reformats(&[
            ("a: 1, # one\nb: 2\n", "a: 1 # one\n\nb: 2\n"),
            ("a: 1 # one\n, b: 2\n", "a: 1 # one\n\nb: 2\n"),
            ("a: 1\n# about b\n, b: 2\n", "a: 1\n\n# about b\nb: 2\n"),
            ("a: 1# one\nb: 2\n", "a: 1 # one\n\nb: 2\n"),
            ("a: 1\t# one \nb: 2\n", "a: 1        # one\n\nb: 2\n"),
            ("a: 1\n# b, \nb: 2\n", "a: 1\n\n# b,\nb: 2\n"),
        ]);
    }

    #[test]
    fn a_comment_continued_below_stays_whole() {
        assert_kept(&[
            "a: 1  # a note\n      # and the rest\n      # of it\n\n# about b\nb: 2\n",
            "a: 1 # a note\n  # and the rest\n",
            "{ :m } # a note\n       # and the rest\n\n# about a\na: 1\n",
        ]);
        assert_reformats(&[
            // Not indented, after a blank line, or level with an indented
            // declaration: about what comes next
            ("a: 1 # one\n# b\nb: 2\n", "a: 1 # one\n\n# b\nb: 2\n"),
            ("a: 1 # one\n\n  # b\nb: 2\n", "a: 1 # one\n\n# b\nb: 2\n"),
            ("  a: 1 # one\n  # b\n  b: 2\n", "a: 1 # one\n\n# b\nb: 2\n"),
            (
                "  a: 1 # one\n   # two\n  b: 2\n",
                "a: 1 # one\n   # two\n\nb: 2\n",
            ),
            ("{ :m } # m\n# a\na: 1\n", "{ :m } # m\n\n# a\na: 1\n"),
            // The line of `b` starts inside a string, not four spaces in
            (
                "    a: \"x\ny\" b: 2 # b\n  # more\n",
                "a: \"x\ny\"\n\nb: 2 # b\n  # more\n",
            ),
            // Nothing to continue
            ("a: 1\n  # b\nb: 2\n", "a: 1\n\n# b\nb: 2\n"),
        ]);
    }

    #[test]
    fn a_lone_carriage_return_ends_a_line() {
        assert_reformats(&[
            ("a: x\r# about b\nb: 2\n", "a: x\n\n# about b\nb: 2\n"),
            ("{ a: 1 }\r# d\nb: 2\n", "{ a: 1 }\n\n# d\nb: 2\n"),
            ("a: 1\n# c\n\r# b\nb: 2\n", "a: 1\n\n# c\n\n# b\nb: 2\n"),
            ("a: 1 # c\n\r  # b\nb: 2\n", "a: 1 # c\n\n# b\nb: 2\n"),
        ]);
    }

    // ---- Refusing to change more than the layout ----

    /// Drive the check on a formatted text altered by hand.
    fn check(source: &str, altered: &str) -> Result<(), FormatError> {
        check_unchanged(
            &parse_unit(source).syntax_node(),
            &parse_unit(altered).syntax_node(),
        )
    }

    #[test]
    fn a_change_to_more_than_layout_is_refused() {
        for (source, altered, at) in [
            // Tokens merged, lost, added, changed or put in another place
            ("a: x ! - - y\n", "a: x!--y\n", "x"),
            ("a: 1 b: 2\n", "a: 1\n", "b: 2"),
            ("a: 1\n", "a: 1 b: 2\n", ""),
            ("a: [1, 2]\n", "a: [1, 3]\n", "2"),
            ("a: f(x)\n", "a: f (x)\n", "(x)"),
            // The same tokens, with a name in another expression
            ("a: b `c d: 1\n", "a: b c `d: 1\n", ""),
            // A comma that is more than a separator
            ("f({k: kk, m}): 1\n", "f({k: kk m}): 1\n", ""),
            // Comments lost, changed or out of order
            ("a: 1 # c\nb: 2\n", "a: 1\nb: 2\n", "# c"),
            ("# c\na: 1\n", "# d\na: 1\n", "# c"),
            ("# c\n# d\na: 1\n", "# d\n# c\na: 1\n", "# c"),
        ] {
            match check(source, altered) {
                Err(FormatError::WouldChange { range }) => {
                    assert_eq!(&source[std::ops::Range::from(range)], at, "{source:?}")
                }
                other => panic!("{source:?} to {altered:?}: {other:?}"),
            }
        }
    }

    #[test]
    fn a_change_of_layout_alone_is_allowed() {
        for (source, altered) in [
            ("a: 1+2 # c \r\n", "\na:\n  1 + 2\n\n# c"),
            ("a: { b: 1, c: 2 }\n", "a: { b: 1 c: 2, }\n"),
            ("a: 1, b: 2\n", "a: 1\nb: 2\n"),
        ] {
            assert_eq!(check(source, altered), Ok(()), "{source:?}");
        }
    }

    #[test]
    fn a_declaration_is_checked_on_its_own() {
        // As the language server formats a range
        let unit = parse_unit("a: 1\nb: x ! - - y # c\nc: 3\n").tree();
        let decl = unit.declarations().nth(1).unwrap();
        for reformat in [false, true] {
            let formatter = Formatter::new(FormatterConfig::new(80, 2, reformat));
            assert_eq!(
                formatter.format_declaration(&decl).as_deref(),
                Ok("b: x ! - - y")
            );
        }
        let changed = parse_unit("b: x!--y").syntax_node();
        assert!(check_unchanged(decl.syntax(), &changed).is_err());
    }

    #[test]
    fn source_that_does_not_parse_gives_its_errors() {
        let config = FormatterConfig::default();
        let Err(FormatError::Parse(errors)) = format_source("a:\n", &config) else {
            panic!("`a:` was formatted");
        };
        assert_eq!(errors, *parse_unit("a:\n").errors());
    }
}

#[cfg(test)]
mod correctness_tests {
    use super::*;

    fn reformat(source: &str) -> String {
        let config = FormatterConfig::new(80, 2, true);
        format_source(source, &config).unwrap()
    }

    /// Reformat and assert the output parses and is a fixed point.
    fn reformat_checked(source: &str) -> String {
        let once = reformat(source);
        let errors = crate::syntax::rowan::parse_unit(&once).errors().clone();
        assert!(
            errors.is_empty(),
            "output does not parse: {errors:?}\n{once}"
        );
        assert_eq!(once, reformat(&once), "reformat is not idempotent");
        once
    }

    #[test]
    fn test_leading_unit_docstring_stays_unit_metadata() {
        // eu-oaz72.6: no backtick, which would make it declaration metadata.
        assert_eq!(reformat_checked("\"doc\"\nx: 1\n"), "\"doc\"\n\nx: 1\n");
        assert_eq!(
            reformat_checked("# header\n\"doc\"\nx: 1\n"),
            "# header\n\n\"doc\"\n\nx: 1\n"
        );
    }

    #[test]
    fn test_block_metadata_preserved() {
        assert_eq!(reformat_checked("y: { :m a: 1 }\n"), "y: { :m a: 1 }\n");
        assert_eq!(reformat_checked("y: {x y}\n"), "y: { x y }\n");
    }

    #[test]
    fn test_declaration_metadata_in_block_preserved() {
        assert_eq!(
            reformat_checked("y: { ` \"d\" a: 1 b: 2 }\n"),
            "y: {\n  ` \"d\"\n  a: 1\n  b: 2\n}\n"
        );
    }

    #[test]
    fn test_layout_independent_of_source_layout() {
        // Decisions were made on the original text's length, so a block
        // written across lines and the same block on one line differed.
        // The padding makes the source text of `items` exceed the width
        // budget while its formatted form is short.
        let spread = format!("x: {{ items: [1,{}2] }}\n", " ".repeat(80));
        let compact = "x: { items: [1, 2] }\n";
        assert_eq!(reformat_checked(&spread), reformat_checked(compact));
    }

    #[test]
    fn test_deep_nesting_formats_in_linear_time() {
        // Formatting a body for both layouts at every level made deep
        // nesting exponential (depth 20 took seconds). Run on a thread
        // so a regression fails on the deadline rather than hanging.
        let depth = 40;
        let mut source = String::from("x: ");
        for i in 0..depth {
            source.push_str(&format!("{{ a{i}: [ "));
        }
        source.push('1');
        for _ in 0..depth {
            source.push_str(" ] }");
        }
        source.push('\n');
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let _ = tx.send(reformat_checked(&source));
        });
        let out = rx
            .recv_timeout(std::time::Duration::from_secs(10))
            .expect("reformatting deeply nested blocks did not finish in 10s");
        // Past the width, breaking would not help, so the innermost list
        // stays on one line.
        assert!(out.contains("a39: [1]"), "{out}");
    }

    /// Reformats a list, block, comment run or unit of many items without
    /// nesting once per item (eu-sll1u).
    fn reformats_on_a_small_stack(source: String, ending: &'static str) {
        crate::common::prettify::on_small_stack(move || {
            let out = reformat(&source);
            assert!(
                out.ends_with(ending),
                "{}",
                &out[out.len().saturating_sub(40)..]
            );
        });
    }

    #[test]
    fn test_long_list_on_a_small_stack() {
        let items: Vec<String> = (0..40_000).map(|i| i.to_string()).collect();
        reformats_on_a_small_stack(format!("xs: [{}]\n", items.join(", ")), "39999\n]\n");
    }

    #[test]
    fn test_long_block_on_a_small_stack() {
        let decls: String = (0..40_000).map(|i| format!("k{i}: {i}\n")).collect();
        reformats_on_a_small_stack(format!("b: {{\n{decls}}}\n"), "k39999: 39999\n}\n");
    }

    #[test]
    fn test_many_declarations_on_a_small_stack() {
        let decls = (0..40_000).map(|i| format!("k{i}: {i}\n")).collect();
        reformats_on_a_small_stack(decls, "k39999: 39999\n");
    }

    #[test]
    fn test_many_comments_on_a_small_stack() {
        let comments: String = (0..40_000).map(|i| format!("# c{i}\n")).collect();
        reformats_on_a_small_stack(format!("{comments}\nx: 1\n"), "# c39999\n\nx: 1\n");
    }

    #[test]
    fn test_cons_pattern_preserved() {
        let source = "f([h : t]): h\n";
        let result = reformat(source);
        assert!(
            result.contains(" : "),
            "Cons pattern colon must be preserved: {}",
            result
        );
        assert!(
            !result.contains("[h, t]"),
            "Cons pattern must not become a list: {}",
            result
        );
    }

    #[test]
    fn test_multi_head_cons_pattern_preserved() {
        let source = "f([a, b : rest]): a\n";
        let result = reformat(source);
        assert!(
            result.contains(" : "),
            "Multi-head cons pattern must preserve colon: {}",
            result
        );
        assert!(
            !result.contains("[a, b, rest]"),
            "Multi-head cons must not become a plain list: {}",
            result
        );
    }

    #[test]
    fn test_section_spacing_preserved() {
        let source = "f: (+ 1)\n";
        let result = reformat(source);
        assert!(
            result.contains("(+ 1)"),
            "Section spacing must be preserved: {}",
            result
        );
    }

    #[test]
    fn test_juxtaposed_block_call_preserved() {
        let source = "result: f{x: 1}\n";
        let result = reformat(source);
        assert!(
            !result.contains("f({"),
            "Juxtaposed block call must not gain parens: {}",
            result
        );
    }

    #[test]
    fn test_juxtaposed_list_call_preserved() {
        let source = "result: f[1, 2]\n";
        let result = reformat(source);
        assert!(
            !result.contains("f(["),
            "Juxtaposed list call must not gain parens: {}",
            result
        );
    }

    #[test]
    fn test_juxtaposed_block_definition_preserved() {
        let source = "f{x, y}: x + y\n";
        let result = reformat(source);
        assert!(
            !result.contains("f({"),
            "Juxtaposed block definition must not gain parens: {}",
            result
        );
    }

    #[test]
    fn test_juxtaposed_list_definition_preserved() {
        let source = "f[x, y]: x + y\n";
        let result = reformat(source);
        assert!(
            !result.contains("f(["),
            "Juxtaposed list definition must not gain parens: {}",
            result
        );
    }

    // ========================================================================
    // eu-oaz72.57: fmt follow-ups
    // ========================================================================

    #[test]
    fn test_reformat_keeps_every_comment() {
        let source = "# lead\n\
            a: 1 # trailing\n\
            b: {\n  # inside block\n  x: 1 # t2\n  # before y\n  y: 2\n}\n\
            c: f(1, # arg comment\n  2)\n\
            d: [1, # list comment\n  2]\n\
            # standalone\n\n\
            e: (1 + # paren comment\n 2)\n\
            # final\n";
        let once = reformat(source);
        for comment in [
            "# lead",
            "# trailing",
            "# inside block",
            "# t2",
            "# before y",
            "# arg comment",
            "# list comment",
            "# standalone",
            "# paren comment",
            "# final",
        ] {
            assert!(once.contains(comment), "lost {comment:?}:\n{once}");
        }
        assert!(crate::syntax::rowan::parse_unit(&once).errors().is_empty());
        assert_eq!(once, reformat(&once), "not idempotent:\n{once}");
    }

    #[test]
    fn test_reformat_keeps_comment_after_unit_metadata() {
        // The comment stays attached to the declaration it precedes.
        let once = reformat("{ :m }\n\n# about a\na: 1\n");
        assert_eq!(once, "{ :m }\n\n# about a\na: 1\n");
        assert_eq!(once, reformat(&once));
        // A blank line after the comment is kept.
        let once = reformat("{ :m }\n\n# about\n\n# a\na: 1\n");
        assert_eq!(once, "{ :m }\n\n# about\n\n# a\na: 1\n");
    }

    #[test]
    fn test_conservative_keeps_tabs_in_interpolations() {
        let source = "a: \"x {n\t} y\tz\"\nb: \"{n:%s\t}\"\n";
        let out = format_source(source, &FormatterConfig::default()).unwrap();
        assert_eq!(out, source);
    }

    #[test]
    fn test_nested_block_metadata_forces_multi_line() {
        // A block nested anywhere in block metadata, not only at its top
        // level, rules out the single-line layout.
        let out = reformat("x: { f({a: 1}) y: 2 }\n");
        assert!(out.contains("{\n  f("), "{out}");
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_deep_nesting_is_not_quadratic() {
        // Layout decisions used to clone whole subtrees at every level
        // (about 3 s at depth 1600 in a debug build, now tens of ms).
        // Formatting alone, over trees parsed beforehand.
        let formatter = Formatter::new(FormatterConfig::new(80, 2, true));
        crate::syntax::rowan::scaling::assert_prepared_linear_in_depth(
            "lay_out_unit",
            crate::syntax::rowan::scaling::FORMATTED,
            |src| crate::syntax::rowan::parse_unit(src).tree(),
            |unit| {
                formatter.lay_out_unit(unit).unwrap();
            },
        );
    }
    /// Cases whose every line can be brought within the width by breaking
    /// blocks and lists (no atom or soup is wider than the narrowest width
    /// tried below).
    const NESTED_WIDTH_CASES: &[&str] = &[
        "a: { b: { c: { d: 1, e: \"two\", f: [3, 4, 5] } g: [6, 7] } }\n",
        "x: { y: { z: { alpha: \"aaaaaaaa\", beta: \"bbbbbbbb\", gamma: 1 } } }\n",
        "m: [[1, 2, 3], [\"four\", \"five\", \"six\"], { k: 7, l: [8, 9] }]\n",
        "p: { ` \"doc\" q: { r: [1, 2] s: { t: 3 } } u: [{ v: 4 }, { w: 5 }] }\n",
    ];

    #[test]
    fn test_nested_layout_respects_starting_column() {
        // Single-line layouts were chosen by the width of the block or
        // list alone, so a nested one starting well into the line ran
        // past the width.
        for width in (24..=100).step_by(4) {
            let config = FormatterConfig::new(width, 2, true);
            for case in NESTED_WIDTH_CASES {
                let once = format_source(case, &config).unwrap();
                for line in once.lines() {
                    assert!(
                        line.chars().count() <= width,
                        "width {width}: line {line:?} too wide in\n{once}"
                    );
                }
                let twice = format_source(&once, &config).unwrap();
                assert_eq!(once, twice, "width {width}: not idempotent on {case:?}");
            }
        }
    }

    #[test]
    fn test_nested_block_breaks_when_its_line_is_full() {
        // The inner block is narrow enough for the old width budget but
        // starts at column 21, so it no longer fits on the line.
        let src = "outer: {\n  inner: {\n    nested-key-name: { a: \"aaaaaaaaaaaa\", b: \"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\", c: 3 }\n  }\n}\n";
        let out = reformat_checked(src);
        assert!(out.contains("nested-key-name: {\n      a: "), "{out}");
        assert!(out.lines().all(|l| l.chars().count() <= 80), "{out}");
    }

    #[test]
    fn test_no_break_once_indentation_passes_width() {
        // Breaking a list whose items would be indented past the width
        // only adds lines that do not fit either.
        let config = FormatterConfig::new(20, 2, true);
        let src = "a: { b: { c: { d: { e: { f: { g: { h: { i: { k: [1, 2] } } } } } } } } }\n";
        let once = format_source(src, &config).unwrap();
        assert!(once.contains("k: [1, 2]"), "{once}");
        assert_eq!(once, format_source(&once, &config).unwrap());
    }

    #[test]
    fn test_wide_characters_measured_by_display_width() {
        // Columns are display widths, so a list of wide characters that
        // fits by character count but not by display width breaks.
        let config = FormatterConfig::new(20, 2, true);
        let out = format_source("x: [\"漢字漢字\", \"漢字漢字\"]\n", &config).unwrap();
        assert!(out.starts_with("x: [\n"), "{out}");
        assert!(
            out.lines()
                .all(|l| unicode_width::UnicodeWidthStr::width(l) <= 20),
            "{out}"
        );
    }

    #[test]
    fn test_multi_line_text_breaks_enclosing_group() {
        // A string literal spanning lines is never measured as one line.
        let src = "x: [\"a\nb\", 1]\n";
        let out = reformat_checked(src);
        assert_eq!(out, "x: [\n  \"a\nb\",\n  1\n]\n");
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn many_declarations_on_a_line_take_linear_time() {
        // The start of the line was looked for from each of them.
        let formatter = Formatter::new(FormatterConfig::new(80, 2, true));
        crate::syntax::rowan::scaling::assert_prepared_linear_in_depth(
            "declarations on a line",
            crate::syntax::rowan::scaling::FORMATTED,
            // As many declarations as the source has blocks
            |src| parse_unit(&"k: 1 ".repeat(src.matches('{').count())).tree(),
            |unit| {
                formatter.lay_out_unit(unit).unwrap();
            },
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn test_format_source_scales_linearly_in_nesting_depth() {
        // Parsing and formatting together: parse_unit copied each nested
        // block's events into every enclosing block, so it was quadratic
        // in depth.
        let config = FormatterConfig::new(80, 2, true);
        //
        // The formatted text is parsed again to check it, and its indentation
        // is quadratic in depth, so the depths are closer than for the layout
        // alone (this measures about 2, and a quadratic pass up to 8).
        let scaling = crate::syntax::rowan::scaling::Depths {
            shallow: 125,
            spread: 8,
        };
        crate::syntax::rowan::scaling::assert_linear_in_depth("format_source", scaling, |src| {
            format_source(src, &config).unwrap();
        });
    }
}
