//! Source code formatter for Eucalypt
//!
//! Provides formatting capabilities with two modes:
//!
//! - **Conservative mode** (`reformat: false`): Fixes whitespace violations
//!   (e.g., tabs to spaces, trailing whitespace) while preserving the overall
//!   structure and formatting decisions of the original code. Note that this
//!   mode does not break long lines - the `line_width` setting is not used.
//!   Line endings are normalized to LF.
//!
//! - **Full reformat mode** (`reformat: true`): Generates canonical output
//!   from scratch using the pretty printer. Uses `line_width` for breaking
//!   decisions and applies consistent formatting rules.

use crate::common::prettify::{concat_rc, intersperse_rc};
use crate::syntax::rowan::ast::{self as rowan_ast, AstToken, HasSoup};
use crate::syntax::rowan::kind::{SyntaxKind, SyntaxNode, SyntaxToken};
use pretty::RcDoc;
use rowan::ast::AstNode;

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
    pub fn format_unit(&self, unit: &rowan_ast::Unit) -> Result<String, String> {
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
    pub fn format_declaration(&self, decl: &rowan_ast::Declaration) -> Result<String, String> {
        self.index_comments(&Self::root_of(decl.syntax()));
        let doc = if self.config.reformat {
            self.reformat_declaration(decl)
        } else {
            self.fix_whitespace_violations(decl.syntax())
        };
        self.render_doc(doc)
    }

    /// Format a Soup (expression)
    pub fn format_soup(&self, soup: &rowan_ast::Soup) -> Result<String, String> {
        self.index_comments(&Self::root_of(soup.syntax()));
        let doc = self.format_soup_doc(soup);
        self.render_doc(doc)
    }

    fn root_of(node: &SyntaxNode) -> SyntaxNode {
        node.ancestors().last().unwrap_or_else(|| node.clone())
    }

    /// Render a document to string
    fn render_doc(&self, doc: RcDoc<'static, ()>) -> Result<String, String> {
        let mut w = Vec::new();
        doc.render(self.config.line_width, &mut w)
            .map_err(|e| format!("Render error: {e}"))?;
        String::from_utf8(w).map_err(|e| format!("UTF-8 error: {e}"))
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
                        comments.push(t.text().to_string());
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

    /// Extract every comment in the gap between the previous declaration
    /// (or the start of the unit) and `decl`, each with whether a blank
    /// line separates it from what follows it in the source. A blank line
    /// no longer discards the comments above it: those are standalone
    /// comments, not documentation of `decl`, but they are still content.
    fn extract_declaration_leading_comments(
        &self,
        decl: &rowan_ast::Declaration,
    ) -> Vec<(String, bool)> {
        let mut found: Vec<(String, bool)> = Vec::new();
        let mut blank_after = false;
        let mut prev = decl.syntax().prev_sibling_or_token();

        while let Some(sibling) = prev {
            match &sibling {
                rowan::NodeOrToken::Token(t) => match t.kind() {
                    SyntaxKind::COMMENT => {
                        found.push((t.text().to_string(), blank_after));
                        blank_after = false;
                    }
                    SyntaxKind::WHITESPACE => {
                        if t.text().chars().filter(|&c| c == '\n').count() > 1 {
                            blank_after = true;
                        }
                    }
                    _ => break,
                },
                rowan::NodeOrToken::Node(_) => break,
            }
            prev = sibling.prev_sibling_or_token();
        }

        found.reverse();
        found
    }

    fn reformat_unit(&self, unit: &rowan_ast::Unit) -> RcDoc<'static, ()> {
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
            let (meta_doc, trailing) = self.split_meta_trailing_comments(&meta);
            docs.push(meta_doc);
            docs.push(RcDoc::hardline());
            docs.push(RcDoc::hardline());
            for (comment, blank_after) in trailing {
                docs.push(RcDoc::text(comment));
                docs.push(RcDoc::hardline());
                if blank_after {
                    docs.push(RcDoc::hardline());
                }
            }
        }

        // Format each declaration with its leading comments
        let declarations: Vec<_> = unit.declarations().collect();
        for (i, decl) in declarations.iter().enumerate() {
            if i > 0 {
                // Blank line between declarations
                docs.push(RcDoc::hardline());
            }
            // Comments before the first declaration are already emitted:
            // as the header by extract_leading_comments, or, after unit
            // metadata, by split_meta_trailing_comments.
            if i > 0 {
                for (comment, blank_after) in self.extract_declaration_leading_comments(decl) {
                    docs.push(RcDoc::text(comment));
                    docs.push(RcDoc::hardline());
                    if blank_after {
                        docs.push(RcDoc::hardline());
                    }
                }
            }

            docs.push(self.reformat_declaration(decl));
            if i < declarations.len() - 1 {
                docs.push(RcDoc::hardline());
            }
        }

        // Comments after the last declaration belong to no declaration.
        if !declarations.is_empty() {
            for comment in self.extract_trailing_comments(unit.syntax()) {
                docs.push(RcDoc::hardline());
                docs.push(RcDoc::text(comment));
            }
        }

        concat_rc(docs)
    }

    /// Unit metadata, split from the comments that trail it inside its
    /// soup. Each trailing comment carries whether a blank line follows it.
    fn split_meta_trailing_comments(
        &self,
        meta: &rowan_ast::BlockMetadata,
    ) -> (RcDoc<'static, ()>, Vec<(String, bool)>) {
        let Some(soup) = meta.soup() else {
            return (RcDoc::nil(), Vec::new());
        };
        let children: Vec<_> = soup.syntax().children_with_tokens().collect();
        // Index of the first comment of the trailing run of comments and
        // whitespace.
        let mut first = children.len();
        for (i, c) in children.iter().enumerate().rev() {
            match c {
                rowan::NodeOrToken::Token(t)
                    if matches!(t.kind(), SyntaxKind::COMMENT | SyntaxKind::WHITESPACE) =>
                {
                    if t.kind() == SyntaxKind::COMMENT {
                        first = i;
                    }
                }
                _ => break,
            }
        }
        if first == children.len() {
            return (self.reformat_block_metadata(meta), Vec::new());
        }

        let mut trailing: Vec<(String, bool)> = Vec::new();
        for c in &children[first..] {
            if let rowan::NodeOrToken::Token(t) = c {
                match t.kind() {
                    SyntaxKind::COMMENT => trailing.push((t.text().to_string(), false)),
                    _ if t.text().matches('\n').count() > 1 => {
                        if let Some(last) = trailing.last_mut() {
                            last.1 = true;
                        }
                    }
                    _ => {}
                }
            }
        }

        let mut text = String::new();
        let mut col = 0;
        for c in &children[..first] {
            match c {
                rowan::NodeOrToken::Node(n) => {
                    self.process_node_conservative(n, &mut text, &mut col)
                }
                rowan::NodeOrToken::Token(t) => {
                    self.process_token_conservative(t, &mut text, &mut col)
                }
            }
        }
        (RcDoc::text(text.trim().to_string()), trailing)
    }

    /// Comments that follow the last declaration of `node`, as direct
    /// children, with the blank line separating them kept.
    fn extract_trailing_comments(&self, node: &SyntaxNode) -> Vec<String> {
        let mut out = Vec::new();
        for child in node
            .children_with_tokens()
            .collect::<Vec<_>>()
            .into_iter()
            .rev()
        {
            match child {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::COMMENT => {
                    out.push(t.text().to_string());
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::WHITESPACE => {}
                _ => break,
            }
        }
        out.reverse();
        out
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
        match head.classify_declaration() {
            rowan_ast::DeclarationKind::Property(id) => RcDoc::text(id.syntax().text().to_string()),
            rowan_ast::DeclarationKind::Function(name, args) => {
                let name_doc = RcDoc::text(name.syntax().text().to_string());
                let args_doc = self.reformat_apply_tuple(&args);
                name_doc.append(args_doc)
            }
            rowan_ast::DeclarationKind::Nullary(_, op) => {
                // Format: (op)
                RcDoc::text("(")
                    .append(RcDoc::text(op.syntax().text().to_string()))
                    .append(RcDoc::text(")"))
            }
            rowan_ast::DeclarationKind::Prefix(_, op, operand) => {
                // Format: (op operand) - no space between operator and operand
                RcDoc::text("(")
                    .append(RcDoc::text(op.syntax().text().to_string()))
                    .append(RcDoc::text(operand.syntax().text().to_string()))
                    .append(RcDoc::text(")"))
            }
            rowan_ast::DeclarationKind::Postfix(_, operand, op) => {
                // Format: (operand op) - no space between operand and operator
                RcDoc::text("(")
                    .append(RcDoc::text(operand.syntax().text().to_string()))
                    .append(RcDoc::text(op.syntax().text().to_string()))
                    .append(RcDoc::text(")"))
            }
            rowan_ast::DeclarationKind::Binary(_, x, op, y) => {
                // Format: (x op y) - spaces around operator
                RcDoc::text("(")
                    .append(RcDoc::text(x.syntax().text().to_string()))
                    .append(RcDoc::space())
                    .append(RcDoc::text(op.syntax().text().to_string()))
                    .append(RcDoc::space())
                    .append(RcDoc::text(y.syntax().text().to_string()))
                    .append(RcDoc::text(")"))
            }
            rowan_ast::DeclarationKind::BracketPair(paren, bracket, _) => {
                // Format: preserve source text (with or without surrounding parens)
                if let Some(p) = paren {
                    RcDoc::text(p.syntax().text().to_string())
                } else {
                    RcDoc::text(bracket.syntax().text().to_string())
                }
            }
            rowan_ast::DeclarationKind::BracketBlockDef(paren, bracket) => {
                // Format: preserve source text (with or without surrounding parens)
                if let Some(p) = paren {
                    RcDoc::text(p.syntax().text().to_string())
                } else {
                    RcDoc::text(bracket.syntax().text().to_string())
                }
            }
            rowan_ast::DeclarationKind::MalformedHead(_) => {
                // Preserve original for malformed heads
                RcDoc::text(head.syntax().text().to_string())
            }
        }
    }

    fn reformat_soup(&self, soup: &rowan_ast::Soup) -> RcDoc<'static, ()> {
        if self.contains_comment(soup.syntax()) {
            return self.verbatim_with_comments(soup.syntax());
        }
        let elements: Vec<_> = soup.elements().collect();
        if elements.is_empty() {
            return RcDoc::nil();
        }

        let mut docs = Vec::new();

        for (i, elem) in elements.iter().enumerate() {
            // Check spacing between elements
            if i > 0 {
                // ApplyTuple is a function call - no space before it (tight binding)
                let is_apply_tuple = matches!(elem, rowan_ast::Element::ApplyTuple(_));

                // Check if this is a dot-connected expression (lookup)
                let is_dot_op = elem
                    .as_operator_identifier()
                    .is_some_and(|op| op.syntax().text() == ".");

                let prev_was_dot = elements[i - 1]
                    .as_operator_identifier()
                    .is_some_and(|op| op.syntax().text() == ".");

                // Check for unary operators - no space after prefix ops, no space before postfix ops
                let prev_is_prefix_op = self.is_prefix_operator(&elements, i - 1);

                let is_postfix_op = self.is_postfix_operator(&elements, i);

                // Add space unless:
                // - This is an ApplyTuple (function call, no space before)
                // - This or previous element is a dot operator
                // - Previous element is a prefix operator (tight binding)
                // - This element is a postfix operator (tight binding)
                let need_space = !is_apply_tuple
                    && !is_dot_op
                    && !prev_was_dot
                    && !prev_is_prefix_op
                    && !is_postfix_op;

                if need_space {
                    docs.push(RcDoc::space());
                }
            }

            docs.push(self.reformat_element(elem));
        }

        concat_rc(docs)
    }

    /// Check if an element at a given position is likely a prefix operator.
    ///
    /// Uses positional heuristics since we don't have operator metadata at this phase.
    /// This works for common cases but may misclassify edge cases like chained unary
    /// operators (`--x`) or mixed fixity sequences. A more robust approach would use
    /// operator fixity metadata from the core desugar phase.
    fn is_prefix_operator(&self, elements: &[rowan_ast::Element], idx: usize) -> bool {
        // Must be an operator
        if elements[idx].as_operator_identifier().is_none() {
            return false;
        }
        // An operator at position 0 is NOT necessarily prefix — it may be the
        // operator in a section like `(+ 1)`. Returning true here would suppress
        // the space between `+` and `1`, producing `(+1)` which is wrong.
        if idx == 0 {
            return false;
        }
        // If the previous element is also an operator, this could be a prefix op
        // (e.g., in "x + -y", the "-" after "+" is a prefix operator)
        elements[idx - 1].as_operator_identifier().is_some()
    }

    /// Check if an element at a given position is likely a postfix operator.
    ///
    /// See `is_prefix_operator` for limitations of this heuristic approach.
    fn is_postfix_operator(&self, elements: &[rowan_ast::Element], idx: usize) -> bool {
        // Must be an operator
        if elements[idx].as_operator_identifier().is_none() {
            return false;
        }
        // Postfix operator is at the end, or followed by another operator
        if idx == elements.len() - 1 {
            return true;
        }
        // If the next element is also an operator, this could be a postfix op
        // (e.g., in "x! + y", the "!" before "+" is a postfix operator)
        elements[idx + 1].as_operator_identifier().is_some()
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
                RcDoc::text(be.syntax().text().to_string())
            }
            rowan_ast::Element::BracketBlock(bb) => {
                // Preserve bracket blocks as-is from source text
                RcDoc::text(bb.syntax().text().to_string())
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

    fn reformat_block(&self, block: &rowan_ast::Block) -> RcDoc<'static, ()> {
        if self.contains_comment(block.syntax()) {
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
        let items: Vec<_> = list.items().collect();

        if items.is_empty() {
            return RcDoc::text("[]");
        }

        // Preserve cons patterns: `[x : xs]` or `[a, b : rest]`.
        // These have different semantics from fixed-length lists and must NOT be
        // reformatted as `[x, xs]`.
        if list.is_cons_pattern() && items.len() >= 2 {
            let (heads, tail_slice) = items.split_at(items.len() - 1);
            let tail = &tail_slice[0];
            let head_docs: Vec<_> = heads.iter().map(|s| self.reformat_soup(s)).collect();
            return RcDoc::text("[")
                .append(intersperse_rc(head_docs, RcDoc::text(", ")))
                .append(RcDoc::text(" : "))
                .append(self.reformat_soup(tail))
                .append(RcDoc::text("]"));
        }

        let docs: Vec<_> = items.iter().map(|s| self.reformat_soup(s)).collect();

        // Single line: [a, b, c]
        let flat = RcDoc::text("[")
            .append(intersperse_rc(docs.iter().cloned(), RcDoc::text(", ")))
            .append(RcDoc::text("]"));

        // Multi-line - same pattern as blocks for consistent indentation
        let indent = self.config.indent_size;
        let inner = intersperse_rc(docs, RcDoc::text(",").append(RcDoc::hardline()));
        let multi = RcDoc::text("[")
            .append(RcDoc::hardline().append(inner).nest(indent as isize))
            .append(RcDoc::hardline())
            .append(RcDoc::text("]"));

        self.fit_or_break(flat, multi)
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
        let items: Vec<_> = at.items().collect();

        if items.is_empty() {
            return RcDoc::text("()");
        }

        // Juxtaposed apply sugar: `f{...}` and `f[...]` must be preserved as such.
        // The ApplyTuple wraps the block/list content — emit with the appropriate
        // brackets rather than canonical parentheses.
        if at.is_block_apply() || at.is_list_apply() {
            // Preserve the original source text to avoid losing shorthand patterns
            // like `{x y}` (which have no declarations, only block meta).
            return RcDoc::text(at.syntax().text().to_string());
        }

        let docs: Vec<_> = items.iter().map(|s| self.reformat_soup(s)).collect();
        RcDoc::text("(")
            .append(intersperse_rc(docs, RcDoc::text(", ")))
            .append(RcDoc::text(")"))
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
            SyntaxKind::WHITESPACE => {
                // Convert tabs to spaces and normalize excessive whitespace
                let normalized = self.normalize_whitespace(text, *line_col);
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

    /// Normalize whitespace: convert tabs to spaces while preserving alignment
    /// line_col is the column position at the start of this whitespace token
    fn normalize_whitespace(&self, ws: &str, line_col: usize) -> String {
        let mut result = String::new();
        let mut col = line_col;

        // Standard tab width for alignment preservation
        const TAB_WIDTH: usize = 8;

        for c in ws.chars() {
            match c {
                '\n' => {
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
                '\r' => {
                    // Normalize line endings to LF by discarding CR characters.
                    // This standardizes output regardless of input line ending style.
                }
                _ => {
                    result.push(c);
                    col += 1;
                }
            }
        }

        // In conservative mode, we preserve whitespace structure to maintain alignment.
        // Only tabs are converted to spaces, keeping the overall spacing intent.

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

/// Format a source file
pub fn format_source(source: &str, config: &FormatterConfig) -> Result<String, String> {
    use crate::syntax::rowan::parse_unit;

    let parsed = parse_unit(source);
    if !parsed.errors().is_empty() {
        return Err(format!("Parse errors: {:?}", parsed.errors()));
    }

    let unit = parsed.tree();
    let formatter = Formatter::new(config.clone());
    formatter.format_unit(&unit)
}

/// Check if a source file needs formatting
pub fn needs_formatting(source: &str, config: &FormatterConfig) -> Result<bool, String> {
    let formatted = format_source(source, config)?;
    Ok(formatted != source)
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

    // ========================================================================
    // Idempotency Tests (eu-bdj)
    // Format twice, verify identical output
    // ========================================================================

    #[test]
    fn test_idempotency_conservative_simple() {
        let source = "x: 1\ny: 2\n";
        let config = FormatterConfig::default();

        let first = format_source(source, &config).unwrap();
        let second = format_source(&first, &config).unwrap();

        assert_eq!(first, second, "Conservative mode should be idempotent");
    }

    #[test]
    fn test_idempotency_conservative_block() {
        let source = "obj: {\n  a: 1\n  b: 2\n}\n";
        let config = FormatterConfig::default();

        let first = format_source(source, &config).unwrap();
        let second = format_source(&first, &config).unwrap();

        assert_eq!(first, second, "Block formatting should be idempotent");
    }

    #[test]
    fn test_idempotency_reformat_simple() {
        let source = "x: 1\ny: 2\n";
        let config = FormatterConfig::new(80, 2, true);

        let first = format_source(source, &config).unwrap();
        let second = format_source(&first, &config).unwrap();

        assert_eq!(first, second, "Reformat mode should be idempotent");
    }

    #[test]
    fn test_idempotency_reformat_block() {
        let source = "obj: {\n  a: 1\n  b: 2\n}\n";
        let config = FormatterConfig::new(80, 2, true);

        let first = format_source(source, &config).unwrap();
        let second = format_source(&first, &config).unwrap();

        assert_eq!(first, second, "Reformat block should be idempotent");
    }

    #[test]
    fn test_idempotency_with_comments() {
        let source = "# Comment\nx: 1\n";
        let config = FormatterConfig::new(80, 2, true);

        let first = format_source(source, &config).unwrap();
        let second = format_source(&first, &config).unwrap();

        assert_eq!(first, second, "Comments should be preserved idempotently");
    }

    // ========================================================================
    // Round-trip Tests (eu-ybn)
    // Format then parse, verify no parse errors
    // ========================================================================

    #[test]
    fn test_roundtrip_conservative_simple() {
        use crate::syntax::rowan::parse_unit;

        let source = "x: 1\ny: 2\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();
        let reparsed = parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Formatted output should parse without errors: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_roundtrip_reformat_block() {
        use crate::syntax::rowan::parse_unit;

        let source = "obj: { a: 1, b: 2 }\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Reformatted block should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_roundtrip_reformat_list() {
        use crate::syntax::rowan::parse_unit;

        let source = "items: [1, 2, 3]\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Reformatted list should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_roundtrip_nested_structures() {
        use crate::syntax::rowan::parse_unit;

        let source = "outer: { inner: { deep: [1, 2, { x: 3 }] } }\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Nested structures should round-trip: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_roundtrip_with_operators() {
        use crate::syntax::rowan::parse_unit;

        let source = "result: 1 + 2 * 3\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Operators should round-trip: {:?}",
            reparsed.errors()
        );
    }

    // ========================================================================
    // Tab Handling Test Fixtures (eu-i32)
    // ========================================================================

    #[test]
    fn test_tab_detection_and_conversion() {
        // Input with tabs
        let source = "x:\t1\ny:\t2\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();

        // Should not contain tabs after formatting
        assert!(
            !formatted.contains('\t'),
            "Tabs should be converted to spaces"
        );
    }

    #[test]
    fn test_tab_alignment_preservation() {
        // Tabs used for alignment
        let source = "short:\t\t1\nlonger_name:\t2\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();

        // Should convert tabs but preserve relative alignment intent
        assert!(!formatted.contains('\t'), "Tabs should be converted");

        // Verify it still parses
        use crate::syntax::rowan::parse_unit;
        let reparsed = parse_unit(&formatted);
        assert!(reparsed.errors().is_empty());
    }

    #[test]
    fn test_mixed_tabs_and_spaces() {
        let source = "x: \t 1\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();

        assert!(
            !formatted.contains('\t'),
            "Mixed tabs/spaces should convert tabs"
        );
    }

    // ========================================================================
    // Line Breaking Test Fixtures (eu-evs)
    // ========================================================================

    #[test]
    fn test_line_break_short_block() {
        let source = "obj: { a: 1 }\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Short blocks can stay on one line
        assert!(formatted.contains("{ a: 1 }") || formatted.contains("{\n"));
    }

    #[test]
    fn test_line_break_long_block() {
        let source = "obj: { very_long_name_a: 1, very_long_name_b: 2, very_long_name_c: 3 }\n";
        let config = FormatterConfig::new(40, 2, true); // Narrow width forces breaks

        let formatted = format_source(source, &config).unwrap();

        // Long content should break across lines
        let line_count = formatted.lines().count();
        assert!(line_count > 1, "Long blocks should break across lines");
    }

    #[test]
    fn test_line_break_preserves_blank_lines() {
        let source = "x: 1\n\ny: 2\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();

        // Conservative mode should preserve blank line separation
        assert!(
            formatted.contains("\n\n") || formatted == source,
            "Blank lines should be preserved in conservative mode"
        );
    }

    #[test]
    fn test_line_break_nested_indent() {
        let source = "outer: {\n  inner: {\n    deep: 1\n  }\n}\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Verify indentation is consistent
        for line in formatted.lines() {
            if line.starts_with(' ') {
                let indent = line.len() - line.trim_start().len();
                assert_eq!(indent % 2, 0, "Indent should be multiple of 2: {:?}", line);
            }
        }
    }

    // ========================================================================
    // Spacing Normalisation Test Fixtures (eu-2n5)
    // ========================================================================

    #[test]
    fn test_spacing_colon() {
        let source = "x:1\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Colon should have space after
        assert!(
            formatted.contains(": "),
            "Colon should have space after: {}",
            formatted
        );
    }

    #[test]
    fn test_spacing_comma_in_list() {
        let source = "items: [1,2,3]\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Commas should have space after
        assert!(
            formatted.contains(", ") || formatted.contains(",\n"),
            "Commas should have proper spacing: {}",
            formatted
        );
    }

    #[test]
    fn test_spacing_braces() {
        let source = "obj: {a:1}\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Braces should have proper spacing
        assert!(
            formatted.contains("{ ") || formatted.contains("{\n"),
            "Opening brace should have space: {}",
            formatted
        );
    }

    #[test]
    fn test_spacing_operators() {
        let source = "result: 1+2*3\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Binary operators should have spaces
        assert!(
            formatted.contains(" + ") || formatted.contains(" * "),
            "Operators should have spaces: {}",
            formatted
        );
    }

    #[test]
    fn test_spacing_dot_access() {
        let source = "result: obj . field\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // Dot access should not have extra spaces
        // Note: This depends on the language's style preferences
        use crate::syntax::rowan::parse_unit;
        let reparsed = parse_unit(&formatted);
        assert!(reparsed.errors().is_empty(), "Dot access should parse");
    }

    #[test]
    fn test_spacing_no_trailing_whitespace() {
        let source = "x: 1   \ny: 2\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();

        // No trailing whitespace on lines
        for line in formatted.lines() {
            assert!(
                !line.ends_with(' ') && !line.ends_with('\t'),
                "No trailing whitespace: {:?}",
                line
            );
        }
    }

    // ========================================================================
    // Edge Case Test Fixtures (eu-2261)
    // ========================================================================

    #[test]
    fn test_edge_case_empty_block() {
        let source = "empty: {}\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = crate::syntax::rowan::parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Empty block should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_edge_case_empty_list() {
        let source = "items: []\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = crate::syntax::rowan::parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Empty list should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_edge_case_comment_only() {
        let source = "# Just a comment\n";
        let config = FormatterConfig::new(80, 2, true);

        let result = format_source(source, &config);
        // Comment-only files should either format successfully or gracefully handle
        assert!(result.is_ok(), "Comment-only file should not error");
    }

    #[test]
    fn test_edge_case_deeply_nested() {
        let source = "a: { b: { c: { d: { e: 1 } } } }\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = crate::syntax::rowan::parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Deeply nested should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_edge_case_unicode_identifier() {
        let source = "données: 42\n";
        let config = FormatterConfig::new(80, 2, true);

        let formatted = format_source(source, &config).unwrap();
        let reparsed = crate::syntax::rowan::parse_unit(&formatted);

        assert!(
            reparsed.errors().is_empty(),
            "Unicode identifier should parse: {:?}",
            reparsed.errors()
        );
    }

    #[test]
    fn test_edge_case_multiple_blank_lines() {
        let source = "x: 1\n\n\n\ny: 2\n";
        let config = FormatterConfig::default();

        let formatted = format_source(source, &config).unwrap();

        // Conservative mode should preserve some blank lines
        assert!(
            formatted.contains("\n\n"),
            "Multiple blank lines should preserve separation"
        );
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
            "format_unit",
            crate::syntax::rowan::scaling::FORMATTED,
            |src| crate::syntax::rowan::parse_unit(src).tree(),
            |unit| {
                formatter.format_unit(unit).unwrap();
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
    fn test_format_source_scales_linearly_in_nesting_depth() {
        // Parsing and formatting together: parse_unit copied each nested
        // block's events into every enclosing block, so it was quadratic
        // in depth.
        let config = FormatterConfig::new(80, 2, true);
        let scaling = crate::syntax::rowan::scaling::FORMATTED;
        crate::syntax::rowan::scaling::assert_linear_in_depth("format_source", scaling, |src| {
            format_source(src, &config).unwrap();
        });
    }
}
