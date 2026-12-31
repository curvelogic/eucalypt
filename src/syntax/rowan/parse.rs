//! Rowan parser

use std::marker::PhantomData;
use std::mem::swap;

use super::brackets;
use super::kind::SyntaxKind::{self, *};

use super::lex::Lexer;
use super::{ast, Parse, ParseError};
use crate::common::depth::MAX_EXPRESSION_DEPTH;

use rowan::{GreenNode, GreenNodeBuilder};
use rowan::{TextRange, TextSize};

/// Parse generates a sequence of events, which read alongside the
/// lexer's token sequence can be used to create a GreenNode.
#[derive(Debug)]
enum ParseEvent {
    StartNode(SyntaxKind),
    Finish,
    Token(SyntaxKind),
    /// The complete events of a nested block's content, spliced in
    /// place. Moving a nested block's events up as one event, rather
    /// than copying them into every enclosing sink, keeps parsing linear
    /// in nesting depth. A splice always sits inside the node that opened
    /// the block (`BLOCK`, `BRACKET_BLOCK` or `UNIT`), so sinks that scan
    /// their buffers never see one at their top level.
    Splice(Vec<ParseEvent>),
}

/// Flatten spliced events into a single stream, without recursion so
/// deep nesting cannot overflow the stack.
fn flatten_events(events: Vec<ParseEvent>) -> Vec<ParseEvent> {
    let mut out = Vec::with_capacity(events.len());
    let mut stack = vec![events.into_iter()];
    while let Some(top) = stack.last_mut() {
        match top.next() {
            Some(ParseEvent::Splice(inner)) => stack.push(inner.into_iter()),
            Some(e) => out.push(e),
            None => {
                stack.pop();
            }
        }
    }
    out
}

/// Parser to consume lexer and product a green tree
pub struct Parser<'text> {
    /// tokens
    tokens: Vec<(SyntaxKind, &'text str)>,
    /// `starts[i]` is the byte offset of token `i`; `starts[tokens.len()]`
    /// is the length of the text. Offsets are looked up rather than summed
    /// so a position costs O(1) however far into the text it is.
    starts: Vec<TextSize>,
    /// `block_brackets[i]` is whether token `i` is a bracket with a colon
    /// directly inside it: see [`top_level_colons`]
    block_brackets: Vec<bool>,
    /// index into tokens
    next_token: usize,
    /// stack of event sinks to capture events into
    sink_stack: Vec<Box<dyn EventSink>>,
    /// accumulated errors
    errors: Vec<ParseError>,
    /// brackets open around the next token
    nesting: usize,
    /// the most brackets that may be: [`MAX_EXPRESSION_DEPTH`], but for tests
    max_nesting: usize,
    /// the first bracket nested past the limit, if any
    too_deep: Option<TextRange>,
}

/// For each token, whether it opens a bracket with a `COLON` token directly
/// inside it, that is, before its close and not inside another bracket.
///
/// This is the **colon heuristic**: `⟦ … ⟧` content with such a colon is
/// declarations (block mode); without one it is a soup expression. The other
/// kinds of bracket count as nesting, and any close ends the innermost open
/// bracket, whatever its kind: mismatches are reported elsewhere.
///
/// One pass finds them all. Scanning ahead at each bracket instead costs the
/// nesting depth times the length of the text.
fn top_level_colons(tokens: &[(SyntaxKind, &str)]) -> Vec<bool> {
    let mut has_colon = vec![false; tokens.len()];
    let mut open: Vec<usize> = Vec::new();
    for (index, (kind, _)) in tokens.iter().enumerate() {
        if kind.is_open_bracket() {
            open.push(index);
        } else if kind.is_close_bracket() {
            open.pop();
        } else if *kind == COLON {
            if let Some(&innermost) = open.last() {
                has_colon[innermost] = true;
            }
        }
    }
    has_colon
}

impl<'text> Parser<'text> {
    /// Construct directly from text.
    ///
    /// A pre-scan of the token stream is performed to populate the bracket
    /// registry before the main parse begins.
    pub fn new(text: &'text str) -> Self {
        let mut lexer = Lexer::from_text(text);
        let tokens: Vec<_> = lexer
            .by_ref()
            .map(|(tok, span)| (tok, &text[(span.start().into())..span.end().into()]))
            .collect();
        let errors = lexer.unterminated().map(|(kind, span)| {
            let range =
                TextRange::new(u32::from(span.start()).into(), u32::from(span.end()).into());
            match kind {
                SYMBOL | SINGLE_QUOTE_IDENTIFIER => ParseError::UnclosedSingleQuote { range },
                _ => ParseError::UnclosedDoubleQuote { range },
            }
        });
        let mut starts = Vec::with_capacity(tokens.len() + 1);
        let mut offset = TextSize::from(0);
        starts.push(offset);
        for (_, s) in &tokens {
            offset += TextSize::of(*s);
            starts.push(offset);
        }

        Parser {
            block_brackets: top_level_colons(&tokens),
            tokens,
            starts,
            next_token: 0,
            sink_stack: vec![Box::new(SimpleEventSink::default())],
            errors: errors.into_iter().collect(),
            nesting: 0,
            max_nesting: MAX_EXPRESSION_DEPTH,
            too_deep: None,
        }
    }

    /// Parse a unit, including top level metadata and all declarations
    pub fn parse_unit(&mut self) -> Parse<ast::Unit> {
        self.sink().start_node(UNIT);
        self.add_trivia();
        self.parse_block_content();
        self.add_trivia();
        self.sink().finish_node();

        // anything else is an error

        Parse {
            green_node: self.build(),
            errors: self.take_errors(),
            _ty: PhantomData,
        }
    }

    /// Parse a single expression (as might be passed to `-e`)
    pub fn parse_expression(&mut self) -> Parse<ast::Soup> {
        self.parse_soup();
        Parse {
            green_node: self.build(),
            errors: self.take_errors(),
            _ty: PhantomData,
        }
    }

    /// Take the accumulated errors. Nesting past the limit is reported
    /// alone: with the brackets past it unparsed, any other error may be a
    /// consequence of it, and there can be one for each open bracket.
    fn take_errors(&mut self) -> Vec<ParseError> {
        let errors = std::mem::take(&mut self.errors);
        match self.too_deep.take() {
            Some(range) => vec![ParseError::NestedTooDeeply { range }],
            None => errors,
        }
    }

    /// Calculate the text range of the next token for when reporting errors.
    ///
    /// At end of input there is no next token, so the result is an empty
    /// range at the end of the text (an unclosed bracket at end of file
    /// reports its error there rather than indexing past the tokens).
    fn next_range(&self) -> TextRange {
        let ch = self.token_start_at(self.next_token.min(self.tokens.len()));
        match self.tokens.get(self.next_token) {
            Some((_, s)) => TextRange::at(ch, TextSize::of(*s)),
            None => TextRange::empty(ch),
        }
    }

    /// Calculate a text range covering the last consumed token and the next token.
    /// Used for reporting errors that span two adjacent tokens (e.g. `::` is two COLON tokens).
    fn prev_and_next_range(&self) -> TextRange {
        let len = self.tokens.len();
        let start_token = self.next_token.saturating_sub(1).min(len);
        let mut ch = self.token_start_at(start_token);
        let start = ch;
        // span from prev token start to end of next token (either may be
        // absent at the edges of the token stream)
        if let Some((_, s)) = self.tokens.get(start_token) {
            ch += TextSize::of(*s);
        }
        if let Some((_, s)) = self.tokens.get(self.next_token) {
            if self.next_token != start_token {
                ch += TextSize::of(*s);
            }
        }
        TextRange::new(start, ch)
    }

    /// Calculate the text range of the token at the given index (empty at the
    /// end of the text if the index is past the last token).
    fn token_range_at(&self, idx: usize) -> TextRange {
        let start = self.token_start_at(idx.min(self.tokens.len()));
        match self.tokens.get(idx) {
            Some((_, s)) => TextRange::at(start, TextSize::of(*s)),
            None => TextRange::empty(start),
        }
    }

    /// Calculate the start offset of the token at the given index.
    fn token_start_at(&self, idx: usize) -> TextSize {
        self.starts[idx]
    }

    /// Return the byte length of the most recently consumed token.
    ///
    /// Returns zero if no token has been consumed yet (`next_token == 0`) or
    /// the cursor is past the end of the token stream.
    fn prev_token_len(&self) -> TextSize {
        self.next_token
            .checked_sub(1)
            .and_then(|i| self.tokens.get(i))
            .map_or_else(|| 0.into(), |(_, s)| TextSize::of(*s))
    }

    /// Operate on the event sink at the top of the stack
    fn sink(&mut self) -> &mut dyn EventSink {
        self.sink_stack.last_mut().unwrap().as_mut()
    }

    /// Pop and complete the top event sink, passing its events to the
    /// caller.
    ///
    /// Also merges any sink-generated errors into `self.errors`.
    fn finish_sink(&mut self) -> Vec<ParseEvent> {
        if let Some(mut sink) = self.sink_stack.pop() {
            let (events, mut errs) = sink.as_mut().complete();
            self.errors.append(&mut errs);
            events
        } else {
            unreachable!()
        }
    }

    /// Complete the sink that collected a block's content and hand its
    /// events to the enclosing sink as one splice, with the byte length of
    /// the tokens consumed (`start_idx` is the first token of the content).
    fn finish_block_sink(&mut self, start_idx: usize) {
        let events = self.finish_sink();
        // The block sink saw exactly the tokens from `start_idx` up to the
        // cursor, so their length is a difference of offsets.
        let len = self.token_start_at(self.next_token) - self.token_start_at(start_idx);
        self.sink().accept(vec![ParseEvent::Splice(events)], len);
    }

    /// Convert the parse events into a GreenNode
    fn build(&mut self) -> GreenNode {
        let mut events = flatten_events(self.finish_sink());
        let mut surplus_events = self.read_surplus();

        if !surplus_events.is_empty() {
            // tuck any surplus events inside the top level node in a
            // stowaways wrapper
            let last = events.pop().unwrap();
            events.append(&mut surplus_events);
            events.push(last);
        }

        // check that the number of tokens in the event stream is
        // correct
        let mut event_tokens = vec![];
        for e in &events {
            if let ParseEvent::Token(k) = e {
                event_tokens.push(k);
            }
        }
        assert_eq!(
            event_tokens,
            self.tokens
                .iter()
                .map(|(k, _)| k)
                .collect::<Vec<&SyntaxKind>>()
        );

        let mut builder = GreenNodeBuilder::default();
        let mut idx = 0;
        for e in &events {
            match e {
                ParseEvent::StartNode(k) => builder.start_node((*k).into()),
                ParseEvent::Finish => builder.finish_node(),
                ParseEvent::Token(k) => {
                    builder.token((*k).into(), self.tokens[idx].1);
                    idx += 1;
                }
                // flatten_events leaves no splices
                ParseEvent::Splice(_) => {
                    debug_assert!(false, "splice left after flattening")
                }
            }
        }
        builder.finish()
    }

    /// Try to parse literal, pushing token back into tokens on failure
    fn try_parse_literal(&mut self) -> bool {
        if let Some((k, text)) = self.next() {
            if k.is_literal_terminal()
                || k == STRING_PATTERN_START
                || k == C_STRING_PATTERN_START
                || k == RAW_STRING_PATTERN_START
            {
                let start_len = TextSize::of(text);
                match k {
                    STRING_PATTERN_START => {
                        // This is a string pattern, parse it specially
                        self.parse_string_pattern(
                            STRING_PATTERN,
                            STRING_PATTERN_START,
                            STRING_PATTERN_END,
                            start_len,
                        );
                        true
                    }
                    C_STRING_PATTERN_START => {
                        // This is a c-string pattern, parse it specially
                        self.parse_string_pattern(
                            C_STRING_PATTERN,
                            C_STRING_PATTERN_START,
                            C_STRING_PATTERN_END,
                            start_len,
                        );
                        true
                    }
                    RAW_STRING_PATTERN_START => {
                        // This is a raw string pattern, parse it specially
                        self.parse_string_pattern(
                            RAW_STRING_PATTERN,
                            RAW_STRING_PATTERN_START,
                            RAW_STRING_PATTERN_END,
                            start_len,
                        );
                        true
                    }
                    _ => {
                        // Regular literal
                        self.sink().start_node(LITERAL);
                        self.sink().token(k, start_len);
                        self.sink().finish_node();
                        true
                    }
                }
            } else {
                self.push_back();
                false
            }
        } else {
            false
        }
    }

    /// Try to parse name, pushing token back into tokens failure
    fn try_parse_name(&mut self) -> bool {
        if let Some((k, text)) = self.next() {
            if k.is_name_terminal() {
                self.sink().start_node(NAME);
                self.sink().token(k, TextSize::of(text));
                self.sink().finish_node();
                true
            } else {
                self.push_back();
                false
            }
        } else {
            false
        }
    }

    /// An atom is a name or a literal
    fn try_parse_atom(&mut self) -> bool {
        self.try_parse_literal() || self.try_parse_name()
    }

    /// Parse a self contained element
    ///
    /// Every bracket is parsed through here, so this is where nesting is
    /// limited (see [`MAX_EXPRESSION_DEPTH`]).
    fn try_parse_element(&mut self) -> bool {
        if !self.peek().is_some_and(|(k, _)| k.is_open_bracket()) {
            return self.try_parse_atom();
        }
        if self.nesting >= self.max_nesting {
            self.skip_nested_too_deeply();
            return true;
        }
        self.nesting += 1;
        let parsed = self.try_parse_bracketed();
        self.nesting -= 1;
        parsed
    }

    /// Record that the bracket at the next token is nested too deeply and
    /// consume it, up to its matching close bracket, without recursing.
    fn skip_nested_too_deeply(&mut self) {
        let range = self.next_range();
        self.too_deep.get_or_insert(range);
        self.sink().start_node(ERROR_STOWAWAYS);
        let mut open: usize = 0;
        while let Some((k, text)) = self.next() {
            self.sink().token(k, TextSize::of(text));
            if k.is_open_bracket() {
                open += 1;
            } else if k.is_close_bracket() {
                open -= 1;
                if open == 0 {
                    break;
                }
            }
        }
        self.sink().finish_node();
    }

    /// Parse an element that starts with an opening bracket
    fn try_parse_bracketed(&mut self) -> bool {
        match self.peek() {
            Some((OPEN_PAREN, _)) => {
                self.parse_paren_expression();
                true
            }
            Some((OPEN_PAREN_APPLY, _)) => {
                self.parse_apply_tuple();
                true
            }
            Some((OPEN_SQUARE, _)) => self.try_parse_list_expression(),
            Some((OPEN_BRACE, _)) => {
                self.parse_block_expression();
                true
            }
            Some((OPEN_BRACE_APPLY, _)) => {
                // f{x: 1} — juxtaposed block call: sugar for f({x: 1})
                self.parse_block_apply_tuple();
                true
            }
            Some((OPEN_SQUARE_APPLY, _)) => {
                // f[1, 2] — juxtaposed list call: sugar for f([1, 2])
                self.parse_list_apply_tuple();
                true
            }
            Some((BRACKET_OPEN, _)) => {
                self.parse_bracket_expression();
                true
            }
            Some((RESERVED_OPEN, _)) => {
                self.parse_reserved_paren_expression();
                true
            }
            _ => false,
        }
    }

    /// Parse a list expression `[x, y, z]` or a cons pattern `[h : t]`.
    ///
    /// A cons pattern has exactly one soup item before a `:` token (with no
    /// preceding comma), and one soup item after the `:`.  Everything else is
    /// a normal comma-separated list.
    fn try_parse_list_expression(&mut self) -> bool {
        let open_token = self.next_token;
        if let Some((k, text)) = self.next() {
            if k == OPEN_SQUARE {
                // Speculatively parse the first soup item, then decide
                // whether this is a cons pattern or a normal list.
                self.sink().start_node(LIST);
                self.sink().token(k, TextSize::of(text));
                self.add_trivia();
                while self.try_parse_soup() {
                    if self.try_accept(COMMA) {
                        self.add_trivia();
                    } else if self.try_accept(COLON) {
                        // Head/tail separator in list pattern: [heads... : tail]
                        // Emit the colon token and parse exactly one more soup.
                        self.add_trivia();
                        self.try_parse_soup();
                        break;
                    } else {
                        break;
                    }
                }
                self.add_trivia();
                if !self.expect(CLOSE_SQUARE) {
                    self.report_list_open_at_end(open_token);
                    // Recovery: consume to matching ']' or a block boundary.
                    self.recover_to(
                        CLOSE_SQUARE,
                        &[CLOSE_BRACE, CLOSE_PAREN, RESERVED_CLOSE, BRACKET_CLOSE],
                        OPEN_SQUARE,
                    );
                }
                self.sink().finish_node();
                true
            } else {
                false
            }
        } else {
            false
        }
    }

    /// Report the list opened by the token at `open_token` if the input ends
    /// before its `]`. `expect` reports any other token found in its place.
    fn report_list_open_at_end(&mut self, open_token: usize) {
        if self.peek().is_none() {
            let range = self.token_range_at(open_token);
            self.errors.push(ParseError::UnclosedList { range });
        }
    }

    /// Assuming all trivia has been passed, try parsing soup
    /// (requiring at least one element), returning None otherwise
    fn try_parse_soup(&mut self) -> bool {
        if let Some((k, _)) = self.peek() {
            if matches!(
                k,
                CLOSE_BRACE | CLOSE_PAREN | CLOSE_SQUARE | RESERVED_CLOSE | BRACKET_CLOSE | COMMA
            ) {
                return false;
            }
        }

        self.sink().start_node(SOUP);
        while self.try_parse_element() {
            self.add_trivia();
        }
        self.add_trivia();
        self.sink().finish_node();
        true
    }

    fn parse_soup(&mut self) {
        self.sink().start_node(SOUP);
        loop {
            match self.next() {
                Some((WHITESPACE, text)) => {
                    self.sink().token(WHITESPACE, TextSize::of(text));
                }
                Some((COMMENT, text)) => {
                    self.sink().token(COMMENT, TextSize::of(text));
                }
                Some((_k, _s)) => {
                    self.push_back();
                    if !self.try_parse_element() {
                        break;
                    }
                }
                None => break,
            }
        }
        self.add_trivia();
        self.sink().finish_node();
    }

    /// Parse a paren expression: (x y z)
    fn parse_paren_expression(&mut self) {
        self.sink().start_node(PAREN_EXPR);
        self.expect(OPEN_PAREN);
        self.add_trivia();

        self.parse_soup();
        if !self.expect(CLOSE_PAREN) {
            // Recovery: consume to matching ')' or a block/list boundary.
            self.recover_to(
                CLOSE_PAREN,
                &[CLOSE_BRACE, CLOSE_SQUARE, RESERVED_CLOSE, BRACKET_CLOSE],
                OPEN_PAREN,
            );
        }
        self.sink().finish_node();
    }

    /// A paren expression using illegal open / close characters.
    ///
    /// Not valid (and exotic brackets are reserved for future use)
    /// but we'll treat as a paren expression for error handling / LSP
    /// use cases
    fn parse_reserved_paren_expression(&mut self) {
        self.sink().start_node(PAREN_EXPR);
        self.expect(RESERVED_OPEN);
        self.add_trivia();

        self.parse_soup();
        self.expect(RESERVED_CLOSE);
        self.sink().finish_node();
    }

    /// Parse a bracket expression using a Unicode idiot bracket pair.
    ///
    /// For example: `⟦ x ⟧` or `⌈ x ⌉`.
    ///
    /// Block vs soup mode is determined by the **colon heuristic**: if the
    /// bracket content contains a `COLON` token at the top level (nesting
    /// depth zero inside the brackets), the content is parsed as block
    /// declarations (`BRACKET_BLOCK`).  Otherwise it is parsed as a soup
    /// expression (`BRACKET_EXPR`).  An empty bracket pair is soup mode.
    ///
    /// This replaces the earlier `BracketRegistry` pre-scan and makes the
    /// parser self-contained: no cross-file seeding of bracket modes is
    /// required.
    fn parse_bracket_expression(&mut self) {
        let open_char = if let Some((BRACKET_OPEN, open_text)) = self.peek() {
            open_text.chars().next()
        } else {
            None
        };

        // Remember where the opening bracket is; its text range is only
        // computed (an O(n) scan) if the bracket turns out to be unclosed.
        let open_token = self.next_token;
        let is_block_mode = self.block_brackets.get(open_token) == Some(&true);

        if is_block_mode {
            self.sink().start_node(BRACKET_BLOCK);
            self.expect(BRACKET_OPEN);
            self.add_trivia();
            self.parse_block_content_until_bracket_close();
            self.add_trivia();
            if !self.try_accept(BRACKET_CLOSE) {
                let range = self.token_range_at(open_token);
                self.errors.push(ParseError::UnclosedBracketExpr { range });
            }
            self.sink().finish_node();
        } else {
            self.sink().start_node(BRACKET_EXPR);
            // Determine expected close char for validation (deferred to validate.rs)
            let expected_close = open_char.and_then(brackets::close_for_open);
            self.expect(BRACKET_OPEN);
            self.add_trivia();
            self.parse_soup();
            if !self.try_accept(BRACKET_CLOSE) {
                let range = self.token_range_at(open_token);
                self.errors.push(ParseError::UnclosedBracketExpr { range });
            } else if let Some(expected) = expected_close {
                let _ = expected; // validation deferred to validate.rs
            }
            self.sink().finish_node();
        }
    }

    /// Parse block content terminated by BRACKET_CLOSE instead of CLOSE_BRACE.
    fn parse_block_content_until_bracket_close(&mut self) {
        let start_idx = self.next_token;
        let start_offset = self.token_start_at(start_idx);
        self.sink_stack
            .push(Box::new(BlockEventSink::with_start(start_offset)));
        while self.parse_protoblock_element_until_bracket_close() {}
        self.finish_block_sink(start_idx);
    }

    /// Like `parse_protoblock_element` but stops at BRACKET_CLOSE instead of CLOSE_BRACE.
    fn parse_protoblock_element_until_bracket_close(&mut self) -> bool {
        match self.next() {
            Some((COLON, _)) => {
                let first_colon_len = self.prev_token_len();
                if let Some((COLON, _)) = self.peek() {
                    let range = self.prev_and_next_range();
                    self.next();
                    let second_colon_len = self.prev_token_len();
                    self.errors.push(ParseError::InvalidDoubleColon { range });
                    self.sink().start_node(ERROR_STOWAWAYS);
                    self.sink().token(COLON, first_colon_len);
                    self.sink().token(COLON, second_colon_len);
                    self.sink().finish_node();
                } else {
                    self.sink().token(COLON, first_colon_len);
                }
                self.add_trivia();
                true
            }
            Some((k, text)) if k == BACKTICK || k == COMMA || k == WHITESPACE || k == COMMENT => {
                let len = TextSize::of(text);
                self.sink().token(k, len);
                self.add_trivia();
                true
            }
            Some((BRACKET_CLOSE, _)) => {
                self.push_back();
                false
            }
            Some(_) => {
                self.push_back();
                self.try_parse_element()
            }
            None => false,
        }
    }

    /// Parse an apply tuple [...](x, y, z)
    fn parse_apply_tuple(&mut self) {
        self.sink().start_node(ARG_TUPLE);
        self.expect(OPEN_PAREN_APPLY);
        self.add_trivia();

        while self.try_parse_soup() {
            if !self.try_accept(COMMA) {
                break;
            }
            self.add_trivia();
        }
        self.add_trivia();

        if !self.expect(CLOSE_PAREN) {
            // Error recovery: consume unexpected tokens up to and including the
            // closing paren. Without this, stray tokens (e.g. a bare colon in
            // `f(2, 2:)`) escape into the block parser, which misinterprets them
            // as declaration separators and drops buffered events, causing a
            // token-accounting assertion failure.
            while let Some((k, _)) = self.next() {
                if k == CLOSE_PAREN {
                    let len = self.prev_token_len();
                    self.sink().token(CLOSE_PAREN, len);
                    break;
                }
                // Don't cross block or list boundaries.
                if matches!(
                    k,
                    CLOSE_BRACE | CLOSE_SQUARE | RESERVED_CLOSE | BRACKET_CLOSE
                ) {
                    self.push_back();
                    break;
                }
                let tok_len = self.prev_token_len();
                self.sink().start_node(ERROR_STOWAWAYS);
                self.sink().token(k, tok_len);
                self.sink().finish_node();
            }
        }

        self.sink().finish_node();
    }

    /// Parse a juxtaposed block call `f{x: 1}` as an `ARG_TUPLE` containing a single block.
    ///
    /// This desugars `f{x: 1}` to the same AST as `f({x: 1})`.
    fn parse_block_apply_tuple(&mut self) {
        self.sink().start_node(ARG_TUPLE);
        self.sink().start_node(SOUP);
        self.sink().start_node(BLOCK);
        // Consume the OPEN_BRACE_APPLY token as-is.
        self.expect(OPEN_BRACE_APPLY);
        self.add_trivia();
        self.parse_block_content();
        self.add_trivia();
        self.expect(CLOSE_BRACE);
        self.sink().finish_node(); // BLOCK
        self.sink().finish_node(); // SOUP
        self.sink().finish_node(); // ARG_TUPLE
    }

    /// Parse a juxtaposed list call `f[1, 2]` as an `ARG_TUPLE` containing a single list.
    ///
    /// This desugars `f[1, 2]` to the same AST as `f([1, 2])`.
    fn parse_list_apply_tuple(&mut self) {
        let open_token = self.next_token;
        self.sink().start_node(ARG_TUPLE);
        self.sink().start_node(SOUP);
        self.sink().start_node(LIST);
        // Consume the OPEN_SQUARE_APPLY token as-is.
        self.expect(OPEN_SQUARE_APPLY);
        self.add_trivia();
        while self.try_parse_soup() {
            if self.try_accept(COMMA) {
                self.add_trivia();
            } else if self.try_accept(COLON) {
                // Head/tail separator inside a list apply argument
                self.add_trivia();
                self.try_parse_soup();
                break;
            } else {
                break;
            }
        }
        self.add_trivia();
        if !self.expect(CLOSE_SQUARE) {
            self.report_list_open_at_end(open_token);
        }
        self.sink().finish_node(); // LIST
        self.sink().finish_node(); // SOUP
        self.sink().finish_node(); // ARG_TUPLE
    }

    /// Parse a block expression (next token is '{')
    fn parse_block_expression(&mut self) {
        self.sink().start_node(BLOCK);
        self.expect(OPEN_BRACE);
        self.add_trivia();
        self.parse_block_content();
        self.add_trivia();
        if !self.expect(CLOSE_BRACE) {
            // Recovery: consume to matching '}' or EOF, wrapping stray tokens.
            self.recover_to(
                CLOSE_BRACE,
                &[CLOSE_PAREN, CLOSE_SQUARE, RESERVED_CLOSE, BRACKET_CLOSE],
                OPEN_BRACE,
            );
        }
        self.sink().finish_node();
    }

    /// Parse content of block or unit
    fn parse_block_content(&mut self) {
        // Pass the starting byte offset so the BlockEventSink can compute
        // accurate source positions for declaration-level errors.
        let start_idx = self.next_token;
        let start_offset = self.token_start_at(start_idx);
        self.sink_stack
            .push(Box::new(BlockEventSink::with_start(start_offset)));
        while self.parse_protoblock_element() {}
        self.finish_block_sink(start_idx);
    }

    /// Parse a temporary protoblock element
    fn parse_protoblock_element(&mut self) -> bool {
        match self.next() {
            Some((COLON, _)) => {
                // Check for '::' — this is not valid eucalypt syntax and, if both
                // COLON tokens reach the BlockEventSink unguarded, causes a panic in
                // token accounting. Catch it here: wrap both tokens in an ERROR node so
                // the BlockEventSink treats them as ordinary buffered content rather
                // than declaration separators.
                let first_colon_len = self.prev_token_len();
                if let Some((COLON, _)) = self.peek() {
                    let range = self.prev_and_next_range();
                    self.next(); // consume second COLON
                    let second_colon_len = self.prev_token_len();
                    self.errors.push(ParseError::InvalidDoubleColon { range });
                    self.sink().start_node(ERROR_STOWAWAYS);
                    self.sink().token(COLON, first_colon_len);
                    self.sink().token(COLON, second_colon_len);
                    self.sink().finish_node();
                } else {
                    self.sink().token(COLON, first_colon_len);
                }
                self.add_trivia();
                true
            }
            Some((k, text)) if k == BACKTICK || k == COMMA || k == WHITESPACE || k == COMMENT => {
                let len = TextSize::of(text);
                self.sink().token(k, len);
                self.add_trivia();
                true
            }
            Some((CLOSE_BRACE, _)) => {
                self.push_back();
                false
            }
            Some(_) => {
                self.push_back();
                self.try_parse_element()
            }
            None => false,
        }
    }

    /// Gather up any unparsed tokens for insertion as stowaways
    fn read_surplus(&mut self) -> Vec<ParseEvent> {
        let mut surplus_events = vec![];
        while let Some((token, _)) = self.next() {
            if surplus_events.is_empty() {
                surplus_events.push(ParseEvent::StartNode(ERROR_STOWAWAYS));
            }
            surplus_events.push(ParseEvent::Token(token));
        }
        if !surplus_events.is_empty() {
            surplus_events.push(ParseEvent::Finish);
        }
        surplus_events
    }

    /// Expects and adds as leaf a particular token, otherwise recording
    /// an `UnexpectedToken` error and returning false
    fn expect(&mut self, kind: SyntaxKind) -> bool {
        if let Some((k, text)) = self.next() {
            if k == kind {
                let len = TextSize::of(text);
                self.sink().token(k, len);
                true
            } else {
                self.push_back();
                self.errors.push(ParseError::UnexpectedToken {
                    expected: kind,
                    actual: k,
                    range: self.next_range(),
                });
                false
            }
        } else {
            false
        }
    }

    /// Consume tokens, wrapping them in `ERROR_STOWAWAYS`, until the given
    /// closing delimiter is found (consuming it) or a higher-level boundary
    /// (`stop_at`) is encountered (pushing it back).
    ///
    /// Nesting is tracked so inner delimiter pairs are consumed as a unit.
    /// Used for expression-level error recovery on missing closing delimiters.
    fn recover_to(&mut self, close: SyntaxKind, stop_at: &[SyntaxKind], open: SyntaxKind) {
        let mut depth: usize = 0;
        let mut has_stowaways = false;

        loop {
            match self.peek() {
                None => break,
                Some((k, text)) if k == close && depth == 0 => {
                    // Found the matching close delimiter — consume it.
                    let len = TextSize::of(text);
                    self.next();
                    if has_stowaways {
                        self.sink().finish_node();
                    }
                    self.sink().token(close, len);
                    return;
                }
                Some((k, _)) if stop_at.contains(&k) => {
                    // Higher-level boundary: leave it for the parent parser.
                    break;
                }
                Some((k, _)) => {
                    // Track nesting.
                    if k == open || k.is_open_bracket() {
                        depth += 1;
                    } else if k.is_close_bracket() && depth > 0 {
                        depth -= 1;
                    }

                    if !has_stowaways {
                        self.sink().start_node(ERROR_STOWAWAYS);
                        has_stowaways = true;
                    }
                    self.next();
                    let tok_len = self.prev_token_len();
                    self.sink().token(k, tok_len);
                }
            }
        }

        if has_stowaways {
            self.sink().finish_node();
        }
    }

    fn try_accept(&mut self, kind: SyntaxKind) -> bool {
        if let Some((k, text)) = self.next() {
            if k == kind {
                let len = TextSize::of(text);
                self.sink().token(k, len);
                true
            } else {
                self.push_back();
                false
            }
        } else {
            false
        }
    }

    /// Back up one token
    fn push_back(&mut self) {
        if self.next_token > 0 {
            self.next_token -= 1
        } else {
            panic!("reversing beyond start of stream")
        }
    }

    fn peek(&self) -> Option<(SyntaxKind, &'text str)> {
        self.tokens.get(self.next_token).cloned()
    }

    /// Take the next token from tokens
    fn next(&mut self) -> Option<(SyntaxKind, &'text str)> {
        let ret = self.tokens.get(self.next_token);
        if ret.is_some() {
            self.next_token += 1;
        }
        ret.cloned()
    }

    fn add_trivia(&mut self) {
        while let Some((k, text)) = self.peek() {
            if k.is_trivial() {
                let len = TextSize::of(text);
                self.next();
                self.sink().token(k, len);
            } else {
                break;
            }
        }
    }

    /// Parse a string pattern with interpolation
    ///
    /// The pattern_kind, start_kind, and end_kind parameters allow this method
    /// to work for plain strings, c-strings, and r-strings.
    ///
    /// `start_len` is the byte length of the opening delimiter token, which
    /// was already consumed by the caller before this method is entered.
    fn parse_string_pattern(
        &mut self,
        pattern_kind: SyntaxKind,
        start_kind: SyntaxKind,
        end_kind: SyntaxKind,
        start_len: TextSize,
    ) {
        self.sink().start_node(pattern_kind);
        self.sink().token(start_kind, start_len); // emit already-consumed opening quote

        // Process tokens until we reach the end kind
        while let Some((kind, text)) = self.peek() {
            let tok_len = TextSize::of(text);
            if kind == end_kind {
                self.next(); // consume closing quote
                self.sink().token(end_kind, tok_len);
                break;
            }

            match kind {
                STRING_LITERAL_CONTENT => {
                    self.next();
                    self.sink().start_node(STRING_LITERAL_CONTENT);
                    self.sink().token(STRING_LITERAL_CONTENT, tok_len);
                    self.sink().finish_node();
                }
                STRING_ESCAPED_OPEN => {
                    self.next();
                    self.sink().start_node(STRING_ESCAPED_OPEN);
                    self.sink().token(STRING_ESCAPED_OPEN, tok_len);
                    self.sink().finish_node();
                }
                STRING_ESCAPED_CLOSE => {
                    self.next();
                    self.sink().start_node(STRING_ESCAPED_CLOSE);
                    self.sink().token(STRING_ESCAPED_CLOSE, tok_len);
                    self.sink().finish_node();
                }
                OPEN_BRACE => {
                    // Start of interpolation — record the token index before consuming
                    let open_brace_idx = self.next_token;
                    self.sink().start_node(STRING_INTERPOLATION);
                    self.next(); // consume {
                    self.sink().token(OPEN_BRACE, tok_len);

                    // Parse interpolation content
                    let reported_later = self.parse_string_interpolation_content();

                    // Consume closing brace
                    if let Some((CLOSE_BRACE, close_text)) = self.peek() {
                        let close_len = TextSize::of(close_text);
                        self.next();
                        self.sink().token(CLOSE_BRACE, close_len);
                    } else {
                        // No closing brace immediately — consume any stray
                        // interpolation tokens that the content parser did not
                        // consume.  We stop if we encounter a closing brace (which
                        // means the format spec or dotted path was merely malformed,
                        // not truly unclosed) or the end of the enclosing string.
                        let mut found_close = false;
                        // The range of the non-trivia tokens left over, if any.
                        let mut leftover: Option<TextRange> = None;
                        // In a c-string, `{{` is not an escape (a literal
                        // brace there is `\{`): an interpolation opening
                        // straight onto a second `{` gets a note saying so.
                        let doubled_c_brace = end_kind == C_STRING_PATTERN_END
                            && self.next_token == open_brace_idx + 1
                            && matches!(self.peek(), Some((OPEN_BRACE, _)));
                        while let Some((k, stray_text)) = self.peek() {
                            let stray_len = TextSize::of(stray_text);
                            if k == CLOSE_BRACE {
                                // A closing brace is present; consume it and stop.
                                // The interpolation is closed but malformed —
                                // `{a b}`, `{x:.2f}` — so the tokens left over
                                // are reported rather than silently dropped.
                                self.next();
                                self.sink().token(CLOSE_BRACE, stray_len);
                                found_close = true;
                                // A doubled brace in a c-string is reported
                                // here even when the content would otherwise
                                // be reported by desugaring (`c"{{a.b}}"`),
                                // whose hint (double the brace) is wrong
                                // for a c-string.
                                if let Some(range) =
                                    leftover.filter(|_| doubled_c_brace || !reported_later)
                                {
                                    self.errors.push(if doubled_c_brace {
                                        ParseError::DoubledBraceInCString { range }
                                    } else {
                                        ParseError::InvalidStringInterpolation { range }
                                    });
                                }
                                break;
                            }
                            if k == STRING_LITERAL_CONTENT
                                || k == STRING_PATTERN_END
                                || k == C_STRING_PATTERN_END
                                || k == RAW_STRING_PATTERN_END
                                || k == end_kind
                            {
                                // Stop before the end of the string — these
                                // will be consumed by the outer loop.
                                break;
                            }
                            if !k.is_trivial() {
                                let at =
                                    TextRange::at(self.token_start_at(self.next_token), stray_len);
                                leftover = Some(leftover.map_or(at, |r| r.cover(at)));
                            }
                            self.next();
                            self.sink().token(k, stray_len);
                        }
                        if !found_close {
                            let open_start = self.token_start_at(open_brace_idx);
                            let open_len = TextSize::of(self.tokens[open_brace_idx].1);
                            self.errors.push(ParseError::UnclosedStringInterpolation {
                                range: TextRange::at(open_start, open_len),
                            });
                        }
                    }

                    self.sink().finish_node(); // end STRING_INTERPOLATION
                }
                _ => {
                    // Unexpected token - consume and keep it in the tree so
                    // that the tree remains lossless
                    self.next();
                    self.sink().token(kind, tok_len);
                }
            }
        }

        self.sink().finish_node(); // end pattern
    }

    /// Parse the content inside an interpolation {...}
    ///
    /// Returns true when the content has already been reported as invalid,
    /// so the caller does not report its leftovers too. That is the case
    /// for a dotted lookup with no name in it at all (`{..}`), which
    /// desugaring reports, and for a dotted lookup with a leading or
    /// trailing dot (`{.x}`, `{x.}`), which is reported here: without the
    /// error it would read silently as `{x}`.
    fn parse_string_interpolation_content(&mut self) -> bool {
        self.add_trivia();
        let mut parsed_name = false;
        // The first dot not between two names (`{.x}`, `{x.}`), if any.
        let mut stray_dot: Option<TextRange> = None;

        // Check if we have dotted references by looking ahead, no further
        // than the string: the rest of the text is not this lookup's
        let has_dots = self
            .tokens
            .iter()
            .skip(self.next_token)
            .take_while(|(kind, _)| {
                !matches!(
                    kind,
                    CLOSE_BRACE
                        | COLON
                        | STRING_PATTERN_END
                        | C_STRING_PATTERN_END
                        | RAW_STRING_PATTERN_END
                )
            })
            .any(|(kind, _)| *kind == OPERATOR_IDENTIFIER);

        if has_dots {
            // Create a soup to hold the interpolation expression
            self.sink().start_node(SOUP);

            // Parse the first target (must exist)
            if let Some((STRING_INTERPOLATION_TARGET, text)) = self.peek() {
                let len = TextSize::of(text);
                self.next();
                self.sink().start_node(NAME);
                self.sink().token(STRING_INTERPOLATION_TARGET, len);
                self.sink().finish_node(); // end NAME
                parsed_name = true;
            }
            self.add_trivia();
            let leading_dot = !parsed_name;

            // Parse alternating dots and targets
            while let Some((OPERATOR_IDENTIFIER, text)) = self.peek() {
                if text == "." {
                    let dot_len = TextSize::of(text);
                    let dot_range = TextRange::at(self.token_start_at(self.next_token), dot_len);
                    if leading_dot && stray_dot.is_none() {
                        stray_dot = Some(dot_range);
                    }
                    // Parse the dot
                    self.next();
                    self.sink().start_node(NAME);
                    self.sink().token(OPERATOR_IDENTIFIER, dot_len);
                    self.sink().finish_node(); // end NAME
                    self.add_trivia();

                    // Parse the following target
                    if let Some((STRING_INTERPOLATION_TARGET, tgt_text)) = self.peek() {
                        let tgt_len = TextSize::of(tgt_text);
                        self.next();
                        self.sink().start_node(NAME);
                        self.sink().token(STRING_INTERPOLATION_TARGET, tgt_len);
                        self.sink().finish_node(); // end NAME
                        parsed_name = true;
                        self.add_trivia();
                    } else {
                        // Malformed - dot without following target
                        if stray_dot.is_none() {
                            stray_dot = Some(dot_range);
                        }
                        break;
                    }
                } else {
                    break;
                }
            }

            self.sink().finish_node(); // end SOUP
        } else {
            // Simple case - just one target
            if let Some((STRING_INTERPOLATION_TARGET, text)) = self.peek() {
                let len = TextSize::of(text);
                self.next();
                self.sink().start_node(STRING_INTERPOLATION_TARGET);
                self.sink().token(STRING_INTERPOLATION_TARGET, len);
                self.sink().finish_node();
            }
            self.add_trivia();
        }

        // Check for format spec (colon followed by format)
        if let Some((COLON, colon_text)) = self.peek() {
            let colon_len = TextSize::of(colon_text);
            self.next(); // consume :
            self.sink().token(COLON, colon_len);
            self.add_trivia();

            if let Some((STRING_FORMAT_SPEC, spec_text)) = self.peek() {
                let spec_len = TextSize::of(spec_text);
                self.next();
                self.sink().start_node(STRING_FORMAT_SPEC);
                self.sink().token(STRING_FORMAT_SPEC, spec_len);
                self.sink().finish_node();
            }
            self.add_trivia();
        }
        if !has_dots || !parsed_name {
            // `{..}` and friends are reported by desugaring.
            return has_dots;
        }
        if let Some(range) = stray_dot {
            self.errors
                .push(ParseError::InvalidStringInterpolation { range });
            return true;
        }
        false
    }
}

trait EventSink {
    fn start_node(&mut self, kind: SyntaxKind);
    fn finish_node(&mut self);
    /// Accept events from a sub-sink.
    ///
    /// `len` is the total byte length of all tokens in `events`.  Sinks that
    /// track source positions (e.g. [`BlockEventSink`]) use it to advance
    /// their running offset; sinks that do not (e.g. [`SimpleEventSink`])
    /// ignore it.
    fn accept(&mut self, events: Vec<ParseEvent>, len: TextSize);
    /// Emit a token of the given kind.
    ///
    /// `len` is the byte length of the token text.  Sinks that track source
    /// positions (e.g. [`BlockEventSink`]) use it to maintain a running
    /// offset; sinks that do not (e.g. [`SimpleEventSink`]) ignore it.
    fn token(&mut self, kind: SyntaxKind, len: TextSize);
    /// Complete and return `(events, additional_errors)`.
    ///
    /// Most sinks return an empty error vec; `BlockEventSink` also returns
    /// errors for malformed declarations (e.g. missing colon).
    fn complete(&mut self) -> (Vec<ParseEvent>, Vec<ParseError>);
}

#[derive(Default)]
struct SimpleEventSink(Vec<ParseEvent>);

impl EventSink for SimpleEventSink {
    fn start_node(&mut self, kind: SyntaxKind) {
        self.0.push(ParseEvent::StartNode(kind));
    }

    fn finish_node(&mut self) {
        self.0.push(ParseEvent::Finish);
    }

    fn accept(&mut self, events: Vec<ParseEvent>, _len: TextSize) {
        self.0.extend(events);
    }

    fn token(&mut self, kind: SyntaxKind, _len: TextSize) {
        self.0.push(ParseEvent::Token(kind));
    }

    fn complete(&mut self) -> (Vec<ParseEvent>, Vec<ParseError>) {
        let mut ret = vec![];
        swap(&mut self.0, &mut ret);
        (ret, vec![])
    }
}

/// Stores state while accumulating a block
#[derive(Default)]
struct BlockEventSink {
    committed: Vec<ParseEvent>,
    /// Events for the block metadata
    block_meta: Vec<ParseEvent>,
    /// Events waiting for assigning to metadata or declaration
    buffer: Vec<ParseEvent>,
    /// Current declaration if any
    declaration: Option<PendingDeclaration>,
    /// Node depth so we can identify top level delimiters
    depth: usize,
    /// Parse errors discovered while committing declarations (e.g. missing colon)
    errors: Vec<ParseError>,
    /// Running byte offset into the source text, updated by every `token()` call.
    ///
    /// Used to compute accurate `TextRange` values for declaration-level errors
    /// such as [`ParseError::MalformedDeclarationHead`].
    current_offset: TextSize,
    /// Byte offset at the start of the current pending declaration.
    ///
    /// Set when we first see a `COLON` token that begins a new declaration.
    /// `None` when no declaration is being accumulated.
    decl_start_offset: Option<TextSize>,
    /// Byte offset just after the colon of the pending declaration, the end
    /// of an error range for a declaration whose body is empty.
    decl_colon_end: Option<TextSize>,
    /// For each significant (non-trivia) token or nested block in `buffer`,
    /// its event index there and the byte offset where it ends. Kept so
    /// that an error range for a malformed declaration ends at its last
    /// significant token, not at trailing whitespace or the next head.
    /// Only the last entry is read, but `split_off_head` can take any
    /// number of trailing tokens as the next head, and the body then ends
    /// at the last entry before them, so the whole list is kept.
    sig_ends: Vec<(usize, TextSize)>,
    /// End of the last significant token of the body being committed, taken
    /// from `sig_ends` as the buffer becomes the body.
    body_end: Option<TextSize>,
}

struct PendingDeclaration {
    /// Metadata content (if signalled by backtick)
    meta: Option<Vec<ParseEvent>>,
    /// Head content
    head: Vec<ParseEvent>,
    /// Content and trivia around colon
    colon: Vec<ParseEvent>,
    /// Body content
    body: Vec<ParseEvent>,
}

impl BlockEventSink {
    /// Construct a `BlockEventSink` whose running offset begins at `start`.
    ///
    /// This should be the byte offset of the first token that will be
    /// delivered to this sink, so that error ranges reflect absolute file
    /// positions rather than positions relative to the block start.
    fn with_start(start: TextSize) -> Self {
        Self {
            current_offset: start,
            ..Default::default()
        }
    }
}

impl EventSink for BlockEventSink {
    fn start_node(&mut self, kind: SyntaxKind) {
        self.depth += 1;
        self.buffer.push(ParseEvent::StartNode(kind))
    }

    fn finish_node(&mut self) {
        self.depth -= 1;
        self.buffer.push(ParseEvent::Finish)
    }

    fn accept(&mut self, events: Vec<ParseEvent>, len: TextSize) {
        self.current_offset += len;
        self.sig_ends.push((self.buffer.len(), self.current_offset));
        self.buffer.extend(events);
    }

    fn token(&mut self, kind: SyntaxKind, len: TextSize) {
        // Record where a significant token ends, at its index in the buffer.
        // A colon or backtick at depth 0 delimits declarations rather than
        // being body content, and a comma only separates.
        let delimiter = kind == COMMA || (self.depth == 0 && matches!(kind, COLON | BACKTICK));
        if !kind.is_trivial() && !delimiter {
            self.sig_ends
                .push((self.buffer.len(), self.current_offset + len));
        }
        if self.depth == 0 {
            match kind {
                BACKTICK => {
                    // A backtick starts a new declaration, so a pending one
                    // that already has its colon is complete even if its
                    // body is empty (`x: ` + backtick): commit it rather
                    // than let the new declaration overwrite it.
                    if !self.buffer.is_empty() || self.declaration_awaiting_body() {
                        match self.declaration {
                            Some(ref mut d) => {
                                self.body_end = self.sig_ends.last().map(|&(_, end)| end);
                                swap(&mut d.body, &mut self.buffer);
                                self.sig_ends.clear();
                                self.commit_declaration();
                                self.decl_start_offset = None;
                            }
                            None => {
                                swap(&mut self.block_meta, &mut self.buffer);
                                self.sig_ends.clear();
                                self.commit_meta();
                            }
                        }
                    }
                    self.declaration = Some(PendingDeclaration {
                        meta: Some(vec![]), // expect meta
                        head: vec![],
                        colon: vec![],
                        body: vec![],
                    });
                    // Record the start of this declaration at the backtick.
                    self.decl_start_offset = Some(self.current_offset);
                    self.current_offset += len;
                    self.buffer.push(ParseEvent::Token(kind));
                }
                COLON => {
                    let mut head_nodes = self.split_off_head();

                    // A declaration that already has its colon is complete
                    // when the next colon arrives, even if nothing but its
                    // head candidate (or nothing at all) has been buffered
                    // since: `x: : 1`. Commit it now with its empty body so
                    // that the new declaration cannot overwrite its head and
                    // drop its tokens.
                    if self.buffer.is_empty() && self.declaration_awaiting_body() {
                        self.commit_declaration();
                        self.decl_start_offset = None;
                    } else if !self.buffer.is_empty() {
                        match self.declaration {
                            Some(ref mut d) => {
                                // if meta is set and empty it is
                                // expecting metadata
                                if d.meta.as_ref().is_some_and(|m| m.is_empty()) {
                                    swap(d.meta.as_mut().unwrap(), &mut self.buffer);
                                    self.sig_ends.clear();
                                } else {
                                    // expecting body of last block
                                    self.body_end = self.sig_ends.last().map(|&(_, end)| end);
                                    swap(&mut d.body, &mut self.buffer);
                                    self.sig_ends.clear();
                                    self.commit_declaration();
                                    self.decl_start_offset = None;
                                }
                            }
                            None => {
                                swap(&mut self.block_meta, &mut self.buffer);
                                self.sig_ends.clear();
                                self.commit_meta();
                            }
                        }
                    }

                    // If we have empty head but we have a declaration with metadata,
                    // try to backtrack and extract the last expression from metadata as head
                    if head_nodes.is_empty() {
                        if let Some(ref mut d) = self.declaration {
                            if let Some(ref mut meta) = d.meta {
                                if let Some(extracted_head) =
                                    Self::extract_last_expression_from_metadata(meta)
                                {
                                    head_nodes = extracted_head;
                                }
                            }
                        }
                    }

                    // Record the start of this new declaration at the colon's
                    // byte position, which is the current offset before we
                    // consume the colon.  A backtick-prefixed declaration may
                    // have set decl_start_offset already; overwrite it here so
                    // the range always starts at the colon when no valid head
                    // preceded it.
                    self.decl_start_offset = Some(self.current_offset);

                    self.current_offset += len;
                    self.decl_colon_end = Some(self.current_offset);

                    match self.declaration {
                        Some(ref mut d) => {
                            swap(&mut head_nodes, &mut d.head);
                            d.colon.push(ParseEvent::Token(kind));
                        }
                        None => {
                            self.declaration = Some(PendingDeclaration {
                                meta: None,
                                head: head_nodes,
                                colon: vec![ParseEvent::Token(kind)],
                                body: vec![],
                            })
                        }
                    }
                }
                COMMA => {
                    self.current_offset += len;
                    // comma always tacks on the end of what we're buffering
                    self.buffer.push(ParseEvent::Token(kind));
                    match self.declaration {
                        Some(ref mut d) => {
                            if d.meta.is_some() {
                                // error case ' { ` x , }'
                            } else {
                                // expecting body of last block
                                self.body_end = self.sig_ends.last().map(|&(_, end)| end);
                                swap(&mut d.body, &mut self.buffer);
                                self.sig_ends.clear();
                                self.commit_declaration();
                                self.decl_start_offset = None;
                            }
                        }
                        None => {
                            // Bare names separated by commas, e.g. `{x, y}` in a
                            // block pattern. Commas are optional separators just as
                            // in block literals, so leave the buffer as-is and let
                            // complete() accumulate everything into block metadata,
                            // producing the same result as `{x y}`.
                        }
                    }
                }
                _ => {
                    self.current_offset += len;
                    self.buffer.push(ParseEvent::Token(kind));
                }
            }
        } else {
            self.current_offset += len;
            self.buffer.push(ParseEvent::Token(kind));
        }
    }

    /// Complete the block parse and return `(events, errors)`.
    fn complete(&mut self) -> (Vec<ParseEvent>, Vec<ParseError>) {
        let mut ret = vec![];
        if !self.buffer.is_empty() {
            match self.declaration {
                Some(ref mut d) => {
                    // expecting body of last block
                    self.body_end = self.sig_ends.last().map(|&(_, end)| end);
                    swap(&mut d.body, &mut self.buffer);
                    self.sig_ends.clear();
                    self.commit_declaration();
                }
                None => {
                    swap(&mut self.block_meta, &mut self.buffer);
                    self.sig_ends.clear();
                    self.commit_meta();
                }
            }
        } else if self.declaration.is_some() {
            // Orphaned declaration with empty body (e.g. `{ : }` while
            // typing a monad tag).  Commit it so all tokens are accounted
            // for — it will have an empty body which is valid for error
            // recovery and LSP completion.
            self.commit_declaration();
        }
        swap(&mut self.committed, &mut ret);
        let mut errs = vec![];
        swap(&mut self.errors, &mut errs);
        (ret, errs)
    }
}

impl BlockEventSink {
    /// Whether the pending declaration has seen its colon and so is
    /// collecting its body. Such a declaration must be committed, even with
    /// an empty body, before another declaration starts; otherwise the new
    /// one replaces it and its tokens are lost from the tree.
    fn declaration_awaiting_body(&self) -> bool {
        self.declaration
            .as_ref()
            .is_some_and(|d| !d.colon.is_empty())
    }

    /// Block metadata is complete, copy it to the underlying builder,
    /// unless we've already committed other content in which this is
    /// not meta but surplus content
    fn commit_meta(&mut self) {
        if self.committed.is_empty() {
            self.committed.push(ParseEvent::StartNode(BLOCK_META));
            self.committed.push(ParseEvent::StartNode(SOUP));
            self.committed.append(&mut self.block_meta);
            self.committed.push(ParseEvent::Finish);
            self.committed.push(ParseEvent::Finish);
        } else {
            // loose content at this stage is no longer metadata -
            // it's trivia or stowaways
            if self
                .block_meta
                .iter()
                .all(|e| matches!(e, ParseEvent::Token(k) if k.is_trivial()))
            {
                self.committed.append(&mut self.block_meta);
            } else {
                self.committed.push(ParseEvent::StartNode(ERROR_STOWAWAYS));
                self.committed.append(&mut self.block_meta);
                self.committed.push(ParseEvent::Finish);
            }
        }
    }

    /// Pending declaration is complete, copy it to the underlying builder.
    ///
    /// If the declaration head is empty (i.e. `split_off_head` failed to
    /// extract a valid head), the entire declaration is wrapped in an `ERROR`
    /// node for declaration-level error recovery.  This isolates the malformed
    /// binding so that surrounding valid declarations still parse correctly.
    fn commit_declaration(&mut self) {
        if let Some(ref mut decl) = self.declaration {
            // Determine whether the head is non-trivially populated.
            let has_non_trivial_head = decl
                .head
                .iter()
                .any(|e| !matches!(e, ParseEvent::Token(k) if k.is_trivial()));

            if !has_non_trivial_head && !decl.colon.is_empty() {
                // Malformed declaration: colon present but no valid head was
                // extracted.  Wrap the whole thing in an ERROR node so that
                // adjacent valid declarations are not affected.
                //
                // The range covers from the declaration start (the colon or
                // backtick that opened it) up to the current offset.  If no
                // start was recorded (shouldn't happen), fall back to the
                // current offset as a single-byte range.
                // It ends at the body's last significant token, or after the
                // colon when the body is empty, so it covers no trailing
                // whitespace and no head split off for the next declaration.
                // (A head `split_off_head` refuses stays in this body.)
                let range_start = self.decl_start_offset.unwrap_or(self.current_offset);
                let range_end = self
                    .body_end
                    .or(self.decl_colon_end)
                    .unwrap_or(self.current_offset)
                    .max(range_start);
                let range = rowan::TextRange::new(range_start, range_end);
                self.errors
                    .push(ParseError::MalformedDeclarationHead { range });
                self.committed.push(ParseEvent::StartNode(ERROR));
                if let Some(m) = &mut decl.meta {
                    self.committed.append(m);
                }
                self.committed.append(&mut decl.head);
                self.committed.append(&mut decl.colon);
                self.committed.append(&mut decl.body);
                self.committed.push(ParseEvent::Finish);
            } else {
                self.committed.push(ParseEvent::StartNode(DECLARATION));
                if let Some(m) = &mut decl.meta {
                    self.committed.push(ParseEvent::StartNode(DECL_META));
                    self.committed.push(ParseEvent::StartNode(SOUP));
                    self.committed.append(m);
                    self.committed.push(ParseEvent::Finish);
                    self.committed.push(ParseEvent::Finish);
                }

                self.committed.push(ParseEvent::StartNode(DECL_HEAD));
                self.committed.append(&mut decl.head);
                self.committed.push(ParseEvent::Finish);

                self.committed.append(&mut decl.colon);

                self.committed.push(ParseEvent::StartNode(DECL_BODY));
                self.committed.push(ParseEvent::StartNode(SOUP));

                // split trailing comma & trivia off the body
                let mut idx = decl.body.len();
                for e in decl.body.iter().rev() {
                    match e {
                        ParseEvent::Token(COMMA)
                        | ParseEvent::Token(WHITESPACE)
                        | ParseEvent::Token(COMMENT) => {
                            idx -= 1;
                        }
                        _ => {
                            break;
                        }
                    }
                }
                let trailer = decl.body.split_off(idx);

                self.committed.append(&mut decl.body);
                self.committed.push(ParseEvent::Finish);
                self.committed.push(ParseEvent::Finish);
                self.committed.push(ParseEvent::Finish);

                for e in trailer {
                    self.committed.push(e);
                }
            }
        }
        self.declaration = None;
        self.body_end = None;
        self.decl_colon_end = None;
    }

    /// After encoutering a colon, split what must be the declaration
    /// head off the end of the buffer.
    ///
    /// If a sensible declaration head cannot be split off, return an
    /// empty split as best effot to continue the parse
    fn split_off_head(&mut self) -> Vec<ParseEvent> {
        if self.buffer.is_empty() {
            return vec![];
        }

        let mut depth = 0;
        let mut has_args = false;
        let mut idx = self.buffer.len();
        for e in self.buffer.iter().rev() {
            idx -= 1;
            match e {
                ParseEvent::Finish => {
                    depth += 1;
                }
                ParseEvent::StartNode(_) if depth > 1 => {
                    depth -= 1;
                }
                ParseEvent::StartNode(PAREN_EXPR)
                | ParseEvent::StartNode(NAME)
                | ParseEvent::StartNode(BRACKET_EXPR) => {
                    break;
                }
                // A pattern to take a value apart with. Parameters can only
                // follow a name.
                ParseEvent::StartNode(LIST) | ParseEvent::StartNode(BLOCK) if !has_args => {
                    break;
                }
                ParseEvent::StartNode(ARG_TUPLE) => {
                    has_args = true;
                    depth -= 1;
                }
                ParseEvent::StartNode(_t) => {
                    // invalid - refuse split
                    return vec![];
                }
                ParseEvent::Token(k) if k.is_trivial() => {}
                ParseEvent::Token(_) if depth == 0 => {
                    // invalid - refuse split
                    return vec![];
                }
                // A nested block's content, always inside its BLOCK node.
                ParseEvent::Splice(_) => {
                    debug_assert!(depth > 0, "splice outside its block node")
                }
                _ => {}
            }
        }
        // The head's tokens leave the buffer, so their ends no longer bound
        // the body.
        self.sig_ends.retain(|&(i, _)| i < idx);
        self.buffer.split_off(idx)
    }

    /// Extract the last complete expression from metadata events to use as declaration head.
    /// This handles cases like: ` { complex: metadata } (head): body
    /// where (head) should be the declaration head, not part of metadata.
    fn extract_last_expression_from_metadata(
        meta: &mut Vec<ParseEvent>,
    ) -> Option<Vec<ParseEvent>> {
        if meta.is_empty() {
            return None;
        }

        let mut depth = 0;
        let mut idx = meta.len();
        let mut found_expression = false;

        // Scan backwards to find the last complete expression
        for e in meta.iter().rev() {
            idx -= 1;
            match e {
                ParseEvent::Finish => {
                    depth += 1;
                }
                ParseEvent::StartNode(_) if depth > 1 => {
                    depth -= 1;
                }
                ParseEvent::StartNode(PAREN_EXPR)
                | ParseEvent::StartNode(NAME)
                | ParseEvent::StartNode(ARG_TUPLE) => {
                    found_expression = true;
                    if depth == 0 {
                        break;
                    }
                    depth -= 1;
                }
                ParseEvent::StartNode(_) => {
                    if depth == 0 {
                        // We've gone too far back - this is not part of the expression
                        idx += 1;
                        break;
                    }
                    depth -= 1;
                }
                ParseEvent::Token(k) if k.is_trivial() => {
                    // Skip whitespace, comments
                    if depth == 0 && found_expression {
                        idx += 1;
                        break;
                    }
                }
                ParseEvent::Token(_) => {
                    if depth == 0 {
                        // We've gone too far back
                        idx += 1;
                        break;
                    }
                }
                // A nested block's content, always inside its BLOCK node.
                ParseEvent::Splice(_) => {
                    debug_assert!(depth > 0, "splice outside its block node")
                }
            }
        }

        if found_expression && idx < meta.len() {
            // Split off the expression from the metadata
            let mut extracted = meta.split_off(idx);

            // Convert ARG_TUPLE to PAREN_EXPR for operator declarations
            // ARG_TUPLE is used in parameter context, but for declaration heads
            // we need PAREN_EXPR to match the validation logic
            if let Some(ParseEvent::StartNode(ARG_TUPLE)) = extracted.first() {
                extracted[0] = ParseEvent::StartNode(PAREN_EXPR);
            }

            Some(extracted)
        } else {
            None
        }
    }
}

#[cfg(test)]
mod tests {

    use std::path::Path;

    use crate::syntax::rowan::kind::SyntaxKind::{DECLARATION, DECL_HEAD};
    use crate::syntax::rowan::{parse_expr, parse_unit, ParseError};
    use rowan::ast::AstNode;

    fn verify_expr(text: &str, parse_repr: &str) {
        let parse = parse_expr(text);
        println!("checking: {text}");
        assert_eq!(format!("\n{:#?}", parse.syntax_node()), parse_repr);
        assert!(parse.ok().is_ok());
    }

    fn verify_unit(text: &str, parse_repr: &str) {
        let parse = parse_unit(text);
        assert_eq!(format!("\n{:#?}", parse.syntax_node()), parse_repr);
        assert!(parse.ok().is_ok());
    }

    #[test]
    fn test_literals() {
        verify_expr(
            ":foo",
            r#"
SOUP@0..4
  LITERAL@0..4
    SYMBOL@0..4 ":foo"
"#,
        );

        verify_expr(
            ":'bar'",
            r#"
SOUP@0..6
  LITERAL@0..6
    SYMBOL@0..6 ":'bar'"
"#,
        );

        verify_expr(
            ":'~*&^%'",
            r#"
SOUP@0..8
  LITERAL@0..8
    SYMBOL@0..8 ":'~*&^%'"
"#,
        );

        verify_expr(
            "\"foo\"",
            r#"
SOUP@0..5
  LITERAL@0..5
    STRING@0..5 "\"foo\""
"#,
        );

        verify_expr(
            "\"إ\"",
            r#"
SOUP@0..4
  LITERAL@0..4
    STRING@0..4 "\"إ\""
"#,
        );

        verify_expr(
            "-1234.1234",
            r#"
SOUP@0..10
  LITERAL@0..10
    NUMBER@0..10 "-1234.1234"
"#,
        );

        verify_expr(
            "-1234",
            r#"
SOUP@0..5
  LITERAL@0..5
    NUMBER@0..5 "-1234"
"#,
        );

        verify_expr(
            "999",
            r#"
SOUP@0..3
  LITERAL@0..3
    NUMBER@0..3 "999"
"#,
        );
    }

    #[test]
    fn test_identifiers() {
        verify_expr(
            "xyz",
            r#"
SOUP@0..3
  NAME@0..3
    UNQUOTED_IDENTIFIER@0..3 "xyz"
"#,
        );

        verify_expr(
            "?xyz",
            r#"
SOUP@0..4
  NAME@0..4
    UNQUOTED_IDENTIFIER@0..4 "?xyz"
"#,
        );

        verify_expr(
            "a-b-c?",
            r#"
SOUP@0..6
  NAME@0..6
    UNQUOTED_IDENTIFIER@0..6 "a-b-c?"
"#,
        );

        verify_expr(
            "•1",
            r#"
SOUP@0..4
  NAME@0..4
    UNQUOTED_IDENTIFIER@0..4 "•1"
"#,
        );

        verify_expr(
            "__BIF",
            r#"
SOUP@0..5
  NAME@0..5
    UNQUOTED_IDENTIFIER@0..5 "__BIF"
"#,
        );

        verify_expr(
            "__1",
            r#"
SOUP@0..3
  NAME@0..3
    UNQUOTED_IDENTIFIER@0..3 "__1"
"#,
        );

        verify_expr(
            "∨",
            r#"
SOUP@0..3
  NAME@0..3
    OPERATOR_IDENTIFIER@0..3 "∨"
"#,
        );

        verify_expr(
            "∘",
            r#"
SOUP@0..3
  NAME@0..3
    OPERATOR_IDENTIFIER@0..3 "∘"
"#,
        );

        verify_expr(
            "&&",
            r#"
SOUP@0..2
  NAME@0..2
    OPERATOR_IDENTIFIER@0..2 "&&"
"#,
        );

        verify_expr(
            "-",
            r#"
SOUP@0..1
  NAME@0..1
    OPERATOR_IDENTIFIER@0..1 "-"
"#,
        );

        verify_expr(
            "'asdf'",
            r#"
SOUP@0..6
  NAME@0..6
    SINGLE_QUOTE_IDENTIFIER@0..6 "'asdf'"
"#,
        );

        verify_expr(
            "'::||\t||::'",
            r#"
SOUP@0..11
  NAME@0..11
    SINGLE_QUOTE_IDENTIFIER@0..11 "'::||\t||::'"
"#,
        );
    }

    #[test]
    fn test_empty_list() {
        verify_expr(
            "[]",
            r#"
SOUP@0..2
  LIST@0..2
    OPEN_SQUARE@0..1 "["
    CLOSE_SQUARE@1..2 "]"
"#,
        );
    }

    #[test]
    fn test_expressions() {
        verify_expr(
            "(2 + 3)",
            r#"
SOUP@0..7
  PAREN_EXPR@0..7
    OPEN_PAREN@0..1 "("
    SOUP@1..6
      LITERAL@1..2
        NUMBER@1..2 "2"
      WHITESPACE@2..3 " "
      NAME@3..4
        OPERATOR_IDENTIFIER@3..4 "+"
      WHITESPACE@4..5 " "
      LITERAL@5..6
        NUMBER@5..6 "3"
    CLOSE_PAREN@6..7 ")"
"#,
        );

        verify_expr(
            "(2+3)",
            r#"
SOUP@0..5
  PAREN_EXPR@0..5
    OPEN_PAREN@0..1 "("
    SOUP@1..4
      LITERAL@1..2
        NUMBER@1..2 "2"
      NAME@2..3
        OPERATOR_IDENTIFIER@2..3 "+"
      LITERAL@3..4
        NUMBER@3..4 "3"
    CLOSE_PAREN@4..5 ")"
"#,
        );

        verify_expr(
            "[x, y, z]",
            r#"
SOUP@0..9
  LIST@0..9
    OPEN_SQUARE@0..1 "["
    SOUP@1..2
      NAME@1..2
        UNQUOTED_IDENTIFIER@1..2 "x"
    COMMA@2..3 ","
    WHITESPACE@3..4 " "
    SOUP@4..5
      NAME@4..5
        UNQUOTED_IDENTIFIER@4..5 "y"
    COMMA@5..6 ","
    WHITESPACE@6..7 " "
    SOUP@7..8
      NAME@7..8
        UNQUOTED_IDENTIFIER@7..8 "z"
    CLOSE_SQUARE@8..9 "]"
"#,
        );

        verify_expr(
            "f(x)",
            r#"
SOUP@0..4
  NAME@0..1
    UNQUOTED_IDENTIFIER@0..1 "f"
  ARG_TUPLE@1..4
    OPEN_PAREN_APPLY@1..2 "("
    SOUP@2..3
      NAME@2..3
        UNQUOTED_IDENTIFIER@2..3 "x"
    CLOSE_PAREN@3..4 ")"
"#,
        );

        verify_expr(
            "x f g h",
            r#"
SOUP@0..7
  NAME@0..1
    UNQUOTED_IDENTIFIER@0..1 "x"
  WHITESPACE@1..2 " "
  NAME@2..3
    UNQUOTED_IDENTIFIER@2..3 "f"
  WHITESPACE@3..4 " "
  NAME@4..5
    UNQUOTED_IDENTIFIER@4..5 "g"
  WHITESPACE@5..6 " "
  NAME@6..7
    UNQUOTED_IDENTIFIER@6..7 "h"
"#,
        );

        verify_expr(
            " x f g h ",
            r#"
SOUP@0..9
  WHITESPACE@0..1 " "
  NAME@1..2
    UNQUOTED_IDENTIFIER@1..2 "x"
  WHITESPACE@2..3 " "
  NAME@3..4
    UNQUOTED_IDENTIFIER@3..4 "f"
  WHITESPACE@4..5 " "
  NAME@5..6
    UNQUOTED_IDENTIFIER@5..6 "g"
  WHITESPACE@6..7 " "
  NAME@7..8
    UNQUOTED_IDENTIFIER@7..8 "h"
  WHITESPACE@8..9 " "
"#,
        );

        verify_expr(
            "#\n x #\n f #\n g #\n h ",
            r##"
SOUP@0..20
  COMMENT@0..1 "#"
  WHITESPACE@1..3 "\n "
  NAME@3..4
    UNQUOTED_IDENTIFIER@3..4 "x"
  WHITESPACE@4..5 " "
  COMMENT@5..6 "#"
  WHITESPACE@6..8 "\n "
  NAME@8..9
    UNQUOTED_IDENTIFIER@8..9 "f"
  WHITESPACE@9..10 " "
  COMMENT@10..11 "#"
  WHITESPACE@11..13 "\n "
  NAME@13..14
    UNQUOTED_IDENTIFIER@13..14 "g"
  WHITESPACE@14..15 " "
  COMMENT@15..16 "#"
  WHITESPACE@16..18 "\n "
  NAME@18..19
    UNQUOTED_IDENTIFIER@18..19 "h"
  WHITESPACE@19..20 " "
"##,
        );

        verify_expr(
            "[:x,]",
            r#"
SOUP@0..5
  LIST@0..5
    OPEN_SQUARE@0..1 "["
    SOUP@1..3
      LITERAL@1..3
        SYMBOL@1..3 ":x"
    COMMA@3..4 ","
    CLOSE_SQUARE@4..5 "]"
"#,
        );

        verify_expr(
            "[:x, ]",
            r#"
SOUP@0..6
  LIST@0..6
    OPEN_SQUARE@0..1 "["
    SOUP@1..3
      LITERAL@1..3
        SYMBOL@1..3 ":x"
    COMMA@3..4 ","
    WHITESPACE@4..5 " "
    CLOSE_SQUARE@5..6 "]"
"#,
        );
    }

    #[test]
    fn test_blocks() {
        verify_expr(
            "{x: 3}",
            r#"
SOUP@0..6
  BLOCK@0..6
    OPEN_BRACE@0..1 "{"
    DECLARATION@1..5
      DECL_HEAD@1..2
        NAME@1..2
          UNQUOTED_IDENTIFIER@1..2 "x"
      COLON@2..3 ":"
      DECL_BODY@3..5
        SOUP@3..5
          WHITESPACE@3..4 " "
          LITERAL@4..5
            NUMBER@4..5 "3"
    CLOSE_BRACE@5..6 "}"
"#,
        );

        verify_expr(
            "{x: 3 y: 4}",
            r#"
SOUP@0..11
  BLOCK@0..11
    OPEN_BRACE@0..1 "{"
    DECLARATION@1..5
      DECL_HEAD@1..2
        NAME@1..2
          UNQUOTED_IDENTIFIER@1..2 "x"
      COLON@2..3 ":"
      DECL_BODY@3..5
        SOUP@3..5
          WHITESPACE@3..4 " "
          LITERAL@4..5
            NUMBER@4..5 "3"
    WHITESPACE@5..6 " "
    DECLARATION@6..10
      DECL_HEAD@6..7
        NAME@6..7
          UNQUOTED_IDENTIFIER@6..7 "y"
      COLON@7..8 ":"
      DECL_BODY@8..10
        SOUP@8..10
          WHITESPACE@8..9 " "
          LITERAL@9..10
            NUMBER@9..10 "4"
    CLOSE_BRACE@10..11 "}"
"#,
        );

        verify_expr(
            "{}",
            r#"
SOUP@0..2
  BLOCK@0..2
    OPEN_BRACE@0..1 "{"
    CLOSE_BRACE@1..2 "}"
"#,
        );
    }

    #[test]
    fn test_fn_declaration() {
        verify_expr(
            "{f(x, y): x + 3}",
            r#"
SOUP@0..16
  BLOCK@0..16
    OPEN_BRACE@0..1 "{"
    DECLARATION@1..15
      DECL_HEAD@1..8
        NAME@1..2
          UNQUOTED_IDENTIFIER@1..2 "f"
        ARG_TUPLE@2..8
          OPEN_PAREN_APPLY@2..3 "("
          SOUP@3..4
            NAME@3..4
              UNQUOTED_IDENTIFIER@3..4 "x"
          COMMA@4..5 ","
          WHITESPACE@5..6 " "
          SOUP@6..7
            NAME@6..7
              UNQUOTED_IDENTIFIER@6..7 "y"
          CLOSE_PAREN@7..8 ")"
      COLON@8..9 ":"
      DECL_BODY@9..15
        SOUP@9..15
          WHITESPACE@9..10 " "
          NAME@10..11
            UNQUOTED_IDENTIFIER@10..11 "x"
          WHITESPACE@11..12 " "
          NAME@12..13
            OPERATOR_IDENTIFIER@12..13 "+"
          WHITESPACE@13..14 " "
          LITERAL@14..15
            NUMBER@14..15 "3"
    CLOSE_BRACE@15..16 "}"
"#,
        );
    }

    #[test]
    fn test_plain_binop_decl() {
        verify_expr(
            "{ (x &&& y): y }",
            r#"
SOUP@0..16
  BLOCK@0..16
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    DECLARATION@2..14
      DECL_HEAD@2..11
        PAREN_EXPR@2..11
          OPEN_PAREN@2..3 "("
          SOUP@3..10
            NAME@3..4
              UNQUOTED_IDENTIFIER@3..4 "x"
            WHITESPACE@4..5 " "
            NAME@5..8
              OPERATOR_IDENTIFIER@5..8 "&&&"
            WHITESPACE@8..9 " "
            NAME@9..10
              UNQUOTED_IDENTIFIER@9..10 "y"
          CLOSE_PAREN@10..11 ")"
      COLON@11..12 ":"
      DECL_BODY@12..14
        SOUP@12..14
          WHITESPACE@12..13 " "
          NAME@13..14
            UNQUOTED_IDENTIFIER@13..14 "y"
    WHITESPACE@14..15 " "
    CLOSE_BRACE@15..16 "}"
"#,
        );
    }

    #[test]
    fn test_plain_prefixop_decl() {
        verify_expr(
            "{(! y): y}",
            r#"
SOUP@0..10
  BLOCK@0..10
    OPEN_BRACE@0..1 "{"
    DECLARATION@1..9
      DECL_HEAD@1..6
        PAREN_EXPR@1..6
          OPEN_PAREN@1..2 "("
          SOUP@2..5
            NAME@2..3
              OPERATOR_IDENTIFIER@2..3 "!"
            WHITESPACE@3..4 " "
            NAME@4..5
              UNQUOTED_IDENTIFIER@4..5 "y"
          CLOSE_PAREN@5..6 ")"
      COLON@6..7 ":"
      DECL_BODY@7..9
        SOUP@7..9
          WHITESPACE@7..8 " "
          NAME@8..9
            UNQUOTED_IDENTIFIER@8..9 "y"
    CLOSE_BRACE@9..10 "}"
"#,
        );
    }

    #[test]
    fn test_plain_postfixop_decl() {
        verify_expr(
            "{ ( y * ): y }",
            r#"
SOUP@0..14
  BLOCK@0..14
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    DECLARATION@2..12
      DECL_HEAD@2..9
        PAREN_EXPR@2..9
          OPEN_PAREN@2..3 "("
          WHITESPACE@3..4 " "
          SOUP@4..8
            NAME@4..5
              UNQUOTED_IDENTIFIER@4..5 "y"
            WHITESPACE@5..6 " "
            NAME@6..7
              OPERATOR_IDENTIFIER@6..7 "*"
            WHITESPACE@7..8 " "
          CLOSE_PAREN@8..9 ")"
      COLON@9..10 ":"
      DECL_BODY@10..12
        SOUP@10..12
          WHITESPACE@10..11 " "
          NAME@11..12
            UNQUOTED_IDENTIFIER@11..12 "y"
    WHITESPACE@12..13 " "
    CLOSE_BRACE@13..14 "}"
"#,
        );
    }

    #[test]
    fn test_unary_op_decl() {
        verify_expr(
            "{(∅):0}",
            r#"
SOUP@0..9
  BLOCK@0..9
    OPEN_BRACE@0..1 "{"
    DECLARATION@1..8
      DECL_HEAD@1..6
        PAREN_EXPR@1..6
          OPEN_PAREN@1..2 "("
          SOUP@2..5
            NAME@2..5
              OPERATOR_IDENTIFIER@2..5 "∅"
          CLOSE_PAREN@5..6 ")"
      COLON@6..7 ":"
      DECL_BODY@7..8
        SOUP@7..8
          LITERAL@7..8
            NUMBER@7..8 "0"
    CLOSE_BRACE@8..9 "}"
"#,
        );
    }

    #[test]
    fn test_block_meta() {
        verify_expr(
            "{ a b c foo: :bar}",
            r#"
SOUP@0..18
  BLOCK@0..18
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    BLOCK_META@2..8
      SOUP@2..8
        NAME@2..3
          UNQUOTED_IDENTIFIER@2..3 "a"
        WHITESPACE@3..4 " "
        NAME@4..5
          UNQUOTED_IDENTIFIER@4..5 "b"
        WHITESPACE@5..6 " "
        NAME@6..7
          UNQUOTED_IDENTIFIER@6..7 "c"
        WHITESPACE@7..8 " "
    DECLARATION@8..17
      DECL_HEAD@8..11
        NAME@8..11
          UNQUOTED_IDENTIFIER@8..11 "foo"
      COLON@11..12 ":"
      DECL_BODY@12..17
        SOUP@12..17
          WHITESPACE@12..13 " "
          LITERAL@13..17
            SYMBOL@13..17 ":bar"
    CLOSE_BRACE@17..18 "}"
"#,
        );
    }

    #[test]
    fn test_complex_blocks() {
        verify_expr(
            "{ α: [:x, :y, :z] = [:x, :y, :z, ] }",
            r#"
SOUP@0..37
  BLOCK@0..37
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    DECLARATION@2..35
      DECL_HEAD@2..4
        NAME@2..4
          UNQUOTED_IDENTIFIER@2..4 "α"
      COLON@4..5 ":"
      DECL_BODY@5..35
        SOUP@5..35
          WHITESPACE@5..6 " "
          LIST@6..18
            OPEN_SQUARE@6..7 "["
            SOUP@7..9
              LITERAL@7..9
                SYMBOL@7..9 ":x"
            COMMA@9..10 ","
            WHITESPACE@10..11 " "
            SOUP@11..13
              LITERAL@11..13
                SYMBOL@11..13 ":y"
            COMMA@13..14 ","
            WHITESPACE@14..15 " "
            SOUP@15..17
              LITERAL@15..17
                SYMBOL@15..17 ":z"
            CLOSE_SQUARE@17..18 "]"
          WHITESPACE@18..19 " "
          NAME@19..20
            OPERATOR_IDENTIFIER@19..20 "="
          WHITESPACE@20..21 " "
          LIST@21..35
            OPEN_SQUARE@21..22 "["
            SOUP@22..24
              LITERAL@22..24
                SYMBOL@22..24 ":x"
            COMMA@24..25 ","
            WHITESPACE@25..26 " "
            SOUP@26..28
              LITERAL@26..28
                SYMBOL@26..28 ":y"
            COMMA@28..29 ","
            WHITESPACE@29..30 " "
            SOUP@30..32
              LITERAL@30..32
                SYMBOL@30..32 ":z"
            COMMA@32..33 ","
            WHITESPACE@33..34 " "
            CLOSE_SQUARE@34..35 "]"
    WHITESPACE@35..36 " "
    CLOSE_BRACE@36..37 "}"
"#,
        );
    }

    #[test]
    pub fn test_simple_unit() {
        verify_unit(
            "x: :foo",
            r#"
UNIT@0..7
  DECLARATION@0..7
    DECL_HEAD@0..1
      NAME@0..1
        UNQUOTED_IDENTIFIER@0..1 "x"
    COLON@1..2 ":"
    DECL_BODY@2..7
      SOUP@2..7
        WHITESPACE@2..3 " "
        LITERAL@3..7
          SYMBOL@3..7 ":foo"
"#,
        );
    }

    #[test]
    pub fn test_block_with_decl_meta() {
        verify_expr(
            "{ `:meta foo: :bar }",
            r#"
SOUP@0..20
  BLOCK@0..20
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    DECLARATION@2..18
      DECL_META@2..9
        SOUP@2..9
          BACKTICK@2..3 "`"
          LITERAL@3..8
            SYMBOL@3..8 ":meta"
          WHITESPACE@8..9 " "
      DECL_HEAD@9..12
        NAME@9..12
          UNQUOTED_IDENTIFIER@9..12 "foo"
      COLON@12..13 ":"
      DECL_BODY@13..18
        SOUP@13..18
          WHITESPACE@13..14 " "
          LITERAL@14..18
            SYMBOL@14..18 ":bar"
    WHITESPACE@18..19 " "
    CLOSE_BRACE@19..20 "}"
"#,
        );
    }

    #[test]
    pub fn test_several_decls() {
        verify_unit(
            "` :foo z(f): g g(x): y x: 0",
            r#"
UNIT@0..27
  DECLARATION@0..14
    DECL_META@0..7
      SOUP@0..7
        BACKTICK@0..1 "`"
        WHITESPACE@1..2 " "
        LITERAL@2..6
          SYMBOL@2..6 ":foo"
        WHITESPACE@6..7 " "
    DECL_HEAD@7..11
      NAME@7..8
        UNQUOTED_IDENTIFIER@7..8 "z"
      ARG_TUPLE@8..11
        OPEN_PAREN_APPLY@8..9 "("
        SOUP@9..10
          NAME@9..10
            UNQUOTED_IDENTIFIER@9..10 "f"
        CLOSE_PAREN@10..11 ")"
    COLON@11..12 ":"
    DECL_BODY@12..14
      SOUP@12..14
        WHITESPACE@12..13 " "
        NAME@13..14
          UNQUOTED_IDENTIFIER@13..14 "g"
  WHITESPACE@14..15 " "
  DECLARATION@15..22
    DECL_HEAD@15..19
      NAME@15..16
        UNQUOTED_IDENTIFIER@15..16 "g"
      ARG_TUPLE@16..19
        OPEN_PAREN_APPLY@16..17 "("
        SOUP@17..18
          NAME@17..18
            UNQUOTED_IDENTIFIER@17..18 "x"
        CLOSE_PAREN@18..19 ")"
    COLON@19..20 ":"
    DECL_BODY@20..22
      SOUP@20..22
        WHITESPACE@20..21 " "
        NAME@21..22
          UNQUOTED_IDENTIFIER@21..22 "y"
  WHITESPACE@22..23 " "
  DECLARATION@23..27
    DECL_HEAD@23..24
      NAME@23..24
        UNQUOTED_IDENTIFIER@23..24 "x"
    COLON@24..25 ":"
    DECL_BODY@25..27
      SOUP@25..27
        WHITESPACE@25..26 " "
        LITERAL@26..27
          NUMBER@26..27 "0"
"#,
        );
    }

    #[test]
    pub fn test_block_with_commas() {
        verify_expr(
            "{ x: y, z: w, }",
            r#"
SOUP@0..15
  BLOCK@0..15
    OPEN_BRACE@0..1 "{"
    WHITESPACE@1..2 " "
    DECLARATION@2..6
      DECL_HEAD@2..3
        NAME@2..3
          UNQUOTED_IDENTIFIER@2..3 "x"
      COLON@3..4 ":"
      DECL_BODY@4..6
        SOUP@4..6
          WHITESPACE@4..5 " "
          NAME@5..6
            UNQUOTED_IDENTIFIER@5..6 "y"
    COMMA@6..7 ","
    WHITESPACE@7..8 " "
    DECLARATION@8..12
      DECL_HEAD@8..9
        NAME@8..9
          UNQUOTED_IDENTIFIER@8..9 "z"
      COLON@9..10 ":"
      DECL_BODY@10..12
        SOUP@10..12
          WHITESPACE@10..11 " "
          NAME@11..12
            UNQUOTED_IDENTIFIER@11..12 "w"
    COMMA@12..13 ","
    WHITESPACE@13..14 " "
    CLOSE_BRACE@14..15 "}"
"#,
        );
    }

    #[test]
    pub fn test_complex_unit() {
        verify_unit(
            r#"#!/usr/bin/env eu

{ doc: "unit meta" }

x: 123

` "docs"
f(y): y + 234

ns: {
  a: b d c e # comment
}

"#,
            r##"
UNIT@0..105
  COMMENT@0..17 "#!/usr/bin/env eu"
  WHITESPACE@17..19 "\n\n"
  BLOCK_META@19..41
    SOUP@19..41
      BLOCK@19..39
        OPEN_BRACE@19..20 "{"
        WHITESPACE@20..21 " "
        DECLARATION@21..37
          DECL_HEAD@21..24
            NAME@21..24
              UNQUOTED_IDENTIFIER@21..24 "doc"
          COLON@24..25 ":"
          DECL_BODY@25..37
            SOUP@25..37
              WHITESPACE@25..26 " "
              LITERAL@26..37
                STRING@26..37 "\"unit meta\""
        WHITESPACE@37..38 " "
        CLOSE_BRACE@38..39 "}"
      WHITESPACE@39..41 "\n\n"
  DECLARATION@41..47
    DECL_HEAD@41..42
      NAME@41..42
        UNQUOTED_IDENTIFIER@41..42 "x"
    COLON@42..43 ":"
    DECL_BODY@43..47
      SOUP@43..47
        WHITESPACE@43..44 " "
        LITERAL@44..47
          NUMBER@44..47 "123"
  WHITESPACE@47..49 "\n\n"
  DECLARATION@49..71
    DECL_META@49..58
      SOUP@49..58
        BACKTICK@49..50 "`"
        WHITESPACE@50..51 " "
        LITERAL@51..57
          STRING@51..57 "\"docs\""
        WHITESPACE@57..58 "\n"
    DECL_HEAD@58..62
      NAME@58..59
        UNQUOTED_IDENTIFIER@58..59 "f"
      ARG_TUPLE@59..62
        OPEN_PAREN_APPLY@59..60 "("
        SOUP@60..61
          NAME@60..61
            UNQUOTED_IDENTIFIER@60..61 "y"
        CLOSE_PAREN@61..62 ")"
    COLON@62..63 ":"
    DECL_BODY@63..71
      SOUP@63..71
        WHITESPACE@63..64 " "
        NAME@64..65
          UNQUOTED_IDENTIFIER@64..65 "y"
        WHITESPACE@65..66 " "
        NAME@66..67
          OPERATOR_IDENTIFIER@66..67 "+"
        WHITESPACE@67..68 " "
        LITERAL@68..71
          NUMBER@68..71 "234"
  WHITESPACE@71..73 "\n\n"
  DECLARATION@73..103
    DECL_HEAD@73..75
      NAME@73..75
        UNQUOTED_IDENTIFIER@73..75 "ns"
    COLON@75..76 ":"
    DECL_BODY@76..103
      SOUP@76..103
        WHITESPACE@76..77 " "
        BLOCK@77..103
          OPEN_BRACE@77..78 "{"
          WHITESPACE@78..81 "\n  "
          DECLARATION@81..91
            DECL_HEAD@81..82
              NAME@81..82
                UNQUOTED_IDENTIFIER@81..82 "a"
            COLON@82..83 ":"
            DECL_BODY@83..91
              SOUP@83..91
                WHITESPACE@83..84 " "
                NAME@84..85
                  UNQUOTED_IDENTIFIER@84..85 "b"
                WHITESPACE@85..86 " "
                NAME@86..87
                  UNQUOTED_IDENTIFIER@86..87 "d"
                WHITESPACE@87..88 " "
                NAME@88..89
                  UNQUOTED_IDENTIFIER@88..89 "c"
                WHITESPACE@89..90 " "
                NAME@90..91
                  UNQUOTED_IDENTIFIER@90..91 "e"
          WHITESPACE@91..92 " "
          COMMENT@92..101 "# comment"
          WHITESPACE@101..102 "\n"
          CLOSE_BRACE@102..103 "}"
  WHITESPACE@103..105 "\n\n"
"##,
        );
    }

    fn parse_eucalypt_file(path: &Path) {
        let text = std::fs::read_to_string(path).unwrap();
        let parse = parse_unit(&text);
        if !parse.errors().is_empty() {
            print!(
                "
{:#?}",
                parse.syntax_node()
            );
            assert!(parse.ok().is_ok());
        }
    }

    /// Whitespace inside a string interpolation must stay in the tree:
    /// the tree's text must equal the source (eu-oaz72.3). A shorter tree
    /// made LSP handlers panic with rowan "Bad offset".
    #[test]
    fn string_interpolation_whitespace_is_lossless() {
        let cases = [
            "x: \"{ a }\"\n",
            "x: \"{a }\"\n",
            "x: \"{\ta:%03d }\"\n",
            "x: \"{ a . b . c : %d }\"\n",
            "x: c\"{ a }\\n\"\n",
            "x: \"{ a b }\"\n",
            "x: \"{ }\"\n",
            "x: \"{ \"\n",
            // eu-oaz72.3 repro, found by fuzzing edits of 096_monadic_blocks.eu
            "(M.\"\n⌈{}⌉: { :monad bind: b }\n`\n\"N\"\n",
        ];
        for src in cases {
            let parse = parse_unit(src);
            let root = parse.syntax_node();
            assert_eq!(
                root.text().to_string(),
                src,
                "tree text differs from source:\n{root:#?}"
            );
        }

        // Whitespace is trivia: the interpolation target is unchanged.
        let parse = parse_unit("x: \"{ a }\"\n");
        let interp = parse
            .syntax_node()
            .descendants()
            .find_map(crate::syntax::rowan::ast::StringInterpolation::cast)
            .expect("interpolation");
        assert_eq!(
            interp.target().and_then(|t| t.value()).as_deref(),
            Some("a")
        );
    }

    /// Tokens left over in a closed interpolation are an error, not
    /// silently dropped: `"{ a b }"` used to read as `{a}`.
    #[test]
    fn string_interpolation_leftover_tokens_are_an_error() {
        for (src, leftover) in [
            ("x: \"{ a b }\"\n", "b"),
            ("x: \"{a b c}\"\n", "b c"),
            ("x: c\"{ a b }\"\n", "b"),
            ("x: \"{a.b c}\"\n", "c"),
            ("x: \"{x:.2f}\"\n", ".2f"),
            ("x: \"{x:a:b}\"\n", ":b"),
            // A leading or trailing dot is reported, once, at the dot:
            // `{.x}` and `{x.}` used to read silently as `{x}`.
            ("x: \"{.x y}\"\n", "."),
            ("x: \"{.x:.2f}\"\n", "."),
            ("x: \"{.x}\"\n", "."),
            ("x: \"{x.}\"\n", "."),
            ("x: \"{ .x }\"\n", "."),
            ("x: \"{ x. }\"\n", "."),
            ("x: \"{x.:%03d}\"\n", "."),
            ("x: c\"{.x}\"\n", "."),
            ("x: c\"{x.}\"\n", "."),
        ] {
            let parse = parse_unit(src);
            assert_eq!(parse.syntax_node().text().to_string(), src);
            match &parse.errors()[..] {
                [crate::syntax::rowan::ParseError::InvalidStringInterpolation { range }] => {
                    assert_eq!(&src[*range], leftover, "range for {src:?}")
                }
                errs => panic!("expected one invalid interpolation error for {src:?}: {errs:?}"),
            }
        }
        for src in [
            "x: \"{ a }\"\n",
            "x: \"{ a.b.c }\"\n",
            "x: \"{a.b}\"\n",
            "x: \"{a.b:%03d}\"\n",
            "x: \"{0}\"\n",
            "x: \"{}\"\n",
            "x: \"{ s : up }\"\n",
            "x: \"{ n : %03d }\"\n",
            "x: c\"{ n : %03d }\\n\"\n",
        ] {
            let parse = parse_unit(src);
            assert!(parse.errors().is_empty(), "{src:?}: {:?}", parse.errors());
        }
    }

    /// A dotted lookup with no first name is reported by desugaring as an
    /// invalid string interpolation, not by the parser as well.
    #[test]
    fn string_interpolation_without_first_name_is_left_to_desugaring() {
        let parse = parse_unit("x: \"{..}\"\n");
        assert!(parse.errors().is_empty(), "{:?}", parse.errors());
    }

    /// A padded format specifier excludes its trailing whitespace.
    #[test]
    fn string_format_spec_is_trimmed() {
        let parse = parse_unit("x: \"{ s : up }\"\n");
        let interp = parse
            .syntax_node()
            .descendants()
            .find_map(crate::syntax::rowan::ast::StringInterpolation::cast)
            .expect("interpolation");
        assert_eq!(
            interp.format_spec().and_then(|f| f.value()).as_deref(),
            Some("up")
        );
    }

    #[test]
    fn test_string_patterns() {
        // Simple string pattern with interpolation
        let text = r#""Hello {name}!""#;
        let parse = parse_expr(text);
        println!("String pattern parse tree:\n{:#?}", parse.syntax_node());
        assert!(parse.ok().is_ok());

        // String pattern with format specifier
        let text = r#""Value: {num:%03d}""#;
        let parse = parse_expr(text);
        println!(
            "String pattern with format spec:\n{:#?}",
            parse.syntax_node()
        );
        assert!(parse.ok().is_ok());

        // String pattern with escaped braces
        let text = r#""Escaped {{braces}} here""#;
        let parse = parse_expr(text);
        println!(
            "String pattern with escaped braces:\n{:#?}",
            parse.syntax_node()
        );
        assert!(parse.ok().is_ok());

        // Test examples from actual harness files

        // From 024_interpolation.eu - basic variable interpolation
        let text = r#"test: "{x}+{y}={z}""#;
        let parse = parse_unit(text);
        println!(
            "Harness example - basic interpolation:\n{:#?}",
            parse.syntax_node()
        );
        assert!(
            parse.ok().is_ok(),
            "Failed to parse basic interpolation from harness"
        );

        // From 024_interpolation.eu - dotted reference with format
        let text = r#"test: "{data.foo.bar:%06d}""#;
        let parse = parse_unit(text);
        println!(
            "Harness example - dotted reference with format:\n{:#?}",
            parse.syntax_node()
        );
        assert!(
            parse.ok().is_ok(),
            "Failed to parse dotted reference with format from harness"
        );

        // From 041_numeric_formats.eu - complex format
        let text = r#"test: "{a:%04d}-{b:%04f}""#;
        let parse = parse_unit(text);
        println!(
            "Harness example - complex format:\n{:#?}",
            parse.syntax_node()
        );
        assert!(
            parse.ok().is_ok(),
            "Failed to parse complex format from harness"
        );

        // From 041_numeric_formats.eu - anaphora with format
        let text = r#"test: "{:%03d}{:%05x}""#;
        let parse = parse_unit(text);
        println!(
            "Harness example - anaphora with format:\n{:#?}",
            parse.syntax_node()
        );
        assert!(
            parse.ok().is_ok(),
            "Failed to parse anaphora with format from harness"
        );
    }

    #[test]
    fn test_specific_string_pattern_files() {
        // Test specific files known to contain string patterns
        let test_files = [
            "tests/harness/024_interpolation.eu",
            "tests/harness/041_numeric_formats.eu",
        ];

        for file_path in &test_files {
            println!("Testing string pattern file: {file_path}");
            let content = std::fs::read_to_string(file_path).unwrap();
            let parse = parse_unit(&content);

            if !parse.errors().is_empty() {
                println!("Errors in {}: {:?}", file_path, parse.errors());
            }

            assert!(
                parse.errors().is_empty(),
                "{file_path} should parse without errors"
            );
            assert!(parse.ok().is_ok(), "{file_path} should parse successfully");
        }
    }

    #[test]
    fn test_block_anaphora() {
        // Test basic block anaphora patterns

        // Unnumbered anaphora
        let text = r#"test: { x: • y: • }"#;
        let parse = parse_unit(text);
        println!("Block anaphora - unnumbered:\n{:#?}", parse.syntax_node());
        assert!(
            parse.ok().is_ok(),
            "Failed to parse unnumbered block anaphora"
        );

        // Numbered anaphora
        let text = r#"test: { third: •2 second: •1 first: •0 }"#;
        let parse = parse_unit(text);
        println!("Block anaphora - numbered:\n{:#?}", parse.syntax_node());
        assert!(
            parse.ok().is_ok(),
            "Failed to parse numbered block anaphora"
        );

        // Anaphora in lambda context
        let text = r#"test: {it: •}"#;
        let parse = parse_unit(text);
        println!("Block anaphora - lambda:\n{:#?}", parse.syntax_node());
        assert!(
            parse.ok().is_ok(),
            "Failed to parse block anaphora in lambda"
        );

        // Test the actual harness file
        let content = std::fs::read_to_string("tests/harness/031_block_anaphora.eu").unwrap();
        let parse = parse_unit(&content);

        if !parse.errors().is_empty() {
            println!("Errors in block anaphora harness: {:?}", parse.errors());
        }

        assert!(
            parse.errors().is_empty(),
            "031_block_anaphora.eu should parse without errors"
        );
        assert!(
            parse.ok().is_ok(),
            "031_block_anaphora.eu should parse successfully"
        );
    }

    #[test]
    fn test_rowan_integration() {
        // Comprehensive integration test for Rowan parser functionality
        // Tests string patterns, block anaphora, and complex structures together

        let complex_code = r#"
        // Test file demonstrating key Rowan parser features
        "Integration test metadata"
        
        string-patterns: {
            basic: "Hello {name}!"
            formatted: "Value: {num:%03d}"
            escaped: "Literal {{braces}} preserved"
            complex: "{a:%04d}-{b:%04f}"
            anaphora: "{:%03d}{:%05x}"
        }
        
        block-anaphora: {
            unnumbered: { x: • y: • }
            numbered: { third: •2 second: •1 first: •0 }
            lambda: [1, 2, 3] map({it: •})
        }
        
        complex-structure: {
            nested: {
                deep: {
                    values: [:a, :b, :c]
                    pattern: "Items: {values}"
                    func: { result: • * •1 }
                }
            }
        }
        
        RESULT: :INTEGRATION_SUCCESS
        "#;

        println!("Testing comprehensive Rowan integration...");
        let parse = parse_unit(complex_code);

        if !parse.errors().is_empty() {
            println!("Integration test errors: {:?}", parse.errors());
            for error in parse.errors() {
                println!("  - {error:?}");
            }
        }

        // Verify parsing succeeds
        assert!(
            parse.errors().is_empty(),
            "Integration test should parse without errors"
        );

        // Get the tree before consuming parse with ok()
        let tree = parse.tree();
        let syntax = tree.syntax();

        // Verify the tree structure is reasonable

        // Should have declarations
        assert!(
            syntax.to_string().contains("string-patterns"),
            "Should contain string-patterns declaration"
        );
        assert!(
            syntax.to_string().contains("block-anaphora"),
            "Should contain block-anaphora declaration"
        );
        assert!(
            syntax.to_string().contains("complex-structure"),
            "Should contain complex-structure declaration"
        );

        println!("✓ Rowan parser integration test passed!");
    }

    #[test]
    pub fn parse_harness_eucalypt_files() {
        let mut parsed = 0;
        for entry in std::fs::read_dir(Path::new("tests/harness"))
            .unwrap()
            .flatten()
        {
            let path = entry.path();
            if path.is_file() && path.extension().is_some_and(|ext| ext == "eu") {
                println!("parsing {}", path.display());
                parse_eucalypt_file(&path);
                parsed += 1;
            }
        }
        assert!(parsed > 100, "only {parsed} harness files were parsed");
    }

    #[test]
    pub fn test_cstring_parsing() {
        use crate::syntax::rowan::kind::SyntaxKind;

        // Simple c-string should parse as a C_STRING literal
        let text = r#"test: c"hello""#;
        let parse = parse_unit(text);
        println!("C-string parse tree:\n{:#?}", parse.syntax_node());

        // Check that the literal token is C_STRING
        let syntax = parse.syntax_node().to_string();
        println!("Syntax: {}", syntax);

        // The tree should contain C_STRING
        let has_cstring = parse.syntax_node().descendants_with_tokens().any(|elem| {
            if let rowan::NodeOrToken::Token(token) = elem {
                token.kind() == SyntaxKind::C_STRING
            } else {
                false
            }
        });
        assert!(has_cstring, "C-string should be parsed as C_STRING token");
    }

    #[test]
    pub fn test_tstring_parsing() {
        use crate::syntax::rowan::kind::SyntaxKind;

        // Simple t-string should parse as a T_STRING literal
        let text = r#"meeting: t"2023-01-15T10:30:00Z""#;
        let parse = parse_unit(text);

        // Should parse without errors
        assert!(
            parse.errors().is_empty(),
            "Valid t-string should parse without errors: {:?}",
            parse.errors()
        );

        // The tree should contain T_STRING
        let has_tstring = parse.syntax_node().descendants_with_tokens().any(|elem| {
            if let rowan::NodeOrToken::Token(token) = elem {
                token.kind() == SyntaxKind::T_STRING
            } else {
                false
            }
        });
        assert!(has_tstring, "T-string should be parsed as T_STRING token");
    }

    #[test]
    pub fn test_tstring_invalid_produces_error() {
        // Invalid t-string content should produce a validation error
        let text = r#"bad: t"not-a-date""#;
        let parse = parse_unit(text);

        assert!(
            !parse.errors().is_empty(),
            "Invalid t-string should produce validation error"
        );
    }

    #[test]
    pub fn test_tstring_date_only_parsing() {
        // Date-only t-string should parse successfully
        let text = r#"birthday: t"1990-06-15""#;
        let parse = parse_unit(text);

        assert!(
            parse.errors().is_empty(),
            "Date-only t-string should parse without errors: {:?}",
            parse.errors()
        );
    }

    #[test]
    pub fn test_cons_pattern_in_list() {
        // A cons pattern [h : t] should parse without errors inside a function param
        let text = r#"{ f([h : t]): h }"#;
        let parse = parse_expr(text);

        assert!(
            parse.errors().is_empty(),
            "Cons pattern [h : t] should parse without errors: {:?}",
            parse.errors()
        );

        // Verify the shape: LIST with COLON token child. As an expression, it
        // is an error.
        let parse = parse_expr("[x : xs]");
        assert!(matches!(
            parse.ok(),
            Err(errors) if matches!(errors[..], [ParseError::ColonInList { .. }])
        ));
        let parse = parse_expr("[x : xs]");
        assert_eq!(
            format!("\n{:#?}", parse.syntax_node()),
            r#"
SOUP@0..8
  LIST@0..8
    OPEN_SQUARE@0..1 "["
    SOUP@1..3
      NAME@1..2
        UNQUOTED_IDENTIFIER@1..2 "x"
      WHITESPACE@2..3 " "
    COLON@3..4 ":"
    WHITESPACE@4..5 " "
    SOUP@5..7
      NAME@5..7
        UNQUOTED_IDENTIFIER@5..7 "xs"
    CLOSE_SQUARE@7..8 "]"
"#,
        );
    }

    // ── W4p2: Declaration-level error recovery tests ──────────────────────────

    /// eu-pken2: a colon or backtick that starts a new declaration while the
    /// previous one has its colon but an empty body used to replace that
    /// declaration, dropping its tokens and tripping the token-accounting
    /// assertion in `build`. The pending declaration must survive as a
    /// `DECLARATION` and the stray part must be an error.
    #[test]
    pub fn test_stray_colon_after_empty_body_keeps_declaration() {
        // (input, head of the first DECLARATION if `x` must survive,
        // the exact parse errors)
        let cases: [(&str, Option<&str>, &str); 7] = [
            // The error range of a malformed declaration ends at its body,
            // not at the head of the declaration after it.
            (
                ": bad\ngood: 1",
                Some("good"),
                "[MalformedDeclarationHead { range: 0..5 }]",
            ),
            (
                "x: : 1",
                Some("x"),
                "[MalformedDeclarationHead { range: 3..6 }, EmptyExpression { range: 2..2 }]",
            ),
            (
                "x: :1",
                Some("x"),
                "[MalformedDeclarationHead { range: 3..5 }, EmptyExpression { range: 2..2 }]",
            ),
            (
                "{ x: : 1 }",
                Some("x"),
                "[MalformedDeclarationHead { range: 5..8 }, EmptyExpression { range: 4..4 }]",
            ),
            (
                "x: :",
                Some("x"),
                "[MalformedDeclarationHead { range: 3..4 }, EmptyExpression { range: 2..2 }]",
            ),
            (
                "x:` y: 1",
                Some("x"),
                "[EmptyExpression { range: 2..2 }, EmptyExpression { range: 2..4 }]",
            ),
            // Only the bare colon's own error is this case's: the errors
            // after it are the ones any dangling backtick gives (as for "`"
            // alone, or `x: 1` and a backtick in fixture 163), from
            // validation of a declaration with metadata and no head.
            (":`", None, "[MalformedDeclarationHead { range: 0..1 }, .."),
        ];
        for (text, first_head, errors) in cases {
            let parse = parse_unit(text);
            let root = parse.syntax_node();
            assert_eq!(root.text().to_string(), text, "{text:?}: not lossless");
            if let Some(head) = first_head {
                let decl = root
                    .descendants()
                    .find(|n| n.kind() == DECLARATION)
                    .unwrap_or_else(|| panic!("{text:?}: no DECLARATION\n{root:#?}"));
                let decl_head = decl
                    .children()
                    .find(|n| n.kind() == DECL_HEAD)
                    .unwrap_or_else(|| panic!("{text:?}: DECLARATION has no head"));
                assert_eq!(
                    decl_head.text().to_string().trim(),
                    head,
                    "{text:?}: the first declaration must be the pending one\n{root:#?}"
                );
            }
            let actual = format!("{:?}", parse.errors());
            match errors.strip_suffix(", ..") {
                Some(prefix) => assert!(actual.starts_with(prefix), "{text:?}: {actual}"),
                None => assert_eq!(actual, errors, "{text:?}"),
            }
        }
    }

    /// eu-pken2: exhaustive sweep of short sequences of declaration
    /// punctuation, at top level and inside a block, through both entry
    /// points. Every one must parse without panicking and losslessly.
    #[test]
    pub fn test_declaration_punctuation_sweep_never_panics() {
        let alphabet = ["x", ":", " ", "1", ",", "`", "{", "}", "\n"];
        let n = alphabet.len();
        for len in 1..=5u32 {
            for mut i in 0..n.pow(len) {
                let mut body = String::new();
                for _ in 0..len {
                    body.push_str(alphabet[i % n]);
                    i /= n;
                }
                for text in [body.clone(), format!("{{{body}}}")] {
                    let unit = parse_unit(&text);
                    assert_eq!(unit.syntax_node().text().to_string(), text);
                    let expr = parse_expr(&text);
                    assert_eq!(expr.syntax_node().text().to_string(), text);
                }
            }
        }
    }

    /// A block with a leading bare colon (no head) should wrap the malformed
    /// part in an `ERROR` node while leaving other declarations intact.
    #[test]
    pub fn test_error_recovery_bare_colon_wraps_in_error() {
        let text = "{ : bad\ngood: 1 }";
        let parse = parse_unit(text);

        // There should be at least one parse error for the malformed declaration.
        assert!(
            !parse.errors().is_empty(),
            "expected a parse error for the bare-colon declaration, got none"
        );

        // The tree should contain an ERROR node for the malformed declaration.
        let debug = format!("{:#?}", parse.syntax_node());
        assert!(
            debug.contains("ERROR@"),
            "expected ERROR node in parse tree for bare-colon declaration\ntree:\n{debug}"
        );

        // The valid declaration `good: 1` should still produce a DECLARATION node.
        assert!(
            debug.contains("DECLARATION@"),
            "expected DECLARATION node for `good: 1` to survive error recovery\ntree:\n{debug}"
        );
    }

    /// A block where the first declaration is malformed and three valid ones follow —
    /// all three valid declarations should still be present in the parse tree.
    #[test]
    pub fn test_error_recovery_valid_siblings_survive() {
        let text = "{ : bad\na: 1\nb: 2\nc: 3 }";
        let parse = parse_unit(text);

        let debug = format!("{:#?}", parse.syntax_node());

        // All three valid bindings should be present as DECLARATION nodes.
        let decl_count = debug.matches("DECLARATION@").count();
        assert!(
            decl_count >= 3,
            "expected at least 3 DECLARATION nodes but found {decl_count}\ntree:\n{debug}"
        );

        // An ERROR node should isolate the malformed part.
        assert!(
            debug.contains("ERROR@"),
            "expected ERROR node for the malformed declaration\ntree:\n{debug}"
        );
    }

    /// When a valid declaration is sandwiched between two malformed ones, it
    /// should still parse as a DECLARATION.
    #[test]
    pub fn test_error_recovery_valid_sandwiched_between_errors() {
        let text = "{ : bad1\ngood: 42\n: bad2 }";
        let parse = parse_unit(text);

        let debug = format!("{:#?}", parse.syntax_node());

        // The valid binding should survive.
        assert!(
            debug.contains("DECLARATION@"),
            "expected DECLARATION node for `good: 42`\ntree:\n{debug}"
        );
    }

    /// Regression (eu-oaz72.2, eu-oaz72.42): an unclosed unicode bracket at end
    /// of file must report `UnclosedBracketExpr` (not panic), pointing at the
    /// opening bracket, with no stray "empty expression" error.
    #[test]
    pub fn test_unclosed_unicode_bracket_at_eof() {
        use super::ParseError;
        use rowan::{TextRange, TextSize};

        for (text, open) in [("«: 1", 0usize), ("x: «", 3), ("⟦", 0), ("x: 1 ⟦", 5)] {
            let parse = parse_unit(text);
            let bracket = text[open..].chars().next().unwrap();
            let want = TextRange::at(TextSize::from(open as u32), TextSize::of(bracket));
            assert!(
                parse.errors().iter().any(|e| matches!(
                    e,
                    ParseError::UnclosedBracketExpr { range } if *range == want
                )),
                "expected UnclosedBracketExpr at {want:?} in {text:?}, got {:?}",
                parse.errors()
            );
            assert!(
                !parse
                    .errors()
                    .iter()
                    .any(|e| matches!(e, ParseError::EmptyExpression { .. })),
                "unexpected EmptyExpression in {text:?}: {:?}",
                parse.errors()
            );
        }
    }

    /// eu-oaz72.42: the range helpers must be total over the token stream.
    #[test]
    pub fn test_range_helpers_bounds() {
        use super::Parser;
        for text in ["", "a", "a b"] {
            let mut p = Parser::new(text);
            let _ = p.prev_token_len(); // nothing consumed
            let _ = p.prev_and_next_range();
            let _ = p.next_range();
            p.next_token = p.tokens.len(); // past the end
            let _ = p.prev_token_len();
            let r = p.prev_and_next_range();
            assert!(u32::from(r.end()) as usize <= text.len());
            p.next_token = p.tokens.len() + 3; // beyond the end
            let _ = p.prev_token_len();
            let _ = p.prev_and_next_range();
            let _ = p.next_range();
        }
    }

    /// eu-92f0m.7: brackets nested past the limit are one error, at the first
    /// bracket past it, whether or not they are closed; the tree is lossless.
    ///
    /// The limit is lowered here, as building a tree of the real one takes a
    /// debug build many seconds. `test_nested_too_deeply` in the harness tests
    /// covers the real one.
    #[test]
    pub fn test_nesting_limit() {
        use crate::syntax::rowan::ParseError;
        use rowan::{TextRange, TextSize};

        const LIMIT: usize = 20;
        let parse = |text: &str| {
            let mut parser = super::Parser::new(text);
            parser.max_nesting = LIMIT;
            let mut parse = parser.parse_expression();
            parse.validate();
            parse
        };
        let brackets = [
            ("(", ")"),
            ("[", "]"),
            ("{a: ", "}"),
            ("f(", ")"),
            ("f[", "]"),
            ("f{a: ", "}"),
            ("⟦", "⟧"),
            ("⟦a: ", "⟧"),
        ];
        for (open, close) in brackets {
            let nest = |levels: usize, close: &str| {
                format!("{}1{}", open.repeat(levels), close.repeat(levels))
            };
            assert_eq!(parse(&nest(LIMIT, close)).errors(), &vec![], "{open}");

            let bracket = open.trim_start_matches('f').chars().next().unwrap();
            let at = LIMIT * open.len() + open.find(bracket).unwrap();
            let range = TextRange::at(TextSize::from(at as u32), TextSize::of(bracket));
            for (levels, close) in [(LIMIT + 1, close), (LIMIT + 1, ""), (LIMIT + 9, close)] {
                let text = nest(levels, close);
                let parse = parse(&text);
                let expected = vec![ParseError::NestedTooDeeply { range }];
                assert_eq!(parse.errors(), &expected, "{text}");
                assert_eq!(parse.syntax_node().text().to_string(), text);
            }
        }
    }

    /// eu-92f0m.7: any number of brackets may stand side by side.
    #[test]
    pub fn test_nesting_limit_ignores_siblings() {
        let text = format!("[{}]", "(1), ".repeat(20_000));
        assert_eq!(parse_expr(&text).errors(), &vec![]);
    }
}

#[cfg(test)]
mod interpolation_tests {
    use crate::syntax::rowan::parse_unit;

    /// Interpolations left open parse in time linear in the length of the
    /// text, as closed ones do. A lookahead past the end of each string takes
    /// hundreds of times as long.
    #[test]
    fn open_interpolations_do_not_each_scan_the_rest_of_the_text() {
        let time = |item: &str| {
            let text = format!("x: [{}]", format!("{item}\n").repeat(20_000));
            let start = std::time::Instant::now();
            let errors = parse_unit(&text).errors().len();
            (start.elapsed(), errors)
        };
        let (closed, no_errors) = time("\"{a}\"");
        let (open, errors) = time("\"{a\"");
        assert_eq!((no_errors, errors), (0, 20_000));
        assert!(open < closed * 10, "open {open:?}, closed {closed:?}");
    }
}

#[cfg(test)]
mod bracket_tests {
    use super::*;
    use crate::syntax::rowan::parse_unit;

    /// The colon heuristic as a scan from each bracket, the definition that
    /// `top_level_colons` finds in one pass.
    fn has_top_level_colon(tokens: &[(SyntaxKind, &str)], open: usize) -> bool {
        let mut depth = 0;
        for (kind, _) in &tokens[open + 1..] {
            match kind {
                COLON if depth == 0 => return true,
                k if k.is_open_bracket() => depth += 1,
                k if k.is_close_bracket() => {
                    if depth == 0 {
                        return false;
                    }
                    depth -= 1;
                }
                _ => {}
            }
        }
        false
    }

    #[test]
    fn one_pass_finds_the_colons_a_scan_from_each_bracket_does() {
        // Every string of up to six of these, matched or not.
        let units = ["⟦", "⟧", "(", ")", ": ", "a "];
        for length in 1..=6u32 {
            for n in 0..units.len().pow(length) {
                let text: String = (0..length)
                    .map(|i| units[n / units.len().pow(i) % units.len()])
                    .collect();
                let parser = Parser::new(&text);
                for (i, (kind, _)) in parser.tokens.iter().enumerate() {
                    if *kind == BRACKET_OPEN {
                        assert_eq!(
                            parser.block_brackets[i],
                            has_top_level_colon(&parser.tokens, i),
                            "token {i} of {text:?}"
                        );
                    }
                }
            }
        }
        let parser = Parser::new("⟦ { a: 1 } f(x) f{ b: 2 } f[c] [d] ⟧ ⟦ { } : ⟧");
        let modes: Vec<bool> = (parser.tokens.iter().zip(&parser.block_brackets))
            .filter(|((kind, _), _)| *kind == BRACKET_OPEN)
            .map(|(_, block)| *block)
            .collect();
        assert_eq!(modes, [false, true]);
    }

    /// Nested brackets around a long text parse in time linear in its length.
    /// A scan from each bracket takes DEPTH times as long.
    #[test]
    fn nested_brackets_do_not_multiply_the_cost_of_a_text() {
        const DEPTH: usize = 5_000;
        let text = |open: &str, close: &str| {
            let inner = "1 ".repeat(400_000);
            format!("x: {}{inner}{}", open.repeat(DEPTH), close.repeat(DEPTH))
        };
        let time = |text: String| {
            let start = std::time::Instant::now();
            assert!(parse_unit(&text).errors().is_empty());
            start.elapsed()
        };
        let parens = time(text("(", ")"));
        let brackets = time(text("⟦", "⟧"));
        println!("parens {parens:?}, brackets {brackets:?}");
        assert!(
            brackets < parens * 4,
            "brackets took {brackets:?}, parentheses {parens:?}"
        );
    }
}
