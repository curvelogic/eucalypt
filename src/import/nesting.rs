//! Limit how deeply imported data nests.
//!
//! The parsers of TOML and EDN recurse for each level, and so do the passes
//! over what an import becomes, so data nested without limit would overflow
//! the stack. The nesting of TOML and EDN is found from their brackets before
//! their parsers run.
use codespan::{ByteIndex, ByteOffset};
use toml_parser::{parser::EventReceiver, ErrorSink, Span};

use super::error::SourceError;
use crate::common::depth::MAX_EXPRESSION_DEPTH;

/// The most levels data may nest.
///
/// An imported file becomes part of the program's expression, where every
/// list or block is at least one level. Text parsed at run time by `parse-as`
/// does not, but it is read by the same recursive parsers.
pub(super) const LIMIT: usize = MAX_EXPRESSION_DEPTH;

/// Fail if `past_limit` finds a place where `text` nests past the limit.
pub(super) fn check(
    text: &str,
    file_id: usize,
    past_limit: fn(&str, usize) -> Option<usize>,
) -> Result<(), SourceError> {
    match past_limit(text, LIMIT) {
        Some(offset) => {
            let start = ByteIndex(offset as u32);
            let span = codespan::Span::new(start, start + ByteOffset(1));
            Err(SourceError::NestedTooDeeply(LIMIT, file_id, span))
        }
        None => Ok(()),
    }
}

/// The byte offset at which TOML `text` first nests more than `limit` deep.
///
/// Arrays and inline tables nest by their brackets, and tables by the dots of
/// a key, whether it is in a header (`[a.b.c]`) or an entry (`a.b.c = 1`). An
/// entry's value is inside the tables of its key, and an entry is inside the
/// table of the header above it.
///
/// `toml` carries on after a mistake, so this must follow what it makes of
/// text that is not TOML too, such as `[}[}`. It is told so by the parser that
/// `toml` uses, which goes no deeper once the limit is passed.
pub(super) fn toml_past_limit(text: &str, limit: usize) -> Option<usize> {
    let mut nesting = TomlNesting::new(limit);
    let tokens = toml_parser::Source::new(text).lex().into_vec();
    toml_parser::parser::parse_document(&tokens, &mut nesting, &mut ());
    nesting.past_limit
}

/// How deep the parts of a TOML document are nested, as its parser meets them.
struct TomlNesting {
    limit: usize,
    past_limit: Option<usize>,
    /// The levels of the last header's table.
    table: usize,
    /// The levels around each open bracket.
    open: Vec<usize>,
    /// The levels around this point, but for the dots of the key it is in.
    level: usize,
    dots: usize,
    /// The levels that the header being read adds to its key's.
    header: Option<usize>,
    /// Whether the last header has no closing bracket. `toml` then goes on
    /// looking for its key, to the end of the next header or of the text.
    unclosed: bool,
    /// How many `[[a]]` headers there have been. A dotted header goes through
    /// the last item of each array of tables it names, which is a level more.
    arrays: usize,
}

impl TomlNesting {
    fn new(limit: usize) -> Self {
        TomlNesting {
            limit,
            past_limit: None,
            table: 0,
            open: Vec::new(),
            level: 0,
            dots: 0,
            header: None,
            unclosed: false,
            arrays: 0,
        }
    }

    fn depth(&self) -> usize {
        let through_arrays = if self.header.is_some() || self.unclosed {
            self.dots.min(self.arrays)
        } else {
            0
        };
        self.level + self.dots + through_arrays
    }

    fn check(&mut self, at: Span) {
        if self.past_limit.is_none() && self.depth() > self.limit {
            self.past_limit = Some(at.start());
        }
    }

    fn start_header(&mut self, levels: usize, at: Span) {
        // The next header takes the place of one that is not closed, but is an
        // array of tables if that was. Two levels are the most it can add.
        let levels = if self.unclosed { 2 } else { levels };
        self.header = Some(levels);
        self.level = levels;
        self.dots = 0;
        self.check(at);
    }

    /// End a header, which a mistake can leave without its bracket.
    fn end_header(&mut self, closed: bool) {
        let depth = self.depth();
        if let Some(levels) = self.header.take() {
            self.table = depth;
            self.arrays += levels - 1;
            self.unclosed = !closed;
            self.level = depth;
            self.dots = 0;
        }
    }

    /// Enter a bracket, unless that is past the limit.
    fn enter(&mut self, at: Span) -> bool {
        // A mistake can leave out the `=` that ends a key.
        self.level += self.dots;
        self.open.push(self.level);
        self.level += 1;
        self.dots = 0;
        self.check(at);
        self.past_limit.is_none()
    }

    fn leave(&mut self) {
        self.level = self.open.pop().unwrap_or(self.table);
        self.dots = 0;
    }

    /// Start the next entry or item of what this point is in.
    fn next(&mut self) {
        self.level = self.open.last().map_or(self.table, |around| around + 1);
        self.dots = 0;
    }
}

impl EventReceiver for TomlNesting {
    fn std_table_open(&mut self, at: Span, _error: &mut dyn ErrorSink) {
        self.start_header(1, at);
    }
    fn std_table_close(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.end_header(true);
    }
    fn array_table_open(&mut self, at: Span, _error: &mut dyn ErrorSink) {
        self.start_header(2, at);
    }
    fn array_table_close(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.end_header(true);
    }
    fn inline_table_open(&mut self, at: Span, _error: &mut dyn ErrorSink) -> bool {
        self.enter(at)
    }
    fn inline_table_close(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.leave();
    }
    fn array_open(&mut self, at: Span, _error: &mut dyn ErrorSink) -> bool {
        self.enter(at)
    }
    fn array_close(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.leave();
    }
    fn key_sep(&mut self, at: Span, _error: &mut dyn ErrorSink) {
        self.dots += 1;
        self.check(at);
    }
    fn key_val_sep(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.level += self.dots;
        self.dots = 0;
    }
    fn value_sep(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.next();
    }
    fn newline(&mut self, _at: Span, _error: &mut dyn ErrorSink) {
        self.end_header(false);
        // Inside brackets, a line can end between a key and its value.
        if self.open.is_empty() {
            self.next();
        }
    }
}

/// A form of EDN whose end has not been reached.
enum EdnForm {
    /// A list, vector, map or set.
    Collection,
    /// `#_`, waiting for the form it discards.
    Discard,
    /// `#`, waiting for the form that is its tag.
    Tag,
    /// `#tag`, waiting for the form it tags.
    Tagged,
}

/// The byte offset at which EDN `text` first nests more than `limit` deep.
pub(super) fn edn_past_limit(text: &str, limit: usize) -> Option<usize> {
    match scan_edn(text, limit)? {
        EdnStop::PastLimit(offset) => Some(offset),
        EdnStop::CutCharacter(_) => None,
    }
}

/// The byte offset of the first character in EDN `text`, after its `\`, that
/// `edn_format` panics on.
///
/// It takes the four bytes after a `u` as a code, and panics if they end
/// inside a character, as in `\uaaaé`.
pub(super) fn edn_cut_character(text: &str) -> Option<usize> {
    match scan_edn(text, usize::MAX)? {
        EdnStop::CutCharacter(offset) => Some(offset),
        EdnStop::PastLimit(_) => None,
    }
}

/// Why, and at which byte offset, [`scan_edn`] stopped before the end.
enum EdnStop {
    PastLimit(usize),
    CutCharacter(usize),
}

/// Find what in EDN `text` must not reach `edn_format`: nesting more than
/// `limit` deep, or a character it panics on.
///
/// This follows `edn_format`'s parser, which recurses for each item of a
/// collection, each discarded form, and each tag and what it tags. Every form
/// at the top level counts, as they are all read. Text it would reject is
/// followed only as far as it would read.
fn scan_edn(text: &str, limit: usize) -> Option<EdnStop> {
    let mut open: Vec<EdnForm> = Vec::new();
    let mut i = 0;
    let peek = |i: usize| text[i..].chars().next();
    loop {
        i = skip_edn_comment(text, i);
        let start = i;
        let c = peek(i)?;
        i += c.len_utf8();
        let complete = match c {
            '(' | '[' | '{' => {
                open.push(EdnForm::Collection);
                false
            }
            ')' | ']' | '}' => {
                if !matches!(open.pop(), Some(EdnForm::Collection)) {
                    return None;
                }
                true
            }
            '#' => {
                i = skip_edn_comment(text, i);
                let form = match peek(i)? {
                    '_' => {
                        i += 1;
                        EdnForm::Discard
                    }
                    '{' => {
                        i += 1;
                        EdnForm::Collection
                    }
                    _ => EdnForm::Tag,
                };
                open.push(form);
                false
            }
            '"' => {
                loop {
                    let c = peek(i)?;
                    i += c.len_utf8();
                    match c {
                        '"' => break,
                        '\\' => i += peek(i)?.len_utf8(),
                        _ => {}
                    }
                }
                true
            }
            '\\' => {
                i = skip_edn_comment(text, i);
                if edn_character_is_cut(&text[i..]) {
                    return Some(EdnStop::CutCharacter(i));
                }
                i += edn_character(&text[i..])?;
                true
            }
            c if c == ',' || c.is_whitespace() => false,
            c if is_edn_atom(c) => {
                loop {
                    i = skip_edn_comment(text, i);
                    match peek(i) {
                        Some(c) if is_edn_atom(c) => i += c.len_utf8(),
                        _ => break,
                    }
                }
                true
            }
            // A comment straight after another.
            ';' => {
                i = start;
                false
            }
            _ => return None,
        };
        if open.len() > limit {
            return Some(EdnStop::PastLimit(start));
        }
        if complete {
            // What was waiting only for this form is complete too, but for a
            // discard, which leaves whatever it is in still waiting.
            loop {
                match open.pop() {
                    // The end of a form at the top level: another may follow.
                    None => break,
                    Some(EdnForm::Tagged) => {}
                    Some(EdnForm::Discard) => break,
                    Some(EdnForm::Tag) => {
                        open.push(EdnForm::Tagged);
                        break;
                    }
                    Some(EdnForm::Collection) => {
                        open.push(EdnForm::Collection);
                        break;
                    }
                }
            }
        }
    }
}

/// The offset past the comment at `i` in EDN `text`, or `i` if there is none.
fn skip_edn_comment(text: &str, i: usize) -> usize {
    match &text[i..] {
        rest if rest.starts_with(';') => rest.find('\n').map_or(text.len(), |n| i + n + 1),
        _ => i,
    }
}

/// The length of the character that `edn_format` reads at the start of `text`,
/// which follows a `\`, or `None` if it would reject it.
fn edn_character(text: &str) -> Option<usize> {
    if let Some(name) = ["newline", "return", "space", "tab"]
        .iter()
        .find(|name| text.starts_with(**name))
    {
        return Some(name.len());
    }
    if text.starts_with('u') && text.len() >= 5 {
        // This takes a sign, as `edn_format` does: `\u+041` is an `A`.
        let code = u16::from_str_radix(text.get(1..5)?, 16).ok()?;
        return char::from_u32(code.into()).map(|_| 5);
    }
    let mut chars = text.chars();
    let first = chars.next()?;
    let rejected = chars.next().is_some_and(is_edn_atom);
    (!rejected).then(|| first.len_utf8())
}

/// Whether the code of a `\u` character, which starts `text`, ends inside a
/// character.
fn edn_character_is_cut(text: &str) -> bool {
    text.starts_with('u') && text.len() >= 5 && !text.is_char_boundary(5)
}

/// Whether `edn_format` takes `c` as part of a number, symbol or keyword.
fn is_edn_atom(c: char) -> bool {
    ".*+!-_?$%&=<>/:".contains(c) || c.is_alphabetic() || c.is_numeric()
}

/// YAML values that nest `depth` deep between them, each but the first holding
/// an alias of the one before. Each adds many levels, so that the aliases stand
/// for few enough values.
#[cfg(test)]
pub(super) fn steps_of_aliases(depth: usize) -> Vec<String> {
    const LEVELS: usize = 100;
    let brackets = |levels: usize, inner: &str| {
        let (open, close) = ("[".repeat(levels), "]".repeat(levels));
        format!("{open}{inner}{close}")
    };
    let mut steps = vec![format!("&a0 {}", brackets((depth - 1) % LEVELS + 1, ""))];
    for i in 1..depth.div_ceil(LEVELS) {
        let step = brackets(LEVELS, &format!("*a{}", i - 1));
        steps.push(format!("&a{i} {step}"));
    }
    steps
}

#[cfg(test)]
mod tests {
    use super::*;
    use toml::de::{DeTable, DeValue};

    #[test]
    fn toml_nests_by_brackets_and_dotted_keys() {
        for (text, depth) in [
            ("a = 1", 0),
            ("a = [[1, [2]], [3]]", 3),
            ("a = [1]\nb = [1]\nc = [1]", 1),
            ("a = [{b = [1]}, {c = 1}]", 3),
            ("a.b.c.d = 1", 3),
            ("[a.b.c]\nd = 1", 3),
            ("[[a.b]]\nc = 1", 3),
            ("a = {b.c = {d.e = 1}, f = 1}", 4),
            ("a = {b.c = [{d.e = 1}]}\nf.g = [1]", 5),
            ("a.b = [[1], [1]]\nc.d = 1", 3),
            ("[a.b]\nc.d = {e = [1]}\n[f]\ng = {h = 1}", 5),
            ("\u{feff}[a.b]\nc = [[1]]", 4),
            ("  [a.b] # x\n  c = [[1]]", 4),
            ("[[a]]\n[[a.b]]\n[a.b.c]\nd = 1", 5),
            ("a = [\n[1],\n[2]\n]\nb = [1]", 2),
            ("a = {b.c\n= {d.e # x\n= 1}}", 4),
            ("a = {\nb.c = 1,\nd.e = 1,\nf.g = [\n1,\n2]\n}\nh.i = 1", 3),
            ("a = [1.5, 2.5, 3.5, 4.5]", 1),
            ("a = 1979-05-27T07:32:00.5Z", 0),
            // Brackets in strings, keys and comments are not nesting.
            ("a = \"[[[[ \\\" [[[[\" # [[[[\nb = [1]", 1),
            ("a = '[[[[\\' # [[[[\nb = [1]", 1),
            ("a = \"\"\"[[ \" \"\" \\\"\"\" [[\"\"\"\"\"\nb = [1]", 1),
            ("a = '''[[ ' '' [[\n[['''\nb = [1]", 1),
            ("\"[[.[[\" = [1]", 1),
        ] {
            assert_eq!(toml_past_limit(text, depth), None, "{text}");
            if depth > 0 {
                assert!(toml_past_limit(text, depth - 1).is_some(), "{text}");
            }
        }
        assert_eq!(toml_past_limit("a = [[é, [", 2), Some(10));
    }

    #[test]
    fn toml_with_mistakes_nests_as_its_parser_reads_it() {
        // Each unit is a level more, or the end of something that is not open.
        for (start, unit) in [
            ("a = ", "[}"),
            ("a = ", "{x]"),
            ("a = ", "[=[}"),
            ("a = ", "{b=[}"),
            ("a = {b", ".b"),
            ("a = \"\\\n b = ", "[1, "),
            ("a = \"\\\n b", ".b"),
            ("[a\n b = ", "["),
            ("[a", ".b"),
            ("[[a", ".b"),
        ] {
            let text = format!("{start}{}", unit.repeat(100));
            assert!(toml_past_limit(&text, 99).is_some(), "{text}");
        }
        for (text, depth) in [
            // The levels of a key that no `=` follows.
            ("a = {b.c [", 3),
            // A header that is not closed goes through arrays of tables, and
            // the next one takes its place, still an array of tables.
            ("[[a]]\n[\na.b\n", 3),
            ("[[a]]\n[[\n[a.", 4),
        ] {
            assert!(toml_past_limit(text, depth - 1).is_some(), "{text}");
        }
    }

    /// The most levels of arrays and tables around anything in `value`.
    fn depth_of(value: &DeValue) -> usize {
        let deepest = match value {
            DeValue::Array(items) => items.iter().map(|v| depth_of(v.get_ref())).max(),
            DeValue::Table(table) => table.values().map(|v| depth_of(v.get_ref())).max(),
            _ => return 0,
        };
        1 + deepest.unwrap_or(0)
    }

    /// Whatever the text, what `toml` makes of it, mistakes and all, nests no
    /// deeper than was found.
    #[test]
    fn toml_nests_no_deeper_than_was_found() {
        const PARTS: [&str; 22] = [
            "[", "]", "{", "}", "[[", "]]", "=", ".", ",", "\n", " ", "a", "b.c", "a = ", "1",
            "2.5", "\"", "'", "\"\"\"", "#x\n", "\\", "a.b\n= ",
        ];
        let mut random = 1u64;
        let mut pick = |n: usize| {
            random = random
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (random >> 33) as usize % n
        };
        let mut deepest = 0;
        for _ in 0..200_000 {
            let start = ["", "a = ", "x = {", "[a.b]\n", "[[a]]\n"][pick(5)];
            let mut text = start.to_string();
            for _ in 0..pick(16) {
                text.push_str(PARTS[pick(PARTS.len())]);
            }
            let (table, _) = DeTable::parse_recoverable(&text);
            // The document is a table too, and is not counted.
            let depth = depth_of(&DeValue::Table(table.clone().into_inner())) - 1;
            deepest = deepest.max(depth);
            if depth > 0 {
                assert!(
                    toml_past_limit(&text, depth - 1).is_some(),
                    "{depth}: {text:?}"
                );
            }
        }
        assert!(deepest > 5, "the texts nest: {deepest}");
    }

    #[test]
    fn edn_characters_that_end_inside_another_are_found() {
        for (text, offset) in [
            ("\\uaaaé", 1),
            ("\\ué€", 1),
            ("[1 #_ \\u004€ 2]", 7),
            ("#a #_ \\u+001 \\u00😀", 14),
            ("1 #_ [2] \\uaaaé", 10),
        ] {
            assert_eq!(edn_cut_character(text), Some(offset), "{text}");
        }
        for text in [
            "\\u00e9é",
            "\\ué",
            "\\uéé",
            "\\é",
            "[1 ; \\uaaaé\n 2]",
            "\"\\\\uaaaé\"",
        ] {
            assert_eq!(edn_cut_character(text), None, "{text}");
        }
    }

    #[test]
    fn edn_nests_by_brackets_and_tags() {
        for (text, depth) in [
            ("1", 0),
            ("[1 (2 [3])] [4]", 3),
            ("{:a [1]} {:b [1]}", 2),
            ("#{1 #{2}}", 2),
            ("[1] [1] [1]", 1),
            ("#a #b [1]", 3),
            ("[#a 1 #b 2 #c 3]", 2),
            ("#_#_ 1 2", 2),
            ("[#a [1] [[2]]]", 3),
            // A discarded form leaves the tags before it waiting.
            ("#a #_ 1 #a #_ \"x\" #a #_ [1] 2", 5),
            ("#a #_ \\x #a #_ :k #a #_ #b 1 2", 5),
            ("[#_ 1 #_ 2 #_ 3 4]", 2),
            // Whatever follows `#` is its tag, though only a symbol is valid.
            ("# a # b # c 1", 3),
            ("####a 1", 4),
            ("#;x\n;y\na #\u{2003}b\u{2003}[1]", 3),
            ("#a#b[1]", 3),
            // Every form is read.
            ("1 [[[1]]]", 3),
            ("#_ 1 #a 2 [1] #_ [[1]]", 3),
            // Brackets in strings, characters and comments are not nesting.
            ("[\"[[ \\\" [[\" ; [[[\n 1]", 1),
            ("[\\[ \\( \\{ \\\" [1]]", 2),
            ("[\\newline [1]]", 2),
            ("[\\é [1]]", 2),
            // A character's name or code ends where the parser says it does.
            ("#a #_ \\u+001 #a #_ \\u+001 2", 3),
            ("#_\\u+041 [[1]]", 2),
            ("[[#a #_ \\tabx] [[[1]]]]", 4),
            ("[[#a #_ \\u0041x] [[[1]]]]", 4),
            ("[a;[[[\nb [1]]", 2),
            ("[1 ; ]\n;; [[\n [2]]", 2),
        ] {
            assert_eq!(edn_past_limit(text, depth), None, "{text}");
            if depth > 0 {
                assert!(edn_past_limit(text, depth - 1).is_some(), "{text}");
            }
        }
        assert_eq!(edn_past_limit("[\"é\" [", 1), Some(6));
    }
}
