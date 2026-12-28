//! Limit how deeply imported data nests.
//!
//! The parsers of TOML and EDN recurse for each level, and so do the passes
//! over what an import becomes, so data nested without limit would overflow
//! the stack. The nesting of TOML and EDN is found from their brackets before
//! their parsers run.
use codespan::{ByteIndex, ByteOffset, Span};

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
            let span = Span::new(start, start + ByteOffset(1));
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
pub(super) fn toml_past_limit(text: &str, limit: usize) -> Option<usize> {
    let bytes = text.as_bytes();
    // The levels of the last header's table.
    let mut table = 0usize;
    // The levels around each open bracket.
    let mut open: Vec<usize> = Vec::new();
    // The levels around this point, but for the dots of the key it is in.
    let mut level = 0usize;
    let mut dots = 0usize;
    let mut line_start = true;
    let mut in_header = false;
    // How many `[[a]]` headers there have been. A dotted header goes through
    // the last item of each array of tables it names, which is a level more.
    let mut arrays = 0usize;
    // The parser skips a byte order mark.
    let mut i = if text.starts_with('\u{feff}') { 3 } else { 0 };
    while i < bytes.len() {
        let at_line_start = line_start;
        line_start = line_start && matches!(bytes[i], b' ' | b'\t' | b'\r');
        match bytes[i] {
            quote @ (b'"' | b'\'') => {
                i = toml_string_end(bytes, i, quote);
                continue;
            }
            b'#' => {
                while i < bytes.len() && bytes[i] != b'\n' {
                    i += 1;
                }
                continue;
            }
            b'[' if at_line_start && open.is_empty() => {
                in_header = true;
                level = 1;
                dots = 0;
            }
            b'[' if in_header => level += 1,
            b']' if in_header => {}
            b'\n' if in_header => {
                table = level + dots + dots.min(arrays);
                if level > 1 {
                    arrays += 1;
                }
                level = table;
                dots = 0;
                in_header = false;
                line_start = true;
            }
            b'[' | b'{' => {
                open.push(level);
                level += 1;
                dots = 0;
            }
            b']' | b'}' => {
                level = open.pop().unwrap_or(table);
                dots = 0;
            }
            b'.' => dots += 1,
            b'=' => {
                level += dots;
                dots = 0;
            }
            b',' | b'\n' => {
                level = open.last().map_or(table, |around| around + 1);
                dots = 0;
                line_start = bytes[i] == b'\n';
            }
            _ => {}
        }
        let through_arrays = if in_header { dots.min(arrays) } else { 0 };
        if level + dots + through_arrays > limit {
            return Some(i);
        }
        i += 1;
    }
    None
}

/// The offset just past the TOML string that starts at `start`.
fn toml_string_end(bytes: &[u8], start: usize, quote: u8) -> usize {
    let triple = [quote; 3];
    let multiline = bytes[start..].starts_with(&triple);
    let mut i = start + if multiline { 3 } else { 1 };
    while i < bytes.len() {
        if bytes[i] == b'\\' && quote == b'"' {
            i += 2;
        } else if multiline && bytes[i..].starts_with(&triple) {
            // Up to two quotes may come just before the closing three.
            i += 3;
            while i < bytes.len() && bytes[i] == quote {
                i += 1;
            }
            return i;
        } else if !multiline && (bytes[i] == quote || bytes[i] == b'\n') {
            return i + 1;
        } else {
            i += 1;
        }
    }
    bytes.len()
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
            ("a = [1.5, 2.5, 3.5, 4.5]", 2),
            ("a = 1979-05-27T07:32:00.5Z", 1),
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
