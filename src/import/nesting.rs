//! Limit how deeply imported data nests.
//!
//! The parsers of TOML and EDN recurse for each level, and so do the passes
//! over what an import becomes, so data nested without limit would overflow
//! the stack. The nesting of TOML and EDN is found from their brackets before
//! their parsers run.
use codespan::{ByteIndex, ByteOffset, Span};

use super::error::SourceError;
use crate::common::depth::{MAX_EXPRESSION_DEPTH, MAX_OUTPUT_DEPTH};

/// The most levels data may nest, or `None` for no limit.
///
/// An imported file becomes part of the program's expression, where every
/// list or block is at least one level. Data parsed at run time
/// (`data_only`) does not, but in the WASM build it needs a limit too, as the
/// stack is small there.
pub(super) fn limit(data_only: bool) -> Option<usize> {
    if !data_only {
        Some(MAX_EXPRESSION_DEPTH)
    } else if cfg!(target_arch = "wasm32") {
        Some(MAX_EXPRESSION_DEPTH.min(MAX_OUTPUT_DEPTH))
    } else {
        None
    }
}

/// Fail if `past_limit` finds a place where `text` nests past the limit.
pub(super) fn check(
    text: &str,
    file_id: usize,
    data_only: bool,
    past_limit: fn(&str, usize) -> Option<usize>,
) -> Result<(), SourceError> {
    let Some(limit) = limit(data_only) else {
        return Ok(());
    };
    match past_limit(text, limit) {
        Some(offset) => {
            let start = ByteIndex(offset as u32);
            let span = Span::new(start, start + ByteOffset(1));
            Err(SourceError::NestedTooDeeply(limit, file_id, span))
        }
        None => Ok(()),
    }
}

/// The byte offset at which TOML `text` first nests more than `limit` deep.
///
/// Arrays and inline tables nest by their brackets, and tables by the dots of
/// a key, whether it is in a header (`[a.b.c]`) or an entry (`a.b.c = 1`).
/// Only a key has more than one dot with no separator between them.
pub(super) fn toml_past_limit(text: &str, limit: usize) -> Option<usize> {
    let bytes = text.as_bytes();
    let mut brackets = 0usize;
    let mut dots = 0usize;
    let mut i = 0;
    while i < bytes.len() {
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
            b'[' | b'{' => {
                brackets += 1;
                dots = 0;
            }
            b']' | b'}' => {
                brackets = brackets.saturating_sub(1);
                dots = 0;
            }
            b'.' => dots += 1,
            b',' | b'=' | b'\n' => dots = 0,
            _ => {}
        }
        if brackets + dots > limit {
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

/// The byte offset at which EDN `text` first nests more than `limit` deep.
///
/// Collections nest by their brackets. A tag or a discard (`#_`) nests the
/// form after it.
pub(super) fn edn_past_limit(text: &str, limit: usize) -> Option<usize> {
    let bytes = text.as_bytes();
    let is_token = |b: u8| !b.is_ascii_whitespace() && !b",()[]{}\";".contains(&b);
    // The levels each open bracket adds: itself, and the tags before it.
    let mut open: Vec<usize> = Vec::new();
    let mut depth = 0usize;
    let mut tags = 0usize;
    let mut i = 0;
    while i < bytes.len() {
        let start = i;
        i += 1;
        match bytes[start] {
            b'"' => {
                while i < bytes.len() && bytes[i] != b'"' {
                    i += if bytes[i] == b'\\' { 2 } else { 1 };
                }
                i += 1;
                tags = 0;
            }
            b';' => {
                while i < bytes.len() && bytes[i] != b'\n' {
                    i += 1;
                }
            }
            b'(' | b'[' | b'{' => {
                open.push(tags + 1);
                depth += tags + 1;
                tags = 0;
            }
            b')' | b']' | b'}' => {
                depth -= open.pop().unwrap_or(0);
                tags = 0;
            }
            // `#_` ends its token, so `#_#_ a b` is two.
            b'#' if bytes.get(i) == Some(&b'_') => {
                i += 1;
                tags += 1;
            }
            // `#{` is one bracket.
            b'#' if bytes.get(i) == Some(&b'{') => {}
            first if is_token(first) => {
                // The character of a literal such as `\[` is part of it.
                if first == b'\\' {
                    i += 1;
                }
                while i < bytes.len() && is_token(bytes[i]) {
                    i += 1;
                }
                tags = if first == b'#' { tags + 1 } else { 0 };
            }
            _ => {}
        }
        if depth + tags > limit {
            return Some(start);
        }
    }
    None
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
            // Brackets in strings, characters and comments are not nesting.
            ("[\"[[ \\\" [[\" ; [[[\n 1]", 1),
            ("[\\[ \\( \\{ \\\" [1]]", 2),
            ("a#[1]", 1),
        ] {
            assert_eq!(edn_past_limit(text, depth), None, "{text}");
            if depth > 0 {
                assert!(edn_past_limit(text, depth - 1).is_some(), "{text}");
            }
        }
        assert_eq!(edn_past_limit("[\"é\" [", 1), Some(6));
    }
}
