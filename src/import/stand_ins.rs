//! Characters that the YAML parser refuses and that JSON allows.
//!
//! YAML has no raw control characters, but a JSON string may hold those from
//! U+007F up, and files with others have always been read. So the parser is
//! given a private-use character that the text does not have in place of each,
//! and the values that it reads are changed back.

use std::borrow::Cow;
use std::collections::{BTreeMap, HashSet};

/// A text for the parser, with a stand-in for each character it refuses.
pub struct StandIns<'a> {
    text: Cow<'a, str>,
    /// Each stand-in and the character it is for
    originals: BTreeMap<char, char>,
    /// Where in `text` each stand-in ends, and how many bytes longer `text` is
    /// than the original up to there
    added: Vec<(usize, usize)>,
}

/// Whether the parser refuses `c`. A NUL is left to be an error.
fn is_refused(c: char) -> bool {
    matches!(c,
        '\u{1}'..='\u{8}' | '\u{b}' | '\u{c}' | '\u{e}'..='\u{1f}'
        | '\u{7f}'..='\u{84}' | '\u{86}'..='\u{9f}'
        | '\u{fffe}' | '\u{ffff}')
}

/// The characters of the private use area that a value of `text` could have,
/// as written or as an escape.
fn private_use(text: &str) -> HashSet<char> {
    let escaped = |(at, escape): (usize, &str)| {
        let digits = if escape == "\\u" { 4 } else { 8 };
        let hex = text.get(at + 2..at + 2 + digits)?;
        char::from_u32(u32::from_str_radix(hex, 16).ok()?)
    };
    let escapes = text.match_indices("\\u").chain(text.match_indices("\\U"));
    let written = text.chars().chain(escapes.filter_map(escaped));
    written.filter(|c| PRIVATE_USE.contains(c)).collect()
}

const PRIVATE_USE: std::ops::RangeInclusive<char> = '\u{e000}'..='\u{f8ff}';

impl<'a> StandIns<'a> {
    pub fn new(text: &'a str) -> Self {
        let mut stand_ins = StandIns {
            text: Cow::Borrowed(text),
            originals: BTreeMap::new(),
            added: Vec::new(),
        };
        if !text.contains(is_refused) {
            return stand_ins;
        }
        let used = private_use(text);
        let mut free = PRIVATE_USE.filter(|c| !used.contains(c));
        let mut chosen: BTreeMap<char, char> = BTreeMap::new();
        let mut changed = String::with_capacity(text.len());
        let mut added = 0;
        for c in text.chars() {
            let stand_in = match chosen.get(&c) {
                Some(&stand_in) => Some(stand_in),
                None if is_refused(c) => free.next(),
                None => None,
            };
            // With none free, the parser refuses the character
            let Some(stand_in) = stand_in else {
                changed.push(c);
                continue;
            };
            chosen.insert(c, stand_in);
            changed.push(stand_in);
            added += stand_in.len_utf8() - c.len_utf8();
            stand_ins.added.push((changed.len(), added));
        }
        stand_ins.originals = chosen.into_iter().map(|(c, s)| (s, c)).collect();
        stand_ins.text = Cow::Owned(changed);
        stand_ins
    }

    /// The text to parse.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// Where in the original text the byte offset `at` of [`Self::text`] is.
    pub fn original_offset(&self, at: usize) -> usize {
        let before = self.added.partition_point(|(end, _)| *end <= at);
        match before.checked_sub(1) {
            Some(last) => at - self.added[last].1,
            None => at,
        }
    }

    /// `value`, as read from [`Self::text`], with its own characters back.
    pub fn restore(&self, value: Cow<str>) -> String {
        if self.originals.is_empty() {
            return value.into_owned();
        }
        let original = |c| self.originals.get(&c).copied().unwrap_or(c);
        value.chars().map(original).collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_without_such_characters_is_not_changed() {
        let text = "a: \"\\u0001\t\r\n\u{85}é\u{a0}\u{e000}\"";
        let stand_ins = StandIns::new(text);
        assert!(matches!(stand_ins.text, Cow::Borrowed(t) if t == text));
    }

    #[test]
    fn a_stand_in_is_a_character_that_no_value_has() {
        let text = "\u{7f}\u{e000}\\ue001\\U0000E002\u{1}\u{7f}";
        let stand_ins = StandIns::new(text);
        let expected = "\u{e003}\u{e000}\\ue001\\U0000E002\u{e004}\u{e003}";
        assert_eq!(stand_ins.text(), expected);
        assert_eq!(stand_ins.restore(expected.into()), text);
    }

    #[test]
    fn offsets_are_those_of_the_original() {
        let text = "\u{7f}é\u{83}\u{1}x\u{ffff}\u{9f}y";
        let stand_ins = StandIns::new(text);
        let changed = stand_ins.text().char_indices().map(|(i, _)| i);
        let offsets: Vec<_> = changed.map(|i| stand_ins.original_offset(i)).collect();
        let expected: Vec<_> = text.char_indices().map(|(i, _)| i).collect();
        assert_eq!(offsets, expected);
        assert_eq!(
            stand_ins.original_offset(stand_ins.text().len()),
            text.len()
        );
    }
}
