//! Writes a tree of values as a block-style YAML document.
//!
//! The layout and the rules for quoting come from the emitter of yaml-rust
//! 0.4.5 (<https://github.com/chyh1990/yaml-rust>), which is licensed under
//! the MIT licence or the Apache License 2.0. Its MIT licence is:
//!
//! > The MIT License (MIT)
//! >
//! > Copyright (c) 2015 Chen Yuheng
//! >
//! > Permission is hereby granted, free of charge, to any person obtaining a copy
//! > of this software and associated documentation files (the "Software"), to deal
//! > in the Software without restriction, including without limitation the rights
//! > to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
//! > copies of the Software, and to permit persons to whom the Software is
//! > furnished to do so, subject to the following conditions:
//! >
//! > The above copyright notice and this permission notice shall be included in all
//! > copies or substantial portions of the Software.
//! >
//! > THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
//! > IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
//! > FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
//! > AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
//! > LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
//! > OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
//! > SOFTWARE.

use indexmap::IndexMap;
use regex::Regex;
use std::sync::OnceLock;

/// A value to write, with its tag.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Yaml {
    tag: Option<String>,
    content: Content,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Content {
    /// The text of a scalar as it is written, with any quotes
    Scalar(String),
    List(Vec<Yaml>),
    /// Keys and values, each key once
    Block(Vec<(Yaml, Yaml)>),
}

impl Yaml {
    /// A scalar that is written as `text`, unaltered.
    pub fn plain(tag: Option<String>, text: impl Into<String>) -> Self {
        Yaml {
            tag,
            content: Content::Scalar(text.into()),
        }
    }

    /// A string, in quotes if it needs them.
    pub fn string(tag: Option<String>, text: &str) -> Self {
        let text = if needs_quotes(text, tag.is_some()) {
            double_quoted(text)
        } else {
            text.to_string()
        };
        Yaml::plain(tag, text)
    }

    pub fn list(tag: Option<String>, items: Vec<Yaml>) -> Self {
        Yaml {
            tag,
            content: Content::List(items),
        }
    }

    /// A block. Where a key is repeated, its last value is kept, in the last
    /// place.
    pub fn block(tag: Option<String>, pairs: Vec<(Yaml, Yaml)>) -> Self {
        let mut last = IndexMap::with_capacity(pairs.len());
        for (key, value) in pairs.into_iter().rev() {
            last.entry(key).or_insert(value);
        }
        Yaml {
            tag,
            content: Content::Block(last.into_iter().rev().collect()),
        }
    }

    /// The text of a document that holds this value, with no newline at the
    /// end.
    pub fn document(&self) -> String {
        let mut out = String::from("---\n");
        if let Some(tag) = &self.tag {
            out.push_str(tag);
            out.push(if self.is_collection() { '\n' } else { ' ' });
        }
        self.write_content(&mut out, 0);
        out
    }

    fn is_collection(&self) -> bool {
        !matches!(self.content, Content::Scalar(_))
    }

    /// Whether this is written over lines of its own.
    fn has_lines(&self) -> bool {
        match &self.content {
            Content::Scalar(_) => false,
            Content::List(items) => !items.is_empty(),
            Content::Block(pairs) => !pairs.is_empty(),
        }
    }

    /// Write the value without its tag. The first line starts where `out` is,
    /// and the others are indented by `level` levels.
    fn write_content(&self, out: &mut String, level: usize) {
        match &self.content {
            Content::Scalar(text) => out.push_str(text),
            Content::List(items) if items.is_empty() => out.push_str("[]"),
            Content::List(items) => {
                for (i, item) in items.iter().enumerate() {
                    if i > 0 {
                        new_line(out, level);
                    }
                    out.push('-');
                    item.write_after_indicator(out, level, true);
                }
            }
            Content::Block(pairs) if pairs.is_empty() => out.push_str("{}"),
            Content::Block(pairs) => {
                for (i, (key, value)) in pairs.iter().enumerate() {
                    if i > 0 {
                        new_line(out, level);
                    }
                    let explicit = key.is_collection();
                    if explicit {
                        out.push('?');
                        key.write_after_indicator(out, level, true);
                        new_line(out, level);
                    } else {
                        if let Some(tag) = &key.tag {
                            out.push_str(tag);
                            out.push(' ');
                        }
                        key.write_content(out, level);
                    }
                    out.push(':');
                    value.write_after_indicator(out, level, explicit);
                }
            }
        }
    }

    /// Write the value, with its tag, after the `-`, `?` or `:` of an entry at
    /// `level`.
    ///
    /// After an indicator that begins its line (`alone`), a list or block may
    /// start on the same line (`- - 1`), but not if it has a tag: in
    /// `- !T a: 1` the tag is that of the key `a`, and `- !T - 1` is an error.
    fn write_after_indicator(&self, out: &mut String, level: usize, alone: bool) {
        if let Some(tag) = &self.tag {
            out.push(' ');
            out.push_str(tag);
        }
        if self.has_lines() && (self.tag.is_some() || !alone) {
            new_line(out, level + 1);
        } else {
            out.push(' ');
        }
        self.write_content(out, level + 1);
    }
}

fn new_line(out: &mut String, level: usize) {
    out.push('\n');
    out.extend(std::iter::repeat_n("  ", level));
}

/// Whether the string `s` must be written in quotes, to be read back as the
/// same string.
///
/// A tag says what a scalar is read as, whatever it looks like, and some
/// readers heed it only on a scalar that is not quoted. So a tagged string
/// that looks like a date, or like a number in one of the less common forms,
/// is not quoted.
fn needs_quotes(s: &str, is_tagged: bool) -> bool {
    s.is_empty()
        || s.starts_with([
            ' ', '&', '*', '?', '|', '-', '<', '>', '=', '!', '%', '@', '.',
        ])
        || s.ends_with(' ')
        || s.contains(|c: char| {
            matches!(
                c,
                ':' | '{' | '}' | '[' | ']' | ',' | '#' | '`' | '"' | '\'' | '\\'
            ) || must_escape(c)
        })
        || matches!(
            s,
            // http://yaml.org/type/bool.html, except for `y` and `n`, which
            // other writers leave bare and PyYAML reads as strings
            "yes" | "Yes" | "YES" | "no" | "No" | "NO"
                | "true" | "True" | "TRUE" | "false" | "False" | "FALSE"
                | "on" | "On" | "ON" | "off" | "Off" | "OFF"
                // http://yaml.org/type/null.html
                | "null" | "Null" | "NULL" | "~"
        )
        || s.starts_with("0x")
        || s.parse::<f64>().is_ok()
        || (!is_tagged && reads_as_date_or_number(s))
}

/// Whether YAML refuses `c` in a stream, or takes it for white space, a line
/// break or a byte-order mark.
fn must_escape(c: char) -> bool {
    c.is_control()
        || matches!(
            c,
            '\u{2028}' | '\u{2029}' | '\u{feff}' | '\u{fffe}' | '\u{ffff}'
        )
}

fn double_quoted(s: &str) -> String {
    let mut quoted = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => quoted.push_str("\\\""),
            '\\' => quoted.push_str("\\\\"),
            '\t' => quoted.push_str("\\t"),
            '\n' => quoted.push_str("\\n"),
            '\r' => quoted.push_str("\\r"),
            // Every character that must be escaped is in the BMP.
            c if must_escape(c) => quoted.push_str(&format!("\\u{:04x}", c as u32)),
            c => quoted.push(c),
        }
    }
    quoted.push('"');
    quoted
}

/// Whether a plain scalar `s` is a date, or a number in a form that YAML 1.1
/// or 1.2 has.
fn reads_as_date_or_number(s: &str) -> bool {
    static PATTERN: OnceLock<Regex> = OnceLock::new();
    PATTERN
        .get_or_init(|| {
            Regex::new(
                r"(?x)^(?:
                    [0-9]{4}-[0-9]{1,2}-[0-9]{1,2} (?: [Tt\ \t] .* )?  # date
                  | [-+]? 0 [box] [0-9a-fA-F_]+
                  | [-+]? [0-9] [0-9_]* (?: \. [0-9_]* )? (?: [eE] [-+]? [0-9]+ )?
                )$",
            )
            .expect("the pattern compiles")
        })
        .is_match(s)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tagged(tag: &str) -> Option<String> {
        Some(tag.to_string())
    }

    fn string(s: &str) -> Yaml {
        Yaml::string(None, s)
    }

    #[test]
    fn a_tagged_list_or_block_in_a_list_starts_on_a_new_line() {
        let items = || vec![string("a"), string("b")];
        let pairs = || vec![(string("k"), string("v")), (string("l"), string("w"))];
        let doc = Yaml::list(
            None,
            vec![
                Yaml::list(tagged("!T"), items()),
                Yaml::block(tagged("!B"), pairs()),
                Yaml::list(tagged("!O"), vec![Yaml::list(tagged("!I"), items())]),
                Yaml::list(tagged("!E"), vec![]),
                Yaml::block(tagged("!F"), vec![]),
                Yaml::string(tagged("!S"), "s"),
            ],
        );
        let expected = "---
- !T
  - a
  - b
- !B
  k: v
  l: w
- !O
  - !I
    - a
    - b
- !E []
- !F {}
- !S s";
        assert_eq!(doc.document(), expected);
    }

    #[test]
    fn lists_and_blocks_without_tags_start_on_the_same_line() {
        let list = || Yaml::list(None, vec![string("a"), string("b")]);
        let doc = Yaml::block(
            tagged("!D"),
            vec![
                (string("k"), Yaml::list(None, vec![list(), list()])),
                (list(), Yaml::block(None, vec![(string("x"), list())])),
                (string("t"), Yaml::list(tagged("!T"), vec![list()])),
            ],
        );
        let expected = "---
!D
k:
  - - a
    - b
  - - a
    - b
? - a
  - b
: x:
    - a
    - b
t: !T
  - - a
    - b";
        assert_eq!(doc.document(), expected);
    }

    #[test]
    fn a_tagged_key_that_is_a_list_starts_on_a_new_line() {
        let key = Yaml::list(tagged("!K"), vec![string("a"), string("b")]);
        let value = Yaml::block(tagged("!V"), vec![(string("x"), string("y"))]);
        let doc = Yaml::block(None, vec![(key, value)]);
        assert_eq!(doc.document(), "---\n? !K\n  - a\n  - b\n: !V\n  x: y",);
    }

    #[test]
    fn a_repeated_key_has_its_last_value_in_the_last_place() {
        let pair = |k, v| (string(k), string(v));
        let doc = Yaml::block(None, vec![pair("a", "x"), pair("b", "y"), pair("a", "z")]);
        assert_eq!(doc.document(), "---\nb: y\na: z");
    }

    /// Any document whose tags are valid is read back with the same shape,
    /// text and tags.
    #[cfg(not(target_arch = "wasm32"))] // proptest is not built for WASM
    mod round_trip {
        use super::*;
        use proptest::collection::vec;
        use proptest::prelude::*;
        use yaml_rust::parser::{Event, Parser};
        use yaml_rust::scanner::{Scanner, TScalarStyle, TokenType};

        #[derive(Clone, Debug)]
        struct Value(Option<String>, Kind);

        #[derive(Clone, Debug)]
        enum Kind {
            Null,
            Bool(bool),
            Text(String),
            List(Vec<Value>),
            Block(Vec<(Value, Value)>),
        }

        fn value() -> impl Strategy<Value = Value> {
            let tag = || {
                proptest::option::weighted(
                    0.4,
                    prop_oneof![Just("!T"), Just("!Fn::Join"), Just("!!seq")]
                        .prop_map(String::from),
                )
            };
            let text = prop_oneof![
                "[a1 .:#,'\"\\\\\\-~!&*?|>%@`{}\\[\\]\t\n\r\u{1}\u{85}\u{2028}é]{0,6}",
                prop_oneof![Just("true"), Just("null"), Just("2024-03-15"), Just("0x1")]
                    .prop_map(String::from),
            ];
            let kind = prop_oneof![
                Just(Kind::Null),
                any::<bool>().prop_map(Kind::Bool),
                text.prop_map(Kind::Text),
            ];
            let leaf = (tag(), kind).prop_map(|(tag, kind)| Value(tag, kind));
            leaf.prop_recursive(4, 30, 4, move |inner| {
                let pair = (inner.clone(), inner.clone());
                let kind = prop_oneof![
                    vec(inner, 0..4).prop_map(Kind::List),
                    vec(pair, 0..4).prop_map(Kind::Block),
                ];
                (tag(), kind).prop_map(|(tag, kind)| Value(tag, kind))
            })
        }

        fn to_yaml(Value(tag, kind): &Value) -> Yaml {
            let tag = tag.clone();
            match kind {
                Kind::Null => Yaml::plain(tag, "~"),
                Kind::Bool(b) => Yaml::plain(tag, b.to_string()),
                Kind::Text(s) => Yaml::string(tag, s),
                Kind::List(items) => Yaml::list(tag, items.iter().map(to_yaml).collect()),
                Kind::Block(pairs) => Yaml::block(
                    tag,
                    pairs
                        .iter()
                        .map(|(k, v)| (to_yaml(k), to_yaml(v)))
                        .collect(),
                ),
            }
        }

        /// The events that reading `value` should give, and its tags, each
        /// with whether it is that of a scalar.
        fn expect(value: &Value, events: &mut Vec<String>, tags: &mut Vec<(String, bool)>) {
            let Value(tag, kind) = value;
            let is_scalar = !matches!(kind, Kind::List(_) | Kind::Block(_));
            tags.extend(tag.iter().map(|t| (t.clone(), is_scalar)));
            match kind {
                Kind::Null => events.push("plain ~".to_string()),
                Kind::Bool(b) => events.push(format!("plain {b}")),
                Kind::Text(s) => {
                    // Whether a string may be plain is `needs_quotes`'s part
                    let style = match needs_quotes(s, tag.is_some()) {
                        true => "quoted",
                        false => "plain",
                    };
                    events.push(format!("{style} {s}"));
                }
                Kind::List(items) => {
                    events.push("[".to_string());
                    items.iter().for_each(|i| expect(i, events, tags));
                    events.push("]".to_string());
                }
                Kind::Block(pairs) => {
                    events.push("{".to_string());
                    for (i, (k, v)) in pairs.iter().enumerate() {
                        let key = to_yaml(k);
                        if pairs[i + 1..].iter().all(|(k, _)| to_yaml(k) != key) {
                            expect(k, events, tags);
                            expect(v, events, tags);
                        }
                    }
                    events.push("}".to_string());
                }
            }
        }

        fn read_events(text: &str) -> Result<Vec<String>, String> {
            let mut parser = Parser::new(text.chars());
            let mut events = vec![];
            loop {
                match parser.next().map_err(|e| e.to_string())?.0 {
                    Event::Scalar(s, TScalarStyle::Plain, ..) => events.push(format!("plain {s}")),
                    Event::Scalar(s, ..) => events.push(format!("quoted {s}")),
                    Event::SequenceStart(_) => events.push("[".to_string()),
                    Event::SequenceEnd => events.push("]".to_string()),
                    Event::MappingStart(_) => events.push("{".to_string()),
                    Event::MappingEnd => events.push("}".to_string()),
                    Event::StreamEnd => return Ok(events),
                    _ => {}
                }
            }
        }

        /// The tags, from the tokens, as the parser drops that of a
        /// collection.
        fn read_tags(text: &str) -> Vec<(String, bool)> {
            let mut tags = vec![];
            let mut tag = None;
            for token in Scanner::new(text.chars()) {
                match token.1 {
                    TokenType::Tag(handle, suffix) => tag = Some(format!("{handle}{suffix}")),
                    next => {
                        let is_scalar = matches!(next, TokenType::Scalar(..));
                        tags.extend(tag.take().map(|t| (t, is_scalar)));
                    }
                }
            }
            tags
        }

        proptest! {
            #[test]
            fn output_reads_back(value in value()) {
                let text = to_yaml(&value).document();
                let (mut events, mut tags) = (vec![], vec![]);
                expect(&value, &mut events, &mut tags);
                let read = read_events(&text)
                    .map_err(|e| TestCaseError::fail(format!("{e}\n{text}")))?;
                prop_assert_eq!(read, events, "{}", text);
                prop_assert_eq!(read_tags(&text), tags, "{}", text);
            }
        }
    }
}
