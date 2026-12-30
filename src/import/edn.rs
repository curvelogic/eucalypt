//! EDN import

use std::{cell::Cell, iter};

use super::{error::SourceError, names_in_scope, nesting};
use crate::{
    common::sourcemap::SourceMap,
    core::expr::{acore, RcExpr},
};
use codespan::Span;
use edn_format::{parse_str, Parser, ParserError, ParserErrorWithContext, ParserOptions, Value};
use serde_json::Number;

/// Read EDN format data
///
/// EDN text may hold several top-level forms, which are returned as a list. A
/// single form is returned as itself.
///
/// When `data_only` is `true`, `#inst` datetime values are returned as plain
/// strings rather than `ZDT.PARSE` applications. This must be set when parsing
/// untrusted input.
pub fn read_edn<'smap>(
    _source_map: &'smap mut SourceMap,
    file_id: usize,
    text: &'smap str,
    data_only: bool,
) -> Result<RcExpr, SourceError> {
    nesting::check(text, file_id, nesting::edn_past_limit)?;
    // edn-format panics on a character such as `\uaaaé`. Give it a wrong code
    // that it can read there, and it reports the error and its position.
    let cut = nesting::edn_cut_character(text)
        .map(|offset| format!("{}uzzzz{}", &text[..offset], &text[offset + 1..]));
    let text = cut.as_deref().unwrap_or(text);
    let forms = match read_forms(text) {
        Ok(forms) => forms,
        // edn-format reads an unsuffixed integer only as an i64 and rejects
        // a wider one (`BadInt`) before eucalypt sees it. Third-party EDN can
        // hold such integers without the `N` suffix eucalypt's exporter
        // writes, so suffix them and read again: `value_to_core` then keeps
        // every one a eucalypt number can hold exactly and rejects the rest,
        // just as for the suffixed form.
        Err(e) if matches!(e.error, ParserError::BadInt { .. }) => {
            match suffix_wide_integers(text) {
                Some((suffixed, inserted)) => read_forms(&suffixed).map_err(|mut e| {
                    // Report the position in the text the user wrote, not
                    // in the rewritten text. edn-format 3.3 fills its `row`
                    // field with the column and `col` with the line.
                    e.row = original_col(&inserted, e.col, e.row);
                    SourceError::InvalidEdn(Box::new(e), file_id)
                })?,
                None => return Err(SourceError::InvalidEdn(Box::new(e), file_id)),
            }
        }
        Err(e) => return Err(SourceError::InvalidEdn(Box::new(e), file_id)),
    };
    match forms.as_slice() {
        [form] => value_to_core(form, file_id, data_only).map(names_in_scope),
        forms => forms
            .iter()
            .map(|form| value_to_core(form, file_id, data_only))
            .collect::<Result<Vec<RcExpr>, SourceError>>()
            .map(acore::list),
    }
}

/// Every top-level form in `text`, of which there must be one.
fn read_forms(text: &str) -> Result<Vec<Value>, ParserErrorWithContext> {
    let first = parse_str(text)?;
    // The parser of several forms does not say where an error is, so count the
    // characters it has taken.
    let taken = Cell::new(0);
    let chars = text.chars().inspect(|_| taken.set(taken.get() + 1));
    let rest = Parser::from_iter(chars, ParserOptions::default())
        .skip(1)
        .map(|form| {
            form.map_err(|error| {
                let (mut line, mut col) = (1, 0);
                for c in text.chars().take(taken.get()) {
                    match c {
                        '\n' => (line, col) = (line + 1, 0),
                        _ => col += 1,
                    }
                }
                // edn-format 3.3 fills its `row` field with the column and
                // `col` with the line.
                ParserErrorWithContext {
                    context: Vec::new(),
                    row: col,
                    col: line,
                    error,
                }
            })
        });
    iter::once(Ok(first)).chain(rest).collect()
}

/// A keyword's, symbol's or tag's name, with its namespace if it has one.
fn qualified(namespace: Option<&str>, name: &str) -> String {
    match namespace {
        Some(namespace) => format!("{namespace}/{name}"),
        None => name.to_string(),
    }
}

/// Whether `c` ends an EDN token.
fn is_delimiter(c: char) -> bool {
    c.is_whitespace() || matches!(c, ',' | '(' | ')' | '[' | ']' | '{' | '}' | '"' | ';')
}

/// Whether `token` is an unsuffixed decimal integer outside i64, which
/// edn-format would reject: an optional sign, then digits with no leading
/// zero (a leading zero is a different error, left to the parser).
fn is_wide_integer(token: &str) -> bool {
    let digits = token.strip_prefix(['+', '-']).unwrap_or(token);
    !digits.is_empty()
        && digits.bytes().all(|b| b.is_ascii_digit())
        && !digits.starts_with('0')
        && token.parse::<i64>().is_err()
}

/// Map a 1-indexed column `col` on 1-indexed line `row` of the text
/// [`suffix_wide_integers`] produced back to the text it was given.
/// `inserted` holds the rewritten `(row, col)` of each `N` it added, in order.
fn original_col(inserted: &[(usize, usize)], row: usize, col: usize) -> usize {
    let before = inserted
        .iter()
        .filter(|&&(r, c)| r == row && c < col)
        .count();
    col - before
}

/// Rewrite `text` with an `N` after every unsuffixed integer token outside
/// i64, so edn-format reads it as a BigInt. Strings, comments and character
/// literals are copied unchanged. Returns `None` if there is no such token,
/// so the caller keeps the parser's original error. Otherwise returns the
/// rewritten text and the 1-indexed `(row, col)` of each added `N` in it,
/// counted in characters as edn-format counts its error positions.
fn suffix_wide_integers(text: &str) -> Option<(String, Vec<(usize, usize)>)> {
    let mut out = String::with_capacity(text.len() + 8);
    let mut inserted = Vec::new();
    let mut chars = text.char_indices().peekable();
    while let Some((start, c)) = chars.next() {
        match c {
            '"' => {
                // A string runs to the next unescaped quote.
                out.push(c);
                let mut escaped = false;
                for (_, c) in chars.by_ref() {
                    out.push(c);
                    if escaped {
                        escaped = false;
                    } else if c == '\\' {
                        escaped = true;
                    } else if c == '"' {
                        break;
                    }
                }
            }
            ';' => {
                // A comment runs to the end of the line.
                out.push(c);
                for (_, c) in chars.by_ref() {
                    out.push(c);
                    if c == '\n' {
                        break;
                    }
                }
            }
            c if is_delimiter(c) => out.push(c),
            _ => {
                // A token. A character literal's first character may be a
                // delimiter (`\(`, `\"`), so it is taken unconditionally.
                let mut end = start + c.len_utf8();
                if c == '\\' {
                    if let Some((i, c)) = chars.next() {
                        end = i + c.len_utf8();
                    }
                }
                while let Some(&(i, c)) = chars.peek() {
                    if is_delimiter(c) {
                        break;
                    }
                    end = i + c.len_utf8();
                    chars.next();
                }
                let token = &text[start..end];
                out.push_str(token);
                // `#_` discards the next form, which the parser still reads.
                let number = token.strip_prefix("#_").unwrap_or(token);
                if is_wide_integer(number) {
                    let line_start = out.rfind('\n').map_or(0, |i| i + 1);
                    let row = out.matches('\n').count() + 1;
                    let col = out[line_start..].chars().count() + 1;
                    inserted.push((row, col));
                    out.push('N');
                }
            }
        }
    }
    (!inserted.is_empty()).then_some((out, inserted))
}

fn value_to_key(edn: &Value, file_id: usize) -> Result<String, SourceError> {
    match edn {
        Value::Character(c) => Ok(c.to_string()),
        Value::String(s) => Ok(s.to_string()),
        Value::Symbol(sym) => Ok(qualified(sym.namespace(), sym.name())),
        Value::Keyword(kw) => Ok(qualified(kw.namespace(), kw.name())),
        v => Err(SourceError::InvalidBlockKey(
            v.to_string(),
            file_id,
            Span::default(),
        )),
    }
}

fn value_to_core(edn: &Value, file_id: usize, data_only: bool) -> Result<RcExpr, SourceError> {
    match edn {
        Value::Nil => Ok(acore::null()),
        Value::Boolean(b) => Ok(acore::bool_(*b)),
        Value::Character(c) => Ok(acore::str(c.to_string())),
        Value::String(s) => Ok(acore::str(s)),
        Value::Symbol(sym) => Ok(acore::sym(qualified(sym.namespace(), sym.name()))),
        Value::Keyword(kw) => Ok(acore::sym(qualified(kw.namespace(), kw.name()))),
        Value::Integer(i) => Ok(acore::num(*i)),
        Value::Float(f) => match Number::from_f64(f.into_inner()) {
            Some(n) => Ok(acore::num(n)),
            None => Err(SourceError::InvalidNumber(
                f.to_string(),
                file_id,
                Span::default(),
            )),
        },
        // The EDN exporter writes integers above i64::MAX as BigInt (`N`
        // suffix) to keep their exact digits, so read back every BigInt
        // that a eucalypt number can hold exactly. Anything wider is still
        // rejected: rounding it to a float would silently change the value.
        Value::BigInt(i) => i64::try_from(i)
            .map(Number::from)
            .or_else(|_| u64::try_from(i).map(Number::from))
            .map(acore::num)
            .map_err(|_| SourceError::IntegerTooLarge(i.to_string(), file_id, Span::default())),
        Value::BigDec(d) => Err(SourceError::InvalidNumber(
            d.to_string(),
            file_id,
            Span::default(),
        )),
        Value::List(xs) => xs
            .iter()
            .map(|v| value_to_core(v, file_id, data_only))
            .collect::<Result<Vec<RcExpr>, SourceError>>()
            .map(acore::list),
        Value::Vector(xs) => xs
            .iter()
            .map(|v| value_to_core(v, file_id, data_only))
            .collect::<Result<Vec<RcExpr>, SourceError>>()
            .map(acore::list),
        Value::Map(m) => m
            .iter()
            .map(|(k, v)| {
                match (
                    value_to_key(k, file_id),
                    value_to_core(v, file_id, data_only),
                ) {
                    (Ok(k), Ok(v)) => Ok((k, v)),
                    (Err(e), _) => Err(e),
                    (_, Err(e)) => Err(e),
                }
            })
            .collect::<Result<Vec<(String, RcExpr)>, SourceError>>()
            .map(acore::block),
        Value::Set(xs) => xs
            .iter()
            .map(|v| value_to_core(v, file_id, data_only))
            .collect::<Result<Vec<RcExpr>, SourceError>>()
            .map(acore::list),
        Value::Inst(dt) => {
            if data_only {
                Ok(acore::str(dt.to_rfc3339()))
            } else {
                Ok(acore::app(
                    acore::bif("ZDT.PARSE"),
                    vec![acore::str(dt.to_rfc3339())],
                ))
            }
        }
        Value::Uuid(uuid) => Ok(acore::meta(
            acore::str(uuid.to_string()),
            acore::block(iter::once(("tag".to_string(), acore::str("uuid")))),
        )),
        Value::TaggedElement(t, e) => Ok(acore::meta(
            value_to_core(e, file_id, data_only)?,
            acore::block(iter::once((
                "tag".to_string(),
                acore::str(qualified(t.namespace(), t.name())),
            ))),
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::tests::smid_strip;

    fn read(text: &str) -> Result<RcExpr, SourceError> {
        let mut sm = SourceMap::new();
        read_edn(&mut sm, 0, text, true).map(smid_strip)
    }

    #[test]
    fn bigint_above_i64_max_reads_back_exactly() {
        // The form the EDN exporter emits for an integer above i64::MAX.
        assert_eq!(
            read("9999999999999999999N").unwrap(),
            acore::num(9_999_999_999_999_999_999u64)
        );
        assert_eq!(read("18446744073709551615N").unwrap(), acore::num(u64::MAX));
    }

    /// `edn-format` itself overflows the stack or panics on these.
    #[test]
    fn a_later_form_is_checked_before_it_is_read() {
        let deep = format!("1 {}", "[".repeat(200_000));
        assert!(matches!(read(&deep), Err(SourceError::NestedTooDeeply(..))));
        assert!(matches!(
            read("1 \\uaaaé"),
            Err(SourceError::InvalidEdn(..))
        ));
    }

    #[test]
    fn an_error_after_the_first_form_is_reported_where_it_is() {
        let position = |text: &str| match read(text) {
            // edn-format's `row` field holds the column.
            Err(SourceError::InvalidEdn(e, _)) => (e.col, e.row),
            other => panic!("{text} read as {other:?}"),
        };
        assert_eq!(position("1\n2 }"), (2, 3));
        assert_eq!(position("[1] 9999999999999999999 )"), (1, 25));
        assert_eq!(read("1 #_ 2 ; three").unwrap(), acore::num(1));
    }

    #[test]
    fn bigint_within_i64_reads_as_ordinary_integer() {
        assert_eq!(read("5N").unwrap(), acore::num(5));
        assert_eq!(read("-5N").unwrap(), acore::num(-5));
    }

    #[test]
    fn unsuffixed_integer_above_i64_max_reads_back_exactly() {
        // Third-party EDN may omit the `N` suffix; edn-format alone rejects
        // these with BadInt.
        assert_eq!(
            read("9999999999999999999").unwrap(),
            acore::num(9_999_999_999_999_999_999u64)
        );
        assert_eq!(read("+18446744073709551615").unwrap(), acore::num(u64::MAX));
        assert_eq!(
            read("{:big 9999999999999999999, :small 1}").unwrap(),
            acore::default_let(vec![
                ("big".to_string(), acore::num(9_999_999_999_999_999_999u64)),
                ("small".to_string(), acore::num(1)),
            ])
        );
    }

    #[test]
    fn unsuffixed_integer_beyond_number_range_is_rejected() {
        // As for the suffixed form: no eucalypt number holds these exactly.
        assert!(matches!(
            read("18446744073709551616"),
            Err(SourceError::IntegerTooLarge(..))
        ));
        assert!(matches!(
            read("-9223372036854775809"),
            Err(SourceError::IntegerTooLarge(..))
        ));
    }

    #[test]
    fn suffixing_leaves_strings_comments_and_characters_alone() {
        assert_eq!(
            suffix_wide_integers(
                "[\"9999999999999999999 \\\" 9999999999999999999\" \\9 \\( \
                 ; 9999999999999999999\n 9999999999999999999 -9999999999999999999 \
                 12 sym9999999999999999999 #_9999999999999999999]"
            )
            .unwrap()
            .0,
            "[\"9999999999999999999 \\\" 9999999999999999999\" \\9 \\( \
             ; 9999999999999999999\n 9999999999999999999N -9999999999999999999N \
             12 sym9999999999999999999 #_9999999999999999999N]"
        );
        assert_eq!(suffix_wide_integers("[1 2 \"99999999999999999999\"]"), None);
    }

    /// The (column, line) a parse error reports. edn-format 3.3 fills its
    /// `row` field with the column and `col` with the line.
    fn error_position(text: &str) -> (usize, usize) {
        match read(text) {
            Err(SourceError::InvalidEdn(e, _)) => (e.row, e.col),
            other => panic!("expected an EDN parse error, got {other:?}"),
        }
    }

    #[test]
    fn a_character_code_that_ends_inside_a_character_is_an_error() {
        for (text, alike) in [
            ("\\uaaaé", "\\uaaaz"),
            ("[1\n #_ \\u004€]", "[1\n #_ \\u004z]"),
            (
                "[9999999999999999999 \\u00😀]",
                "[9999999999999999999 \\u00zz]",
            ),
        ] {
            assert_eq!(error_position(text), error_position(alike), "{text}");
        }
    }

    #[test]
    fn error_after_suffixing_points_into_the_original_text() {
        // Each added `N` would otherwise push the reported column right.
        // The positions are those edn-format reports for the same text with
        // the wide integers replaced by ones of the same length that fit.
        assert_eq!(
            error_position("[9999999999999999999 9999999999999999999 :a:b]"),
            error_position("[1000000000000000000 1000000000000000000 :a:b]"),
        );
        assert_eq!(error_position("[9999999999999999999 12abc]"), (26, 1));
        assert_eq!(
            error_position("[9999999999999999999\n 9999999999999999999 9999999999999999999 :a:b]"),
            (45, 2)
        );
    }

    #[test]
    fn bigint_beyond_number_range_is_rejected() {
        // No eucalypt number holds these exactly; rounding would corrupt.
        assert!(matches!(
            read("18446744073709551616N"),
            Err(SourceError::IntegerTooLarge(..))
        ));
        assert!(matches!(
            read("-9223372036854775809N"),
            Err(SourceError::IntegerTooLarge(..))
        ));
    }
}
