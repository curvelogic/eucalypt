//! EDN import

use std::iter;

use super::error::SourceError;
use crate::{
    common::sourcemap::SourceMap,
    core::expr::{acore, RcExpr},
};
use codespan::Span;
use edn_format::{parse_str, ParserError, Value};
use serde_json::Number;

/// Read EDN format data
///
/// Note that EDN files may have many top-level items, until we
/// support streaming, we need to read on and return as a list.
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
    let edn = match parse_str(text) {
        Ok(edn) => edn,
        // edn-format reads an unsuffixed integer only as an i64 and rejects
        // a wider one (`BadInt`) before eucalypt sees it. Third-party EDN can
        // hold such integers without the `N` suffix eucalypt's exporter
        // writes, so suffix them and read again: `value_to_core` then keeps
        // every one a eucalypt number can hold exactly and rejects the rest,
        // just as for the suffixed form.
        Err(e) if matches!(e.error, ParserError::BadInt { .. }) => {
            match suffix_wide_integers(text) {
                Some(suffixed) => parse_str(&suffixed)
                    .map_err(|e| SourceError::InvalidEdn(Box::new(e), file_id))?,
                None => return Err(SourceError::InvalidEdn(Box::new(e), file_id)),
            }
        }
        Err(e) => return Err(SourceError::InvalidEdn(Box::new(e), file_id)),
    };
    value_to_core(&edn, file_id, data_only)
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

/// Rewrite `text` with an `N` after every unsuffixed integer token outside
/// i64, so edn-format reads it as a BigInt. Strings, comments and character
/// literals are copied unchanged. Returns `None` if there is no such token,
/// so the caller keeps the parser's original error.
fn suffix_wide_integers(text: &str) -> Option<String> {
    let mut out = String::with_capacity(text.len() + 8);
    let mut changed = false;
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
                    out.push('N');
                    changed = true;
                }
            }
        }
    }
    changed.then_some(out)
}

fn value_to_key(edn: &Value, file_id: usize) -> Result<String, SourceError> {
    match edn {
        Value::Character(c) => Ok(c.to_string()),
        Value::String(s) => Ok(s.to_string()),
        Value::Symbol(sym) => Ok(sym.name().to_string()),
        Value::Keyword(kw) => Ok(kw.name().to_string()),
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
        Value::Symbol(sym) => Ok(acore::sym(sym.name())),
        Value::Keyword(kw) => Ok(acore::sym(kw.name())),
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
            .map_err(|_| SourceError::InvalidNumber(i.to_string(), file_id, Span::default())),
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
                Ok(acore::str(dt.to_string()))
            } else {
                Ok(acore::app(
                    acore::bif("ZDT.PARSE"),
                    vec![acore::str(dt.to_string())],
                ))
            }
        }
        Value::Uuid(uuid) => Ok(acore::meta(
            acore::str(uuid.to_string()),
            acore::block(iter::once(("tag".to_string(), acore::str("uuid")))),
        )),
        Value::TaggedElement(t, e) => Ok(acore::meta(
            value_to_core(e, file_id, data_only)?,
            acore::block(iter::once(("tag".to_string(), acore::str(t.name())))),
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
            acore::block([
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
            Err(SourceError::InvalidNumber(..))
        ));
        assert!(matches!(
            read("-9223372036854775809"),
            Err(SourceError::InvalidNumber(..))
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
            .unwrap(),
            "[\"9999999999999999999 \\\" 9999999999999999999\" \\9 \\( \
             ; 9999999999999999999\n 9999999999999999999N -9999999999999999999N \
             12 sym9999999999999999999 #_9999999999999999999N]"
        );
        assert_eq!(suffix_wide_integers("[1 2 \"99999999999999999999\"]"), None);
    }

    #[test]
    fn bigint_beyond_number_range_is_rejected() {
        // No eucalypt number holds these exactly; rounding would corrupt.
        assert!(matches!(
            read("18446744073709551616N"),
            Err(SourceError::InvalidNumber(..))
        ));
        assert!(matches!(
            read("-9223372036854775809N"),
            Err(SourceError::InvalidNumber(..))
        ));
    }
}
