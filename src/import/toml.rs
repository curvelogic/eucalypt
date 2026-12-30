//! Read TOML into core

use codespan::Span;

use serde_json::Number;

use crate::{
    common::sourcemap::SourceMap,
    core::expr::{acore, RcExpr},
};

use super::{error::SourceError, names_in_scope, nesting, saturating_byte_index};
use toml::{value::Datetime, Table, Value};

/// Read the TOML into a core expression
///
/// Use `source_map` to create new SMIDs and `file_id` for error reporting.
///
/// When `data_only` is `true`, datetime values are returned as plain strings
/// rather than `ZDT.PARSE` applications. This must be set when parsing
/// untrusted input. A time with no date is always a string.
pub fn read_toml<'smap>(
    _source_map: &'smap mut SourceMap,
    file_id: usize,
    text: &'smap str,
    data_only: bool,
) -> Result<RcExpr, SourceError> {
    nesting::check(text, file_id, nesting::toml_past_limit)?;
    let table = text
        .parse::<Table>()
        .map_err(|e| invalid_toml(&e, file_id, text))?;
    to_core(&Value::Table(table), file_id, data_only).map(names_in_scope)
}

/// The error for text that is not TOML. The message gives the place too, as
/// `parse-as` shows no excerpt of the text it is given.
fn invalid_toml(error: &toml::de::Error, file_id: usize, text: &str) -> SourceError {
    let Some(range) = error.span() else {
        return SourceError::InvalidToml(error.message().to_string(), file_id, Span::default());
    };
    let message = match error.message() {
        // An integer too large for one Rust type is named as another.
        m if m.contains("value was too large")
            || m.starts_with("invalid type: integer")
            || m == "integer number overflowed" =>
        {
            "integer outside the range of TOML's, which are signed and of 64 bits,"
        }
        m => m,
    };
    let before = text.get(..range.start).unwrap_or(text);
    let line_start = before.rfind('\n').map_or(0, |i| i + 1);
    let line = before.matches('\n').count() + 1;
    let column = before[line_start..].chars().count() + 1;
    SourceError::InvalidToml(
        format!("{message} at line {line} column {column}"),
        file_id,
        Span::new(
            saturating_byte_index(range.start),
            saturating_byte_index(range.end),
        ),
    )
}

/// The text of a date-time, with the seconds that TOML 1.1 lets it leave out.
fn datetime_text(mut datetime: Datetime) -> String {
    if let Some(time) = &mut datetime.time {
        time.second.get_or_insert(0);
    }
    datetime.to_string()
}

/// Convert a toml Value into a core expression
fn to_core(value: &Value, file_id: usize, data_only: bool) -> Result<RcExpr, SourceError> {
    match value {
        Value::String(s) => Ok(acore::str(s)),
        Value::Integer(n) => Ok(acore::num(*n)),
        Value::Float(n) => Number::from_f64(*n)
            .map(acore::num)
            .ok_or_else(|| SourceError::InvalidNumber(n.to_string(), file_id, Span::default())),
        Value::Boolean(b) => Ok(acore::bool_(*b)),
        Value::Datetime(d) => {
            // A time with no date is no zoned date-time.
            if data_only || d.date.is_none() {
                Ok(acore::str(datetime_text(*d)))
            } else {
                Ok(acore::app(
                    acore::bif("ZDT.PARSE"),
                    vec![acore::str(datetime_text(*d))],
                ))
            }
        }
        Value::Array(arr) => arr
            .iter()
            .map(|v| to_core(v, file_id, data_only))
            .collect::<Result<Vec<RcExpr>, SourceError>>()
            .map(acore::list),
        Value::Table(t) => t
            .iter()
            .map(|(k, v)| to_core(v, file_id, data_only).map(|expr| (k.clone(), expr)))
            .collect::<Result<Vec<(String, RcExpr)>, SourceError>>()
            .map(acore::block),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::span::HasSpan;

    fn read(text: &str) -> Result<RcExpr, SourceError> {
        read_toml(&mut SourceMap::new(), 0, text, true)
    }

    #[test]
    fn brackets_that_do_not_match_do_not_overflow_the_stack() {
        for unit in ["[}", "{x]", "[", "{x=", "{[", "[{]"] {
            for count in [nesting::LIMIT - 1, 100_000] {
                read(&format!("a = {}", unit.repeat(count))).expect_err("not TOML");
            }
        }
        // Keys that nest as well.
        let key = ["a"; 1_000].join(".");
        for unit in ["\n= {", " [{"] {
            let text = format!("a = {{{}", format!("{key}{unit}").repeat(1_000));
            read(&text).expect_err("not TOML");
        }
    }

    #[test]
    fn an_error_gives_its_place() {
        let error = read("a = 1\né = = 2\n").expect_err("not TOML");
        assert!(
            error.to_string().ends_with(" at line 2 column 5"),
            "{error}"
        );
        assert_eq!(error.span().start().to_usize(), 11);
        for text in [
            "a",
            "[",
            "a = \"",
            "a = 1\na = 2",
            "a = 9223372036854775808",
        ] {
            assert!(matches!(read(text), Err(SourceError::InvalidToml(..))));
        }
        for integer in [
            "9223372036854775808",
            "-9223372036854775809",
            "99999999999999999999999999999999999999999999",
            "0xffffffffffffffff",
        ] {
            assert_eq!(
                read(&format!("a = {integer}"))
                    .expect_err("too large")
                    .to_string(),
                "invalid toml syntax integer outside the range of TOML's, which are signed \
                 and of 64 bits, at line 1 column 5"
            );
        }
    }

    #[test]
    fn a_time_keeps_its_offset_and_has_seconds() {
        for (written, expected) in [
            ("2024-01-01T00:00:00-00:30", "2024-01-01T00:00:00-00:30"),
            ("2024-01-01T00:00:00-05:30", "2024-01-01T00:00:00-05:30"),
            ("2024-01-01 00:00+00:30", "2024-01-01T00:00:00+00:30"),
            ("2024-01-01T00:00:00.5Z", "2024-01-01T00:00:00.5Z"),
            ("2024-01-01", "2024-01-01"),
            ("07:32", "07:32:00"),
        ] {
            assert_eq!(
                read(&format!("a = {written}")).expect("TOML"),
                acore::default_let(vec![("a".to_string(), acore::str(expected))]),
            );
        }
    }
}
