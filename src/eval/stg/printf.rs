//! Printf-style %-formats, as `str.format` and `"{x:%5.2f}"` take them.
//!
//! A format is `%`, flags (`-`, `0`, `+`), a width, a precision after `.`
//! and one conversion letter, and formats the one value it is given. The
//! conversions and what each accepts are in the table in
//! `docs/guide/string-interpolation.md`. Anything else, including a flag or
//! precision that a conversion has no use for, is an error, so that nothing
//! asked for is silently left undone.

use serde_json::Number;

use crate::eval::memory::{mutator::MutatorHeapView, symbol::SymbolPool, syntax::Native};

/// The largest width or precision a format may give. Rust's own formatting,
/// which writes the digits of a fraction, panics on a larger one.
const MAX_WIDTH: usize = u16::MAX as usize;

/// Without a precision, `%g` writes numbers from this one up in scientific
/// notation, as eucalypt's own output does for a float.
const AUTO_MAX_EXPONENT: i32 = 16;

/// The conversion letter of a format.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
enum Conversion {
    /// `d`, `i`
    Decimal,
    /// `u`
    Unsigned,
    /// `b`, `o`, `x`, `X`: the digits of a whole number, or of the 64-bit
    /// two's complement of a negative one
    Bits(Base),
    /// `f`, `F`
    Fixed,
    /// `e`, `E`
    Scientific { upper: bool },
    /// `g`, `G`
    Auto { upper: bool },
    /// `c`
    Char,
    /// `s`
    Text,
}

#[derive(Debug, Copy, Clone, PartialEq, Eq)]
enum Base {
    Binary,
    Octal,
    Hex,
    UpperHex,
}

impl Conversion {
    fn from_letter(letter: char) -> Option<Self> {
        Some(match letter {
            'd' | 'i' => Conversion::Decimal,
            'u' => Conversion::Unsigned,
            'b' => Conversion::Bits(Base::Binary),
            'o' => Conversion::Bits(Base::Octal),
            'x' => Conversion::Bits(Base::Hex),
            'X' => Conversion::Bits(Base::UpperHex),
            'f' | 'F' => Conversion::Fixed,
            'e' => Conversion::Scientific { upper: false },
            'E' => Conversion::Scientific { upper: true },
            'g' => Conversion::Auto { upper: false },
            'G' => Conversion::Auto { upper: true },
            'c' => Conversion::Char,
            's' => Conversion::Text,
            _ => return None,
        })
    }

    /// Whether the conversion writes a number's sign, so may take `+`.
    fn is_signed(self) -> bool {
        matches!(
            self,
            Conversion::Decimal
                | Conversion::Fixed
                | Conversion::Scientific { .. }
                | Conversion::Auto { .. }
        )
    }

    /// Whether the conversion writes digits, so may take `0`.
    fn is_numeric(self) -> bool {
        !matches!(self, Conversion::Char | Conversion::Text)
    }
}

/// A parsed format.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
struct Spec {
    left: bool,
    plus: bool,
    zero: bool,
    width: usize,
    precision: Option<usize>,
    conversion: Conversion,
}

/// Why a value could not be formatted.
#[derive(Debug, PartialEq, Eq)]
pub enum PrintfError {
    /// The format is not one that is accepted
    InvalidFormatString(String),
    /// The value is not one that the format's conversion accepts
    UnsuitableValue(String),
}

/// A value to format.
enum Value<'a> {
    Integer(i128),
    Float(f64),
    Text(&'a str),
}

/// Text to be padded, with its sign apart so that zeros can go between.
struct Body {
    sign: &'static str,
    text: String,
    /// Whether the `0` flag may fill it
    fill: bool,
}

/// Read a run of digits off the front of `rest`. A number past any limit
/// stays at the largest `usize`.
fn take_number(rest: &mut &str) -> usize {
    let digits = rest.len() - rest.trim_start_matches(|c: char| c.is_ascii_digit()).len();
    let (number, tail) = rest.split_at(digits);
    *rest = tail;
    number.bytes().fold(0usize, |n, digit| {
        n.saturating_mul(10)
            .saturating_add(usize::from(digit - b'0'))
    })
}

/// Parse a format, other than `%%`.
fn parse_format(format: &str) -> Result<Spec, PrintfError> {
    let invalid = |problem: String| PrintfError::InvalidFormatString(problem);

    let Some(mut rest) = format.strip_prefix('%') else {
        return Err(invalid(format!(
            "'{format}' is not a printf specifier (must start with '%', e.g. '%d', '%s', '%.2f')"
        )));
    };

    let (mut left, mut plus, mut zero) = (false, false, false);
    loop {
        match rest.as_bytes().first() {
            Some(b'-') => left = true,
            Some(b'+') => plus = true,
            Some(b'0') => zero = true,
            _ => break,
        }
        rest = &rest[1..];
    }
    let width = take_number(&mut rest);
    let precision = rest.strip_prefix('.').map(|after| {
        rest = after;
        take_number(&mut rest)
    });

    let mut letters = rest.chars();
    let Some(letter) = letters.next() else {
        return Err(invalid(format!("'{format}' has no conversion letter")));
    };
    let Some(conversion) = Conversion::from_letter(letter) else {
        return Err(invalid(format!(
            "'{format}' is not a recognised printf specifier: '{letter}' is not a flag or conversion it may have here"
        )));
    };
    if !letters.as_str().is_empty() {
        return Err(invalid(format!(
            "'{format}' has text after its conversion: a format is a single specifier"
        )));
    }
    if width.max(precision.unwrap_or(0)) > MAX_WIDTH {
        return Err(invalid(format!(
            "'{format}' has a width or precision over {MAX_WIDTH}"
        )));
    }
    if plus && !conversion.is_signed() {
        return Err(invalid(format!(
            "'{format}' has the flag '+', but '%{letter}' writes no sign"
        )));
    }
    // A `0` with no width after it is a width of 0, which a calculated width
    // can be (`"%-{w}s"`), and asks for nothing.
    if zero && width > 0 && !conversion.is_numeric() {
        return Err(invalid(format!(
            "'{format}' has the flag '0', but '%{letter}' does not write a number"
        )));
    }
    if precision.is_some() && conversion == Conversion::Char {
        return Err(invalid(format!(
            "'{format}' has a precision, but '%c' writes one character"
        )));
    }

    Ok(Spec {
        left,
        plus,
        zero,
        width,
        precision,
        conversion,
    })
}

fn value_of_number(number: &Number) -> Option<Value<'static>> {
    number
        .as_i64()
        .map(i128::from)
        .or_else(|| number.as_u64().map(i128::from))
        .map(Value::Integer)
        .or_else(|| number.as_f64().map(Value::Float))
}

/// The sign and the digits of a whole number, or `None` for any other value.
/// A float with no fraction is a whole number, and is written in full.
fn whole_digits(value: &Value) -> Option<(bool, String)> {
    match value {
        Value::Integer(i) => Some((*i < 0, i.unsigned_abs().to_string())),
        Value::Float(f) if f.is_finite() && f.fract() == 0.0 => {
            Some((*f < 0.0, format!("{:.0}", f.abs())))
        }
        _ => None,
    }
}

/// The 64 bits of a whole number: those of its two's complement when it is
/// negative.
fn bits(value: &Value) -> Option<u64> {
    let whole = match value {
        Value::Integer(i) => *i,
        // The cast is exact for a whole number in range, and clamps one that
        // is not to a number that is out of range below
        Value::Float(f) if f.is_finite() && f.fract() == 0.0 => *f as i128,
        _ => return None,
    };
    u64::try_from(whole)
        .or_else(|_| i64::try_from(whole).map(|negative| negative as u64))
        .ok()
}

/// Remove the zeros that end a fraction, and the point if nothing is left.
fn trim_fraction(digits: &str) -> &str {
    if digits.contains('.') {
        digits.trim_end_matches('0').trim_end_matches('.')
    } else {
        digits
    }
}

/// Write a number's size (the sign is apart) in ordinary notation. An
/// integer is written exactly, whatever its size.
fn fixed(value: &Value, precision: Option<usize>) -> String {
    match (value, precision) {
        (Value::Integer(i), None | Some(0)) => i.unsigned_abs().to_string(),
        (Value::Integer(i), Some(p)) => format!("{}.{:0<p$}", i.unsigned_abs(), ""),
        (Value::Float(f), None) => f.abs().to_string(),
        (Value::Float(f), Some(p)) => format!("{:.p$}", f.abs()),
        (Value::Text(text), _) => (*text).to_string(),
    }
}

/// Write a number's size in scientific notation, as `1.5e3`.
fn scientific(value: &Value, precision: Option<usize>) -> String {
    match (value, precision) {
        (Value::Integer(i), None) => format!("{:e}", i.unsigned_abs()),
        (Value::Integer(i), Some(p)) => format!("{:.p$e}", i.unsigned_abs()),
        (Value::Float(f), None) => format!("{:e}", f.abs()),
        (Value::Float(f), Some(p)) => format!("{:.p$e}", f.abs()),
        (Value::Text(text), _) => (*text).to_string(),
    }
}

/// Write a number as `%g` does. The precision counts significant digits, and
/// zeros that end the fraction are left out. Scientific notation is for a
/// number below 0.0001, or with more digits before the point than the
/// precision (without one, more than [`AUTO_MAX_EXPONENT`]).
fn auto(value: &Value, precision: Option<usize>) -> String {
    let significant = precision.map(|p| p.max(1));
    let in_full = scientific(value, significant.map(|p| p - 1));
    let (digits, exponent) = in_full.split_once('e').unwrap_or((&in_full, "0"));
    let exponent: i32 = exponent.parse().unwrap_or(0);
    let limit = match significant {
        // At most `MAX_WIDTH`, which fits
        Some(p) => p as i32,
        // An integer has every digit written: it is never cut short
        None if matches!(value, Value::Integer(_)) => i32::MAX,
        None => AUTO_MAX_EXPONENT,
    };
    if exponent < -4 || exponent >= limit {
        format!("{}e{exponent}", trim_fraction(digits))
    } else {
        // The zeros after the point of a small number are not counted by the
        // precision, so can take the places over what Rust can write. No float
        // has digits that far down, so only zeros are lost.
        let places = significant.map(|p| ((p as i32 - 1 - exponent) as usize).min(MAX_WIDTH));
        trim_fraction(&fixed(value, places)).to_string()
    }
}

/// Format `value` with the sign apart and without padding. The error says
/// what the conversion needs.
fn convert(spec: &Spec, value: &Value) -> Result<Body, &'static str> {
    // A precision is the least number of digits of a whole number, and as
    // in C it leaves nothing for the `0` flag to do.
    let whole = |negative: bool, digits: String| Body {
        sign: sign(spec, negative),
        text: match spec.precision {
            Some(least) => format!("{digits:0>least$}"),
            None => digits,
        },
        fill: spec.precision.is_none(),
    };
    let text = |text: String| Body {
        sign: "",
        text,
        fill: false,
    };

    match spec.conversion {
        Conversion::Decimal => whole_digits(value)
            .map(|(negative, digits)| whole(negative, digits))
            .ok_or("a whole number"),
        Conversion::Unsigned => match whole_digits(value) {
            Some((false, digits)) => Ok(whole(false, digits)),
            _ => Err("a whole number that is not negative"),
        },
        Conversion::Bits(base) => {
            let bits = bits(value).ok_or("a whole number of at most 64 bits")?;
            let digits = match base {
                Base::Binary => format!("{bits:b}"),
                Base::Octal => format!("{bits:o}"),
                Base::Hex => format!("{bits:x}"),
                Base::UpperHex => format!("{bits:X}"),
            };
            Ok(whole(false, digits))
        }
        Conversion::Fixed | Conversion::Scientific { .. } | Conversion::Auto { .. } => {
            let negative = match value {
                Value::Integer(i) => *i < 0,
                Value::Float(f) => f.is_sign_negative(),
                Value::Text(_) => return Err("a number"),
            };
            let (digits, upper) = match spec.conversion {
                Conversion::Scientific { upper } => (scientific(value, spec.precision), upper),
                Conversion::Auto { upper } => (auto(value, spec.precision), upper),
                _ => (fixed(value, spec.precision), false),
            };
            Ok(Body {
                sign: sign(spec, negative),
                text: if upper {
                    digits.replace('e', "E")
                } else {
                    digits
                },
                fill: true,
            })
        }
        Conversion::Char => {
            let character = match value {
                Value::Text(s) => {
                    let mut chars = s.chars();
                    chars.next().filter(|_| chars.next().is_none())
                }
                _ => bits(value)
                    .and_then(|code| u32::try_from(code).ok())
                    .and_then(char::from_u32),
            };
            character
                .map(|c| text(c.to_string()))
                .ok_or("one character, or its code point")
        }
        Conversion::Text => {
            let written = match value {
                Value::Integer(i) => i.to_string(),
                Value::Float(f) => f.to_string(),
                Value::Text(s) => (*s).to_string(),
            };
            Ok(text(match spec.precision {
                Some(most) => written.chars().take(most).collect(),
                None => written,
            }))
        }
    }
}

fn sign(spec: &Spec, negative: bool) -> &'static str {
    match (negative, spec.plus) {
        (true, _) => "-",
        (false, true) => "+",
        (false, false) => "",
    }
}

/// Pad to the format's width: with spaces after the text for `-`, which wins
/// over `0`; with zeros after the sign for `0`; and with spaces in front
/// otherwise.
fn pad(spec: &Spec, body: Body) -> String {
    let Body { sign, text, fill } = body;
    let missing = spec.width.saturating_sub(sign.len() + text.chars().count());
    if spec.left {
        format!("{sign}{text}{:missing$}", "")
    } else if spec.zero && fill {
        format!("{sign}{:0>missing$}{text}", "")
    } else {
        format!("{:missing$}{sign}{text}", "")
    }
}

fn format_value(format: &str, spec: &Spec, value: &Value) -> Result<String, PrintfError> {
    convert(spec, value)
        .map(|body| pad(spec, body))
        .map_err(|needs| {
            let found = match value {
                Value::Integer(i) => i.to_string(),
                Value::Float(f) => f.to_string(),
                Value::Text(s) if s.chars().count() > 40 => {
                    let start: String = s.chars().take(40).collect();
                    format!("'{start}…'")
                }
                Value::Text(s) => format!("'{s}'"),
            };
            PrintfError::UnsuitableValue(format!("'{format}' needs {needs}, and was given {found}"))
        })
}

/// Format a single value according to a printf-style % format
pub fn fmt(
    view: MutatorHeapView<'_>,
    pool: &SymbolPool,
    format: &str,
    nat: &Native,
) -> Result<String, PrintfError> {
    if format == "%%" {
        return Ok("%".to_string());
    }
    let spec = parse_format(format)?;

    let unsuitable = |kind: &str| {
        Err(PrintfError::UnsuitableValue(format!(
            "'{format}' cannot format {kind}"
        )))
    };
    match nat {
        Native::Num(number) => match value_of_number(number) {
            Some(value) => format_value(format, &spec, &value),
            None => unsuitable("this number"),
        },
        Native::Sym(id) => format_value(format, &spec, &Value::Text(pool.resolve(*id))),
        Native::Str(s) => format_value(format, &spec, &Value::Text(view.scoped(*s).as_str())),
        Native::Zdt(dt) => format_value(format, &spec, &Value::Text(&dt.to_rfc3339())),
        Native::Set(_) => unsuitable("a set"),
        Native::Dict(_) => unsuitable("a dict"),
        Native::NdArray(_) => unsuitable("an array"),
        Native::Vec(_) => unsuitable("a vec"),
        Native::Prng(_) => unsuitable("a random number stream"),
        Native::Producer(_) => unsuitable("a stream"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn written(format: &str, value: Value) -> Result<String, PrintfError> {
        format_value(format, &parse_format(format)?, &value)
    }

    fn int(format: &str, n: i128) -> String {
        written(format, Value::Integer(n)).unwrap()
    }

    fn float(format: &str, n: f64) -> String {
        written(format, Value::Float(n)).unwrap()
    }

    #[test]
    fn huge_width_does_not_wrap() {
        for format in ["%18446744073709551617d", "%.99999999999999999999999f"] {
            assert!(
                matches!(parse_format(format), Err(PrintfError::InvalidFormatString(m))
                    if m.contains("over 65535")),
                "{format}"
            );
        }
    }

    #[test]
    fn every_other_letter_and_mark_is_refused() {
        for letter in (0u8..128).map(char::from) {
            let accepted = "diuxXobeEfFgGcs".contains(letter);
            assert_eq!(parse_format(&format!("%{letter}")).is_ok(), accepted);
            // Nothing may stand between a precision and the conversion
            assert_eq!(
                parse_format(&format!("%5.1{letter}")).is_ok(),
                accepted && letter != 'c',
                "{letter}"
            );
        }
        for format in [
            "", "d", "%", "%5", "%.", "%ld", "%#x", "% d", "%'d", "%*d", "%dé", "%é",
        ] {
            assert!(parse_format(format).is_err(), "{format}");
        }
    }

    #[test]
    fn extremes_are_exact() {
        for n in [i64::MIN, i64::MAX, 9_007_199_254_740_993, -1, 0] {
            let n = i128::from(n);
            for format in ["%d", "%f", "%s", "%g"] {
                assert_eq!(int(format, n), n.to_string(), "{format}");
            }
            assert_eq!(int("%.2f", n), format!("{n}.00"));
            assert_eq!(int("%x", n), format!("{:x}", n as i64));
        }
        assert_eq!(float("%d", 1e20), "100000000000000000000");
        assert_eq!(float("%d", -0.0), "0");
        assert_eq!(float("%d", f64::MAX).len(), 309);
        assert!(written("%x", Value::Float(1e20)).is_err());
        assert!(written("%x", Value::Float(-1e19)).is_err());
        assert_eq!(
            float("%x", 1.8e19),
            format!("{:x}", 18_000_000_000_000_000_000u64)
        );
    }

    #[test]
    fn auto_rounds_before_it_chooses_a_notation() {
        assert_eq!(float("%.2g", 99.5), "1e2");
        assert_eq!(float("%.3g", 99.5), "99.5");
        assert_eq!(float("%.2g", 0.0000999), "0.0001");
        assert_eq!(float("%.0g", 0.5), "0.5");
        assert_eq!(float("%.3g", 0.0), "0");
        assert_eq!(float("%g", 1e15), "1000000000000000");
        assert_eq!(float("%g", 1e16), "1e16");
        assert_eq!(float("%g", 0.0001), "0.0001");
        assert_eq!(float("%g", 0.00001), "1e-5");
        assert_eq!(float("%.65535g", 5e-324).chars().next(), Some('4'));
    }

    #[test]
    fn auto_keeps_within_the_places_that_can_be_written() {
        for n in [0.05, 0.001, 0.0001] {
            let most = float("%.65535g", n);
            assert_eq!(most, float("%.2000g", n));
            assert_eq!(most.parse(), Ok(n));
        }
    }

    #[test]
    fn a_width_of_nought_asks_for_nothing() {
        for format in ["%0s", "%-0s", "%0c", "%-0c"] {
            assert_eq!(written(format, Value::Text("a")), Ok("a".to_string()));
        }
        assert_eq!(written("%-0s", Value::Text("")), Ok(String::new()));
        for format in ["%05s", "%-05s", "%05c"] {
            assert!(parse_format(format).is_err(), "{format}");
        }
    }
}
