//! Integers written as text, in source or in imported data, that a number
//! cannot hold exactly.

/// Whether `text` is a decimal integer that fits neither a signed nor an
/// unsigned 64-bit integer. `serde_json` reads one as a rounded float.
pub fn is_oversized_integer(text: &str) -> bool {
    let digits = text.strip_prefix('-').unwrap_or(text);
    !digits.is_empty()
        && digits.bytes().all(|b| b.is_ascii_digit())
        && text.parse::<i64>().is_err()
        && text.parse::<u64>().is_err()
}

/// The first number in `json`, which must be valid JSON, that is an
/// oversized integer.
pub fn oversized_integer_in_json(json: &str) -> Option<&str> {
    let mut rest = json;
    loop {
        let start = rest.find(|c: char| c == '"' || c == '-' || c.is_ascii_digit())?;
        rest = &rest[start..];
        let end = if let Some(string) = rest.strip_prefix('"') {
            let mut escaped = false;
            let close = string.find(|c| {
                let closes = c == '"' && !escaped;
                escaped = c == '\\' && !escaped;
                closes
            })?;
            close + 2
        } else {
            rest.find(|c: char| !matches!(c, '0'..='9' | '-' | '+' | '.' | 'e' | 'E'))
                .unwrap_or(rest.len())
        };
        if is_oversized_integer(&rest[..end]) {
            return Some(&rest[..end]);
        }
        rest = &rest[end..];
    }
}

/// The error for an oversized integer.
pub fn integer_too_large_message(text: &str) -> String {
    format!(
        "integer {text} does not fit in 64 bits\n  \
         help: write it with a decimal point, as in 100000000000000000000.0, if a \
         rounded value will do, or as a string to keep every digit"
    )
}

/// The text of a finite float, which reads back as one: a whole float keeps
/// its decimal point.
pub fn float_text(f: f64) -> String {
    let text = f.to_string();
    match text.contains('.') {
        true => text,
        false => text + ".0",
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn oversized_integers_are_recognised() {
        for text in ["18446744073709551616", "-9223372036854775809"] {
            assert!(is_oversized_integer(text), "{text}");
        }
        for text in [
            "18446744073709551615",
            "-9223372036854775808",
            "-0",
            "99999999999999999999.0",
            "1e30",
            "",
            "-",
        ] {
            assert!(!is_oversized_integer(text), "{text}");
        }
    }

    #[test]
    fn a_whole_float_stays_one() {
        assert_eq!(float_text(1e20), "100000000000000000000.0");
        assert_eq!(float_text(-1e20), "-100000000000000000000.0");
        assert_eq!(float_text(2.0), "2.0");
        assert_eq!(float_text(-0.0), "-0.0");
        assert_eq!(float_text(1e-7), "0.0000001");
        assert_eq!(float_text(2.5), "2.5");
    }

    #[test]
    fn json_text_is_searched_outside_strings() {
        let big = "99999999999999999999";
        let found = |json: &str| oversized_integer_in_json(json).map(str::to_string);
        assert_eq!(found(&format!(r#"{{"a": [1, {big}]}}"#)), Some(big.into()));
        assert_eq!(found(&format!(r#"["\"\\", {big}]"#)), Some(big.into()));
        assert_eq!(found(&format!(r#"["{big}", "\" {big}", 1.5e3, 2]"#)), None);
        assert_eq!(found(&format!("[{big}.0, {big}e1]")), None);
    }
}
