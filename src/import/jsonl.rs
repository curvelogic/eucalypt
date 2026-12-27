//! Import JSON Lines (JSONL) format where each line is a JSON value
use crate::common::sourcemap::SourceMap;
use crate::core::expr::*;
use crate::import::error::SourceError;
use crate::import::saturating_byte_index;
use crate::import::yaml::{read_yaml_part, MAX_ALIASED_VALUES};
use crate::syntax::span::HasSpan;
use codespan::Span;
use codespan_reporting::files::SimpleFiles;

/// Read JSONL (JSON Lines) into a core expression as a list of values
///
/// Each non-empty line is parsed as a JSON value. Empty lines and
/// whitespace-only lines are skipped.
///
/// A line is read by the YAML importer, so `data_only` means what it does
/// there. This must be set when parsing untrusted input.
pub fn read_jsonl<'smap>(
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
    text: &'smap str,
    data_only: bool,
) -> Result<RcExpr, SourceError> {
    let mut items = Vec::new();
    // The limit on what aliases stand for is for the file, not each line.
    let mut aliased = 0;

    for (line_num, line) in text.lines().enumerate() {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            continue;
        }

        let line_file_id = files.add(format!("jsonl:line:{}", line_num + 1), trimmed.to_string());
        match read_yaml_part(
            files,
            source_map,
            line_file_id,
            trimmed,
            data_only,
            &mut aliased,
        ) {
            Ok(expr) => items.push(expr),
            Err(e) => {
                // Where the error is in the file: `line` is a slice of `text`.
                let line_start = trimmed.as_ptr() as usize - text.as_ptr() as usize;
                let in_line = match e.file_id() {
                    // A position counts characters.
                    Some(id) if id == line_file_id => trimmed
                        .char_indices()
                        .nth(e.span().start().to_usize())
                        .map_or(trimmed.len(), |(i, _)| i),
                    _ => 0,
                };
                let at = saturating_byte_index(line_start + in_line);
                let mut message = format!("invalid JSON on line {}", line_num + 1);
                if let (SourceError::InvalidYaml(why, ..), true) = (e, aliased > MAX_ALIASED_VALUES)
                {
                    message = format!("{message}: {why}");
                }
                return Err(SourceError::InvalidJsonl(
                    message,
                    file_id,
                    Span::new(at, at),
                ));
            }
        }
    }

    Ok(acore::list(items))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core::expr::acore;
    use crate::core::expr::tests::smid_strip;
    use codespan_reporting::files::SimpleFiles;

    fn parse(text: &str) -> RcExpr {
        let mut sm = SourceMap::new();
        let mut files = SimpleFiles::new();
        let file_id = files.add("test.jsonl".to_string(), text.to_string());
        smid_strip(read_jsonl(&mut files, &mut sm, file_id, text, false).unwrap())
    }

    #[test]
    fn test_basic_jsonl() {
        let input = r#"{"name": "Alice"}
{"name": "Bob"}"#;
        let result = parse(input);
        let expected = acore::list(vec![
            acore::default_let(vec![("name".to_string(), acore::str("Alice"))]),
            acore::default_let(vec![("name".to_string(), acore::str("Bob"))]),
        ]);
        assert_eq!(result, expected);
    }

    #[test]
    fn test_empty_lines_skipped() {
        let input = r#"{"a": 1}

{"b": 2}"#;
        let result = parse(input);
        let expected = acore::list(vec![
            acore::default_let(vec![("a".to_string(), acore::num(1))]),
            acore::default_let(vec![("b".to_string(), acore::num(2))]),
        ]);
        assert_eq!(result, expected);
    }

    #[test]
    fn test_whitespace_lines_skipped() {
        let input = "1\n   \n2";
        let result = parse(input);
        let expected = acore::list(vec![acore::num(1), acore::num(2)]);
        assert_eq!(result, expected);
    }

    #[test]
    fn test_mixed_json_types() {
        let input = r#"{"obj": true}
[1, 2, 3]
"string"
42
null"#;
        let result = parse(input);
        let expected = acore::list(vec![
            acore::default_let(vec![("obj".to_string(), acore::bool_(true))]),
            acore::list(vec![acore::num(1), acore::num(2), acore::num(3)]),
            acore::str("string"),
            acore::num(42),
            acore::null(),
        ]);
        assert_eq!(result, expected);
    }

    #[test]
    fn test_single_line() {
        let input = r#"{"single": "value"}"#;
        let result = parse(input);
        let expected = acore::list(vec![acore::default_let(vec![(
            "single".to_string(),
            acore::str("value"),
        )])]);
        assert_eq!(result, expected);
    }

    #[test]
    fn test_trailing_newline() {
        let input = "1\n2\n";
        let result = parse(input);
        let expected = acore::list(vec![acore::num(1), acore::num(2)]);
        assert_eq!(result, expected);
    }

    /// The limit on what aliases stand for is for all the lines together.
    #[test]
    fn test_aliases_are_limited_across_lines() {
        let read = |lines: usize| {
            // The alias stands for 100,000 values.
            let text = format!("[&a [{}], *a]\n", "1, ".repeat(99_999)).repeat(lines);
            let mut sm = SourceMap::new();
            let mut files = SimpleFiles::new();
            let file_id = files.add("test.jsonl".to_string(), text.clone());
            read_jsonl(&mut files, &mut sm, file_id, &text, true).map(|_| ())
        };
        assert!(read(10).is_ok());
        let Err(SourceError::InvalidJsonl(message, ..)) = read(11) else {
            panic!("no error");
        };
        assert_eq!(
            message,
            "invalid JSON on line 11: aliases and merges stand for more than 1000000 values"
        );
    }

    /// Aliases nest what they name, however shallow the text is. Text read as
    /// data was once not limited, so a short line could overflow the stack.
    #[test]
    fn test_chained_aliases_are_limited_in_data() {
        let read = |depth: usize| {
            let steps = super::super::nesting::steps_of_aliases(depth);
            let line = format!("[{}]", steps.join(", "));
            let mut sm = SourceMap::new();
            let mut files = SimpleFiles::new();
            let file_id = files.add("test.jsonl".to_string(), line.clone());
            read_jsonl(&mut files, &mut sm, file_id, &line, true).map(|_| ())
        };
        // The outer list is a level too.
        assert!(read(super::super::nesting::LIMIT - 1).is_ok());
        assert!(matches!(
            read(super::super::nesting::LIMIT),
            Err(SourceError::InvalidJsonl(..))
        ));
    }
}
