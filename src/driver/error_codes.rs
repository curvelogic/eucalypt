//! `eu error <CODE>` — prints the catalogue entry for a stable error code.
//!
//! The catalogue is the page `docs/reference/error-codes.md` itself, built
//! into the binary. To add a code (see `ExecutionError::code` and its
//! siblings), add its section there.

use crate::common::pipe::ignore_broken_pipe;
use crate::driver::options::EucalyptOptions;
use regex::{Captures, Regex};
use std::io::Write;

const PAGE: &str = include_str!("../../docs/reference/error-codes.md");

/// Each code that `page` documents, with its section as text for a terminal.
/// A section begins with a `### ` heading that holds only the code.
fn catalogue(page: &str) -> Vec<(String, String)> {
    let comments = Regex::new(r"(?s)<!--.*?-->\n?").expect("valid regex");
    let page = page.replace("\r\n", "\n");
    let page = comments.replace_all(&page, "");
    let mut entries: Vec<(String, String)> = Vec::new();
    for line in page.lines() {
        let code = line
            .strip_prefix("### `")
            .and_then(|rest| rest.strip_suffix('`'));
        if let Some(code) = code {
            entries.push((code.to_string(), String::new()));
        } else if let Some((_, section)) = entries.last_mut() {
            section.push_str(line);
            section.push('\n');
        }
    }
    for (code, section) in &mut entries {
        *section = format!("{code}\n\n{}", plain_text(section));
    }
    entries
}

/// Markdown as plain text: code blocks are indented, and links and bold text
/// are reduced to their words. Code spans keep their backquotes.
fn plain_text(markdown: &str) -> String {
    // A code span comes first, so that nothing inside one is changed.
    let marks =
        Regex::new(r"(?P<code>`[^`]*`)|\[(?P<link>[^\]]*)\]\([^)]*\)|\*\*").expect("valid regex");
    let mut out = String::new();
    // Text and code blocks alternate, beginning with text.
    for (i, part) in split_fences(markdown).into_iter().enumerate() {
        if i % 2 == 0 {
            out.push_str(&marks.replace_all(&part, |c: &Captures| {
                let kept = c.name("code").or_else(|| c.name("link"));
                kept.map_or(String::new(), |m| m.as_str().to_string())
            }));
        } else {
            for line in part.lines() {
                if !line.is_empty() {
                    out.push_str("    ");
                    out.push_str(line);
                }
                out.push('\n');
            }
        }
    }
    out.trim().to_string()
}

/// Split at the lines that open and close code blocks, leaving those out.
fn split_fences(markdown: &str) -> Vec<String> {
    let mut parts = vec![String::new()];
    for line in markdown.lines() {
        if line.starts_with("```") {
            parts.push(String::new());
        } else if let Some(part) = parts.last_mut() {
            part.push_str(line);
            part.push('\n');
        }
    }
    parts
}

/// Run `eu error <CODE>`: print the catalogue entry for `opt.error_code()`,
/// whatever its case, to stdout and return exit code 0, or print an "unknown
/// error code" message and return a non-zero exit code.
pub fn run(opt: &EucalyptOptions) -> Result<i32, String> {
    let code = opt
        .error_code()
        .ok_or_else(|| "eu error: no error code given".to_string())?;

    let entries = catalogue(PAGE);
    match entries.iter().find(|(c, _)| c.eq_ignore_ascii_case(code)) {
        Some((_, entry)) => {
            // A closed pipe (`eu error E… | head`) is not a failure; any
            // other write failure is reported rather than panicking.
            ignore_broken_pipe(writeln!(std::io::stdout(), "{entry}"))
                .map(|()| 0)
                .map_err(|e| format!("eu error: failed to write to stdout: {e}"))
        }
        None => {
            let codes: Vec<&str> = entries.iter().map(|(c, _)| c.as_str()).collect();
            eprintln!("eu error: unknown error code '{code}'");
            eprintln!(
                "Most errors have no code. The codes are: {}",
                codes.join(", ")
            );
            Ok(1)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_section_is_printed_as_plain_text() {
        let page = "# Codes\n\nIntro.\n\n### `EU-A`\n\n**What:** a [long\nlink](x.md#y) \
                    and `[code](**)`.\n\n<!-- doctest\nhidden -->\n```eu,fails\na: **1\n\nb: 2\n```\n\n\
                    After.\n\n### `EU-B`\n\nSecond.\n\n<!--\nTo add a new code\n-->\n";
        let expected = [
            (
                "EU-A".to_string(),
                "EU-A\n\nWhat: a long\nlink and `[code](**)`.\n\n    a: **1\n\n    b: 2\n\nAfter."
                    .to_string(),
            ),
            ("EU-B".to_string(), "EU-B\n\nSecond.".to_string()),
        ];
        assert_eq!(catalogue(page), expected);
        assert_eq!(catalogue(&page.replace('\n', "\r\n")), expected);
    }

    /// The codes that diagnostics carry are those the page documents.
    #[test]
    fn every_code_has_a_section() {
        let assigned = Regex::new(r#""(EU-[A-Z]+-[A-Z]+)""#).expect("valid regex");
        let mut codes: Vec<&str> = assigned
            .captures_iter(include_str!("../eval/error.rs"))
            .filter_map(|c| c.get(1).map(|m| m.as_str()))
            .collect();
        codes.sort_unstable();
        codes.dedup();
        let entries = catalogue(PAGE);
        let mut documented: Vec<&str> = entries.iter().map(|(c, _)| c.as_str()).collect();
        documented.sort_unstable();
        assert_eq!(documented, codes);
        for (code, entry) in &entries {
            assert!(entry.contains("How to fix it:"), "{code}: {entry}");
        }
    }
}
