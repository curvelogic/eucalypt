//! Format command handler for `eu fmt`

use crate::common::input;
use crate::common::pipe::ignore_broken_pipe;
use crate::driver::options::EucalyptOptions;
use crate::syntax::error::ParserError;
use crate::syntax::export::format::{format_source, FormatError, FormatterConfig};
use codespan_reporting::diagnostic::{Diagnostic, Label};
use codespan_reporting::files::SimpleFiles;
use codespan_reporting::term::emit;
use codespan_reporting::term::termcolor::{ColorChoice, StandardStream};
use std::fs;
use std::io::{self, IsTerminal, Write};
use std::path::Path;

/// The exit code for `--check` when a file is not formatted
const EXIT_WOULD_REFORMAT: i32 = 1;

/// The exit code when an input could not be formatted: it cannot be read, does
/// not parse or cannot be written back
const EXIT_ERROR: i32 = 2;

/// Run the format command. The exit code is the highest any input gives.
pub fn format(opt: &EucalyptOptions) -> Result<i32, String> {
    let config = FormatterConfig::new(
        opt.format_width(),
        opt.format_indent(),
        opt.format_reformat(),
    );

    if opt.explicit_inputs().is_empty() {
        return Ok(format_stdin(&config, opt));
    }

    Ok(opt
        .explicit_inputs()
        .iter()
        .map(|input| match input.locator().to_string().as_str() {
            "-" => format_stdin(&config, opt),
            path => format_file(path, &config, opt),
        })
        .max()
        .unwrap_or(0))
}

/// Format a single file
fn format_file(name: &str, config: &FormatterConfig, opt: &EucalyptOptions) -> i32 {
    let path = Path::new(name);
    if !path.exists() {
        return failure(&format!("File not found: {name}"));
    }
    let source = match input::read_file(path) {
        Ok(source) => source,
        Err(e) => {
            return failure(&format!(
                "Error formatting {name}: Failed to read file: {e}"
            ))
        }
    };
    let write_back = |formatted: &str| {
        fs::write(path, formatted).map_err(|e| format!("Failed to write file: {e}"))
    };
    format_text(name, &source, config, opt, write_back)
}

/// Format from stdin
fn format_stdin(config: &FormatterConfig, opt: &EucalyptOptions) -> i32 {
    // `--check` never writes, so `--write` beside it asks for nothing
    if opt.format_write() && !opt.format_check() {
        return failure(
            "Error formatting <stdin>: --write needs a file, as standard input cannot be written back",
        );
    }
    match input::read_stdin() {
        Ok(source) => format_text("<stdin>", &source, config, opt, |_| Ok(())),
        Err(e) => failure(&format!(
            "Error formatting <stdin>: Failed to read stdin: {e}"
        )),
    }
}

/// Format `source` and do with it what the options ask
fn format_text(
    name: &str,
    source: &str,
    config: &FormatterConfig,
    opt: &EucalyptOptions,
    write_back: impl FnOnce(&str) -> Result<(), String>,
) -> i32 {
    let formatted = match format_source(source, config) {
        Ok(formatted) => formatted,
        Err(e) => {
            report(name, source, e);
            return EXIT_ERROR;
        }
    };

    if opt.format_check() {
        if formatted != source {
            eprintln!("Would reformat: {name}");
            return EXIT_WOULD_REFORMAT;
        }
        return 0;
    }

    let done = if !opt.format_write() {
        write_stdout(&formatted)
    } else if formatted != source {
        write_back(&formatted).map(|()| eprintln!("Formatted: {name}"))
    } else {
        Ok(())
    };
    match done {
        Ok(()) => 0,
        Err(e) => failure(&format!("Error formatting {name}: {e}")),
    }
}

fn failure(message: &str) -> i32 {
    eprintln!("{message}");
    EXIT_ERROR
}

/// Print why `source` could not be formatted, with the place in it.
fn report(name: &str, source: &str, error: FormatError) {
    let mut files = SimpleFiles::new();
    let id = files.add(name.to_string(), source.to_string());
    let message = error.to_string();
    let diagnostic = match error {
        FormatError::Parse(errors) => ParserError::ParseErrors(id, errors).to_diagnostic(),
        FormatError::WouldChange { range } => Diagnostic::error()
            .with_message(message)
            .with_labels(vec![Label::primary(id, std::ops::Range::from(range))])
            .with_notes(vec!["this is a fault in eu fmt, not in the source".into()]),
        FormatError::Render(_) => Diagnostic::error().with_message(message),
    };
    emit_diagnostic(&files, &diagnostic);
}

/// Print a diagnostic to stderr, in colour only if that is a terminal.
pub(super) fn emit_diagnostic(files: &SimpleFiles<String, String>, diagnostic: &Diagnostic<usize>) {
    // Editors read this from a pipe
    let colour = if io::stderr().is_terminal() {
        ColorChoice::Auto
    } else {
        ColorChoice::Never
    };
    let writer = StandardStream::stderr(colour);
    let config = codespan_reporting::term::Config::default();
    if emit(&mut writer.lock(), &config, files, diagnostic).is_err() {
        eprintln!("{}", diagnostic.message);
    }
}

/// Write formatted source to stdout without panicking on a write failure.
///
/// A closed pipe (`eu fmt … | head`) is not a failure — the reader has what
/// it wanted — so it is treated as success; any other write failure is
/// reported.
fn write_stdout(formatted: &str) -> Result<(), String> {
    ignore_broken_pipe(io::stdout().write_all(formatted.as_bytes()))
        .map_err(|e| format!("Failed to write to stdout: {e}"))
}
