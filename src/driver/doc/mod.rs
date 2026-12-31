//! `eu doc` — documentation and schema extraction from eucalypt source files.
//!
//! Parses each file, and extracts documentation, type annotations, deprecation
//! notices and visibility from the backtick metadata in its syntax tree. No
//! later stage of the compiler runs.
//!
//! Outputs:
//! - Markdown documentation (`--format md`, default)
//! - JSON Schema (`--format json`)
//! - Coverage report, and a check of the signatures in doc strings (`--check`)

mod extract;
mod names;
mod prelude;
mod render;
mod signature;

use std::io::Write;
use std::path::Path;

use crate::common::input;
use crate::driver::error::EucalyptError;
use crate::driver::format::emit_diagnostic;
use crate::driver::options::{DocFormat, EucalyptOptions};
use crate::driver::resources::Resources;
use crate::syntax::error::ParserError;
use crate::syntax::rowan::ast::Unit;
use crate::syntax::rowan::parse_unit;
use codespan_reporting::files::SimpleFiles;

// Re-export the public API so external callers (eu.rs, driver/mod.rs)
// can continue using `doc::DocEntry`, `doc::render_markdown`, etc.
pub(crate) use extract::extract_visibility;
pub use extract::{
    extract_doc_entries, DeprecationInfo, DocEntry, DocKind, DocVisibility, OperatorInfo,
    OperatorPosition,
};
pub use render::{compute_coverage, render_json_schema, render_markdown, Coverage};

// ── Entry point ───────────────────────────────────────────────────────────────

/// Run `eu doc` — extract and render documentation from eucalypt source.
pub fn doc(opt: &EucalyptOptions) -> Result<i32, EucalyptError> {
    if opt.doc_prelude() {
        return doc_prelude(opt);
    }

    let inputs = opt.explicit_inputs();
    if inputs.is_empty() {
        eprintln!("eu doc: no files specified (use --prelude for the prelude reference)");
        return Ok(1);
    }

    let mut exit = 0;
    for input in inputs {
        use crate::syntax::input::Locator;
        let path_str = match input.locator() {
            Locator::Fs(p) => p.to_string_lossy().into_owned(),
            other => {
                eprintln!("eu doc: unsupported input locator {other:?}");
                exit = 1;
                continue;
            }
        };
        let e = doc_file(Path::new(&path_str), opt)?;
        if e != 0 {
            exit = e;
        }
    }
    Ok(exit)
}

/// Process a single file.
fn doc_file(path: &Path, opt: &EucalyptOptions) -> Result<i32, EucalyptError> {
    let source = input::read_file(path).map_err(|e| {
        EucalyptError::FileCouldNotBeRead(path.display().to_string(), Some(e.to_string()))
    })?;

    let Some(unit) = parse(&path.display().to_string(), &source) else {
        return Ok(1);
    };

    let title = path
        .file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("Documentation");

    let entries = extract_doc_entries(&unit);
    let unit_doc = extract::extract_unit_doc(&unit);
    render_and_output(&entries, title, unit_doc.as_deref(), opt)
}

/// Process the embedded prelude.
fn doc_prelude(opt: &EucalyptOptions) -> Result<i32, EucalyptError> {
    let source = Resources::default()
        .get("prelude")
        .cloned()
        .ok_or_else(|| EucalyptError::UnknownResource("prelude".to_string()))?;
    let Some(unit) = parse("prelude", &source) else {
        return Ok(1);
    };
    let entries = extract_doc_entries(&unit);
    let unit_doc = extract::extract_unit_doc(&unit);

    let Some(output_dir) = opt.doc_output_dir() else {
        let exit = render_and_output(&entries, "Prelude Reference", unit_doc.as_deref(), opt)?;
        if !opt.doc_coverage_check() {
            return Ok(exit);
        }
        let faults = match prelude::extract_pages(&unit) {
            Ok(pages) => prelude::layout_faults(&entries, &pages),
            Err(fault) => vec![fault],
        };
        return Ok(exit.max(report("prelude", &faults)));
    };

    let pages = match prelude::extract_pages(&unit) {
        Ok(pages) => pages,
        Err(fault) => return Ok(report("prelude", &[fault])),
    };
    let supplements = output_dir.join("supplements");
    let mut faults = prelude::layout_faults(&entries, &pages);
    faults.extend(prelude::unused_supplements(&pages, &supplements));
    if !faults.is_empty() {
        return Ok(report("prelude", &faults));
    }
    let mut files = prelude::render_pages(&entries, &pages, &supplements, unit_doc.as_deref());
    files.push(("names.json".to_string(), names::names_json(&unit)));
    if opt.doc_coverage_check() {
        let stale = prelude::stale_pages(&files, output_dir);
        let exit = report(&output_dir.display().to_string(), &stale);
        return Ok(exit.max(render_coverage(&entries, "Prelude Reference")?));
    }
    prelude::write_pages(&files, output_dir)?;
    Ok(0)
}

/// Print the faults found in `what`, and return the exit code they deserve.
fn report(what: &str, faults: &[String]) -> i32 {
    for fault in faults {
        eprintln!("eu doc: {what}: {fault}");
    }
    i32::from(!faults.is_empty())
}

/// Parse a file. If it doesn't parse, say why and return nothing: what could
/// be read of it would pass for the whole.
fn parse(name: &str, source: &str) -> Option<Unit> {
    let parsed = parse_unit(source);
    if parsed.errors().is_empty() {
        return Some(parsed.tree());
    }
    let mut files = SimpleFiles::new();
    let id = files.add(name.to_string(), source.to_string());
    let error = ParserError::ParseErrors(id, parsed.errors().clone());
    emit_diagnostic(&files, &error.to_diagnostic());
    None
}

/// Render and output documentation in the requested format.
fn render_and_output(
    entries: &[DocEntry],
    title: &str,
    unit_doc: Option<&str>,
    opt: &EucalyptOptions,
) -> Result<i32, EucalyptError> {
    if opt.doc_coverage_check() {
        return render_coverage(entries, title);
    }

    let output = match opt.doc_format() {
        DocFormat::Markdown => render_markdown(entries, title, unit_doc),
        DocFormat::Json => render_json_schema(entries, title),
    };

    writeln!(std::io::stdout(), "{output}")?;
    Ok(0)
}

/// Print a coverage report. Coverage itself is only reported; the exit code
/// is 1 if the signature in a doc string disagrees with its definition.
fn render_coverage(entries: &[DocEntry], title: &str) -> Result<i32, EucalyptError> {
    let cov = compute_coverage(entries);
    let pct = if cov.total == 0 {
        100.0
    } else {
        cov.documented as f64 / cov.total as f64 * 100.0
    };

    let mut out = std::io::stdout().lock();
    writeln!(out, "# Documentation coverage: {title}")?;
    writeln!(out)?;
    writeln!(
        out,
        "{}/{} public bindings documented ({:.0}%)",
        cov.documented, cov.total, pct
    )?;

    if !cov.mismatches.is_empty() {
        writeln!(out)?;
        writeln!(out, "Signatures that differ from the definition:")?;
        for fault in &cov.mismatches {
            writeln!(out, "  - {fault}")?;
        }
    }

    if !cov.undocumented_names.is_empty() {
        writeln!(out)?;
        writeln!(out, "Undocumented:")?;
        for name in &cov.undocumented_names {
            writeln!(out, "  - {name}")?;
        }
    }

    Ok(i32::from(!cov.mismatches.is_empty()))
}
