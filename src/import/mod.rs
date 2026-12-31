use codespan_reporting::files::SimpleFiles;

use crate::{common::sourcemap::SourceMap, core::expr::RcExpr};
use codespan_reporting::files::Files;

use self::error::SourceError;

pub mod csv;
pub mod edn;
pub mod error;
#[cfg(not(target_arch = "wasm32"))]
pub mod git;
pub mod jsonl;
mod nesting;
mod stand_ins;
#[cfg(not(target_arch = "wasm32"))]
pub mod stream;
pub mod text;
pub mod toml;
pub mod xml;
pub mod yaml;

/// Read a supported source format into core representation
pub fn read_to_core<'smap>(
    format: &str,
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
) -> Result<RcExpr, SourceError> {
    read_to_core_impl(format, files, source_map, file_id, false)
}

/// Read a supported source format into core representation in data-only mode.
///
/// In data-only mode all code-execution paths are suppressed: YAML `!eu` tags
/// produce plain string literals and timestamps are returned as strings rather
/// than `ZDT.PARSE` applications. This must be used when parsing untrusted
/// input such as shell command output.
pub fn read_to_core_data_only<'smap>(
    format: &str,
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
) -> Result<RcExpr, SourceError> {
    read_to_core_impl(format, files, source_map, file_id, true)
}

fn read_to_core_impl<'smap>(
    format: &str,
    files: &'smap mut SimpleFiles<String, String>,
    source_map: &'smap mut SourceMap,
    file_id: usize,
    data_only: bool,
) -> Result<RcExpr, SourceError> {
    match format {
        "yaml" | "json" => {
            let text = files.source(file_id)?.to_string();
            yaml::read_yaml(files, source_map, file_id, &text, data_only)
        }
        "jsonl" => {
            let text = files.source(file_id)?.to_string();
            jsonl::read_jsonl(files, source_map, file_id, &text, data_only)
        }
        "toml" => toml::read_toml(source_map, file_id, files.source(file_id)?, data_only),
        "text" => text::read_text(source_map, file_id, files.source(file_id)?),
        "csv" => csv::read_csv(source_map, file_id, files.source(file_id)?),
        "xml" => xml::read_xml(source_map, file_id, files.source(file_id)?, data_only),
        "edn" => edn::read_edn(source_map, file_id, files.source(file_id)?, data_only),
        _ => Err(SourceError::UnknownSourceFormat(
            format.to_string(),
            Some(file_id),
        )),
    }
}

/// Make the keys of a block that is a whole file names in scope, for what is
/// merged with it.
fn names_in_scope(contents: RcExpr) -> RcExpr {
    use crate::core::expr::{core, Expr};
    match &*contents.inner {
        Expr::Block(smid, entries) => {
            core::default_let(*smid, entries.clone().into_iter().collect())
        }
        Expr::Meta(smid, inner, metadata) => {
            core::meta(*smid, names_in_scope(inner.clone()), metadata.clone())
        }
        _ => contents,
    }
}

/// Returns true if the format is a streaming format.
#[cfg(not(target_arch = "wasm32"))]
pub fn is_stream_format(format: &str) -> bool {
    matches!(format, "jsonl-stream" | "csv-stream" | "text-stream")
}

/// Streaming imports are not supported on WASM.
#[cfg(target_arch = "wasm32")]
pub fn is_stream_format(_format: &str) -> bool {
    false
}

/// Create a streaming import by registering a producer and returning
/// a core expression that calls `PRODUCER_NEXT(handle)`.
///
/// The `path` must be a resolved filesystem path (or "-" for stdin
/// with text-stream).
#[cfg(not(target_arch = "wasm32"))]
pub fn create_stream_import(format: &str, path: &str) -> Result<RcExpr, SourceError> {
    use crate::core::expr::acore;
    use crate::eval::stg::stream::register_producer;

    let handle = match format {
        "jsonl-stream" => {
            let producer = stream::JsonlProducer::open(path).map_err(|e| {
                SourceError::InvalidSource(format!("cannot open for streaming: {e}"), None)
            })?;
            register_producer(Box::new(producer))
        }
        "csv-stream" => {
            let producer = stream::CsvProducer::open(path).map_err(|e| {
                SourceError::InvalidSource(format!("cannot open for streaming: {e}"), None)
            })?;
            register_producer(Box::new(producer))
        }
        "text-stream" => {
            let producer = stream::TextProducer::open(path).map_err(|e| {
                SourceError::InvalidSource(format!("cannot open for streaming: {e}"), None)
            })?;
            register_producer(Box::new(producer))
        }
        _ => return Err(SourceError::UnknownSourceFormat(format.to_string(), None)),
    };

    // Return: PRODUCER_NEXT(handle)
    Ok(acore::app(
        acore::bif("PRODUCER_NEXT"),
        vec![acore::num(handle as i64)],
    ))
}

/// Another stream of the rows of `rows`, which [`create_stream_import`] made,
/// from the first. `None` if they can be read only once.
pub fn stream_again(rows: &RcExpr) -> Option<RcExpr> {
    use crate::core::expr::{acore, Expr, Primitive};

    let Expr::App(_, _, args) = &*rows.inner else {
        return None;
    };
    let Expr::Literal(_, Primitive::Num(handle)) = &*args.first()?.inner else {
        return None;
    };
    let handle = u32::try_from(handle.as_u64()?).ok()?;
    let again = crate::eval::stg::stream::producer_again(handle)?;
    Some(acore::app(
        acore::bif("PRODUCER_NEXT"),
        vec![acore::num(i64::from(again))],
    ))
}

/// Convert a byte offset to a `ByteIndex`, saturating at `u32::MAX`
/// rather than failing, so that locating an error in a very large file
/// cannot itself abort.
pub fn saturating_byte_index(offset: usize) -> codespan::ByteIndex {
    codespan::ByteIndex(u32::try_from(offset).unwrap_or(u32::MAX))
}

#[cfg(test)]
mod tests {
    use super::*;
    use codespan_reporting::files::Error as FilesError;

    #[test]
    fn saturating_byte_index_saturates_beyond_u32() {
        assert_eq!(saturating_byte_index(7), codespan::ByteIndex(7));
        assert_eq!(
            saturating_byte_index(u32::MAX as usize),
            codespan::ByteIndex(u32::MAX)
        );
        // Only a 64-bit usize can hold an offset just past u32::MAX.
        #[cfg(target_pointer_width = "64")]
        assert_eq!(
            saturating_byte_index(u32::MAX as usize + 1),
            codespan::ByteIndex(u32::MAX)
        );
        assert_eq!(
            saturating_byte_index(usize::MAX),
            codespan::ByteIndex(u32::MAX)
        );
    }

    /// A file-list error belongs to no file: rendering it gives a
    /// diagnostic with no label rather than aborting.
    #[test]
    fn files_error_renders_without_a_file() {
        let err = SourceError::Files(FilesError::FileMissing);
        assert_eq!(err.file_id(), None);
        let diag = err.to_diagnostic(&SourceMap::new());
        assert!(diag.labels.is_empty());
    }
}
