//! Streaming import producers for JSONL, CSV, and text formats.
//!
//! Each producer wraps a file reader and yields one STG value per
//! call to `next()`, enabling lazy line-by-line processing of large
//! files.

use std::fs::File;
use std::rc::Rc;

use crate::common::input::{LimitedLines, TextLines};
use crate::common::integer::{integer_too_large_message, oversized_integer_in_json};
use crate::common::sourcemap::Smid;
use crate::eval::error::ExecutionError;
use crate::eval::stg::json_to_stg::json_to_stg;
use crate::eval::stg::stream::LazyProducer;
use crate::eval::stg::syntax::dsl;
use crate::eval::stg::syntax::StgSyn;

/// A second producer from `open`, if `path` names a file: standard input, a
/// pipe or a device gives its rows only once.
fn reopen<P: LazyProducer + 'static>(
    path: &str,
    open: impl Fn(&str) -> std::io::Result<P>,
) -> Option<Box<dyn LazyProducer>> {
    if !std::fs::metadata(path).is_ok_and(|m| m.is_file()) {
        return None;
    }
    Some(Box::new(open(path).ok()?))
}

/// Streams JSON Lines (JSONL) files, yielding one parsed JSON value
/// per line.
pub struct JsonlProducer {
    lines: TextLines<File>,
    path: String,
}

impl JsonlProducer {
    /// Create a new JSONL producer from a file path.
    pub fn open(path: &str) -> std::io::Result<Self> {
        Ok(JsonlProducer {
            lines: TextLines::new(File::open(path)?),
            path: path.to_string(),
        })
    }
}

impl LazyProducer for JsonlProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        loop {
            match self.lines.next_line() {
                Ok(None) => return None,
                Ok(Some(line)) => {
                    let trimmed = line.trim();
                    if trimmed.is_empty() {
                        continue; // skip blank lines
                    }
                    let malformed = |why: String| {
                        ExecutionError::MalformedText(
                            Smid::default(),
                            format!("malformed JSON in stream: {why}"),
                        )
                    };
                    let value: serde_json::Value = match serde_json::from_str(trimmed) {
                        Ok(value) => value,
                        Err(e) => return Some(Err(malformed(e.to_string()))),
                    };
                    // `value` holds such an integer already rounded.
                    if let Some(text) = oversized_integer_in_json(trimmed) {
                        return Some(Err(malformed(integer_too_large_message(text))));
                    }
                    return Some(Ok(json_to_stg(&value)));
                }
                Err(e) => return Some(Err(ExecutionError::from(e))),
            }
        }
    }

    /// Impure: owns an open file descriptor whose offset is shared with
    /// any forked child, so the JSONL stream must never be advanced inside a
    /// process-parallelism worker.
    fn is_pure(&self) -> bool {
        false
    }

    fn again(&self) -> Option<Box<dyn LazyProducer>> {
        reopen(&self.path, JsonlProducer::open)
    }
}

/// Streams CSV files, yielding one block per row with column-name keys.
pub struct CsvProducer {
    reader: csv::Reader<LimitedLines<File>>,
    headers: csv::StringRecord,
    path: String,
}

impl CsvProducer {
    /// Create a new CSV producer from a file path.
    pub fn open(path: &str) -> std::io::Result<Self> {
        let mut reader = csv::ReaderBuilder::new()
            .has_headers(true)
            .from_reader(LimitedLines::of_csv(File::open(path)?));
        let headers = reader
            .headers()
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))?
            .clone();
        Ok(CsvProducer {
            reader,
            headers,
            path: path.to_string(),
        })
    }
}

impl LazyProducer for CsvProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        let record = match self.reader.records().next() {
            Some(Ok(rec)) => rec,
            Some(Err(e)) => {
                return Some(Err(ExecutionError::MalformedText(
                    Smid::default(),
                    format!("CSV parse error in stream: {e}"),
                )));
            }
            None => return None,
        };

        // Build a JSON object from headers + values, then convert to STG
        let mut map = serde_json::Map::new();
        for (header, value) in self.headers.iter().zip(record.iter()) {
            map.insert(
                header.to_string(),
                serde_json::Value::String(value.to_string()),
            );
        }
        Some(Ok(json_to_stg(&serde_json::Value::Object(map))))
    }

    /// Impure: owns an open file descriptor whose offset is shared with
    /// any forked child, so the CSV stream must never be advanced inside a
    /// process-parallelism worker.
    fn is_pure(&self) -> bool {
        false
    }

    fn again(&self) -> Option<Box<dyn LazyProducer>> {
        reopen(&self.path, CsvProducer::open)
    }
}

/// Streams text files line by line, yielding one string per line.
pub struct TextProducer {
    lines: TextLines<Box<dyn std::io::Read>>,
    path: String,
}

impl TextProducer {
    /// Create a text producer from a file path, or stdin if path is "-".
    pub fn open(path: &str) -> std::io::Result<Self> {
        let input: Box<dyn std::io::Read> = if path == "-" {
            Box::new(std::io::stdin())
        } else {
            Box::new(File::open(path)?)
        };
        Ok(TextProducer {
            lines: TextLines::new(input),
            path: path.to_string(),
        })
    }
}

impl LazyProducer for TextProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        match self.lines.next_line() {
            Ok(line) => line.map(|line| Ok(dsl::box_str(line))),
            Err(e) => Some(Err(ExecutionError::from(e))),
        }
    }

    /// Impure: owns an open file descriptor whose offset is shared with
    /// any forked child, so the text stream must never be advanced inside a
    /// process-parallelism worker.
    fn is_pure(&self) -> bool {
        false
    }

    fn again(&self) -> Option<Box<dyn LazyProducer>> {
        if self.path == "-" {
            return None; // standard input, even if a file has that name
        }
        reopen(&self.path, TextProducer::open)
    }
}
