//! Streaming import producers for JSONL, CSV, and text formats.
//!
//! Each producer wraps a file reader and yields one STG value per
//! call to `next()`, enabling lazy line-by-line processing of large
//! files.

use std::fs::File;
use std::io::{BufRead, BufReader};
use std::rc::Rc;

use crate::common::input::{skip_byte_order_mark, LimitedLines};
use crate::common::sourcemap::Smid;
use crate::eval::error::ExecutionError;
use crate::eval::stg::json_to_stg::json_to_stg;
use crate::eval::stg::stream::LazyProducer;
use crate::eval::stg::syntax::dsl;
use crate::eval::stg::syntax::StgSyn;

/// Streams JSON Lines (JSONL) files, yielding one parsed JSON value
/// per line.
pub struct JsonlProducer {
    reader: BufReader<LimitedLines<File>>,
    line_buf: String,
}

impl JsonlProducer {
    /// Create a new JSONL producer from a file path.
    pub fn open(path: &str) -> std::io::Result<Self> {
        let mut reader = BufReader::new(LimitedLines::new(File::open(path)?));
        skip_byte_order_mark(&mut reader)?;
        Ok(JsonlProducer {
            reader,
            line_buf: String::new(),
        })
    }
}

impl LazyProducer for JsonlProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        loop {
            self.line_buf.clear();
            match self.reader.read_line(&mut self.line_buf) {
                Ok(0) => return None, // EOF
                Ok(_) => {
                    let trimmed = self.line_buf.trim();
                    if trimmed.is_empty() {
                        continue; // skip blank lines
                    }
                    return Some(
                        serde_json::from_str(trimmed)
                            .map(|v: serde_json::Value| json_to_stg(&v))
                            .map_err(|e| {
                                ExecutionError::Panic(
                                    Smid::default(),
                                    format!("malformed JSON in stream: {e}"),
                                )
                            }),
                    );
                }
                Err(e) => return Some(Err(ExecutionError::Io(e))),
            }
        }
    }

    /// Impure: owns an open file descriptor whose offset is shared with
    /// any forked child, so the JSONL stream must never be advanced inside a
    /// process-parallelism worker.
    fn is_pure(&self) -> bool {
        false
    }
}

/// Streams CSV files, yielding one block per row with column-name keys.
pub struct CsvProducer {
    reader: csv::Reader<LimitedLines<File>>,
    headers: csv::StringRecord,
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
        Ok(CsvProducer { reader, headers })
    }
}

impl LazyProducer for CsvProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        let record = match self.reader.records().next() {
            Some(Ok(rec)) => rec,
            Some(Err(e)) => {
                return Some(Err(ExecutionError::Panic(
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
}

/// Streams text files line by line, yielding one string per line.
pub struct TextProducer {
    reader: BufReader<LimitedLines<Box<dyn std::io::Read>>>,
    line_buf: String,
}

impl TextProducer {
    /// Create a text producer from a file path, or stdin if path is "-".
    pub fn open(path: &str) -> std::io::Result<Self> {
        let input: Box<dyn std::io::Read> = if path == "-" {
            Box::new(std::io::stdin())
        } else {
            Box::new(File::open(path)?)
        };
        let mut reader = BufReader::new(LimitedLines::new(input));
        skip_byte_order_mark(&mut reader)?;
        Ok(TextProducer {
            reader,
            line_buf: String::new(),
        })
    }
}

impl LazyProducer for TextProducer {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        self.line_buf.clear();
        match self.reader.read_line(&mut self.line_buf) {
            Ok(0) => None, // EOF
            Ok(_) => {
                // Strip trailing newline
                let line = self.line_buf.trim_end_matches('\n').trim_end_matches('\r');
                Some(Ok(dsl::box_str(line)))
            }
            Err(e) => Some(Err(ExecutionError::Io(e))),
        }
    }

    /// Impure: owns an open file descriptor whose offset is shared with
    /// any forked child, so the text stream must never be advanced inside a
    /// process-parallelism worker.
    fn is_pure(&self) -> bool {
        false
    }
}
