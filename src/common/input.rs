//! Reading input text, up to a limit.
//!
//! A device or pipe can supply text without end, and no heap limit covers
//! what is read here.
use std::fs::File;
use std::io::{self, BufRead, BufReader, Read};
use std::path::Path;
use std::sync::OnceLock;

/// The most text read from one input, or for one line of a stream.
const MAX_BYTES: u64 = 1 << 30;

/// The kind of error that means an input is past the limit.
pub const TOO_LONG: io::ErrorKind = io::ErrorKind::FileTooLarge;

fn too_long(what: &str) -> io::Error {
    io::Error::new(
        TOO_LONG,
        format!("{what} is longer than {} MiB", MAX_BYTES >> 20),
    )
}

/// Read all of the file at `path`.
pub fn read_file(path: &Path) -> io::Result<String> {
    let file = File::open(path)?;
    // A device or pipe gives no length, so what is read is counted as well.
    if file.metadata()?.len() > MAX_BYTES {
        return Err(too_long("it"));
    }
    read_text(file, MAX_BYTES)
}

/// Read all of standard input. It can be taken only once, so the text is kept:
/// the type checker loads a program's inputs again, and must see the same.
pub fn read_stdin() -> io::Result<String> {
    static TEXT: OnceLock<String> = OnceLock::new();
    if let Some(text) = TEXT.get() {
        return Ok(text.clone());
    }
    let text = read_text(io::stdin(), MAX_BYTES)?;
    Ok(TEXT.get_or_init(|| text).clone())
}

fn read_text(input: impl Read, limit: u64) -> io::Result<String> {
    let mut bytes = Vec::new();
    input.take(limit + 1).read_to_end(&mut bytes)?;
    if bytes.len() as u64 > limit {
        return Err(too_long("it"));
    }
    // Windows tools often begin a UTF-8 file with a byte-order mark. It says
    // how the text is encoded and is no part of it.
    if bytes.starts_with(BYTE_ORDER_MARK) {
        bytes.drain(..BYTE_ORDER_MARK.len());
    }
    String::from_utf8(bytes).map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))
}

/// A byte-order mark in UTF-8.
const BYTE_ORDER_MARK: &[u8] = "\u{feff}".as_bytes();

/// Take a byte-order mark off the front of `reader`, which has yet to be read.
pub fn skip_byte_order_mark<R: Read>(reader: &mut BufReader<R>) -> io::Result<()> {
    // A pipe may give fewer bytes at first than the mark has, in which case it
    // is left in place: a wait for more could last for ever.
    if reader.fill_buf()?.starts_with(BYTE_ORDER_MARK) {
        reader.consume(BYTE_ORDER_MARK.len());
    }
    Ok(())
}

/// A stream whose lines have a limit: a stream may go on for ever, but each
/// line is held whole. A newline inside a quoted CSV field ends a line here,
/// so a field that is never closed has no limit.
pub struct LimitedLines<R> {
    inner: R,
    /// The bytes that end a line
    ends: &'static [u8],
    limit: u64,
    /// The length so far of the line being read
    line: u64,
}

impl<R: Read> LimitedLines<R> {
    /// Lines that end in `\n`.
    pub fn new(inner: R) -> Self {
        Self::ending_in(b"\n", inner)
    }

    /// Lines that end in `\n`, `\r` or both, as the rows of a CSV file may.
    pub fn of_csv(inner: R) -> Self {
        Self::ending_in(b"\n\r", inner)
    }

    fn ending_in(ends: &'static [u8], inner: R) -> Self {
        LimitedLines {
            inner,
            ends,
            limit: MAX_BYTES,
            line: 0,
        }
    }
}

impl<R: Read> Read for LimitedLines<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        let n = self.inner.read(buf)?;
        self.line = match buf[..n].iter().rposition(|b| self.ends.contains(b)) {
            Some(end) => (n - end - 1) as u64,
            None => self.line + n as u64,
        };
        if self.line > self.limit {
            return Err(too_long("a line"));
        }
        Ok(n)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_input_without_end_is_not_read_for_ever() {
        let kind = |input: &[u8], limit| read_text(input, limit).map_err(|e| e.kind());
        let endless = read_text(io::repeat(b'a'), 100);
        assert_eq!(endless.unwrap_err().kind(), TOO_LONG);
        assert_eq!(kind(b"abcd", 3), Err(TOO_LONG));
        assert_eq!(kind(b"abcd", 4), Ok("abcd".to_string()));
        assert_eq!(kind(b"\xff", 4), Err(io::ErrorKind::InvalidData));
    }

    #[test]
    fn a_leading_byte_order_mark_is_dropped() {
        let read = |input: &str| read_text(input.as_bytes(), 100).unwrap();
        assert_eq!(read("\u{feff}a"), "a");
        assert_eq!(read("a\u{feff}"), "a\u{feff}");

        let stream = |input: &str| {
            let mut reader = BufReader::new(input.as_bytes());
            skip_byte_order_mark(&mut reader).unwrap();
            let mut text = String::new();
            reader.read_to_string(&mut text).unwrap();
            text
        };
        assert_eq!(stream("\u{feff}a"), "a");
        assert_eq!(stream("a"), "a");
        assert_eq!(stream(""), "");
    }

    #[test]
    fn a_line_without_end_is_not_read_for_ever() {
        fn read<R: Read>(mut lines: LimitedLines<R>) -> Result<usize, io::ErrorKind> {
            lines.limit = 10;
            let mut buf = [0; 7];
            let mut total = 0;
            loop {
                match lines.read(&mut buf) {
                    Ok(0) => return Ok(total),
                    Ok(n) => total += n,
                    Err(e) => return Err(e.kind()),
                }
            }
        }
        let (lines, rows) = ("0123456789\n".repeat(50), "0123456789\r".repeat(50));
        assert_eq!(read(LimitedLines::new(io::repeat(b'a'))), Err(TOO_LONG));
        assert_eq!(read(LimitedLines::new(lines.as_bytes())), Ok(550));
        assert_eq!(read(LimitedLines::new(rows.as_bytes())), Err(TOO_LONG));
        let last = &b"0\n0123456789a"[..];
        assert_eq!(read(LimitedLines::new(last)), Err(TOO_LONG));
        // Any of the ends that a CSV row may have starts a new line.
        assert_eq!(read(LimitedLines::of_csv(io::repeat(b'a'))), Err(TOO_LONG));
        assert_eq!(read(LimitedLines::of_csv(lines.as_bytes())), Ok(550));
        assert_eq!(read(LimitedLines::of_csv(rows.as_bytes())), Ok(550));
    }
}
