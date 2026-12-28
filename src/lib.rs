#![allow(non_local_definitions)]
extern crate codespan;
extern crate codespan_reporting;
extern crate indexmap;
extern crate itertools;
extern crate pretty;
extern crate regex;
extern crate serde_json;
extern crate thiserror;
extern crate url;
#[macro_use]
extern crate lazy_static;

/// Print a line to standard error, giving up quietly if it cannot be written.
///
/// This takes the place of `std::eprintln!` throughout the crate. The
/// standard macro panics when the write fails, so `eu … 2>&1 | head -1`, or
/// a full disk behind `2>`, would end a run with a Rust backtrace and exit
/// 101 instead of its own exit code. There is nowhere left to report that
/// failure, so it is dropped.
#[macro_export]
macro_rules! eprintln {
    ($($arg:tt)*) => {{
        use ::std::io::Write as _;
        let _ = ::std::writeln!(::std::io::stderr(), $($arg)*);
    }};
}

pub mod common;
pub mod core;
pub mod driver;
pub mod eval;
pub mod export;
pub mod import;
pub mod syntax;

pub mod wasm_pipeline;

#[cfg(target_arch = "wasm32")]
pub mod wasm;
