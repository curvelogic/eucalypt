//! A program that overflows the native stack, for the crash report's tests.

use std::path::Path;

/// A program that imports an EDN file of very deeply nested lists, which the
/// EDN reader follows by recursion. The file is written to `dir`.
///
/// That is itself a defect. If a test fails because this no longer crashes,
/// use another program that does.
pub fn stack_overflow_program(dir: &Path) -> String {
    let depth = 2_000_000;
    let data = dir.join("deep.edn");
    std::fs::write(&data, "[".repeat(depth) + &"]".repeat(depth)).unwrap();
    format!("{{ import: \"deep={}\" }}\nr: 1\n", data.display())
}
