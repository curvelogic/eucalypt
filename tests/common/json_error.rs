//! Reading `eu --error-format json` output, for the diagnostics tests.

/// The last JSON diagnostic of level `error` in the first of `streams` that
/// has one.
///
/// `eu --error-format json` writes one JSON object per line, type warnings
/// first and the error last, and a program may write lines of its own to
/// stderr. A run that only warns has no error, so it cannot stand in for the
/// error a test is there to check.
pub fn last_json_error(streams: &[&str]) -> Option<serde_json::Value> {
    streams.iter().find_map(|stream| {
        stream
            .lines()
            .rev()
            .filter_map(|line| serde_json::from_str::<serde_json::Value>(line.trim()).ok())
            .find(|v| v["level"] == "error")
    })
}
