//! Git import caching.
//!
//! On first access a repository is cloned bare to
//! `~/.eu/cache/git/<url-hash>/bare/`. Individual files are then extracted
//! with `git show <commit>:<path>` and written to
//! `~/.eu/cache/git/<url-hash>/<commit>/<path>`.
//!
//! Subsequent imports of the same (url, commit, path) triple are served
//! directly from the cache without any network access.

use std::path::PathBuf;
use std::process::Command;

use super::error::SourceError;

/// Compute a stable hex directory name from a URL string using FNV-1a.
///
/// `DefaultHasher` is deliberately avoided: its implementation is not
/// guaranteed to be stable across Rust versions, which would silently
/// orphan existing cache entries. FNV-1a is simple, dependency-free, and
/// produces the same output on every platform and Rust version.
fn url_hash(url: &str) -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for byte in url.as_bytes() {
        hash ^= *byte as u64;
        hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
    }
    format!("{hash:016x}")
}

/// Return the base cache directory: `<home>/.eu/cache/`.
///
/// `<home>` is `dirs::home_dir()` by default. If the `EU_CACHE_HOME`
/// environment variable is set, it is used instead — this exists so tests
/// (and anyone else who needs an isolated cache) can redirect the cache
/// location portably.
///
/// A plain `HOME` override is not portable for this purpose: on Windows,
/// `dirs::home_dir()` resolves via the OS profile API rather than the
/// `HOME` environment variable, so setting `HOME` alone has no effect
/// there and the cache would silently fall back to the real user profile
/// directory.
pub(crate) fn cache_base() -> Result<PathBuf, SourceError> {
    if let Some(override_home) = std::env::var_os("EU_CACHE_HOME") {
        return Ok(PathBuf::from(override_home).join(".eu").join("cache"));
    }

    let home = dirs::home_dir().ok_or_else(|| {
        SourceError::InvalidSource(
            "cannot determine home directory for the cache".to_string(),
            0,
        )
    })?;
    Ok(home.join(".eu").join("cache"))
}

/// Return the directory of the git cache: `<home>/.eu/cache/git/`.
fn git_cache_base() -> Result<PathBuf, SourceError> {
    Ok(cache_base()?.join("git"))
}

/// Return the expected on-disk path for a cached git file.
///
/// This function is pure — it does not touch the filesystem or network.
/// Use it to compute the cache path when the file is known to exist already
/// (e.g. in `find_source_dir`).
pub fn cached_file_path(url: &str, commit: &str, path: &str) -> Result<PathBuf, SourceError> {
    Ok(git_cache_base()?
        .join(url_hash(url))
        .join(commit)
        .join(path))
}

/// Whether [`resolve_git_import`] would find what it needs in the cache,
/// without fetching the repository.
pub fn is_fetched(url: &str, commit: &str, path: &str) -> bool {
    let repository = git_cache_base().map(|base| base.join(url_hash(url)).join("bare"));
    let file = cached_file_path(url, commit, path.trim_start_matches('/'));
    [repository, file].into_iter().flatten().any(|p| p.exists())
}

/// Ensure the git import is cached and return the path to the local file.
///
/// 1. Validates `commit` and `path` to prevent directory traversal.
/// 2. Clones the repository bare if not already present.
/// 3. Extracts the requested file with `git show <commit>:<path>`.
/// 4. Writes the extracted content to the cache and returns the path.
///
/// If the file is already cached, returns immediately without any git
/// or network operations.
pub fn resolve_git_import(url: &str, commit: &str, path: &str) -> Result<PathBuf, SourceError> {
    // Reject commits that look like path traversal attempts.
    if commit.contains("..") || commit.contains('/') || commit.contains('\\') {
        return Err(SourceError::InvalidSource(
            format!("invalid git commit reference: {commit:?}"),
            0,
        ));
    }

    // Strip a leading `/` from the path and reject traversal sequences.
    let path = path.trim_start_matches('/');
    if path.contains("..") {
        return Err(SourceError::InvalidSource(
            format!("git import path must not contain '..': {path:?}"),
            0,
        ));
    }

    let target_file = cached_file_path(url, commit, path)?;

    // Fast path: already cached.
    if target_file.exists() {
        return Ok(target_file);
    }

    let bare_dir = git_cache_base()?.join(url_hash(url)).join("bare");

    // Clone the bare repository if needed.
    if !bare_dir.exists() {
        std::fs::create_dir_all(&bare_dir).map_err(|e| {
            SourceError::InvalidSource(format!("cannot create git cache directory: {e}"), 0)
        })?;

        let output = Command::new("git")
            .args(["clone", "--bare", url, "."])
            .current_dir(&bare_dir)
            .output()
            .map_err(|e| {
                SourceError::InvalidSource(format!("failed to run git clone for {url}: {e}"), 0)
            })?;

        if !output.status.success() {
            // Remove the incomplete bare directory so a retry can start fresh.
            std::fs::remove_dir_all(&bare_dir).ok();
            return Err(SourceError::InvalidSource(
                format!(
                    "git clone failed for {url}: {}",
                    String::from_utf8_lossy(&output.stderr).trim()
                ),
                0,
            ));
        }
    }

    // Extract the file content from the specified commit.
    let ref_arg = format!("{commit}:{path}");
    let output = Command::new("git")
        .args(["show", &ref_arg])
        .current_dir(&bare_dir)
        .output()
        .map_err(|e| SourceError::InvalidSource(format!("failed to run git show: {e}"), 0))?;

    if !output.status.success() {
        return Err(SourceError::InvalidSource(
            format!(
                "path {path:?} not found in {url} at commit {commit}: {}",
                String::from_utf8_lossy(&output.stderr).trim()
            ),
            0,
        ));
    }

    // Write the extracted content to the cache.
    if let Some(parent) = target_file.parent() {
        std::fs::create_dir_all(parent).map_err(|e| {
            SourceError::InvalidSource(format!("cannot create cache directory for {path}: {e}"), 0)
        })?;
    }

    std::fs::write(&target_file, &output.stdout).map_err(|e| {
        SourceError::InvalidSource(format!("cannot write cached file for {path}: {e}"), 0)
    })?;

    Ok(target_file)
}
