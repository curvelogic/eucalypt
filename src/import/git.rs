//! Git import caching.
//!
//! On first access a repository is cloned bare to
//! `~/.eu/cache/git/<url-hash>/bare/`. Individual files are then extracted
//! with `git show <commit>:<path>` and written to
//! `~/.eu/cache/git/<url-hash>/<commit>/<path>`.
//!
//! Subsequent imports of the same (url, commit, path) triple are served
//! directly from the cache without any network access.

use std::path::{Component, Path, PathBuf};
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
            None,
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

/// Check the parts of a git import, which come from the importing file and
/// are handed to `git` and used as cache paths.
///
/// - `url` may not begin with `-`, which `git` would read as an option, nor
///   name the `ext` or `fd` transport, which run a command and read a
///   descriptor of the caller's. The user's git configuration may allow those,
///   but that is not consent for a URL from a file.
/// - `commit` may be any revision `git show` takes, a tag or branch included,
///   as long as it is not an option and names one cache directory, which is
///   its own: no `/` (`a/b` and `x` would share a file with `a` and `b/x`),
///   no `..`, and not the cached clone, `bare`.
/// - `path` must stay inside the repository, and so inside the cache.
fn check_git_import(url: &str, commit: &str, path: &str) -> Result<(), SourceError> {
    let invalid = |message: String| Err(SourceError::InvalidSource(message, None));

    if url.starts_with('-') {
        return invalid(format!("invalid git repository URL: {url:?}"));
    }
    // Both `ext::address` and `ext://address` start the helper. Its name is
    // that of a program, which some file systems find in any case.
    let transport = url.split(':').next().unwrap_or("");
    if url[transport.len()..].starts_with("::") || url[transport.len()..].starts_with("://") {
        for refused in ["ext", "fd"] {
            if transport.eq_ignore_ascii_case(refused) {
                return invalid(format!(
                    "invalid git repository URL: the {refused} transport is not allowed: {url:?}"
                ));
            }
        }
    }
    // Windows ignores dots and spaces at the end of a file name.
    let directory = commit.trim_end_matches(['.', ' ']);
    if directory.is_empty()
        || directory.eq_ignore_ascii_case("bare")
        || commit.starts_with('-')
        || commit.contains("..")
        || commit.contains(['/', '\\', ':'])
    {
        return invalid(format!("invalid git commit: {commit:?}"));
    }
    if path.contains("..") {
        return invalid(format!("git import path must not contain '..': {path:?}"));
    }
    // On Windows a path can also be absolute, or name a drive.
    if !Path::new(path)
        .components()
        .all(|c| matches!(c, Component::Normal(_) | Component::CurDir))
    {
        return invalid(format!(
            "git import path must be relative to the repository: {path:?}"
        ));
    }
    Ok(())
}

/// Ensure the git import is cached and return the path to the local file.
///
/// 1. Validates `url`, `commit` and `path` (see [`check_git_import`]).
/// 2. Clones the repository bare if not already present.
/// 3. Extracts the requested file with `git show <commit>:<path>`.
/// 4. Writes the extracted content to the cache and returns the path.
///
/// If the file is already cached, returns immediately without any git
/// or network operations.
pub fn resolve_git_import(url: &str, commit: &str, path: &str) -> Result<PathBuf, SourceError> {
    let path = path.trim_start_matches('/');
    check_git_import(url, commit, path)?;

    let target_file = cached_file_path(url, commit, path)?;

    // Fast path: already cached.
    if target_file.exists() {
        return Ok(target_file);
    }

    let bare_dir = git_cache_base()?.join(url_hash(url)).join("bare");

    // Clone the bare repository if needed.
    if !bare_dir.exists() {
        std::fs::create_dir_all(&bare_dir).map_err(|e| {
            SourceError::InvalidSource(format!("cannot create git cache directory: {e}"), None)
        })?;

        let output = Command::new("git")
            // The URL's own transport is checked above, but the user's
            // configuration may rewrite the URL to one of these.
            .args(["-c", "protocol.ext.allow=never"])
            .args(["-c", "protocol.fd.allow=never"])
            // Give up on an HTTP server that sends nothing for a minute.
            .args(["-c", "http.lowSpeedLimit=1"])
            .args(["-c", "http.lowSpeedTime=60"])
            .args(["clone", "--bare", "--", url, "."])
            .current_dir(&bare_dir)
            .output()
            .map_err(|e| {
                SourceError::InvalidSource(format!("failed to run git clone for {url}: {e}"), None)
            })?;

        if !output.status.success() {
            // Remove the incomplete bare directory so a retry can start fresh.
            std::fs::remove_dir_all(&bare_dir).ok();
            return Err(SourceError::InvalidSource(
                format!(
                    "git clone failed for {url}: {}",
                    String::from_utf8_lossy(&output.stderr).trim()
                ),
                None,
            ));
        }
    }

    // Extract the file content from the specified commit.
    let ref_arg = format!("{commit}:{path}");
    let output = Command::new("git")
        .args(["show", &ref_arg])
        .current_dir(&bare_dir)
        .output()
        .map_err(|e| SourceError::InvalidSource(format!("failed to run git show: {e}"), None))?;

    if !output.status.success() {
        return Err(SourceError::InvalidSource(
            format!(
                "path {path:?} not found in {url} at commit {commit}: {}",
                String::from_utf8_lossy(&output.stderr).trim()
            ),
            None,
        ));
    }

    // Write the extracted content to the cache.
    if let Some(parent) = target_file.parent() {
        std::fs::create_dir_all(parent).map_err(|e| {
            SourceError::InvalidSource(
                format!("cannot create cache directory for {path}: {e}"),
                None,
            )
        })?;
    }

    std::fs::write(&target_file, &output.stdout).map_err(|e| {
        SourceError::InvalidSource(format!("cannot write cached file for {path}: {e}"), None)
    })?;

    Ok(target_file)
}

#[cfg(test)]
mod tests {
    use super::*;

    const URL: &str = "https://example.com/lib";
    const SHA: &str = "0140232cf882a922bdd67b520ed56f0cddbd0637";

    #[test]
    fn shas_tags_and_branches_are_accepted() {
        for commit in [
            SHA, "abc123", "main", "v1.0", "20241225", "HEAD~1", "bareback",
        ] {
            check_git_import(URL, commit, "lib/helpers.eu").unwrap();
        }
        check_git_import("git@example.com:lib.git", SHA, "./helpers.eu").unwrap();
    }

    #[test]
    fn a_commit_that_is_an_option_or_leaves_its_cache_directory_is_refused() {
        for commit in [
            "",
            ".",
            "--output=x",
            "bare",
            "Bare",
            "bare.",
            "bare/refs",
            "release/1.0",
            "./bare",
            "../abcdef",
            "x/../bare",
            "/tmp",
            "..\\x",
            "x\\y",
            "C:x",
            "abcdef:x",
        ] {
            let err = check_git_import(URL, commit, "a.eu").unwrap_err();
            assert!(err.to_string().contains("git commit"), "{commit:?}: {err}");
        }
    }

    #[test]
    fn a_url_that_is_an_option_or_runs_a_command_is_refused() {
        for url in [
            "-u",
            "--upload-pack=true",
            "ext::sh -c true",
            "EXT::sh -c true",
            "ext://sh",
            "fd::17",
        ] {
            assert!(check_git_import(url, SHA, "a.eu").is_err(), "{url}");
        }
        for url in ["ext:lib.git", "https://example.com/ext::lib", "next::x"] {
            check_git_import(url, SHA, "a.eu").unwrap();
        }
    }

    #[test]
    fn a_path_outside_the_repository_is_refused() {
        for path in ["../a.eu", "lib/../../a.eu", "/etc/passwd"] {
            assert!(check_git_import(URL, SHA, path).is_err(), "{path}");
        }
        #[cfg(windows)]
        for path in ["C:/a.eu", "C:a.eu", "\\a.eu"] {
            assert!(check_git_import(URL, SHA, path).is_err(), "{path}");
        }
    }
}
