//! The file actions of the IO monad: `io.read-file`, `io.stat`, `io.ls`,
//! `io.walk` and `io.glob`.
//!
//! Each action gives its result as compiled data, which the io-run driver
//! ([`crate::driver::bytecode_io_run`]) puts on the heap. A list is given by a
//! [`LazyProducer`]: `io.walk` reads a directory only when the consumer gets
//! that far, so a large tree is never held in full.
//!
//! Paths are text. One built here is the path it was given, `/`, and the names
//! below it, on every platform. A name that is not UTF-8 is an error, because
//! text could not name that file again.

use std::collections::HashMap;
use std::fs::{self, File, Metadata, ReadDir};
use std::io::{ErrorKind, Read};
use std::path::{is_separator, Component, Path};
use std::rc::Rc;

use chrono::{DateTime, Utc};

use crate::common::sourcemap::Smid;
use crate::driver::io_common::{IoRunError, SpecField};
use crate::eval::error::ExecutionError;
use crate::eval::machine::interrupt::interrupted;
use crate::eval::stg::json_to_stg::block_to_stg;
use crate::eval::stg::stream::LazyProducer;
use crate::eval::stg::syntax::{dsl, StgSyn};

/// Which file action to perform.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FileOp {
    ReadFile,
    Stat,
    Ls,
    Walk,
    Glob,
}

/// A file action, ready to perform.
#[derive(Debug, Clone)]
pub struct FileAction {
    op: FileOp,
    /// The path, or the pattern of `io.glob`.
    path: String,
    call_site: Smid,
}

impl FileOp {
    fn of_name(name: &str) -> Option<Self> {
        Some(match name {
            "read-file" => FileOp::ReadFile,
            "stat" => FileOp::Stat,
            "ls" => FileOp::Ls,
            "walk" => FileOp::Walk,
            "glob" => FileOp::Glob,
            _ => return None,
        })
    }

    fn name(self) -> &'static str {
        match self {
            FileOp::ReadFile => "io.read-file",
            FileOp::Stat => "io.stat",
            FileOp::Ls => "io.ls",
            FileOp::Walk => "io.walk",
            FileOp::Glob => "io.glob",
        }
    }
}

/// The name of the file action in the evaluated fields of a spec block, such as
/// `io.walk`, if it is one.
pub fn file_action_name(fields: &HashMap<String, SpecField>) -> Option<&'static str> {
    match fields.get("file-op") {
        Some(SpecField::Text(op)) => FileOp::of_name(op).map(FileOp::name),
        _ => None,
    }
}

/// The file action in the evaluated fields of a spec block, or `None` if the
/// block is another kind of action. Only a file action has a `file-op` field.
pub fn file_action_from_fields(
    fields: &HashMap<String, SpecField>,
    call_site: Smid,
) -> Result<Option<FileAction>, IoRunError> {
    let Some(SpecField::Text(op)) = fields.get("file-op") else {
        return Ok(None);
    };
    let op = FileOp::of_name(op).ok_or_else(|| {
        IoRunError::from(ExecutionError::IoFile(
            call_site,
            format!("unknown file action '{op}'"),
        ))
    })?;
    match fields.get("path") {
        Some(SpecField::Text(path)) => Ok(Some(FileAction {
            op,
            path: path.clone(),
            call_site,
        })),
        Some(SpecField::List(_)) => Err(IoRunError::from(ExecutionError::IoSpecNotScalar(
            call_site,
            Box::new((
                op.name().to_string(),
                "'path'".to_string(),
                "a list".to_string(),
            )),
        ))),
        None => Err(IoRunError::from(ExecutionError::IoFile(
            call_site,
            format!("{}: no path given", op.name()),
        ))),
    }
}

impl FileAction {
    /// Whether the action's result is the list of what [`Self::perform`]
    /// gives, and not the one value in it.
    pub fn gives_list(&self) -> bool {
        !matches!(self.op, FileOp::ReadFile | FileOp::Stat)
    }

    /// Perform the action. A file of more than `size_limit` bytes is an error.
    pub fn perform(
        &self,
        size_limit: Option<usize>,
    ) -> Result<Box<dyn LazyProducer>, ExecutionError> {
        if self.path.is_empty() {
            return Err(self.error("the path is empty".to_string()));
        }
        let given = match self.op {
            FileOp::ReadFile => vec![self.read_file(size_limit)?],
            FileOp::Stat => {
                let metadata =
                    fs::symlink_metadata(&self.path).map_err(|e| self.unreadable(&self.path, e))?;
                vec![self.entry(&self.path, last_name(&self.path), &metadata)?]
            }
            FileOp::Ls => {
                let mut entries = Vec::new();
                for (path, name) in self.names_below(&self.path)? {
                    if let Some(metadata) = self.metadata_if_present(&path)? {
                        entries.push(self.entry(&path, &name, &metadata)?);
                    }
                }
                entries
            }
            FileOp::Walk => {
                let mut pending = self.names_below(&self.path)?;
                pending.reverse();
                return Ok(Box::new(Walk {
                    action: self.clone(),
                    pending,
                    unread: None,
                }));
            }
            FileOp::Glob => self.glob()?.into_iter().map(dsl::box_str).collect(),
        };
        Ok(Box::new(Given(given.into_iter())))
    }

    fn error(&self, why: String) -> ExecutionError {
        ExecutionError::IoFile(self.call_site, format!("{}: {why}", self.op.name()))
    }

    fn unreadable(&self, path: &str, e: std::io::Error) -> ExecutionError {
        let why = match e.kind() {
            ErrorKind::NotFound => "no such file or directory".to_string(),
            ErrorKind::NotADirectory => "not a directory".to_string(),
            ErrorKind::PermissionDenied => "permission denied".to_string(),
            _ => e.to_string(),
        };
        self.error(format!("cannot read '{path}': {why}"))
    }

    fn read_file(&self, size_limit: Option<usize>) -> Result<Rc<StgSyn>, ExecutionError> {
        let unreadable = |e| self.unreadable(&self.path, e);
        if fs::metadata(&self.path).map_err(unreadable)?.is_dir() {
            return Err(self.error(format!("'{}' is a directory", self.path)));
        }
        let most = size_limit.map_or(u64::MAX, |limit| (limit as u64).saturating_add(1));
        let mut bytes = Vec::new();
        File::open(&self.path)
            .and_then(|file| file.take(most).read_to_end(&mut bytes))
            .map_err(unreadable)?;
        if let Some(limit) = size_limit.filter(|limit| bytes.len() > *limit) {
            return Err(self.error(format!(
                "'{}' is over the heap limit of {} MiB \
                 (raise --heap-limit-mib, or use 0 for no limit)",
                self.path,
                limit >> 20
            )));
        }
        let mut text = String::from_utf8(bytes).map_err(|e| {
            self.error(format!(
                "'{}' is not UTF-8 text: byte {} is not valid",
                self.path,
                e.utf8_error().valid_up_to()
            ))
        })?;
        // A byte-order mark is no part of the text, as in an import.
        if text.starts_with('\u{feff}') {
            text.remove(0);
        }
        Ok(dsl::box_str(text))
    }

    /// The path and name of everything in a directory, in order of name.
    fn names_below(&self, directory: &str) -> Result<Vec<(String, String)>, ExecutionError> {
        let contents = fs::read_dir(directory).map_err(|e| self.unreadable(directory, e))?;
        self.names_in(directory, contents)
    }

    /// As [`Self::names_below`], but nothing if it is no longer a directory.
    fn names_if_directory(&self, directory: &str) -> Result<Vec<(String, String)>, ExecutionError> {
        match fs::read_dir(directory) {
            Ok(contents) => self.names_in(directory, contents),
            Err(e) if is_absent(&e) => Ok(Vec::new()),
            Err(e) => Err(self.unreadable(directory, e)),
        }
    }

    fn names_in(
        &self,
        directory: &str,
        contents: ReadDir,
    ) -> Result<Vec<(String, String)>, ExecutionError> {
        let mut names = Vec::new();
        for item in contents {
            let name = item
                .map_err(|e| self.unreadable(directory, e))?
                .file_name()
                .into_string()
                .map_err(|name| {
                    self.error(format!(
                        "the name '{}' in '{directory}' is not UTF-8 text",
                        name.to_string_lossy()
                    ))
                })?;
            names.push(name);
        }
        names.sort_unstable();
        Ok(names
            .into_iter()
            .map(|name| (joined(directory, &name), name))
            .collect())
    }

    /// The metadata of what has this path, or `None` if nothing has: it may
    /// have been deleted since a directory listed it. A symbolic link's is its
    /// own.
    fn metadata_if_present(&self, path: &str) -> Result<Option<Metadata>, ExecutionError> {
        match fs::symlink_metadata(path) {
            Ok(metadata) => Ok(Some(metadata)),
            Err(e) if is_absent(&e) => Ok(None),
            Err(e) => Err(self.unreadable(path, e)),
        }
    }

    /// Whether a path is a directory or, if links are to be followed, a symbolic
    /// link to one. Not being able to tell is an error.
    fn is_directory(&self, path: &str, follow: bool) -> Result<bool, ExecutionError> {
        let metadata = if follow {
            fs::metadata(path)
        } else {
            fs::symlink_metadata(path)
        };
        match metadata {
            Ok(metadata) => Ok(metadata.is_dir()),
            Err(e) if is_absent(&e) => Ok(false),
            Err(e) => Err(self.unreadable(path, e)),
        }
    }

    /// The block that describes a file.
    fn entry(
        &self,
        path: &str,
        name: &str,
        metadata: &Metadata,
    ) -> Result<Rc<StgSyn>, ExecutionError> {
        let file_type = metadata.file_type();
        let kind = if file_type.is_symlink() {
            "symlink"
        } else if file_type.is_dir() {
            "dir"
        } else if file_type.is_file() {
            "file"
        } else {
            "other"
        };
        let modified = metadata.modified().map_err(|e| self.unreadable(path, e))?;
        let modified = date_time(modified)
            .ok_or_else(|| self.error(format!("the time '{path}' was modified is out of range")))?;
        Ok(block_to_stg(vec![
            ("path", dsl::box_str(path)),
            ("name", dsl::box_str(name)),
            ("type", dsl::box_sym(kind)),
            ("size", dsl::box_num(metadata.len())),
            ("modified", dsl::box_zdt(modified.fixed_offset())),
        ]))
    }

    /// The paths that match the pattern, in order.
    fn glob(&self) -> Result<Vec<String>, ExecutionError> {
        let mut search = self.glob_search()?;
        while search.advance()? {}
        // Two `**` can reach a path in more than one way.
        search.paths.sort_unstable();
        search.paths.dedup();
        Ok(search.paths)
    }

    fn glob_search(&self) -> Result<GlobSearch<'_>, ExecutionError> {
        let (root, pattern) = split_root(&self.path);
        Ok(GlobSearch {
            action: self,
            steps: self.glob_steps(pattern)?,
            paths: Vec::new(),
            todo: vec![Found {
                path: root,
                steps_done: 0,
                by_any_depth: false,
            }],
        })
    }

    /// A pattern without its root, a step for each name in it.
    fn glob_steps(&self, pattern: &str) -> Result<Vec<GlobStep>, ExecutionError> {
        let mut steps = Vec::new();
        for name in pattern.split(is_separator).filter(|n| !n.is_empty()) {
            if name == "**" {
                // Two in a row would find each path twice.
                if !matches!(steps.last(), Some(GlobStep::AnyDepth)) {
                    steps.push(GlobStep::AnyDepth);
                }
                continue;
            }
            steps.push(self.glob_step(name)?);
        }
        if pattern.is_empty() || pattern.ends_with(is_separator) {
            steps.push(GlobStep::Directory);
        } else if matches!(steps.last(), Some(GlobStep::AnyDepth)) {
            steps.push(self.glob_step("*")?);
        }
        Ok(steps)
    }

    fn glob_step(&self, name: &str) -> Result<GlobStep, ExecutionError> {
        if !name.contains(['*', '?', '[']) {
            return Ok(GlobStep::Name(name.to_string()));
        }
        glob::Pattern::new(name)
            .map(GlobStep::Matching)
            .map_err(|e| self.error(format!("'{name}' is not a pattern: {}", e.msg)))
    }
}

/// One name of a pattern.
enum GlobStep {
    /// A name with no wildcard in it.
    Name(String),
    Matching(glob::Pattern),
    /// `**`: no directories, or any number of them, one in another.
    AnyDepth,
    /// Nothing more, but what is found must be a directory.
    Directory,
}

/// The search that `io.glob` makes.
struct GlobSearch<'a> {
    action: &'a FileAction,
    steps: Vec<GlobStep>,
    /// The paths that match the whole pattern.
    paths: Vec<String>,
    todo: Vec<Found>,
}

/// A path that matches the first steps of a pattern.
struct Found {
    /// The path, which is empty for the working directory.
    path: String,
    steps_done: usize,
    /// Whether `**` found the path. A symbolic link to a directory is followed
    /// where the pattern has a name or `*` for it, but not under `**`, which
    /// could go round for ever.
    by_any_depth: bool,
}

impl GlobSearch<'_> {
    /// Take one step from one path, or return `false` if the search is over.
    fn advance(&mut self) -> Result<bool, ExecutionError> {
        if interrupted() {
            return Err(ExecutionError::Interrupted);
        }
        let Some(found) = self.todo.pop() else {
            return Ok(false);
        };
        let Found {
            path: base,
            steps_done,
            by_any_depth,
        } = found;
        let Some(step) = self.steps.get(steps_done) else {
            if !base.is_empty() {
                self.paths.push(base);
            }
            return Ok(true);
        };
        let action = self.action;
        let directory = if base.is_empty() { "." } else { base.as_str() };
        if !action.is_directory(directory, !by_any_depth)? {
            return Ok(true);
        }
        let next = |path, by_any_depth| Found {
            path,
            steps_done: steps_done + 1,
            by_any_depth,
        };
        match step {
            GlobStep::Name(name) => {
                let path = joined(&base, name);
                if action.metadata_if_present(&path)?.is_some() {
                    self.todo.push(next(path, false));
                }
            }
            GlobStep::Directory => self.todo.push(next(base, by_any_depth)),
            GlobStep::Matching(pattern) => {
                for (_, name) in action.names_if_directory(directory)? {
                    if pattern.matches(&name) {
                        self.todo.push(next(joined(&base, &name), false));
                    }
                }
            }
            GlobStep::AnyDepth => {
                for (path, name) in action.names_if_directory(directory)? {
                    if action.is_directory(&path, false)? {
                        self.todo.push(Found {
                            path: joined(&base, &name),
                            steps_done,
                            by_any_depth: true,
                        });
                    }
                }
                self.todo.push(next(base, by_any_depth));
            }
        }
        Ok(true)
    }
}

/// Whether an error says that nothing has the path, as it does when part of
/// the path is a file or a symbolic link that loops.
fn is_absent(e: &std::io::Error) -> bool {
    #[cfg(unix)]
    const LINK_LOOP: i32 = libc::ELOOP;
    // ERROR_CANT_RESOLVE_FILENAME
    #[cfg(not(unix))]
    const LINK_LOOP: i32 = 1921;
    matches!(e.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory)
        || e.raw_os_error() == Some(LINK_LOOP)
}

/// A path's root, or nothing if it is relative, and the rest of the path. On
/// Windows the root may be a drive or a network share, as in `C:/`, and no
/// wildcard is looked for there.
fn split_root(path: &str) -> (String, &str) {
    let mut root = String::new();
    for component in Path::new(path).components() {
        match component {
            Component::Prefix(prefix) => root.push_str(&path[..prefix.as_os_str().len()]),
            Component::RootDir => {
                return (
                    format!("{root}/"),
                    path[root.len()..].trim_start_matches(is_separator),
                );
            }
            _ => break,
        }
    }
    let rest = &path[root.len()..];
    (root, rest)
}

/// The path of `name` in `directory`, which is empty for the working directory.
fn joined(directory: &str, name: &str) -> String {
    // On Windows `C:` is the working directory of that drive, and `C:/` its
    // root.
    let drive = cfg!(windows) && directory.ends_with(':');
    if directory.is_empty() || directory.ends_with(is_separator) || drive {
        format!("{directory}{name}")
    } else {
        format!("{directory}/{name}")
    }
}

/// The last name in a path, or the path itself if it has none, as `/` and `..`
/// have not.
fn last_name(path: &str) -> &str {
    Path::new(path)
        .file_name()
        .and_then(|name| name.to_str())
        .unwrap_or(path)
}

/// A file's time as a date-time, if the calendar reaches it.
fn date_time(time: std::time::SystemTime) -> Option<DateTime<Utc>> {
    let (seconds, nanos) = match time.duration_since(std::time::UNIX_EPOCH) {
        Ok(after) => (i64::try_from(after.as_secs()).ok()?, after.subsec_nanos()),
        Err(before) => {
            let before = before.duration();
            let seconds = -i64::try_from(before.as_secs()).ok()?;
            match before.subsec_nanos() {
                0 => (seconds, 0),
                nanos => (seconds - 1, 1_000_000_000 - nanos),
            }
        }
    };
    DateTime::from_timestamp(seconds, nanos)
}

/// A list that has already been read.
struct Given(std::vec::IntoIter<Rc<StgSyn>>);

impl LazyProducer for Given {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        self.0.next().map(Ok)
    }

    fn is_pure(&self) -> bool {
        true
    }
}

/// Everything below a directory, each directory before its contents. It is read
/// as it is asked for.
struct Walk {
    action: FileAction,
    /// What has been listed and not yet given, by path and name, next one last.
    pending: Vec<(String, String)>,
    /// The directory just given, whose contents come next.
    unread: Option<String>,
}

impl Walk {
    fn advance(&mut self) -> Result<Option<Rc<StgSyn>>, ExecutionError> {
        if let Some(directory) = self.unread.take() {
            // It may have been deleted, or replaced by a file or a link, since
            // it was given.
            if self.action.is_directory(&directory, false)? {
                let contents = self.action.names_if_directory(&directory)?;
                self.pending.extend(contents.into_iter().rev());
            }
        }
        while let Some((path, name)) = self.pending.pop() {
            let Some(metadata) = self.action.metadata_if_present(&path)? else {
                continue;
            };
            let entry = self.action.entry(&path, &name, &metadata)?;
            if metadata.is_dir() {
                self.unread = Some(path);
            }
            return Ok(Some(entry));
        }
        Ok(None)
    }
}

impl LazyProducer for Walk {
    fn next(&mut self) -> Option<Result<Rc<StgSyn>, ExecutionError>> {
        self.advance().transpose()
    }

    /// Pure: between steps it holds paths, not an open directory, so a forked
    /// child that advances its own copy takes nothing from the parent.
    fn is_pure(&self) -> bool {
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::{Duration, UNIX_EPOCH};

    fn action(op: FileOp, path: &str) -> FileAction {
        FileAction {
            op,
            path: path.to_string(),
            call_site: Smid::default(),
        }
    }

    fn message(result: Result<Box<dyn LazyProducer>, ExecutionError>) -> String {
        match result {
            Err(e) => e.to_string(),
            Ok(_) => panic!("expected an error"),
        }
    }

    #[test]
    fn a_file_over_the_limit_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("f");
        fs::write(&file, "x".repeat(100)).unwrap();
        let read = action(FileOp::ReadFile, file.to_str().unwrap());
        assert!(read.perform(Some(100)).is_ok());
        assert!(message(read.perform(Some(99))).contains("is over the heap limit"));
    }

    #[test]
    fn a_walk_reads_a_directory_only_when_it_gets_there() {
        let dir = tempfile::tempdir().unwrap();
        for name in ["a", "b"] {
            fs::create_dir(dir.path().join(name)).unwrap();
        }
        let root = dir.path().to_str().unwrap();
        let mut walk = action(FileOp::Walk, root).perform(None).unwrap();
        let mut next = || walk.next().map(|entry| format!("{:?}", entry.unwrap()));
        assert!(next().unwrap().contains("/a\""));
        // Made after the walk began, in a directory it has not read yet.
        fs::write(dir.path().join("b").join("late"), "").unwrap();
        assert!(next().unwrap().contains("/b\""));
        assert!(next().unwrap().contains("/b/late\""));
        assert!(next().is_none());
    }

    #[test]
    fn a_walk_passes_over_what_has_been_deleted() {
        let dir = tempfile::tempdir().unwrap();
        for name in ["a", "b", "c"] {
            fs::create_dir(dir.path().join(name)).unwrap();
        }
        let root = dir.path().to_str().unwrap();
        let mut walk = action(FileOp::Walk, root).perform(None).unwrap();
        assert!(walk.next().unwrap().is_ok());
        fs::remove_dir(dir.path().join("a")).unwrap();
        fs::remove_dir(dir.path().join("b")).unwrap();
        assert!(format!("{:?}", walk.next().unwrap().unwrap()).contains("/c\""));
        assert!(walk.next().is_none());
    }

    #[test]
    fn a_walk_does_not_read_what_replaced_a_directory() {
        let dir = tempfile::tempdir().unwrap();
        let elsewhere = tempfile::tempdir().unwrap();
        fs::write(elsewhere.path().join("other"), "").unwrap();
        for name in ["a", "b", "c"] {
            fs::create_dir(dir.path().join(name)).unwrap();
        }
        let root = dir.path().to_str().unwrap();
        let mut walk = action(FileOp::Walk, root).perform(None).unwrap();
        let mut next = || walk.next().map(|entry| format!("{:?}", entry.unwrap()));
        assert!(next().unwrap().contains("/a\""));
        fs::remove_dir(dir.path().join("a")).unwrap();
        fs::write(dir.path().join("a"), "").unwrap();
        assert!(next().unwrap().contains("/b\""));
        #[cfg(unix)]
        {
            fs::remove_dir(dir.path().join("b")).unwrap();
            std::os::unix::fs::symlink(elsewhere.path(), dir.path().join("b")).unwrap();
        }
        assert!(next().unwrap().contains("/c\""));
        assert!(next().is_none());
    }

    #[test]
    fn a_glob_does_not_read_what_replaced_a_directory() {
        let elsewhere = tempfile::tempdir().unwrap();
        fs::write(elsewhere.path().join("f"), "").unwrap();
        for pattern in ["*/f", "*/*", "**", "**/f"] {
            for with_link in [false, true] {
                // `*` may follow a link, so only `**` must not.
                if with_link && (cfg!(windows) || !pattern.starts_with("**")) {
                    continue;
                }
                let dir = tempfile::tempdir().unwrap();
                let a = dir.path().join("a");
                fs::create_dir(&a).unwrap();
                fs::write(a.join("f"), "").unwrap();
                let root = dir.path().to_str().unwrap();
                let glob = action(FileOp::Glob, &format!("{root}/{pattern}"));
                let mut search = glob.glob_search().unwrap();
                while !search.todo.iter().any(|found| found.path.ends_with("/a")) {
                    assert!(search.advance().unwrap());
                }
                fs::remove_dir_all(&a).unwrap();
                if with_link {
                    #[cfg(unix)]
                    std::os::unix::fs::symlink(elsewhere.path(), &a).unwrap();
                } else {
                    fs::write(&a, "").unwrap();
                }
                while search.advance().unwrap() {}
                let below = search.paths.iter().filter(|path| path.contains("/a/"));
                assert_eq!(below.count(), 0, "{pattern}");
            }
        }
    }

    #[cfg(unix)]
    #[test]
    fn a_link_that_cannot_be_followed_is_an_error() {
        // A link to a name too long to look up gives an error for root too,
        // who may search any directory.
        let dir = tempfile::tempdir().unwrap();
        let target = "x".repeat(300);
        std::os::unix::fs::symlink(target, dir.path().join("link")).unwrap();
        let root = dir.path().to_str().unwrap();
        for pattern in ["link/f", "link/*", "*/f"] {
            let found = action(FileOp::Glob, &format!("{root}/{pattern}")).glob();
            assert!(found.unwrap_err().to_string().contains("cannot read"));
        }
    }

    #[test]
    fn what_is_no_longer_a_directory_holds_nothing() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("f");
        fs::write(&file, "").unwrap();
        let glob = action(FileOp::Glob, "*");
        for path in [file, dir.path().join("gone")] {
            let names = glob.names_if_directory(path.to_str().unwrap());
            assert!(names.unwrap().is_empty());
        }
    }

    #[test]
    fn a_leading_byte_order_mark_is_dropped() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("f");
        fs::write(&file, "\u{feff}a\u{feff}").unwrap();
        let text = action(FileOp::ReadFile, file.to_str().unwrap()).perform(None);
        let text = text.unwrap().next().unwrap().unwrap();
        assert_eq!(text, dsl::box_str("a\u{feff}"));
    }

    #[test]
    fn the_root_of_a_pattern() {
        let split = |path| {
            let (root, rest) = split_root(path);
            (root, rest.to_string())
        };
        let is = |root: &str, rest: &str| (root.to_string(), rest.to_string());
        assert_eq!(split("a/*"), is("", "a/*"));
        assert_eq!(split("./*"), is("", "./*"));
        #[cfg(unix)]
        assert_eq!(split("//a/*"), is("/", "a/*"));
        assert_eq!(split("/"), is("/", ""));
        #[cfg(windows)]
        {
            assert_eq!(split("C:/*"), is("C:/", "*"));
            assert_eq!(split(r"C:\a\*"), is("C:/", r"a\*"));
            assert_eq!(split("C:*"), is("C:", "*"));
            assert_eq!(split("//server/share/a/*"), is("//server/share/", "a/*"));
            assert_eq!(joined("C:", "a"), "C:a");
        }
    }

    #[cfg(windows)]
    #[test]
    fn a_pattern_directly_under_a_drive() {
        let drive = std::env::var("SystemDrive").unwrap();
        let found = action(FileOp::Glob, &format!("{drive}/*")).glob().unwrap();
        assert!(found.contains(&format!("{drive}/Windows")));
    }

    #[test]
    fn times_before_1970_and_out_of_range() {
        let before = date_time(UNIX_EPOCH - Duration::from_millis(1500)).unwrap();
        assert_eq!(before.to_rfc3339(), "1969-12-31T23:59:58.500+00:00");
        let day_before = date_time(UNIX_EPOCH - Duration::from_secs(86400)).unwrap();
        assert_eq!(day_before.to_rfc3339(), "1969-12-31T00:00:00+00:00");
        #[cfg(unix)]
        assert!(date_time(UNIX_EPOCH + Duration::from_secs(1 << 60)).is_none());
    }

    #[test]
    fn a_path_matched_in_two_ways_is_given_once() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join("x").join("x")).unwrap();
        fs::write(dir.path().join("x").join("x").join("f"), "").unwrap();
        let root = dir.path().to_str().unwrap();
        let found = action(FileOp::Glob, &format!("{root}/**/x/**/f")).glob();
        let found = found.unwrap();
        assert_eq!(found.len(), 1);
        assert!(found[0].ends_with("/x/x/f"));
    }

    #[cfg(unix)]
    #[test]
    fn a_link_to_a_directory_is_not_followed_below_any_depth() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir(dir.path().join("a")).unwrap();
        fs::write(dir.path().join("f.txt"), "").unwrap();
        std::os::unix::fs::symlink("..", dir.path().join("a").join("up")).unwrap();
        let root = dir.path().to_str().unwrap();
        let glob = |pattern: &str| {
            let found = action(FileOp::Glob, &format!("{root}/{pattern}")).glob();
            let found = found.unwrap();
            let found = found.iter().map(|p| p.strip_prefix(root).unwrap());
            found.map(str::to_string).collect::<Vec<_>>()
        };
        assert_eq!(glob("**/*.txt"), ["/f.txt"]);
        assert_eq!(glob("**"), ["/a", "/a/up", "/f.txt"]);
        assert_eq!(glob("*/up/*.txt"), ["/a/up/f.txt"]);
        std::os::unix::fs::symlink("loop", dir.path().join("loop")).unwrap();
        assert_eq!(glob("*/up/*.txt"), ["/a/up/f.txt"]);
        assert_eq!(glob("*/f.txt"), [""; 0]);
        assert_eq!(glob("l*"), ["/loop"]);
        fs::remove_file(dir.path().join("loop")).unwrap();
        let walk = action(FileOp::Walk, root).perform(None).unwrap();
        let walk = std::iter::from_fn({
            let mut walk = walk;
            move || walk.next()
        });
        assert_eq!(walk.count(), 3);
        let link = action(FileOp::Stat, &format!("{root}/a/up")).perform(None);
        let link = link.unwrap().next().unwrap().unwrap();
        assert!(format!("{link:?}").contains("\"symlink\""));
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn a_name_that_is_not_text_is_an_error() {
        use std::os::unix::ffi::OsStrExt;
        let dir = tempfile::tempdir().unwrap();
        let name = std::ffi::OsStr::from_bytes(b"bad\xff");
        fs::write(dir.path().join(name), "").unwrap();
        let root = dir.path().to_str().unwrap();
        for op in [FileOp::Ls, FileOp::Walk] {
            assert!(message(action(op, root).perform(None)).contains("is not UTF-8 text"));
        }
    }
}
