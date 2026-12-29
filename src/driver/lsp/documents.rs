//! The documents that are open in the editor, and what is known of each.

use std::collections::HashMap;
use std::path::{Component, Path, PathBuf};
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use lsp_types::Url;

use crate::common::sourcemap::SourceMap;
use crate::core::typecheck::error::TypeWarning;
use crate::core::typecheck::types::Type;
use crate::driver::source::canonical_path;
use crate::syntax::rowan::error::ParseError;

/// Inferred type environment for a document, mapping binding names to types.
pub type TypeEnv = HashMap<String, Type>;

/// A file that a document imports, itself or through another.
///
/// Used to build symbol tables for go-to-definition and hover on imported
/// names.
pub struct ImportedFile {
    /// The path that messages give.
    pub path: PathBuf,
    /// Where it is imported, and the path as written there: the `path` of the
    /// importing file, or `None` for the document.
    pub imported_as: Vec<(Option<PathBuf>, PathBuf)>,
    /// URI of the imported file.
    pub uri: Url,
    /// Its [`canonical_path`]; `None` for a library built into `eu`.
    pub file: Option<PathBuf>,
    /// Source text of the imported file.
    pub source: String,
}

/// What a completed check of a document found.
pub struct CheckedDocument {
    /// Top-level binding names → inferred types.
    pub type_env: TypeEnv,
    /// Lambda parameter types keyed by `(line, column, param_name)`.
    pub lambda_params: HashMap<(u32, u32, String), Type>,
    /// Type warnings emitted during type checking.
    pub warnings: Vec<TypeWarning>,
    /// Source map for converting SMIDs to file locations.
    pub source_map: SourceMap,
    /// The files that were imported.
    pub imports: Vec<ImportedFile>,
    /// Type alias definitions registered during type checking.
    pub alias_types: HashMap<String, Type>,
    /// Error loading a `prelude:` override, if any; the default prelude
    /// was used instead.
    pub prelude_error: Option<super::PipelineError>,
}

/// A document that is open in the editor.
pub(super) struct Document {
    pub text: Arc<str>,
    /// The version the client gave with the text.
    pub version: i32,
    pub parse_errors: Vec<ParseError>,
    /// The [`canonical_path`] of the document, if it is a file.
    file: Option<PathBuf>,
    /// The cancel flag of the check that was last asked for.
    pub cancel: Arc<AtomicBool>,
    /// The last check that completed. It stays when the text is edited, or
    /// when a later check fails, since stale types and imports are of more
    /// use than none.
    pub checked: Option<Rc<CheckedDocument>>,
    /// Whether the text is what `checked` is a check of.
    pub is_checked: bool,
    /// Whether the last check failed.
    pub failed: bool,
}

/// The text of each open file, by its [`canonical_path`], with its URI.
pub(super) type OpenFiles = HashMap<PathBuf, (Url, Arc<str>)>;

/// The open documents, by URI.
#[derive(Default)]
pub(super) struct DocumentStore {
    documents: HashMap<Url, Document>,
}

impl DocumentStore {
    /// Add a document, in place of any that is open with the same URI.
    pub fn open(&mut self, uri: Url, text: String, version: i32) {
        let document = Document {
            parse_errors: Vec::new(),
            file: uri.to_file_path().ok().map(|path| canonical_path(&path)),
            text: text.into(),
            version,
            cancel: Arc::default(),
            checked: None,
            is_checked: false,
            failed: false,
        };
        self.documents.insert(uri, document);
    }

    pub fn close(&mut self, uri: &Url) {
        if let Some(document) = self.documents.remove(uri) {
            document.cancel.store(true, Ordering::SeqCst);
        }
    }

    /// The text of a document.
    pub fn get(&self, uri: &Url) -> Option<&str> {
        self.document(uri).map(|d| &*d.text)
    }

    pub fn document(&self, uri: &Url) -> Option<&Document> {
        self.documents.get(uri)
    }

    pub fn document_mut(&mut self, uri: &Url) -> Option<&mut Document> {
        self.documents.get_mut(uri)
    }

    /// Set the cancel flag of every check that is waiting or running.
    pub fn cancel_all(&self) {
        for document in self.documents.values() {
            document.cancel.store(true, Ordering::SeqCst);
        }
    }

    pub fn open_files(&self) -> OpenFiles {
        self.documents
            .iter()
            .filter_map(|(uri, d)| Some((d.file.clone()?, (uri.clone(), d.text.clone()))))
            .collect()
    }

    /// Whether a check that read `open` would come out differently now,
    /// because an open file that it read, or if it failed any file, has been
    /// opened, edited or closed since.
    pub fn is_out_of_date(
        &self,
        open: &OpenFiles,
        result: &Result<CheckedDocument, super::PipelineError>,
    ) -> bool {
        let now = self.open_files();
        match result {
            Ok(checked) => checked
                .imports
                .iter()
                .filter_map(|import| import.file.as_ref())
                .any(|file| open.get(file) != now.get(file)),
            Err(_) => *open != now,
        }
    }

    /// The other open documents whose check can come out differently now
    /// that the text of the file `uri` is different: those that import it,
    /// and those whose check failed, which may be because of it.
    pub fn affected_by(&self, uri: &Url) -> Vec<Url> {
        let Ok(path) = uri.to_file_path() else {
            return Vec::new();
        };
        let file = canonical_path(&path);
        self.documents
            .iter()
            .filter(|(other, _)| *other != uri)
            .filter(|(_, d)| {
                let imports = d.checked.iter().flat_map(|c| &c.imports);
                d.failed
                    || imports
                        .into_iter()
                        .any(|i| i.file.as_deref() == Some(file.as_path()))
            })
            .map(|(uri, _)| uri.clone())
            .collect()
    }
}

/// The URI of the file at `path`, without `.` and `..` in it, so that an
/// editor knows the file as the one it may have open.
pub(super) fn file_uri(path: &Path) -> Option<Url> {
    let mut plain = PathBuf::new();
    for component in std::path::absolute(path).ok()?.components() {
        match component {
            Component::ParentDir => {
                plain.pop();
            }
            component => plain.push(component),
        }
    }
    // After a symbolic link, `..` is the parent of what it links to.
    let canonical = canonical_path(path);
    if canonical_path(&plain) != canonical {
        plain = canonical;
    }
    Url::from_file_path(plain).ok()
}

#[cfg(test)]
mod tests {
    use lsp_types::notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidSaveTextDocument,
    };
    use lsp_types::{GotoDefinitionResponse, Location};
    use serde_json::json;

    use super::super::testing::LspTestSession;
    use super::*;

    /// A session with a directory of its own for files.
    struct Files {
        dir: PathBuf,
        session: LspTestSession,
    }

    impl Files {
        fn new(name: &str) -> Self {
            let dir = std::env::temp_dir().join(format!("eu_lsp_{name}_{}", std::process::id()));
            std::fs::create_dir_all(dir.join("sub")).unwrap();
            let session = LspTestSession::new();
            Self { dir, session }
        }

        fn write(&self, name: &str, text: &str) {
            std::fs::write(self.dir.join(name), text).unwrap();
        }

        fn uri(&self, name: &str) -> Url {
            Url::from_file_path(self.dir.join(name)).unwrap()
        }

        /// Do something in the document `name`.
        fn in_file(&mut self, name: &str) -> &mut LspTestSession {
            let uri = self.uri(name);
            self.session.set_uri(uri.as_str());
            &mut self.session
        }

        /// Send a notification about the document `name`.
        fn notify<N: lsp_types::notification::Notification>(&mut self, name: &str) {
            let uri = self.uri(name);
            self.session
                .notify::<N>(json!({ "textDocument": { "uri": uri } }));
        }

        /// Where the name at the start of the second line of `sub/main.eu`'s
        /// value is defined, once its check is done.
        fn definition(&mut self) -> Option<Location> {
            let session = self.in_file(MAIN);
            session.wait_for_pipeline();
            match session.goto_definition(1, 3)? {
                GotoDefinitionResponse::Scalar(place) => Some(place),
                other => panic!("unexpected response: {other:?}"),
            }
        }

        #[track_caller]
        fn assert_defined(&mut self, name: &str, line: u32) {
            let uri = self.uri(name);
            let place = self.definition().expect("a definition");
            assert_eq!((place.uri, place.range.start.line), (uri, line));
        }
    }

    impl Drop for Files {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.dir);
        }
    }

    const MAIN: &str = "sub/main.eu";
    const MAIN_TEXT: &str = "{ import: \"../lib.eu\" }\na: value\n";

    #[test]
    fn an_import_is_read_from_the_open_document() {
        let mut files = Files::new("open_import");
        files.write("lib.eu", "value: 1\n");
        files.in_file(MAIN).open(MAIN_TEXT);
        files.assert_defined("lib.eu", 0);

        // Opened with an edit that is not saved, then edited again.
        files.in_file("lib.eu").open("other: 1\nvalue: 2\n");
        files.assert_defined("lib.eu", 1);
        files.in_file("lib.eu").apply_edit(0, 0, 0, 0, "\n\n");
        files.assert_defined("lib.eu", 3);

        // Once it is closed, only what is on disk counts.
        files.notify::<DidCloseTextDocument>("lib.eu");
        files.assert_defined("lib.eu", 0);
    }

    /// What a document imports is known only once a check of it is done, by
    /// when the import may be another.
    #[test]
    fn an_import_that_is_edited_during_a_check_is_read_again() {
        let mut files = Files::new("import_in_check");
        files.write("lib.eu", "value: 1\n");
        files.in_file(MAIN).open(MAIN_TEXT);
        files.in_file("lib.eu").open("other: 1\nvalue: 2\n");
        files.assert_defined("lib.eu", 1);

        // An import that is new to the document, which is then closed.
        files.write("sub/more.eu", "new: 1\n");
        files.in_file("sub/more.eu").open("other: 1\n\nnew: 1\n");
        files
            .in_file(MAIN)
            .open("{ import: \"more.eu\" }\na: new\n");
        files.notify::<DidCloseTextDocument>("sub/more.eu");
        files.assert_defined("sub/more.eu", 0);
    }

    #[test]
    fn a_check_that_fails_while_its_import_appears_is_done_again() {
        let mut files = Files::new("import_in_failure");
        files.in_file(MAIN).open(MAIN_TEXT);
        files.in_file("lib.eu").open("value: 1\n");
        files.assert_defined("lib.eu", 0);
        assert_eq!(files.session.last_pipeline_error(), None);
    }

    #[test]
    fn saving_an_import_checks_the_document_again() {
        let mut files = Files::new("saved_import");
        files.write("lib.eu", "value: 1\n");
        files.in_file(MAIN).open(MAIN_TEXT);
        files.assert_defined("lib.eu", 0);

        files.write("lib.eu", "other: 1\nvalue: 2\n");
        files.notify::<DidSaveTextDocument>("lib.eu");
        files.assert_defined("lib.eu", 1);
    }

    #[test]
    fn a_failed_check_is_done_again_when_its_import_appears() {
        let mut files = Files::new("late_import");
        files.in_file(MAIN).open(MAIN_TEXT);
        files.in_file(MAIN).wait_for_pipeline();
        assert!(files.session.last_pipeline_error().is_some());

        files.in_file("lib.eu").open("value: 1\n");
        files.assert_defined("lib.eu", 0);
        assert_eq!(files.session.last_pipeline_error(), None);
    }

    #[test]
    fn an_import_of_an_import_is_found_from_its_importer() {
        let mut files = Files::new("nested_import");
        std::fs::create_dir_all(files.dir.join("sub/deep")).unwrap();
        files.write("sub/deep/lib.eu", "{ import: \"more.eu\" }\n");
        files.write("sub/deep/more.eu", "x: 1\n");
        let session = files.in_file(MAIN);
        session.run_pipeline("{ import: \"deep/lib.eu\" }\na: 1\n");
        let uri = files.uri(MAIN);
        let checked = files.session.checked(&uri).expect("a completed check");
        let mut found: Vec<_> = checked.imports.iter().map(|i| i.uri.clone()).collect();
        found.sort();
        assert_eq!(
            found,
            [files.uri("sub/deep/lib.eu"), files.uri("sub/deep/more.eu")]
        );
    }

    #[test]
    fn a_library_built_into_eu_is_opened_from_the_cache() {
        let mut files = Files::new("library_import");
        files
            .in_file(MAIN)
            .open("{ import: \"lens.eu\" }\na: view(1)\n");
        let place = files.definition().expect("a definition");
        let path = place.uri.to_file_path().unwrap();
        assert!(path.ends_with("lsp/lens.eu"), "{path:?}");
        assert!(path.is_file(), "{path:?}");
    }

    #[test]
    fn an_edit_past_the_end_of_a_line_stays_in_that_line() {
        let mut session = LspTestSession::new();
        session.open("a: 1\nb: 2\nc: 3\n");
        session.apply_edit(0, 3, 0, 99, "10");
        assert_eq!(session.content(), "a: 10\nb: 2\nc: 3\n");
        session.apply_edit(1, 99, 1, 99, "0");
        assert_eq!(session.content(), "a: 10\nb: 20\nc: 3\n");
    }

    #[test]
    fn a_change_to_a_document_that_is_not_open_is_ignored() {
        let mut session = LspTestSession::new();
        session.notify::<DidChangeTextDocument>(json!({
            "textDocument": { "uri": "file:///test.eu", "version": 1 },
            "contentChanges": [{ "text": "x: 1\n" }]
        }));
        assert_eq!(session.content(), "");
        assert!(!session.has_pending_pipeline());
        assert_eq!(session.published_version(), None);
    }

    #[test]
    fn diagnostics_say_which_version_they_are_for() {
        let mut session = LspTestSession::new();
        session.open("x: (1\n");
        assert_eq!(session.published_version(), Some(1));
        session.change("x: (1)\n");
        session.change("x: (1) + \"a\"\n");
        assert_eq!(session.published_version(), Some(3));
        session.wait_for_pipeline();
        assert_eq!(session.published_version(), Some(3));
    }

    #[test]
    fn a_file_has_one_uri() {
        let files = Files::new("one_uri");
        files.write("lib.eu", "");
        let expected = Some(files.uri("lib.eu"));
        assert_eq!(file_uri(&files.dir.join("sub/../lib.eu")), expected);
        assert_eq!(file_uri(&files.dir.join("./lib.eu")), expected);
        // `..` leads out of what a link is to, not out of where it is.
        #[cfg(unix)]
        {
            std::fs::create_dir_all(files.dir.join("a/b")).unwrap();
            std::os::unix::fs::symlink(files.dir.join("a/b"), files.dir.join("link")).unwrap();
            files.write("a/lib.eu", "");
            let found = file_uri(&files.dir.join("link/../lib.eu")).unwrap();
            let expected = files.dir.join("a/lib.eu").canonicalize().unwrap();
            assert_eq!(found.to_file_path().unwrap(), expected);
            // A link that `..` does not lead out of stays.
            std::os::unix::fs::symlink(&files.dir, files.dir.join("self")).unwrap();
            let found = file_uri(&files.dir.join("self/sub/../lib.eu"));
            assert_eq!(found, Some(files.uri("self/lib.eu")));
        }
    }
}
