//! In-process LSP test harness.
//!
//! Provides `LspTestSession` — an editing session with the real server
//! state.  Notifications and requests go through the server's own handlers
//! as JSON, and only the transport (stdio, the event loop, the handshake)
//! is left out: `tests/lsp_stdio_test.rs` covers that.

use std::cell::{Cell, RefCell};
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::Duration;

use crossbeam_channel::{Receiver, RecvTimeoutError};
use lsp_server::{Connection, Message, Notification, Request, RequestId, ResponseError};
use lsp_types::notification::{
    DidChangeTextDocument, DidOpenTextDocument, Notification as _, PublishDiagnostics,
};
use lsp_types::request::{self, Request as LspRequest};
use lsp_types::{
    CodeAction, CodeActionOrCommand, CompletionItem, CompletionResponse, Diagnostic,
    DocumentHighlight, FormattingOptions, GotoDefinitionResponse, Hover, InlayHint, Position,
    Range, TextDocumentContentChangeEvent, TextDocumentIdentifier, Url, WorkspaceEdit,
};
use serde_json::json;

use super::query::{FileId, PipelineCacheEntry};
use super::{PipelineResult, RefreshSupport, ServerState};

/// How long to wait for a background type check. It only stops a check
/// that never finishes from hanging the suite, so it is as generous as the
/// stdio tests' (a debug build type-checking the source prelude on a
/// loaded machine; eu-5zqwo).
const PIPELINE_TIMEOUT: Duration = Duration::from_secs(120);

/// An in-process LSP editing session for testing.
///
/// Edits and queries one document at a time; [`Self::set_uri`] moves to
/// another, leaving the first open.
pub struct LspTestSession {
    uri: Url,
    state: ServerState,
    pipeline_rx: Receiver<PipelineResult>,
    /// The two ends of a connection held in memory: the handlers answer
    /// on `server`, and the answers are read from `client`.
    server: Connection,
    client: Connection,
    next_id: Cell<i32>,
    /// The version of the last change sent, for any document.
    version: i32,
    /// Notifications the server has sent, in order.
    notifications: RefCell<Vec<Notification>>,
    /// The cancel flag of the last check whose result was applied, which
    /// identifies the check.
    applied: Option<Arc<AtomicBool>>,
    /// Message of the last check's error, if it failed.
    last_pipeline_error: Option<String>,
}

impl LspTestSession {
    /// Create a new session with the prelude loaded.
    pub fn new() -> Self {
        let (state, pipeline_rx) =
            ServerState::new(RefreshSupport::default()).expect("start the server state");
        let (server, client) = Connection::memory();
        Self {
            uri: Url::parse("file:///test.eu").expect("test URI"),
            state,
            pipeline_rx,
            server,
            client,
            next_id: Cell::new(0),
            version: 0,
            notifications: RefCell::new(Vec::new()),
            applied: None,
            last_pipeline_error: None,
        }
    }

    /// Set the document URI (for import resolution against real files).
    pub fn set_uri(&mut self, uri: &str) {
        self.uri = Url::parse(uri).expect("valid URI");
    }

    /// Send a notification to the server.
    pub fn notify<N: lsp_types::notification::Notification>(&mut self, params: serde_json::Value) {
        let notification = Notification::new(N::METHOD.to_string(), params);
        super::handle_notification(&self.server, &mut self.state, notification)
            .expect("the server handles the notification");
        self.read_messages();
    }

    /// Send a request to the server and return its answer.
    pub fn request<R: LspRequest>(
        &self,
        params: serde_json::Value,
    ) -> Result<R::Result, ResponseError> {
        let id = RequestId::from(self.next_id.replace(self.next_id.get() + 1));
        let request = Request::new(id, R::METHOD.to_string(), params);
        super::handle_request(&self.server, &self.state, request)
            .expect("the server handles the request");
        let response = self.read_messages().expect("an answer to the request");
        match response.error {
            Some(error) => Err(error),
            None => Ok(serde_json::from_value(response.result.unwrap_or_default())
                .expect("a result of the request's type")),
        }
    }

    /// As [`Self::request`], for a request that must not fail.
    fn ask<R: LspRequest>(&self, params: serde_json::Value) -> R::Result {
        self.request::<R>(params)
            .unwrap_or_else(|e| panic!("{} failed: {e:?}", R::METHOD))
    }

    /// Take what the server has sent: keep the notifications, and return
    /// the response if there is one.
    fn read_messages(&self) -> Option<lsp_server::Response> {
        let mut response = None;
        for message in self.client.receiver.try_iter() {
            match message {
                Message::Response(r) => response = Some(r),
                Message::Notification(n) => self.notifications.borrow_mut().push(n),
                Message::Request(_) => {}
            }
        }
        response
    }

    /// The params that name the document and a position in it.
    fn at(&self, line: u32, character: u32) -> serde_json::Value {
        json!({
            "textDocument": TextDocumentIdentifier::new(self.uri.clone()),
            "position": Position::new(line, character),
        })
    }

    /// The params that name the document.
    fn document(&self) -> serde_json::Value {
        json!({ "textDocument": TextDocumentIdentifier::new(self.uri.clone()) })
    }

    /// Open the document, or replace its content if it is open.
    pub fn open(&mut self, content: &str) {
        if self.state.store.get(&self.uri).is_some() {
            self.change(content);
            return;
        }
        self.version += 1;
        self.notify::<DidOpenTextDocument>(json!({
            "textDocument": {
                "uri": self.uri,
                "languageId": "eucalypt",
                "version": self.version,
                "text": content,
            }
        }));
    }

    /// Replace the entire content of the document.
    pub fn change(&mut self, content: &str) {
        self.send_change(TextDocumentContentChangeEvent {
            range: None,
            range_length: None,
            text: content.to_string(),
        });
    }

    fn send_change(&mut self, change: TextDocumentContentChangeEvent) {
        self.version += 1;
        self.notify::<DidChangeTextDocument>(json!({
            "textDocument": { "uri": self.uri, "version": self.version },
            "contentChanges": [change],
        }));
    }

    /// Apply an incremental edit to the document using an LSP-style range
    /// (line, UTF-16 character offsets) and replacement text.
    pub fn apply_edit(
        &mut self,
        start_line: u32,
        start_char: u32,
        end_line: u32,
        end_char: u32,
        new_text: &str,
    ) {
        self.send_change(TextDocumentContentChangeEvent {
            range: Some(Range {
                start: Position::new(start_line, start_char),
                end: Position::new(end_line, end_char),
            }),
            range_length: None,
            text: new_text.to_string(),
        });
    }

    /// Block until the document's background check completes and apply its
    /// result, with that of any other document that comes first.
    ///
    /// Panics if no check of the document is due, or if none completes.
    #[track_caller]
    pub fn wait_for_pipeline(&mut self) {
        assert!(
            self.has_pending_pipeline(),
            "no check of {} is due: its text has not changed since the last",
            self.uri
        );
        while self.has_pending_pipeline() {
            match self.pipeline_rx.recv_timeout(PIPELINE_TIMEOUT) {
                Ok(result) => self.apply(result),
                Err(RecvTimeoutError::Timeout) => {
                    panic!("the check of {} did not complete", self.uri)
                }
                Err(RecvTimeoutError::Disconnected) => {
                    unreachable!("the server state holds a sender")
                }
            }
        }
    }

    /// Give a check's result to the server, as its event loop does.
    fn apply(&mut self, result: PipelineResult) {
        if result.uri == self.uri && !result.cancel.load(Ordering::SeqCst) {
            self.applied = Some(result.cancel.clone());
            self.last_pipeline_error = result.result.as_ref().err().map(|e| e.message.clone());
        }
        self.state.apply_pipeline_result(&self.server, result);
        self.read_messages();
    }

    /// Convenience: open + wait_for_pipeline.
    pub fn run_pipeline(&mut self, content: &str) {
        self.open(content);
        self.wait_for_pipeline();
    }

    /// Request completion at the given line and character offset.
    pub fn complete(&self, line: u32, character: u32) -> Vec<CompletionItem> {
        match self.ask::<request::Completion>(self.at(line, character)) {
            Some(CompletionResponse::Array(items)) => items,
            Some(CompletionResponse::List(list)) => list.items,
            None => vec![],
        }
    }

    /// Request hover information at the given position.
    pub fn hover(&self, line: u32, character: u32) -> Option<Hover> {
        self.ask::<request::HoverRequest>(self.at(line, character))
    }

    /// Request inlay hints for the full document.
    pub fn inlay_hints(&self) -> Vec<InlayHint> {
        let mut params = self.document();
        params["range"] = json!(Range::new(Position::new(0, 0), Position::new(u32::MAX, 0)));
        self.ask::<request::InlayHintRequest>(params)
            .unwrap_or_default()
    }

    /// Get the completion labels as strings (convenience for assertions).
    pub fn complete_labels(&self, line: u32, character: u32) -> Vec<String> {
        self.complete(line, character)
            .into_iter()
            .map(|item| item.label)
            .collect()
    }

    /// Get hover content as a plain string (convenience for assertions).
    pub fn hover_text(&self, line: u32, character: u32) -> Option<String> {
        self.hover(line, character).map(|h| match h.contents {
            lsp_types::HoverContents::Markup(m) => m.value,
            lsp_types::HoverContents::Scalar(s) => match s {
                lsp_types::MarkedString::String(s) => s,
                lsp_types::MarkedString::LanguageString(ls) => ls.value,
            },
            lsp_types::HoverContents::Array(arr) => arr
                .into_iter()
                .map(|s| match s {
                    lsp_types::MarkedString::String(s) => s,
                    lsp_types::MarkedString::LanguageString(ls) => ls.value,
                })
                .collect::<Vec<_>>()
                .join("\n"),
        })
    }

    /// Request go-to-definition at the given cursor position.
    pub fn goto_definition(&self, line: u32, character: u32) -> Option<GotoDefinitionResponse> {
        self.ask::<request::GotoDefinition>(self.at(line, character))
    }

    /// Request the references to the name at the given cursor position.
    pub fn references(
        &self,
        line: u32,
        character: u32,
        include_declaration: bool,
    ) -> Vec<lsp_types::Location> {
        let mut params = self.at(line, character);
        params["context"] = json!({ "includeDeclaration": include_declaration });
        self.ask::<request::References>(params).unwrap_or_default()
    }

    /// Rename at the given cursor position and return the document with the
    /// edits made, or the reason why the rename is refused.
    pub fn renamed(&self, line: u32, character: u32, new_name: &str) -> Result<String, String> {
        let edit = self.rename(line, character, new_name)?;
        let mut changes = edit
            .and_then(|e| e.changes)
            .expect("a name at the position");
        let mut edits = changes.remove(&self.uri).unwrap_or_default();
        assert!(changes.is_empty(), "edits to other files: {changes:?}");
        edits.sort_by_key(|e| e.range.start);
        let text = self.content().to_string();
        Ok(edits.into_iter().rev().fold(text, |text, edit| {
            let change = lsp_types::TextDocumentContentChangeEvent {
                range: Some(edit.range),
                range_length: None,
                text: edit.new_text,
            };
            super::apply_content_change(&text, &change)
        }))
    }

    /// Request a rename at the given cursor position. The error is the
    /// server's reason for refusing it.
    pub fn rename(
        &self,
        line: u32,
        character: u32,
        new_name: &str,
    ) -> Result<Option<WorkspaceEdit>, String> {
        let mut params = self.at(line, character);
        params["newName"] = json!(new_name);
        self.request::<request::Rename>(params)
            .map_err(|e| e.message)
    }

    /// Request document highlights at the given cursor position.
    pub fn document_highlights(&self, line: u32, character: u32) -> Vec<DocumentHighlight> {
        self.ask::<request::DocumentHighlightRequest>(self.at(line, character))
            .unwrap_or_default()
    }

    /// Request code actions for the given range.
    pub fn code_actions(
        &self,
        start_line: u32,
        start_char: u32,
        end_line: u32,
        end_char: u32,
    ) -> Vec<CodeAction> {
        let mut params = self.document();
        params["range"] = json!(Range::new(
            Position::new(start_line, start_char),
            Position::new(end_line, end_char),
        ));
        params["context"] = json!({ "diagnostics": [] });
        self.ask::<request::CodeActionRequest>(params)
            .unwrap_or_default()
            .into_iter()
            .map(|action| match action {
                CodeActionOrCommand::CodeAction(action) => action,
                CodeActionOrCommand::Command(c) => panic!("unexpected command: {c:?}"),
            })
            .collect()
    }

    /// Compute code actions for the full document.
    pub fn all_code_actions(&self) -> Vec<CodeAction> {
        self.code_actions(0, 0, 1000, 0)
    }

    /// Get code action titles (convenience for assertions).
    pub fn code_action_titles(
        &self,
        start_line: u32,
        start_char: u32,
        end_line: u32,
        end_char: u32,
    ) -> Vec<String> {
        self.code_actions(start_line, start_char, end_line, end_char)
            .into_iter()
            .map(|a| a.title)
            .collect()
    }

    /// Send every request the server handles, at every position on every
    /// line and one past its end.  Panics if a handler does, or if one
    /// answers with an error other than a refused rename.  Used for
    /// stability testing — the answers are not checked.
    pub fn exercise_all(&self) {
        let content = self.content().to_string();
        for (line, text) in (0..).zip(content.split('\n')) {
            for character in 0..=text.encode_utf16().count() as u32 + 1 {
                let _ = self.complete(line, character);
                let _ = self.hover(line, character);
                let _ = self.document_highlights(line, character);
                let _ = self.goto_definition(line, character);
                let _ = self.code_actions(line, character, line, character);
                let _ = self.references(line, character, true);
                let mut selection = self.document();
                selection["positions"] = json!([Position::new(line, character)]);
                let _ = self.ask::<request::SelectionRangeRequest>(selection);
                let refusals = [
                    self.request::<request::PrepareRenameRequest>(self.at(line, character))
                        .err(),
                    self.rename(line, character, "renamed")
                        .err()
                        .map(|m| ResponseError {
                            code: lsp_server::ErrorCode::RequestFailed as i32,
                            message: m,
                            data: None,
                        }),
                ];
                for refusal in refusals.into_iter().flatten() {
                    assert_eq!(
                        refusal.code,
                        lsp_server::ErrorCode::RequestFailed as i32,
                        "unexpected error: {refusal:?}"
                    );
                }
            }
            let mut formatting = self.document();
            formatting["range"] = json!(Range::new(
                Position::new(line, 0),
                Position::new(line + 1, 0)
            ));
            formatting["options"] = json!(FormattingOptions::default());
            let _ = self.ask::<request::RangeFormatting>(formatting);
        }
        let _ = self.inlay_hints();
        let _ = self.all_code_actions();
        let _ = self.ask::<request::DocumentSymbolRequest>(self.document());
        let _ = self.ask::<request::FoldingRangeRequest>(self.document());
        let _ = self.ask::<request::SemanticTokensFullRequest>(self.document());
        let mut formatting = self.document();
        formatting["options"] = json!(FormattingOptions::default());
        let _ = self.ask::<request::Formatting>(formatting);
    }

    /// Return the current document content.
    pub fn content(&self) -> &str {
        self.state.store.get(&self.uri).unwrap_or_default()
    }

    /// Lambda param names and types in the cached pipeline (for debugging).
    pub fn lambda_param_names(&self) -> Vec<(String, String)> {
        self.cached_pipeline().map_or(vec![], |c| {
            c.lambda_params
                .iter()
                .map(|((_line, _col, name), v)| (name.clone(), format!("{v}")))
                .collect()
        })
    }

    /// Message of the document's last check, if it failed.
    pub fn last_pipeline_error(&self) -> Option<&str> {
        self.last_pipeline_error.as_deref()
    }

    /// The diagnostics the server last published for the document.
    pub fn diagnostics(&self) -> Vec<Diagnostic> {
        self.notifications
            .borrow()
            .iter()
            .rev()
            .filter(|n| n.method == PublishDiagnostics::METHOD)
            .filter_map(|n| {
                serde_json::from_value::<lsp_types::PublishDiagnosticsParams>(n.params.clone()).ok()
            })
            .find(|p| p.uri == self.uri)
            .map(|p| p.diagnostics)
            .unwrap_or_default()
    }

    /// Warnings from the cached pipeline result (empty if none cached).
    pub fn pipeline_warnings(&self) -> Vec<crate::core::typecheck::error::TypeWarning> {
        let file_id = FileId::from_url(&self.uri);
        self.state
            .queries
            .get_pipeline_result(&file_id)
            .map(|c| c.warnings.clone())
            .unwrap_or_default()
    }

    /// The type-check diagnostics the server last published for the
    /// document.
    pub fn type_diagnostics(&self) -> Vec<Diagnostic> {
        self.diagnostics()
            .into_iter()
            .filter(|d| d.source.as_deref() == Some("eucalypt-types"))
            .collect()
    }

    /// Message of the cached result's `prelude:` override error, if any.
    pub fn prelude_error(&self) -> Option<String> {
        let file_id = FileId::from_url(&self.uri);
        self.state
            .queries
            .get_pipeline_result(&file_id)
            .and_then(|c| c.prelude_error.as_ref().map(|e| e.message.clone()))
    }

    /// Check if a cached pipeline result is available.
    pub fn has_cached(&self) -> bool {
        let file_id = FileId::from_url(&self.uri);
        self.state.queries.get_pipeline_result(&file_id).is_some()
    }

    /// Count of imported files in the cached pipeline.
    pub fn import_count(&self) -> usize {
        self.cached_pipeline().map_or(0, |c| c.imports.len())
    }

    /// Whether a check of the document has been scheduled and its result
    /// not yet applied.
    pub fn has_pending_pipeline(&self) -> bool {
        match (self.state.cancel.get(&self.uri), &self.applied) {
            (Some(due), Some(applied)) => !Arc::ptr_eq(due, applied),
            (due, None) => due.is_some(),
            (None, _) => false,
        }
    }

    /// Try to receive a pipeline result without blocking.
    /// Returns true if a result was received and applied.
    pub fn try_recv_pipeline(&mut self) -> bool {
        match self.pipeline_rx.try_recv() {
            Ok(result) => {
                self.apply(result);
                true
            }
            Err(_) => false,
        }
    }

    /// Return the last cached pipeline result for the session's URI, if any.
    fn cached_pipeline(&self) -> Option<Rc<PipelineCacheEntry>> {
        let file_id = FileId::from_url(&self.uri);
        self.state.queries.get_pipeline_result(&file_id).cloned()
    }

    // ── Query store accessors for tests ─────────────────────────────────────

    /// Return the files that the primary document imports, as recorded by
    /// the query store after the last completed pipeline run.
    pub fn recorded_imports(&self) -> Vec<Url> {
        let file_id = FileId::from_url(&self.uri);
        self.state
            .queries
            .imports_of(&file_id)
            .map(|f| f.uri.clone())
            .collect()
    }

    /// Return whether `importer_uri` is recorded as importing `dependency_uri`
    /// in the query store.
    pub fn is_recorded_importer(&self, importer_uri: &Url, dependency_uri: &Url) -> bool {
        let dep_id = FileId::from_url(dependency_uri);
        self.state
            .queries
            .importers_of(&dep_id)
            .any(|f| &f.uri == importer_uri)
    }

    /// Return the current revision of the query store.
    pub fn query_revision(&self) -> super::query::Revision {
        self.state.queries.revision()
    }

    /// Return whether the query store has a parse result for the primary document.
    pub fn has_parse_cache(&self) -> bool {
        let file_id = FileId::from_url(&self.uri);
        self.state.queries.last_green(&file_id).is_some()
    }

    /// Return whether the parse result for the primary document is still current
    /// (i.e. file text hash matches the stored parse hash).
    pub fn parse_is_current(&self) -> bool {
        let file_id = FileId::from_url(&self.uri);
        self.state.queries.get_parse(&file_id).is_some()
    }

    /// Return whether the pipeline result for the primary document is still
    /// current (i.e. computed from the current file text).
    pub fn pipeline_result_is_current(&self) -> bool {
        let file_id = FileId::from_url(&self.uri);
        self.state.queries.pipeline_result_is_current(&file_id)
    }

    /// Return the per-stage hashes for the last completed pipeline run, if any.
    pub fn stage_hashes(&self) -> Option<super::query::PipelineStageHashes> {
        self.cached_pipeline().map(|c| c.stage_hashes.clone())
    }
}

impl Default for LspTestSession {
    fn default() -> Self {
        Self::new()
    }
}
