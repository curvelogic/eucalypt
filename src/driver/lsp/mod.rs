//! LSP server implementation for eucalypt.
//!
//! Provides a Language Server Protocol server communicating via stdio,
//! built on the `lsp-server` crate. This module implements the main
//! event loop handling initialize/shutdown and dispatching requests
//! and notifications.

mod actions;
pub mod alias_index;
mod completion;
mod debounce;
mod diagnostics;
mod folding;
mod formatting;
mod highlight;
mod hover;
mod inlay_hints;
mod navigation;
pub mod query;
mod references;
mod rename;
mod resolve;
mod scope;
mod selection;
mod semantic;
pub mod symbol_table;
mod symbols;
pub mod testing;

use std::collections::HashMap;
use std::path::PathBuf;
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;

use crossbeam_channel::{Receiver, Sender};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
use lsp_types::{
    notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, Notification as _,
    },
    request::{
        CodeActionRequest, Completion, DocumentHighlightRequest, DocumentSymbolRequest,
        FoldingRangeRequest, Formatting, GotoDefinition, HoverRequest, InlayHintRequest,
        RangeFormatting, References, Rename, SelectionRangeRequest, SemanticTokensFullRequest,
    },
    CompletionOptions, CompletionResponse, DocumentSymbolResponse, FoldingRangeProviderCapability,
    GotoDefinitionResponse, Hover, HoverProviderCapability, InitializeParams, Location,
    PublishDiagnosticsParams, SelectionRangeProviderCapability, SemanticTokensFullOptions,
    SemanticTokensOptions, SemanticTokensServerCapabilities, ServerCapabilities,
    TextDocumentSyncCapability, TextDocumentSyncKind, Url, WorkspaceEdit,
};

use crate::common::sourcemap::SourceMap;
use crate::core::typecheck::types::Type;

use self::debounce::Debouncer;
use self::query::{
    hash_combine, hash_str, ContentHash, FileId, ImportedFile, PipelineCacheEntry,
    PipelineStageHashes, QueryStore, TypeEnv,
};
use self::rename::RenameRefused;
use self::resolve::{ImportedUnit, Resolver};
use self::symbol_table::{SymbolSource, SymbolTable};

/// A pipeline error with a message and optional source location.
pub struct PipelineError {
    /// The error message.
    pub message: String,
    /// Source location of the error, if available.
    pub range: Option<lsp_types::Range>,
}

impl std::fmt::Display for PipelineError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.message)
    }
}

/// Result sent from the background pipeline thread.
struct PipelineResult {
    uri: Url,
    /// The cancel flag of the run that produced this result.  It is set
    /// when the document is edited again, closed, or the server shuts
    /// down, so a result delivered after that is stale.
    cancel: Arc<AtomicBool>,
    result: Result<PipelineCacheEntry, PipelineError>,
}

/// Run the LSP server on stdio.
///
/// This is the entry point called from the `eu lsp` subcommand.
/// It establishes a connection over stdin/stdout, performs the
/// LSP initialize handshake, then enters the main event loop
/// until the client sends `exit` or closes stdin.
///
/// Returns the process exit code: 0 after `shutdown` then `exit`, or
/// when stdin closes; 1 when `exit` arrives without a prior `shutdown`
/// (as the LSP specification requires).
pub fn run() -> Result<i32, Box<dyn std::error::Error>> {
    eprintln!("eucalypt language server starting");

    let (connection, io_threads) = Connection::stdio();

    let server_capabilities = server_capabilities();
    let capabilities_json = serde_json::to_value(server_capabilities)?;

    let init_params = connection.initialize(capabilities_json)?;
    let init_params: InitializeParams = serde_json::from_value(init_params)?;
    let refresh = RefreshSupport::from_capabilities(&init_params.capabilities);

    eprintln!("eucalypt language server initialised");

    // `main_loop` takes the connection by value and drops it on return:
    // the stdout writer thread only ends once every sender is gone, so
    // joining the I/O threads while the connection is alive would hang.
    let exit_code = main_loop(connection, refresh)?;

    io_threads.join()?;

    eprintln!("eucalypt language server shut down");
    Ok(exit_code)
}

/// Server-initiated refresh requests the client has said it handles.
///
/// Sending a request the client does not support is a protocol error
/// some clients report to the user, so each refresh is gated on the
/// matching `workspace.*.refreshSupport` client capability.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct RefreshSupport {
    /// `workspace.inlayHint.refreshSupport`
    inlay_hints: bool,
    /// `workspace.semanticTokens.refreshSupport`
    semantic_tokens: bool,
}

impl RefreshSupport {
    fn from_capabilities(caps: &lsp_types::ClientCapabilities) -> Self {
        let workspace = caps.workspace.as_ref();
        Self {
            inlay_hints: workspace
                .and_then(|w| w.inlay_hint.as_ref())
                .and_then(|c| c.refresh_support)
                .unwrap_or(false),
            semantic_tokens: workspace
                .and_then(|w| w.semantic_tokens.as_ref())
                .and_then(|c| c.refresh_support)
                .unwrap_or(false),
        }
    }
}

/// Build the server capabilities advertised during initialisation.
fn server_capabilities() -> ServerCapabilities {
    ServerCapabilities {
        text_document_sync: Some(TextDocumentSyncCapability::Kind(
            TextDocumentSyncKind::INCREMENTAL,
        )),
        document_symbol_provider: Some(lsp_types::OneOf::Left(true)),
        folding_range_provider: Some(FoldingRangeProviderCapability::Simple(true)),
        selection_range_provider: Some(SelectionRangeProviderCapability::Simple(true)),
        definition_provider: Some(lsp_types::OneOf::Left(true)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(vec![".".to_string()]),
            ..CompletionOptions::default()
        }),
        semantic_tokens_provider: Some(SemanticTokensServerCapabilities::SemanticTokensOptions(
            SemanticTokensOptions {
                legend: semantic::legend(),
                full: Some(SemanticTokensFullOptions::Bool(true)),
                range: None,
                ..SemanticTokensOptions::default()
            },
        )),
        document_formatting_provider: Some(lsp_types::OneOf::Left(true)),
        document_range_formatting_provider: Some(lsp_types::OneOf::Left(true)),
        references_provider: Some(lsp_types::OneOf::Left(true)),
        code_action_provider: Some(lsp_types::CodeActionProviderCapability::Simple(true)),
        inlay_hint_provider: Some(lsp_types::OneOf::Left(true)),
        document_highlight_provider: Some(lsp_types::OneOf::Left(true)),
        rename_provider: Some(lsp_types::OneOf::Right(lsp_types::RenameOptions {
            prepare_provider: Some(true),
            work_done_progress_options: lsp_types::WorkDoneProgressOptions::default(),
        })),
        ..ServerCapabilities::default()
    }
}

/// In-memory store of open document contents, keyed by URI.
///
/// Needed because LSP requests (e.g. documentSymbol) reference
/// documents by URI but don't include the text.
struct DocumentStore {
    documents: HashMap<Url, String>,
}

impl DocumentStore {
    fn new() -> Self {
        Self {
            documents: HashMap::new(),
        }
    }

    fn open(&mut self, uri: Url, text: String) {
        self.documents.insert(uri, text);
    }

    fn change(&mut self, uri: Url, text: String) {
        self.documents.insert(uri, text);
    }

    fn close(&mut self, uri: &Url) {
        self.documents.remove(uri);
    }

    fn get(&self, uri: &Url) -> Option<&str> {
        self.documents.get(uri).map(|s| s.as_str())
    }
}

/// Convert an LSP `Position` (line, UTF-16 character offset) to a byte offset
/// within `text`.  Clamps to the end of file if the position is out of range.
fn lsp_position_to_byte_offset(text: &str, pos: lsp_types::Position) -> usize {
    let mut current_line = 0u32;
    let mut line_start = 0usize;

    // Walk characters to find the start of the target line.
    for (byte_idx, ch) in text.char_indices() {
        if current_line == pos.line {
            break;
        }
        if ch == '\n' {
            current_line += 1;
            line_start = byte_idx + 1; // '\n' is always 1 byte
        }
    }

    // If the requested line is beyond the end of file, clamp.
    if current_line < pos.line {
        return text.len();
    }

    // Walk UTF-16 code units within the target line.
    let line_text = &text[line_start..];
    let mut utf16_count = 0u32;
    let mut byte_offset = 0usize;

    for ch in line_text.chars() {
        if utf16_count >= pos.character {
            break;
        }
        utf16_count += ch.len_utf16() as u32;
        byte_offset += ch.len_utf8();
    }

    (line_start + byte_offset).min(text.len())
}

/// Apply a single LSP `TextDocumentContentChangeEvent` to `text`, returning
/// the updated document string.
///
/// If the change has no `range` it is a full-document replacement (the LSP
/// server may send this even in incremental mode as a fallback).  Otherwise
/// only the specified range is replaced.
pub fn apply_content_change(
    text: &str,
    change: &lsp_types::TextDocumentContentChangeEvent,
) -> String {
    if let Some(range) = change.range {
        let start = lsp_position_to_byte_offset(text, range.start);
        let end = lsp_position_to_byte_offset(text, range.end);
        // Guard against a malformed range where end < start.
        let (start, end) = if end < start {
            (end, start)
        } else {
            (start, end)
        };
        let mut result = String::with_capacity(text.len() - (end - start) + change.text.len());
        result.push_str(&text[..start]);
        result.push_str(&change.text);
        result.push_str(&text[end..]);
        result
    } else {
        // Full-document replacement.
        change.text.clone()
    }
}

/// Server state holding the document store, cached prelude symbols, and
/// the cached pipeline result from the last successful background run.
struct ServerState {
    store: DocumentStore,
    prelude_table: SymbolTable,

    /// Incremental query store: tracks file texts, parse results, pipeline
    /// results, per-stage hashes, and the import graph for cross-file
    /// invalidation.
    ///
    /// Replaces both the former `cached: HashMap<Url, CachedPipeline>` and
    /// the parse-specific `last_green`/`last_parse_errors` fields.
    queries: QueryStore,

    /// Sender cloned to each background thread for delivering results.
    pipeline_tx: Sender<PipelineResult>,

    /// The persistent thread that debounces pipeline runs.
    debouncer: Debouncer<PipelineJob>,

    /// Cancel flags per document URI for in-flight pipeline runs.
    cancel: HashMap<Url, Arc<AtomicBool>>,

    /// Which refresh requests the client accepts.
    refresh: RefreshSupport,

    /// Counter for ids of server-initiated requests.
    next_request_id: i32,
}

impl ServerState {
    fn new(refresh: RefreshSupport) -> std::io::Result<(Self, Receiver<PipelineResult>)> {
        // Write the embedded prelude to the user's cache so go-to-definition
        // can navigate to real source locations instead of the non-existent
        // resource:prelude URI.
        let prelude_uri = Self::write_prelude_to_cache().unwrap_or_else(|| {
            Url::parse("resource:prelude")
                .unwrap_or_else(|_| Url::parse("file:///prelude.eu").expect("fallback URI"))
        });
        let (pipeline_tx, pipeline_rx) = crossbeam_channel::unbounded();
        let state = Self {
            store: DocumentStore::new(),
            prelude_table: symbol_table::prelude_symbols(&prelude_uri),
            queries: QueryStore::new(),
            pipeline_tx,
            debouncer: pipeline_debouncer()?,
            cancel: HashMap::new(),
            refresh,
            next_request_id: 0,
        };
        Ok((state, pipeline_rx))
    }

    /// Write the embedded prelude source to a file in the user's cache and
    /// return its URI.  Returns `None` if the write fails.
    ///
    /// The shared temporary directory will not do: another user could put a
    /// link at a path they can predict, and have the server write through it,
    /// or choose what the editor shows as the prelude.
    fn write_prelude_to_cache() -> Option<Url> {
        let prelude_source = crate::driver::resources::Resources::default()
            .get("prelude")?
            .clone();
        let dir = crate::import::git::cache_base().ok()?.join("lsp");
        std::fs::create_dir_all(&dir).ok()?;
        let path = dir.join("prelude.eu");
        // Written beside its place and renamed, so an editor never reads part
        // of a file that another server is writing.
        static WRITES: AtomicUsize = AtomicUsize::new(0);
        let write = WRITES.fetch_add(1, Ordering::Relaxed);
        let partial = dir.join(format!("prelude.eu.{}-{write}", std::process::id()));
        std::fs::write(&partial, &prelude_source).ok()?;
        std::fs::rename(&partial, &path).ok()?;
        Url::from_file_path(&path).ok()
    }

    /// Look up the type env for a URI from the cached pipeline result.
    fn type_env_for(&self, uri: &Url) -> Option<&TypeEnv> {
        let file_id = FileId::from_url(uri);
        self.queries
            .get_pipeline_result(&file_id)
            .map(|c| &c.type_env)
    }

    /// Look up lambda parameter types from the cached pipeline.
    fn lambda_params_for(&self, uri: &Url) -> Option<&HashMap<(u32, u32, String), Type>> {
        let file_id = FileId::from_url(uri);
        self.queries
            .get_pipeline_result(&file_id)
            .map(|c| &c.lambda_params)
    }

    /// Look up the cached pipeline entry for a URI.
    ///
    /// Returns the last successful result regardless of whether the file
    /// has been edited since (stale results remain useful for hover/completion
    /// while a new pipeline run is in progress).
    fn cached_pipeline(&self, uri: &Url) -> Option<Rc<PipelineCacheEntry>> {
        let file_id = FileId::from_url(uri);
        self.queries.get_pipeline_result(&file_id).cloned()
    }

    /// Build a symbol table for a document from AST, prelude, and
    /// cached pipeline type environment.
    ///
    /// Import resolution is handled by the background pipeline;
    /// symbols for imported names come from the cached type_env.
    fn build_symbol_table(&self, uri: &Url, text: &str) -> SymbolTable {
        let parse = crate::syntax::rowan::parse_unit(text);
        let unit = parse.tree();

        let mut table = SymbolTable::new();

        // Add local file symbols
        table.add_from_unit(&unit, text, uri, SymbolSource::Local);

        // Add prelude symbols
        for sym in self.prelude_table.all_symbols() {
            table.add(sym.clone());
        }

        // Add symbols from imported files resolved by the pipeline.
        if let Some(cached) = self.cached_pipeline(uri) {
            for import in &cached.imports {
                let import_parse = crate::syntax::rowan::parse_unit(&import.source);
                let import_unit = import_parse.tree();
                table.add_from_unit(
                    &import_unit,
                    &import.source,
                    &import.uri,
                    SymbolSource::Import,
                );
            }
        }

        table
    }

    /// The names of the files that a document imports, from the last check
    /// of it.
    fn imported_units(&self, uri: &Url) -> Vec<ImportedUnit> {
        self.cached_pipeline(uri)
            .iter()
            .flat_map(|cached| cached.imports.iter())
            .map(ImportedUnit::new)
            .collect()
    }

    /// Apply a pipeline result: store in QueryStore and publish type diagnostics.
    fn apply_pipeline_result(&mut self, connection: &Connection, result: PipelineResult) {
        let uri = result.uri.clone();
        // Drop a stale result: the document was edited again or closed
        // (or the server is shutting down) while the check ran.
        if result.cancel.load(Ordering::SeqCst) || self.store.get(&uri).is_none() {
            return;
        }
        match result.result {
            Ok(entry) => {
                // Publish type diagnostics from the new pipeline result.
                let text = self.store.get(&uri).unwrap_or_default().to_string();
                let type_diags = diagnostics::diagnostics_from_type_warnings(
                    &text,
                    &entry.warnings,
                    &entry.source_map,
                );
                // Use cached parse errors from the query store rather than
                // re-parsing the document.
                let file_id = FileId::from_url(&uri);
                let empty = vec![];
                let parse_errors = self.queries.last_parse_errors(&file_id).unwrap_or(&empty);
                let mut diags = diagnostics::diagnostics_from_parse_errors(&text, parse_errors);
                diags.extend(type_diags);
                // A `prelude:` override that could not be loaded: the
                // default prelude was used, but the user must be told.
                if let Some(err) = &entry.prelude_error {
                    diags.push(lsp_types::Diagnostic {
                        range: err.range.unwrap_or_default(),
                        severity: Some(lsp_types::DiagnosticSeverity::ERROR),
                        source: Some("eucalypt-pipeline".to_string()),
                        message: err.message.clone(),
                        ..Default::default()
                    });
                }

                let params = PublishDiagnosticsParams {
                    uri: uri.clone(),
                    diagnostics: diags,
                    version: None,
                };
                let notif = lsp_server::Notification::new(
                    lsp_types::notification::PublishDiagnostics::METHOD.to_string(),
                    params,
                );
                send_best_effort(connection, Message::Notification(notif));

                // Update the import graph in the query store so that future
                // edits to imported files trigger re-checking of this file.
                let import_file_ids: Vec<FileId> = entry
                    .imports
                    .iter()
                    .map(|imp| FileId::from_url(&imp.uri))
                    .collect();
                self.queries.set_imports(&file_id, import_file_ids);

                // Compute the combined input hash for this pipeline run
                // (file text hash combined with all import hashes).
                let input_hash = self.queries.compute_pipeline_input_hash(&file_id);

                // Store the pipeline result in the query store.
                self.queries
                    .store_pipeline_result(file_id, entry, input_hash);

                // Ask the client to re-request inlay hints now that
                // pipeline-resolved types (lambda_params) are available.
                // Also try semanticTokens/refresh as some clients respond to
                // that.  Each is sent only if the client advertises support.
                use lsp_types::request::Request as _;
                let refreshes = [
                    (
                        self.refresh.inlay_hints,
                        lsp_types::request::InlayHintRefreshRequest::METHOD,
                    ),
                    (
                        self.refresh.semantic_tokens,
                        lsp_types::request::SemanticTokensRefresh::METHOD,
                    ),
                ];
                for (supported, method) in refreshes {
                    if supported {
                        self.next_request_id += 1;
                        let refresh = Request::new(
                            RequestId::from(format!("eu-refresh-{}", self.next_request_id)),
                            method.to_string(),
                            serde_json::Value::Null,
                        );
                        send_best_effort(connection, Message::Request(refresh));
                    }
                }
            }
            Err(err) => {
                eprintln!("pipeline error for {}: {}", uri, err.message);
                // Note: we intentionally do NOT remove the existing cached pipeline
                // result on error — stale type information is still useful for
                // hover/completion while the user is in the middle of an edit.
                let file_id = FileId::from_url(&uri);
                let text = self.store.get(&uri).unwrap_or_default().to_string();
                let empty = vec![];
                let parse_errors = self.queries.last_parse_errors(&file_id).unwrap_or(&empty);
                let mut diags = diagnostics::diagnostics_from_parse_errors(&text, parse_errors);
                // Surface the pipeline error as a diagnostic so the user
                // can see why type checking and import resolution failed.
                diags.push(lsp_types::Diagnostic {
                    range: err.range.unwrap_or_default(),
                    severity: Some(lsp_types::DiagnosticSeverity::WARNING),
                    source: Some("eucalypt-pipeline".to_string()),
                    message: err.message,
                    ..Default::default()
                });
                let params = PublishDiagnosticsParams {
                    uri: uri.clone(),
                    diagnostics: diags,
                    version: None,
                };
                let notif = lsp_server::Notification::new(
                    lsp_types::notification::PublishDiagnostics::METHOD.to_string(),
                    params,
                );
                send_best_effort(connection, Message::Notification(notif));
            }
        }
    }

    /// Cancel every in-flight or debouncing background check.
    fn cancel_all(&self) {
        for cancel in self.cancel.values() {
            cancel.store(true, Ordering::SeqCst);
        }
    }
}

/// Send a server-initiated message (diagnostics, refresh requests),
/// ignoring failure.
///
/// A failed send means the client has stopped reading our output.  That
/// is not an error in the server: clients end a session with
/// `shutdown`/`exit` or by closing stdin, and the main loop ends on
/// either, so the server carries on until then.
fn send_best_effort(connection: &Connection, msg: Message) {
    if let Err(e) = connection.sender.send(msg) {
        eprintln!("eucalypt language server: client not reading, dropped message: {e}");
    }
}

/// The main event loop, processing client messages and background
/// pipeline results until the client sends `exit` or closes stdin.
///
/// Pipeline results are applied as soon as they arrive, so type-check
/// diagnostics reach an idle client without waiting for its next
/// message.  Returns the process exit code (see [`run`]).
fn main_loop(
    connection: Connection,
    refresh: RefreshSupport,
) -> Result<i32, Box<dyn std::error::Error>> {
    use lsp_types::notification::Exit;
    use lsp_types::request::{Request as _, Shutdown};

    let (mut state, pipeline_rx) = ServerState::new(refresh)?;
    let mut shutdown_requested = false;

    loop {
        crossbeam_channel::select! {
            recv(connection.receiver) -> msg => {
                // A disconnected receiver means stdin closed.
                let Ok(msg) = msg else { return Ok(0) };
                match msg {
                    Message::Request(req) if shutdown_requested => {
                        let resp = Response::new_err(
                            req.id,
                            ErrorCode::InvalidRequest as i32,
                            "server is shutting down".to_string(),
                        );
                        connection.sender.send(Message::Response(resp))?;
                    }
                    Message::Request(req) if req.method == Shutdown::METHOD => {
                        shutdown_requested = true;
                        state.cancel_all();
                        let resp = Response::new_ok(req.id, ());
                        connection.sender.send(Message::Response(resp))?;
                    }
                    Message::Request(req) => handle_request(&connection, &state, req)?,
                    Message::Notification(notif) if notif.method == Exit::METHOD => {
                        return Ok(if shutdown_requested { 0 } else { 1 });
                    }
                    Message::Notification(notif) => {
                        if !shutdown_requested {
                            handle_notification(&connection, &mut state, notif)?;
                        }
                    }
                    Message::Response(_resp) => {
                        // Responses to server-initiated requests (e.g.
                        // workspace/inlayHint/refresh) — nothing to do.
                    }
                }
            }
            recv(pipeline_rx) -> result => {
                // `state` holds a sender, so the channel never disconnects.
                if let Ok(result) = result {
                    if !shutdown_requested {
                        state.apply_pipeline_result(&connection, result);
                    }
                }
            }
        }
    }
}

/// Decode a request's params as `R::Params` and answer it with `handler`.
///
/// Params that do not decode are answered with an `InvalidParams` error
/// rather than failing the server.
fn respond<R, T>(req: Request, handler: impl FnOnce(R::Params) -> T) -> Response
where
    R: lsp_types::request::Request,
    T: serde::Serialize,
{
    try_respond::<R, T>(req, |params| Ok(handler(params)))
}

/// As [`respond`], for a handler that can refuse the request: the reason
/// is the message of a `RequestFailed` error, which editors show.
fn try_respond<R, T>(
    req: Request,
    handler: impl FnOnce(R::Params) -> Result<T, RenameRefused>,
) -> Response
where
    R: lsp_types::request::Request,
    T: serde::Serialize,
{
    // The caller has already matched `req.method` against `R::METHOD`.
    match serde_json::from_value::<R::Params>(req.params) {
        Ok(params) => match handler(params) {
            Ok(result) => Response::new_ok(req.id, result),
            Err(RenameRefused(reason)) => {
                Response::new_err(req.id, ErrorCode::RequestFailed as i32, reason)
            }
        },
        Err(error) => {
            let method = req.method;
            eprintln!("invalid params for {method}: {error}");
            Response::new_err(
                req.id,
                ErrorCode::InvalidParams as i32,
                format!("invalid params for {method}: {error}"),
            )
        }
    }
}

/// Handle an incoming LSP request.
///
/// Dispatches known request types. Unrecognised requests receive a
/// method-not-found error response; requests whose params do not
/// decode receive an invalid-params error response.
fn handle_request(
    connection: &Connection,
    state: &ServerState,
    req: Request,
) -> Result<(), Box<dyn std::error::Error>> {
    use lsp_types::request::{PrepareRenameRequest, Request as _};

    let resp = match req.method.as_str() {
        DocumentSymbolRequest::METHOD => {
            respond::<DocumentSymbolRequest, _>(req, |p| on_document_symbol(&state.store, p))
        }
        FoldingRangeRequest::METHOD => {
            respond::<FoldingRangeRequest, _>(req, |p| on_folding_range(&state.store, p))
        }
        SelectionRangeRequest::METHOD => {
            respond::<SelectionRangeRequest, _>(req, |p| on_selection_range(&state.store, p))
        }
        GotoDefinition::METHOD => {
            respond::<GotoDefinition, _>(req, |p| on_goto_definition(state, p))
        }
        HoverRequest::METHOD => respond::<HoverRequest, _>(req, |p| on_hover(state, p)),
        Completion::METHOD => respond::<Completion, _>(req, |p| on_completion(state, p)),
        SemanticTokensFullRequest::METHOD => {
            respond::<SemanticTokensFullRequest, _>(req, |p| on_semantic_tokens_full(state, p))
        }
        Formatting::METHOD => respond::<Formatting, _>(req, |p| on_formatting(&state.store, p)),
        RangeFormatting::METHOD => {
            respond::<RangeFormatting, _>(req, |p| on_range_formatting(&state.store, p))
        }
        References::METHOD => respond::<References, _>(req, |p| on_references(state, p)),
        CodeActionRequest::METHOD => {
            respond::<CodeActionRequest, _>(req, |p| on_code_action(state, p))
        }
        InlayHintRequest::METHOD => {
            respond::<InlayHintRequest, _>(req, |p| on_inlay_hint(state, p))
        }
        DocumentHighlightRequest::METHOD => {
            respond::<DocumentHighlightRequest, _>(req, |p| on_document_highlight(state, p))
        }
        Rename::METHOD => try_respond::<Rename, _>(req, |p| on_rename(state, p)),
        PrepareRenameRequest::METHOD => {
            try_respond::<PrepareRenameRequest, _>(req, |p| on_prepare_rename(state, p))
        }
        _ => {
            eprintln!("unhandled request: {}", req.method);
            Response::new_err(
                req.id,
                ErrorCode::MethodNotFound as i32,
                format!("unhandled request: {}", req.method),
            )
        }
    };
    connection.sender.send(Message::Response(resp))?;
    Ok(())
}

/// Handle an incoming LSP notification.
///
/// Dispatches known notification types to their handlers. Unknown
/// notifications are logged and ignored per the LSP specification.
fn handle_notification(
    connection: &Connection,
    state: &mut ServerState,
    notif: Notification,
) -> Result<(), Box<dyn std::error::Error>> {
    // A notification cannot be answered, so params that do not decode
    // are logged and the notification dropped rather than failing the
    // server.
    fn decode<P: serde::de::DeserializeOwned>(notif: Notification) -> Option<P> {
        serde_json::from_value(notif.params)
            .map_err(|e| eprintln!("invalid params for {}: {e}", notif.method))
            .ok()
    }

    match notif.method.as_str() {
        DidOpenTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_open(connection, state, params)?;
            }
        }
        DidChangeTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_change(connection, state, params)?;
            }
        }
        DidCloseTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_close(state, params);
            }
        }
        _ => {
            eprintln!("unhandled notification: {}", notif.method);
        }
    }
    Ok(())
}

/// Handle textDocument/didOpen — store the text, parse, and publish diagnostics.
fn on_document_open(
    connection: &Connection,
    state: &mut ServerState,
    params: lsp_types::DidOpenTextDocumentParams,
) -> Result<(), Box<dyn std::error::Error>> {
    let uri = params.text_document.uri;
    let text = params.text_document.text;
    state.store.open(uri.clone(), text.clone());
    on_document_changed(connection, state, uri, &text)?;
    Ok(())
}

/// Handle textDocument/didChange — apply incremental edits, re-parse, and
/// publish diagnostics.
///
/// We use incremental document sync, so each change event may contain a
/// `range` that describes only the modified region.  Multiple changes are
/// applied in order.  A change without a `range` is treated as a full
/// document replacement (the LSP spec permits this as a fallback).
fn on_document_change(
    connection: &Connection,
    state: &mut ServerState,
    params: lsp_types::DidChangeTextDocumentParams,
) -> Result<(), Box<dyn std::error::Error>> {
    let uri = params.text_document.uri;
    let mut text = state.store.get(&uri).unwrap_or_default().to_string();
    for change in &params.content_changes {
        text = apply_content_change(&text, change);
    }
    state.store.change(uri.clone(), text.clone());
    on_document_changed(connection, state, uri, &text)?;
    Ok(())
}

/// Handle textDocument/didClose — clean up per-document caches.
fn on_document_close(state: &mut ServerState, params: lsp_types::DidCloseTextDocumentParams) {
    let uri = params.text_document.uri;
    let file_id = FileId::from_url(&uri);
    state.store.close(&uri);
    // `queries.remove_file` cleans up parse cache, pipeline result, and import graph.
    state.queries.remove_file(&file_id);
    if let Some(cancel) = state.cancel.remove(&uri) {
        cancel.store(true, Ordering::SeqCst);
    }
}

/// Common handler for document open/change: parse, detect changes,
/// publish parse diagnostics, and spawn a background pipeline run.
///
/// ## Cross-file invalidation
///
/// After updating the file text in the query store, we look up all files that
/// import the changed file and trigger a pipeline re-run for each of them.
/// This ensures that edits to a library file propagate to its importers even
/// though the importer's own text hasn't changed.
fn on_document_changed(
    connection: &Connection,
    state: &mut ServerState,
    uri: Url,
    text: &str,
) -> Result<(), Box<dyn std::error::Error>> {
    let parse = crate::syntax::rowan::parse_unit(text);
    let new_green = parse.syntax_node().green().into_owned();

    // Check if the green node actually changed.
    //
    // Rowan's GreenNode equality compares both tree structure AND token text,
    // so changing a string literal (e.g. `"hello"` → `"world"`) is detected
    // as a change and triggers a pipeline re-run.  This is intentional:
    //
    // - Import paths are string literals (`{ import: "foo.eu" }`), and
    //   changing the path must re-run the pipeline to load the new file.
    // - Eucalypt string values participate in type-checking and can affect
    //   pipeline output semantically.
    //
    // A structural-only comparison (ignoring token text) would incorrectly
    // suppress re-runs for such changes.  The current approach is correct.
    let file_id = FileId::from_url(&uri);
    let changed = match state.queries.last_green(&file_id) {
        Some(prev_green) => *prev_green != new_green,
        None => true,
    };

    if !changed {
        return Ok(());
    }

    // Update the query store: set file text (bumps revision), store parse result.
    state
        .queries
        .set_file_text(file_id.clone(), std::sync::Arc::new(text.to_string()));
    state
        .queries
        .store_parse(file_id.clone(), new_green, parse.errors().clone());

    // Publish parse-error diagnostics immediately.
    let diags = diagnostics::diagnostics_from_parse_errors(text, parse.errors());
    let params = PublishDiagnosticsParams {
        uri: uri.clone(),
        diagnostics: diags,
        version: None,
    };
    let notif = lsp_server::Notification::new(
        lsp_types::notification::PublishDiagnostics::METHOD.to_string(),
        params,
    );
    send_best_effort(connection, Message::Notification(notif));

    // Cancel any in-flight pipeline run for this document.
    if let Some(prev_cancel) = state.cancel.get(&uri) {
        prev_cancel.store(true, Ordering::SeqCst);
    }
    let cancel = Arc::new(AtomicBool::new(false));
    state.cancel.insert(uri.clone(), cancel.clone());

    let path = uri.to_file_path().ok();
    let text_owned = text.to_string();
    let tx = state.pipeline_tx.clone();
    let uri_clone = uri.clone();

    schedule_pipeline(&state.debouncer, uri_clone, text_owned, path, tx, cancel);

    // Cross-file invalidation: trigger a pipeline re-run for all files that
    // import the changed file.  The import graph was populated when those
    // files' pipelines previously completed.
    let importers: Vec<FileId> = state.queries.importers_of(&file_id).cloned().collect();
    for importer_id in importers {
        let importer_uri = importer_id.uri.clone();
        // Skip if the importer is not open in the editor.
        let importer_text = match state.store.get(&importer_uri) {
            Some(t) => t.to_string(),
            None => continue,
        };
        // Cancel any in-flight run for the importer.
        if let Some(prev_cancel) = state.cancel.get(&importer_uri) {
            prev_cancel.store(true, Ordering::SeqCst);
        }
        let importer_cancel = Arc::new(AtomicBool::new(false));
        state
            .cancel
            .insert(importer_uri.clone(), importer_cancel.clone());
        let importer_path = importer_uri.to_file_path().ok();
        schedule_pipeline(
            &state.debouncer,
            importer_uri,
            importer_text,
            importer_path,
            state.pipeline_tx.clone(),
            importer_cancel,
        );
    }

    Ok(())
}

/// Handle textDocument/documentSymbol — return symbols from the syntax tree.
fn on_document_symbol(
    store: &DocumentStore,
    params: lsp_types::DocumentSymbolParams,
) -> Option<DocumentSymbolResponse> {
    let uri = &params.text_document.uri;
    let text = store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let unit = parse.tree();
    let syms = symbols::document_symbols(text, &unit);
    Some(DocumentSymbolResponse::Nested(syms))
}

/// Handle textDocument/foldingRange — return folding ranges from the syntax tree.
fn on_folding_range(
    store: &DocumentStore,
    params: lsp_types::FoldingRangeParams,
) -> Option<Vec<lsp_types::FoldingRange>> {
    let uri = &params.text_document.uri;
    let text = store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let unit = parse.tree();
    Some(folding::folding_ranges(text, &unit))
}

/// Handle textDocument/selectionRange — return selection ranges for positions.
fn on_selection_range(
    store: &DocumentStore,
    params: lsp_types::SelectionRangeParams,
) -> Option<Vec<lsp_types::SelectionRange>> {
    let uri = &params.text_document.uri;
    let text = store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    Some(selection::selection_ranges(text, &root, &params.positions))
}

/// Handle textDocument/definition — go to the definition of the symbol at cursor.
fn on_goto_definition(
    state: &ServerState,
    params: lsp_types::GotoDefinitionParams,
) -> Option<GotoDefinitionResponse> {
    let uri = &params.text_document_position_params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let position = &params.text_document_position_params.position;

    // Check for alias reference inside a `type:` string first (§A7).
    let alias_idx = alias_index::build_alias_index(text, &root, uri);
    if let Some(result) =
        alias_index::goto_definition_for_alias(text, &root, position, &alias_idx, uri)
    {
        return Some(result);
    }

    let table = state.build_symbol_table(uri, text);
    let imports = state.imported_units(uri);
    let resolver = Resolver::new(&root, &imports, &state.prelude_table);
    navigation::goto_definition(text, &root, position, uri, &table, &resolver)
}

/// Handle textDocument/hover — return hover information for the symbol at cursor.
fn on_hover(state: &ServerState, params: lsp_types::HoverParams) -> Option<Hover> {
    let uri = &params.text_document_position_params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let position = &params.text_document_position_params.position;

    // Check for alias reference inside a `type:` string first (§A7).
    let alias_idx = alias_index::build_alias_index(text, &root, uri);
    let cached = state.cached_pipeline(uri);
    let alias_types = cached.as_ref().map(|c| &c.alias_types);
    if let Some(h) = alias_index::hover_for_alias(text, &root, position, &alias_idx, alias_types) {
        return Some(h);
    }

    let table = state.build_symbol_table(uri, text);
    let type_env = state.type_env_for(uri);
    hover::hover(text, &root, position, &table, type_env)
}

/// Handle textDocument/references — find all references to the symbol at cursor.
fn on_references(state: &ServerState, params: lsp_types::ReferenceParams) -> Option<Vec<Location>> {
    let uri = &params.text_document_position.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let position = &params.text_document_position.position;
    let include_declaration = params.context.include_declaration;

    // Check for a type alias first, as go-to-definition and rename do.
    let alias_idx = alias_index::build_alias_index(text, &root, uri);
    if let Some(found) =
        alias_index::alias_references(text, &root, position, &alias_idx, uri, include_declaration)
    {
        return Some(found);
    }

    let imports = state.imported_units(uri);
    let resolver = Resolver::new(&root, &imports, &state.prelude_table);
    references::find_references(text, &root, position, uri, &resolver, include_declaration)
}

/// Handle textDocument/completion — return completion items at the cursor position.
fn on_completion(
    state: &ServerState,
    params: lsp_types::CompletionParams,
) -> Option<CompletionResponse> {
    let uri = &params.text_document_position.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let table = state.build_symbol_table(uri, text);
    let type_env = state.type_env_for(uri);
    Some(completion::completions(
        text,
        &root,
        &params.text_document_position.position,
        &table,
        type_env,
    ))
}

/// Handle textDocument/semanticTokens/full — return semantic tokens for the document.
fn on_semantic_tokens_full(
    state: &ServerState,
    params: lsp_types::SemanticTokensParams,
) -> Option<lsp_types::SemanticTokensResult> {
    let uri = &params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let table = state.build_symbol_table(uri, text);
    let tokens = semantic::semantic_tokens_full(text, &root, &table);
    Some(lsp_types::SemanticTokensResult::Tokens(tokens))
}

/// Handle textDocument/formatting — format the entire document.
fn on_formatting(
    store: &DocumentStore,
    params: lsp_types::DocumentFormattingParams,
) -> Option<Vec<lsp_types::TextEdit>> {
    let uri = &params.text_document.uri;
    let text = store.get(uri)?;
    let edits = formatting::format_document(text, &params.options);
    Some(edits)
}

/// Handle textDocument/rangeFormatting — format a range within the document.
fn on_range_formatting(
    store: &DocumentStore,
    params: lsp_types::DocumentRangeFormattingParams,
) -> Option<Vec<lsp_types::TextEdit>> {
    let uri = &params.text_document.uri;
    let text = store.get(uri)?;
    let edits = formatting::format_range(text, &params.range, &params.options);
    Some(edits)
}

/// Handle textDocument/codeAction — return code actions for the given range.
fn on_code_action(
    state: &ServerState,
    params: lsp_types::CodeActionParams,
) -> Option<lsp_types::CodeActionResponse> {
    let uri = &params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let table = state.build_symbol_table(uri, text);

    let cached = state.cached_pipeline(uri);
    let empty_warnings = vec![];
    let empty_source_map = SourceMap::new();
    let (warnings, source_map) = cached
        .as_ref()
        .map(|c| (c.warnings.as_slice(), &c.source_map))
        .unwrap_or((&empty_warnings, &empty_source_map));

    let code_actions = actions::code_actions(
        text,
        &root,
        &params.range,
        uri,
        &table,
        warnings,
        source_map,
    );
    let response: Vec<lsp_types::CodeActionOrCommand> = code_actions
        .into_iter()
        .map(lsp_types::CodeActionOrCommand::CodeAction)
        .collect();
    Some(response)
}

/// Handle textDocument/inlayHint — return inlay hints for the visible range.
fn on_inlay_hint(
    state: &ServerState,
    params: lsp_types::InlayHintParams,
) -> Option<Vec<lsp_types::InlayHint>> {
    let uri = &params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let table = state.build_symbol_table(uri, text);
    let type_env = state.type_env_for(uri);
    let lambda_params = state.lambda_params_for(uri);
    let hints =
        inlay_hints::inlay_hints(text, &root, &params.range, &table, type_env, lambda_params);
    Some(hints)
}

/// Handle textDocument/documentHighlight — highlight matching bracket pairs.
fn on_document_highlight(
    state: &ServerState,
    params: lsp_types::DocumentHighlightParams,
) -> Option<Vec<lsp_types::DocumentHighlight>> {
    let uri = &params.text_document_position_params.text_document.uri;
    let text = state.store.get(uri)?;
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let position = &params.text_document_position_params.position;
    let highlights = highlight::document_highlights(text, &root, position);
    if highlights.is_empty() {
        None
    } else {
        Some(highlights)
    }
}

/// Handle textDocument/rename — rename the symbol at cursor across the file.
fn on_rename(
    state: &ServerState,
    params: lsp_types::RenameParams,
) -> Result<Option<WorkspaceEdit>, RenameRefused> {
    let uri = &params.text_document_position.text_document.uri;
    let Some(text) = state.store.get(uri) else {
        return Ok(None);
    };
    let parse = crate::syntax::rowan::parse_unit(text);
    let root = parse.syntax_node();
    let position = &params.text_document_position.position;

    // If cursor is on an alias reference inside a type: string, rename the alias (§A7).
    let alias_idx = alias_index::build_alias_index(text, &root, uri);
    if let Some(edit) =
        alias_index::rename_alias(text, &parse, position, &params.new_name, &alias_idx, uri)?
    {
        return Ok(Some(edit));
    }

    let document = rename::Document {
        source: text,
        parse: &parse,
        imports: &state.imported_units(uri),
        prelude: &state.prelude_table,
    };
    rename::rename(&document, position, &params.new_name, uri)
}

/// Handle textDocument/prepareRename — validate the rename target.
fn on_prepare_rename(
    state: &ServerState,
    params: lsp_types::TextDocumentPositionParams,
) -> Result<Option<lsp_types::PrepareRenameResponse>, RenameRefused> {
    let uri = &params.text_document.uri;
    let Some(text) = state.store.get(uri) else {
        return Ok(None);
    };
    let parse = crate::syntax::rowan::parse_unit(text);
    let index = alias_index::build_alias_index(text, &parse.syntax_node(), uri);
    let alias = alias_index::prepare_rename_alias(text, &parse, &params.position, &index)?;
    if alias.is_some() {
        return Ok(alias);
    }
    let document = rename::Document {
        source: text,
        parse: &parse,
        imports: &state.imported_units(uri),
        prelude: &state.prelude_table,
    };
    rename::prepare_rename(&document, &params.position)
}

/// Extract binding names from the core expression's nested Lets
/// and insert them into the type env with `Type::Any` as a placeholder.
///
/// This is needed because the checker's scope stack is empty after
/// checking (all scopes are pushed then popped). The Let bindings
/// still provide the names of all resolved symbols (local + imported).
/// We recurse into the body of each Let to capture nested scopes
/// (prelude, imports, user bindings).
fn extract_top_level_bindings(expr: &crate::core::expr::RcExpr, type_env: &mut TypeEnv) {
    use crate::core::expr::Expr;

    match &*expr.inner {
        Expr::Let(_, scope, _) => {
            for b in &scope.pattern {
                type_env.entry(b.name.clone()).or_insert(Type::Any);
            }
            // Recurse into the body to capture nested Let scopes.
            extract_top_level_bindings(&scope.body, type_env);
        }
        Expr::Meta(_, inner, _) => {
            extract_top_level_bindings(inner, type_env);
        }
        _ => {}
    }
}

/// A pipeline run waiting in the debouncer.
struct PipelineJob {
    uri: Url,
    text: String,
    path: Option<PathBuf>,
    tx: Sender<PipelineResult>,
    cancel: Arc<AtomicBool>,
}

/// Start the debounce thread for pipeline runs: each run that falls due
/// [`debounce::DEBOUNCE_DELAY`] after its document's last edit starts on
/// a worker thread.
fn pipeline_debouncer() -> std::io::Result<Debouncer<PipelineJob>> {
    Debouncer::new(debounce::DEBOUNCE_DELAY, start_pipeline)
}

/// Ask for a pipeline run of `text` for `uri` once the document has been
/// quiet for the debounce delay. A later request for the same document
/// replaces this one; results are sent via the pipeline channel.
fn schedule_pipeline(
    debouncer: &Debouncer<PipelineJob>,
    uri: Url,
    text: String,
    path: Option<PathBuf>,
    tx: Sender<PipelineResult>,
    cancel: Arc<AtomicBool>,
) {
    debouncer.schedule(
        uri.clone(),
        PipelineJob {
            uri,
            text,
            path,
            tx,
            cancel,
        },
    );
}

/// Run a debounced pipeline job on a worker thread, unless it was
/// cancelled while it waited. Called on the debounce thread.
fn start_pipeline(job: PipelineJob) {
    let PipelineJob {
        uri,
        text,
        path,
        tx,
        cancel,
    } = job;
    if cancel.load(Ordering::SeqCst) {
        return;
    }
    let spawned = std::thread::Builder::new()
        .stack_size(crate::common::depth::stack_size("EU_TEST_LSP_STACK_KIB"))
        .spawn(move || {
            let _stack_guard = crate::eval::machine::crash::record_stack_guard();
            let result = run_pipeline(&uri, &text, path.as_deref());
            if cancel.load(Ordering::SeqCst) {
                return;
            }

            let _ = tx.send(PipelineResult {
                uri,
                cancel,
                result,
            });
        });
    if let Err(error) = spawned {
        // The debounce thread must survive, so a failed spawn loses only
        // this run. The document (or, for an importer re-run, the edited
        // dependency) is checked again on its next edit.
        eprintln!("failed to start LSP pipeline thread: {error}");
    }
}

/// Run the full SourceLoader pipeline on the given document text.
///
/// Uses `Locator::Buffer` for the primary document so that unsaved
/// editor content is type-checked without requiring a save to disk.
/// Returns extracted data (type env, warnings, source map) since
/// `SourceLoader` is not `Send`.
/// Convert a `EucalyptError` into a `PipelineError` with source location
/// extracted from the loader's source map and file store.
fn make_pipeline_error(
    loader: &crate::driver::source::SourceLoader,
    e: &crate::driver::error::EucalyptError,
) -> PipelineError {
    use codespan_reporting::files::Files;
    let diag = e.to_diagnostic(loader.source_map());
    let range = diag.labels.first().and_then(|label| {
        let files = loader.files();
        let start = files.location(label.file_id, label.range.start).ok()?;
        let end = files.location(label.file_id, label.range.end).ok()?;
        Some(lsp_types::Range {
            start: lsp_types::Position {
                line: (start.line_number - 1) as u32,
                character: (start.column_number - 1) as u32,
            },
            end: lsp_types::Position {
                line: (end.line_number - 1) as u32,
                character: (end.column_number - 1) as u32,
            },
        })
    });
    PipelineError {
        message: format!("{e}"),
        range,
    }
}

fn run_pipeline(
    uri: &Url,
    text: &str,
    path: Option<&std::path::Path>,
) -> Result<PipelineCacheEntry, PipelineError> {
    use crate::driver::source::SourceLoader;
    use crate::syntax::input::{Input, Locator};

    let prelude = Input::new(Locator::Resource("prelude".to_string()), None, "eu");

    // Use Locator::Buffer when we have a path, otherwise fall back to
    // Locator::Literal (no source map location, but still runs).
    let doc_input = if let Some(p) = path {
        Input::new(
            Locator::Buffer {
                path: p.to_path_buf(),
                text: text.to_string(),
            },
            None,
            "eu",
        )
    } else {
        Input::new(Locator::Literal(text.to_string()), None, "eu")
    };

    let mut inputs = vec![prelude, doc_input];
    let mut loader = SourceLoader::new(vec![]).without_git_fetch();

    // Per-stage content hashes.
    //
    // Conservative proxy strategy: each stage's output hash equals its
    // input hash (the pipeline is deterministic, so same input → same output).
    // The type-check hash is derived from the actual output for finer
    // granularity.  More precise structural hashing of RcExpr trees is a
    // future optimisation.
    let file_text_hash = hash_str(text);

    // File id of the open document, so that warnings located in imported
    // files can be told apart from warnings in the document itself.
    let mut doc_file_id = None;
    // Detect a `prelude:` override in the open document before loading, as
    // `prepare()` does for evaluation (eu-oaz72.177).
    // Detection only reads buffer text, so always present the document as a
    // buffer, even when its URI did not map to a path (e.g. on Windows).
    let detect_input = Input::new(
        Locator::Buffer {
            path: path.map(|p| p.to_path_buf()).unwrap_or_default(),
            text: text.to_string(),
        },
        None,
        "eu",
    );
    let mut prelude_error = None;
    if let Err(e) = loader.detect_and_load_prelude_override(&[detect_input]) {
        // Keep the reason, so it is published as a diagnostic below.
        prelude_error = Some(make_pipeline_error(&loader, &e));
        // An override that cannot be loaded (e.g. a relative path that does
        // not resolve from the server's working directory) must not cost
        // the document all its diagnostics: discard the half-set override
        // and check against the default prelude, as before.
        loader = SourceLoader::new(vec![]).without_git_fetch();
    }
    for input in &inputs {
        match loader.load(input) {
            Ok(id) => {
                if std::ptr::eq(input, &inputs[1]) {
                    doc_file_id = Some(id);
                }
            }
            Err(e) => return Err(make_pipeline_error(&loader, &e)),
        }
    }
    // Honour a `prelude:` unit-metadata override found while loading, as
    // evaluation and `eu check` do (eu-oaz72.177): substitute it for the
    // default prelude before translate and merge.  `doc_file_id` is a loader
    // file id, unaffected by the substitution.
    inputs = crate::driver::prepare::substitute_prelude_override(
        &inputs,
        loader.prelude_override(),
        true,
    );
    for input in &inputs {
        if let Err(e) = loader.translate(input) {
            return Err(make_pipeline_error(&loader, &e));
        }
    }

    // Desugar hash: proxy — same file text → same desugared output.
    let desugar_hash = file_text_hash;

    if let Err(e) = loader.merge_units(&inputs) {
        return Err(make_pipeline_error(&loader, &e));
    }

    // Merge hash: proxy — same desugared inputs → same merged output.
    let merge_hash = desugar_hash;

    if let Err(e) = loader.cook() {
        return Err(make_pipeline_error(&loader, &e));
    }

    // Cook hash: proxy — same merge input → same cooked output.
    let cook_hash = merge_hash;

    // Extract all binding names BEFORE dead-code elimination so that
    // completion can offer imported names that aren't yet referenced.
    let mut type_env = TypeEnv::new();
    extract_top_level_bindings(&loader.core().expr, &mut type_env);

    // Extract type aliases BEFORE dead-code elimination.  Dead-code
    // elimination (prune) removes unreferenced bindings, which may include
    // declarations that carry `types:` metadata used only for annotations.
    // We walk all Meta nodes in the cooked expression to collect aliases that
    // would otherwise be lost before the type checker runs on the pruned expr.
    let alias_types_pre = crate::core::typecheck::check::extract_aliases(&loader.core().expr);

    loader.extract_type_names();
    if let Err(e) = loader.eliminate() {
        return Err(make_pipeline_error(&loader, &e));
    }

    // Eliminate hash: proxy — same cook input → same eliminated output.
    let eliminate_hash = cook_hash;
    // Inline hash: proxy (inline pass runs next; no separate call here).
    let inline_hash = eliminate_hash;

    // Deprecation and type warnings through the shared helper `eu check`
    // also uses (here in `Full` mode, for types, lambda parameters and
    // aliases), so that the deprecation quick-fix can fire in an editor.
    let mut result = crate::driver::check::type_check_loaded_core(
        &loader,
        crate::driver::check::CoreCheckMode::Full,
    );
    // Publish only warnings located in the open document: diagnostics and
    // quick-fixes are positioned against its text, so a warning inside an
    // import (or the prelude) would land on unrelated source.  A warning
    // of either kind with no file location is kept and shown at the
    // document's start, since it cannot be shown to belong elsewhere.
    result.warnings.retain(|w| {
        loader
            .source_map()
            .source_info_for_smid(w.smid)
            .and_then(|info| info.file)
            .is_none_or(|file| Some(file) == doc_file_id)
    });

    // Type-check hash: derived from the actual output (warnings + binding names)
    // so that a refactoring that preserves types produces the same hash even
    // when the source text differs.
    let type_check_hash = {
        let mut h: ContentHash = 0;
        // Hash warnings in sorted order for stability.
        let mut w_strs: Vec<String> = result.warnings.iter().map(|w| format!("{:?}", w)).collect();
        w_strs.sort();
        for s in &w_strs {
            h = hash_combine(h, hash_str(s));
        }
        // Hash binding names (sorted for stability).
        let mut names: Vec<&String> = type_env.keys().collect();
        names.sort();
        for n in &names {
            h = hash_combine(h, hash_str(n));
        }
        h
    };

    // Diagnostics hash: combine parse errors (none at this stage — parse errors
    // are tracked separately) with type-check hash.
    let diagnostics_hash = type_check_hash;

    // Merge any types from the checker (currently empty because the
    // scope stack is popped, but future checker changes may fix this).
    for (name, ty) in result.types {
        type_env.insert(name, ty);
    }

    // Extract imported file sources before consuming the loader.
    // Skip the prelude (resource locator) and the primary document
    // (buffer/literal locator) — we only want actual filesystem imports.
    let imports: Vec<ImportedFile> = loader
        .loaded_locators()
        .iter()
        .filter_map(|loc| {
            if let Locator::Fs(fs_path) = loc {
                let source = loader.source_text(loc)?;
                // A shipped library is in no file.
                let abs_path = std::path::absolute(loader.found_file(fs_path)?).ok()?;
                let import_uri = Url::from_file_path(&abs_path).ok()?;
                Some(ImportedFile {
                    path: fs_path.clone(),
                    imported_as: loader.imported_as(fs_path),
                    uri: import_uri,
                    source: source.to_string(),
                })
            } else {
                None
            }
        })
        .collect();

    // Flatten the Smid-keyed lambda_params into (line, col, name) keys
    // using the source map for position resolution.
    let mut lambda_params = HashMap::new();
    {
        use codespan_reporting::files::Files;
        let files = loader.files();
        let sm = loader.source_map();
        for (smid, params) in &result.lambda_params {
            if let Some(info) = sm.source_info_for_smid(*smid) {
                if let (Some(file_id), Some(span)) = (info.file, info.span) {
                    if let Ok(loc) = files.location(file_id, span.start().into()) {
                        let line = (loc.line_number - 1) as u32;
                        let col = (loc.column_number - 1) as u32;
                        for (name, ty) in params {
                            lambda_params.insert((line, col, name.clone()), ty.clone());
                        }
                    }
                }
            }
        }
    }

    let (_, source_map, _, _, _) = loader.complete();

    // Merge pre-elimination aliases with post-elimination aliases.
    // Post-elimination aliases (from the type-check pass) take priority
    // since they are more precisely resolved against the inferred types.
    let mut alias_types = alias_types_pre;
    alias_types.extend(result.aliases);

    let stage_hashes = PipelineStageHashes {
        file_text: file_text_hash,
        desugar: desugar_hash,
        merge: merge_hash,
        cook: cook_hash,
        eliminate: eliminate_hash,
        inline: inline_hash,
        type_check: type_check_hash,
        diagnostics: diagnostics_hash,
    };

    Ok(PipelineCacheEntry {
        uri: uri.clone(),
        type_env,
        lambda_params,
        warnings: result.warnings,
        source_map,
        imports,
        alias_types,
        stage_hashes,
        prelude_error,
    })
}

#[cfg(test)]
mod tests {
    /// The prelude the editor opens is in the user's own cache, where no other
    /// user can put a link in its place.
    #[test]
    fn prelude_is_written_to_the_cache() {
        let uri = ServerState::write_prelude_to_cache().expect("the prelude is written");
        let path = uri.to_file_path().expect("a file URI");
        let cache = crate::import::git::cache_base().expect("a cache directory");
        assert_eq!(path, cache.join("lsp").join("prelude.eu"));
        let written = std::fs::read_to_string(path).expect("the prelude is there");
        let resources = crate::driver::resources::Resources::default();
        assert_eq!(Some(&written), resources.get("prelude"));
    }

    /// Go to definition opens each imported file where it is: beside the file
    /// that imports it or, failing that, in the working directory.
    #[test]
    fn imported_files_are_at_their_own_paths() {
        let dir = tempfile::tempdir().expect("temp dir");
        let sub = dir.path().join("sub");
        std::fs::create_dir(&sub).unwrap();
        std::fs::write(sub.join("m.eu"), "{ import: \"h.eu\" }\nm: h\n").unwrap();
        std::fs::write(sub.join("h.eu"), "h: 1\n").unwrap();
        let main = dir.path().join("main.eu");
        let here = "tests/harness/testdata/import_rules/one/h.eu";
        let entry = super::run_pipeline(
            &Url::from_file_path(&main).unwrap(),
            &format!("{{ import: [\"sub/m.eu\", \"{here}\"] }}\nx: m\n"),
            Some(&main),
        )
        .unwrap_or_else(|_| panic!("the pipeline succeeds"));
        let opened: Vec<_> = entry.imports.iter().map(|i| i.uri.clone()).collect();
        let expected = [
            sub.join("m.eu"),
            sub.join("h.eu"),
            std::env::current_dir().unwrap().join(here),
        ];
        for path in expected {
            let uri = Url::from_file_path(&path).unwrap();
            assert!(opened.contains(&uri), "{uri} is not in {opened:?}");
        }
    }

    /// A deprecated reference inside an imported file must not be reported
    /// against the open document (eu-oaz72.162, review round 1).
    #[test]
    fn run_pipeline_ignores_deprecations_in_imports() {
        let dir = std::env::temp_dir().join(format!("eu_lsp_dep_import_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("lib.eu"), "uses: str.fmt(255, \"%x\")\n").unwrap();
        let main = dir.join("main.eu");
        let mut session = testing::LspTestSession::new();
        session.set_uri(&format!("file://{}", main.display()));
        session.run_pipeline("{ import: \"lib.eu\" }\nresult: uses\n");
        let _ = std::fs::remove_dir_all(&dir);
        assert!(session.has_cached(), "pipeline should succeed");
        assert!(
            session
                .pipeline_warnings()
                .iter()
                .all(|w| !w.message.contains("str.fmt")),
            "import-located deprecation leaked: {:?}",
            session.pipeline_warnings()
        );
    }

    /// A type warning located in an imported file must not be published on
    /// the open document, while one in the document itself still is
    /// (eu-oaz72.166).
    #[test]
    fn run_pipeline_ignores_type_warnings_in_imports() {
        let dir = std::env::temp_dir().join(format!("eu_lsp_type_import_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("lib.eu"), "imported-bad: str.len(5)\n").unwrap();
        let main = dir.join("main.eu");
        let mut session = testing::LspTestSession::new();
        session.set_uri(&format!("file://{}", main.display()));
        session
            .run_pipeline("{ import: \"lib.eu\" }\nresult: imported-bad\nlocal-bad: str.len(6)\n");
        let _ = std::fs::remove_dir_all(&dir);
        assert!(session.has_cached(), "pipeline should succeed");
        let diagnostics = session.type_diagnostics();
        let mismatches: Vec<_> = diagnostics
            .iter()
            .filter(|d| d.message.contains("does not match"))
            .collect();
        assert_eq!(
            mismatches.len(),
            1,
            "expected only the document's own mismatch, got {diagnostics:?}"
        );
        let start = mismatches[0].range.start;
        assert_eq!(
            (start.line, start.character),
            (2, 19),
            "mismatch should sit on `6` in `local-bad`"
        );
    }

    /// A deprecation declared in an imported user file must warn on the open
    /// document's reference to it, with the `replaced-by` quick-fix offered
    /// (eu-spg3a).
    #[test]
    fn run_pipeline_warns_on_deprecation_declared_in_import() {
        let dir = std::env::temp_dir().join(format!("eu_lsp_dep_decl_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("lib.eu"),
            "` { replaced-by: \"new-fn\" }\nold-fn(x): x\nnew-fn(x): x\n",
        )
        .unwrap();
        let main = dir.join("main.eu");
        let mut session = testing::LspTestSession::new();
        session.set_uri(&format!("file://{}", main.display()));
        session.run_pipeline("{ import: \"lib.eu\" }\nresult: old-fn(1)\n");
        let _ = std::fs::remove_dir_all(&dir);
        assert!(session.has_cached(), "pipeline should succeed");
        let diagnostics = session.type_diagnostics();
        let deprecations: Vec<_> = diagnostics
            .iter()
            .filter(|d| d.message.contains("'old-fn' is deprecated"))
            .collect();
        assert_eq!(
            deprecations.len(),
            1,
            "expected one deprecation warning, got {diagnostics:?}"
        );
        let range = deprecations[0].range;
        assert_eq!(
            (range.start.line, range.start.character, range.end.character),
            (1, 8, 14),
            "warning should sit on the document's `old-fn` reference"
        );
        let titles = session.code_action_titles(1, 8, 1, 14);
        assert!(
            titles.iter().any(|t| t == "Replace 'old-fn' with 'new-fn'"),
            "expected deprecation quick-fix, got {titles:?}"
        );
    }

    /// The live pipeline must surface deprecation warnings, so that the
    /// `replaced-by` quick-fix is offered in an editor (eu-oaz72.162).
    #[test]
    fn run_pipeline_offers_deprecation_quickfix() {
        let mut session = testing::LspTestSession::new();
        session.set_uri("file:///tmp/eu_lsp_deprecation_test.eu");
        session.run_pipeline(
            "` { replaced-by: \"new-fn\" }\nold-fn(x): x\nnew-fn(x): x\nresult: old-fn(1)\n",
        );
        let titles = session.code_action_titles(3, 0, 3, 20);
        assert!(
            titles.iter().any(|t| t == "Replace 'old-fn' with 'new-fn'"),
            "expected deprecation quick-fix, got {titles:?}"
        );
    }

    /// An unresolvable `prelude:` path must not discard the document's other
    /// diagnostics (eu-oaz72.177, review round 1).
    #[test]
    fn run_pipeline_survives_unloadable_prelude_override() {
        let mut session = testing::LspTestSession::new();
        session.set_uri("file:///tmp/eu_lsp_prelude_unloadable_test.eu");
        session.run_pipeline("{ prelude: \"tests/fixtures/\" }\nbad: str.fmt(255, \"%x\")\n");
        assert!(session.has_cached(), "pipeline should still succeed");
        assert!(
            !session.pipeline_warnings().is_empty(),
            "diagnostics against the default prelude were lost"
        );
    }

    /// A missing `prelude:` path keeps the default-prelude fallback but is
    /// reported, naming the path (eu-oaz72.181).
    #[test]
    fn run_pipeline_reports_missing_prelude_path() {
        let mut session = testing::LspTestSession::new();
        session.set_uri("file:///tmp/eu_lsp_prelude_missing_test.eu");
        session.run_pipeline("{ prelude: \"nope/prelude.eu\" }\nx: 1\n");
        assert!(session.has_cached(), "fallback to the default prelude");
        let msg = session.prelude_error().expect("prelude error recorded");
        assert!(msg.contains("nope/prelude.eu"), "message: {msg}");
    }

    /// The live pipeline must honour a `prelude:` override in the open
    /// document, so the editor's diagnostics match `eu check` (eu-oaz72.177).
    #[test]
    fn run_pipeline_honours_prelude_override() {
        let mut session = testing::LspTestSession::new();
        session.set_uri("file:///tmp/eu_lsp_prelude_override_test.eu");
        session.run_pipeline(
            "{ prelude: \"tests/fixtures/alt-prelude-typed.eu\" }\nbad: alt-show(\"x\")\n",
        );
        assert!(session.has_cached(), "pipeline should succeed");
        assert!(
            session
                .pipeline_warnings()
                .iter()
                .any(|w| w.message.contains("alt-show")),
            "expected a type warning from the overriding prelude, got {:?}",
            session.pipeline_warnings()
        );
    }

    use super::*;

    /// A pipeline error result for `uri` carrying `cancel`.
    fn error_result(uri: &Url, cancel: Arc<AtomicBool>) -> PipelineResult {
        PipelineResult {
            uri: uri.clone(),
            cancel,
            result: Err(PipelineError {
                message: "boom".to_string(),
                range: None,
            }),
        }
    }

    /// Number of publishDiagnostics notifications waiting on `client`.
    fn published(client: &Connection) -> usize {
        client
            .receiver
            .try_iter()
            .filter(|m| matches!(m, Message::Notification(n) if n.method == "textDocument/publishDiagnostics"))
            .count()
    }

    #[test]
    fn stale_pipeline_results_are_not_published() {
        let (server, client) = Connection::memory();
        let (mut state, _rx) = ServerState::new(RefreshSupport::default()).unwrap();
        let uri = Url::parse("file:///stale.eu").unwrap();

        // Document open and current: published.
        state.store.open(uri.clone(), "x: 1\n".to_string());
        let live = Arc::new(AtomicBool::new(false));
        state.apply_pipeline_result(&server, error_result(&uri, live.clone()));
        assert_eq!(published(&client), 1, "current result not published");

        // Superseded by a newer edit (flag set): dropped.
        live.store(true, Ordering::SeqCst);
        state.apply_pipeline_result(&server, error_result(&uri, live));
        assert_eq!(published(&client), 0, "superseded result published");

        // Document closed: dropped.
        state.store.close(&uri);
        let fresh = Arc::new(AtomicBool::new(false));
        state.apply_pipeline_result(&server, error_result(&uri, fresh));
        assert_eq!(published(&client), 0, "result published for closed file");
    }

    /// Pruning drops the declaration of an alias that only an annotation uses.
    #[test]
    fn declared_alias_is_not_an_unknown_type() {
        let uri = Url::parse("file:///tmp/eu_lsp_declared_alias_test.eu").unwrap();
        let text = "` { type-def: \"Point\" type: s\"{x: number}\" }\n\
                    origin: { x: 0 }\n\
                    ` { type: s\"Point → Pointt → number\" }\n\
                    f(p, q): p.x\n\
                    r: f({ x: 1 }, 2)\n";
        let Ok(entry) = run_pipeline(&uri, text, None) else {
            panic!("the file should load");
        };
        let unknown: Vec<&str> = entry
            .warnings
            .iter()
            .map(|w| w.message.as_str())
            .filter(|m| m.starts_with("unknown type"))
            .collect();
        assert_eq!(unknown, ["unknown type 'Pointt'"]);
    }

    /// A missing `prelude:` path is published to the client as an ERROR
    /// diagnostic (eu-oaz72.181).
    #[test]
    fn missing_prelude_path_is_published_as_error_diagnostic() {
        let (server, client) = Connection::memory();
        let (mut state, _rx) = ServerState::new(RefreshSupport::default()).unwrap();
        let uri = Url::parse("file:///tmp/eu_lsp_prelude_publish_test.eu").unwrap();
        let text = "{ prelude: \"nope/prelude.eu\" }\nx: 1\n";
        state.store.open(uri.clone(), text.to_string());
        let Ok(entry) = run_pipeline(&uri, text, None) else {
            panic!("pipeline should fall back to the default prelude");
        };
        state.apply_pipeline_result(
            &server,
            PipelineResult {
                uri: uri.clone(),
                cancel: Arc::new(AtomicBool::new(false)),
                result: Ok(entry),
            },
        );
        let diags: Vec<lsp_types::Diagnostic> = client
            .receiver
            .try_iter()
            .filter_map(|m| match m {
                Message::Notification(n) if n.method == "textDocument/publishDiagnostics" => {
                    serde_json::from_value::<PublishDiagnosticsParams>(n.params).ok()
                }
                _ => None,
            })
            .flat_map(|p| p.diagnostics)
            .collect();
        assert!(
            diags
                .iter()
                .any(|d| d.severity == Some(lsp_types::DiagnosticSeverity::ERROR)
                    && d.message.contains("nope/prelude.eu")),
            "expected an ERROR diagnostic naming the path, got {diags:?}"
        );
    }

    #[test]
    fn cancel_all_flags_every_in_flight_run() {
        let (state, _rx) = ServerState::new(RefreshSupport::default()).unwrap();
        let mut state = state;
        let a = Arc::new(AtomicBool::new(false));
        let b = Arc::new(AtomicBool::new(false));
        state
            .cancel
            .insert(Url::parse("file:///a.eu").unwrap(), a.clone());
        state
            .cancel
            .insert(Url::parse("file:///b.eu").unwrap(), b.clone());
        state.cancel_all();
        assert!(a.load(Ordering::SeqCst) && b.load(Ordering::SeqCst));
    }

    #[test]
    fn server_capabilities_has_text_sync() {
        let caps = server_capabilities();
        assert!(caps.text_document_sync.is_some());
        match caps.text_document_sync.unwrap() {
            TextDocumentSyncCapability::Kind(kind) => {
                assert_eq!(kind, TextDocumentSyncKind::INCREMENTAL);
            }
            _ => panic!("expected TextDocumentSyncKind"),
        }
    }

    #[test]
    fn server_capabilities_has_definition() {
        let caps = server_capabilities();
        assert!(caps.definition_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_hover() {
        let caps = server_capabilities();
        assert!(caps.hover_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_semantic_tokens() {
        let caps = server_capabilities();
        assert!(caps.semantic_tokens_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_formatting() {
        let caps = server_capabilities();
        assert!(caps.document_formatting_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_range_formatting() {
        let caps = server_capabilities();
        assert!(caps.document_range_formatting_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_references() {
        let caps = server_capabilities();
        assert!(caps.references_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_inlay_hints() {
        let caps = server_capabilities();
        assert!(caps.inlay_hint_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_code_actions() {
        let caps = server_capabilities();
        assert!(caps.code_action_provider.is_some());
    }

    #[test]
    fn server_capabilities_has_completion() {
        let caps = server_capabilities();
        assert!(caps.completion_provider.is_some());
        let opts = caps.completion_provider.unwrap();
        assert!(
            opts.trigger_characters
                .as_ref()
                .is_some_and(|tc| tc.contains(&".".to_string())),
            "dot should be a trigger character"
        );
    }
}
