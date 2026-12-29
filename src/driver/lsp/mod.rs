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
pub mod documents;
mod folding;
mod formatting;
mod highlight;
mod hover;
mod inlay_hints;
mod metadata;
mod navigation;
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
use std::panic::AssertUnwindSafe;
use std::path::PathBuf;
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;

use crossbeam_channel::{Receiver, Sender};
use lsp_server::{Connection, ErrorCode, Message, Notification, Request, RequestId, Response};
use lsp_types::{
    notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument,
        Notification as _,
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
    TextDocumentSyncCapability, TextDocumentSyncKind, TextDocumentSyncOptions,
    TextDocumentSyncSaveOptions, Url, WorkspaceEdit,
};

use crate::core::typecheck::types::Type;
use crate::driver::resources::Resources;

use self::debounce::Debouncer;
use self::diagnostics::LineIndex;
use self::documents::{CheckedDocument, DocumentStore, ImportedFile, OpenFiles, TypeEnv};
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
    /// The open documents as the check read them.
    open: OpenFiles,
    /// The cancel flag of the run that produced this result.  It is set
    /// when the document is edited again, closed, or the server shuts
    /// down, so a result delivered after that is stale.
    cancel: Arc<AtomicBool>,
    result: Result<CheckedDocument, PipelineError>,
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
        text_document_sync: Some(TextDocumentSyncCapability::Options(
            TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(TextDocumentSyncKind::INCREMENTAL),
                save: Some(TextDocumentSyncSaveOptions::Supported(true)),
                ..TextDocumentSyncOptions::default()
            },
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
        let lines = LineIndex::new(text);
        let start = usize::from(lines.offset(&range.start));
        let end = usize::from(lines.offset(&range.end));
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

    /// Sender cloned to each background thread for delivering results.
    pipeline_tx: Sender<PipelineResult>,

    /// The persistent thread that debounces pipeline runs.
    debouncer: Debouncer<PipelineJob>,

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
        let prelude_uri = resource_uri("prelude");
        let (pipeline_tx, pipeline_rx) = crossbeam_channel::unbounded();
        let state = Self {
            store: DocumentStore::default(),
            prelude_table: symbol_table::prelude_symbols(&prelude_uri),
            pipeline_tx,
            debouncer: pipeline_debouncer()?,
            refresh,
            next_request_id: 0,
        };
        Ok((state, pipeline_rx))
    }

    /// What the last completed check of a document found.
    ///
    /// The document may have been edited since: stale results remain useful
    /// for hover/completion while a new check runs.
    fn checked(&self, uri: &Url) -> Option<&CheckedDocument> {
        self.store.document(uri)?.checked.as_deref()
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
        if let Some(cached) = self.checked(uri) {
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
        self.checked(uri)
            .iter()
            .flat_map(|cached| cached.imports.iter())
            .map(ImportedUnit::new)
            .collect()
    }

    /// Apply a pipeline result: store it and publish its diagnostics.
    fn apply_pipeline_result(&mut self, connection: &Connection, result: PipelineResult) {
        let uri = result.uri;
        // Drop a stale result: the document was edited again or closed
        // (or the server is shutting down) while the check ran.
        if result.cancel.load(Ordering::SeqCst) {
            return;
        }
        // An import that the last check did not know of may have been edited
        // while this one ran.
        if self.store.is_out_of_date(&result.open, &result.result) {
            self.schedule_check(&uri);
        }
        let Some(document) = self.store.document_mut(&uri) else {
            return;
        };
        document.failed = result.result.is_err();
        let mut diags =
            diagnostics::diagnostics_from_parse_errors(&document.text, &document.parse_errors);
        let version = document.version;
        let pipeline_diagnostic = |error: &PipelineError, severity| lsp_types::Diagnostic {
            range: error.range.unwrap_or_default(),
            severity: Some(severity),
            source: Some("eucalypt-pipeline".to_string()),
            message: error.message.clone(),
            ..Default::default()
        };
        match result.result {
            Ok(checked) => {
                diags.extend(diagnostics::diagnostics_from_type_warnings(
                    &document.text,
                    &checked.warnings,
                    &checked.source_map,
                ));
                // A `prelude:` override that could not be loaded: the
                // default prelude was used, but the user must be told.
                if let Some(err) = &checked.prelude_error {
                    diags.push(pipeline_diagnostic(
                        err,
                        lsp_types::DiagnosticSeverity::ERROR,
                    ));
                }
                document.checked = Some(Rc::new(checked));
                document.is_checked = true;
                publish_diagnostics(connection, uri, version, diags);
                self.request_refreshes(connection);
            }
            Err(err) => {
                eprintln!("pipeline error for {}: {}", uri, err.message);
                // Surface the pipeline error as a diagnostic so the user
                // can see why type checking and import resolution failed.
                diags.push(pipeline_diagnostic(
                    &err,
                    lsp_types::DiagnosticSeverity::WARNING,
                ));
                publish_diagnostics(connection, uri, version, diags);
            }
        }
    }

    /// Ask the client to re-request inlay hints now that pipeline-resolved
    /// types are available. Also try semanticTokens/refresh as some clients
    /// respond to that.  Each is sent only if the client advertises support.
    fn request_refreshes(&mut self, connection: &Connection) {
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

    /// Ask for a check of an open document as it is now, in place of any
    /// that is waiting or running.
    fn schedule_check(&mut self, uri: &Url) {
        let open = self.store.open_files();
        let Some(document) = self.store.document_mut(uri) else {
            return;
        };
        document.cancel.store(true, Ordering::SeqCst);
        document.cancel = Arc::default();
        self.debouncer.schedule(
            uri.clone(),
            PipelineJob {
                uri: uri.clone(),
                text: document.text.to_string(),
                path: uri.to_file_path().ok(),
                open,
                tx: self.pipeline_tx.clone(),
                cancel: document.cancel.clone(),
            },
        );
    }

    /// Check again the open documents that depend on the text of the file
    /// `uri`, which has changed though theirs has not.
    fn schedule_checks_affected_by(&mut self, uri: &Url) {
        for affected in self.store.affected_by(uri) {
            self.schedule_check(&affected);
        }
    }
}

/// Publish what is known to be wrong with a version of a document.
fn publish_diagnostics(
    connection: &Connection,
    uri: Url,
    version: i32,
    diagnostics: Vec<lsp_types::Diagnostic>,
) {
    let params = PublishDiagnosticsParams {
        uri,
        diagnostics,
        version: Some(version),
    };
    let notification = Notification::new(
        lsp_types::notification::PublishDiagnostics::METHOD.to_string(),
        params,
    );
    send_best_effort(connection, Message::Notification(notification));
}

/// The URI of a library that is built into `eu`. If the cache cannot be
/// written, no editor can open it, but the names are still of use.
fn resource_uri(name: &str) -> Url {
    write_resource_to_cache(name).unwrap_or_else(|| {
        Url::parse(&format!("resource:{name}"))
            .unwrap_or_else(|_| Url::parse("file:///prelude.eu").expect("fallback URI"))
    })
}

/// Write a library that is built into `eu` to a file in the user's cache and
/// return its URI, for the editor to open.  Returns `None` if the write
/// fails.
///
/// The shared temporary directory will not do: another user could put a
/// link at a path they can predict, and have the server write through it,
/// or choose what the editor shows as the library.
fn write_resource_to_cache(name: &str) -> Option<Url> {
    let source = Resources::default().get(name)?.clone();
    let dir = crate::import::git::cache_base().ok()?.join("lsp");
    std::fs::create_dir_all(&dir).ok()?;
    let path = dir.join(format!("{name}.eu"));
    // Written beside its place and renamed, so an editor never reads part
    // of a file that another server is writing.
    static WRITES: AtomicUsize = AtomicUsize::new(0);
    let write = WRITES.fetch_add(1, Ordering::Relaxed);
    let partial = dir.join(format!("{name}.eu.{}-{write}", std::process::id()));
    std::fs::write(&partial, &source).ok()?;
    std::fs::rename(&partial, &path).ok()?;
    Url::from_file_path(&path).ok()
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
                        state.store.cancel_all();
                        let resp = Response::new_ok(req.id, ());
                        connection.sender.send(Message::Response(resp))?;
                    }
                    Message::Request(req) => handle_request(&connection, &state, req)?,
                    Message::Notification(notif) if notif.method == Exit::METHOD => {
                        return Ok(if shutdown_requested { 0 } else { 1 });
                    }
                    Message::Notification(notif) => {
                        if !shutdown_requested {
                            handle_notification(&connection, &mut state, notif);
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
                        without_panic("a check", || {
                            state.apply_pipeline_result(&connection, result)
                        });
                    }
                }
            }
        }
    }
}

/// Do `work` for the message `method`, and return `None` if it panics: a bug
/// that one message meets must not end the session.
fn without_panic<T>(method: &str, work: impl FnOnce() -> T) -> Option<T> {
    std::panic::catch_unwind(AssertUnwindSafe(work))
        .inspect_err(|_| eprintln!("internal error in {method}"))
        .ok()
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
        Ok(params) => match without_panic(&req.method, || handler(params)) {
            Some(Ok(result)) => Response::new_ok(req.id, result),
            Some(Err(RenameRefused(reason))) => {
                Response::new_err(req.id, ErrorCode::RequestFailed as i32, reason)
            }
            None => Response::new_err(
                req.id,
                ErrorCode::InternalError as i32,
                format!("internal error in {}", req.method),
            ),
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
fn handle_notification(connection: &Connection, state: &mut ServerState, notif: Notification) {
    // A notification cannot be answered, so params that do not decode
    // are logged and the notification dropped rather than failing the
    // server.
    fn decode<P: serde::de::DeserializeOwned>(notif: Notification) -> Option<P> {
        serde_json::from_value(notif.params)
            .map_err(|e| eprintln!("invalid params for {}: {e}", notif.method))
            .ok()
    }

    let method = notif.method.clone();
    without_panic(&method, || match method.as_str() {
        DidOpenTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_open(connection, state, params);
            }
        }
        DidChangeTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_change(connection, state, params);
            }
        }
        DidSaveTextDocument::METHOD => {
            if let Some(params) = decode::<lsp_types::DidSaveTextDocumentParams>(notif) {
                state.schedule_checks_affected_by(&params.text_document.uri);
            }
        }
        DidCloseTextDocument::METHOD => {
            if let Some(params) = decode(notif) {
                on_document_close(state, params);
            }
        }
        _ => {
            eprintln!("unhandled notification: {method}");
        }
    });
}

/// Handle textDocument/didOpen — store the text, parse, and publish diagnostics.
fn on_document_open(
    connection: &Connection,
    state: &mut ServerState,
    params: lsp_types::DidOpenTextDocumentParams,
) {
    let document = params.text_document;
    state.store.close(&document.uri);
    state
        .store
        .open(document.uri.clone(), document.text, document.version);
    on_text_changed(connection, state, document.uri);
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
) {
    let uri = params.text_document.uri;
    // An edit is to a text, which only `didOpen` gives.
    let Some(document) = state.store.document_mut(&uri) else {
        eprintln!("change to a document that is not open: {uri}");
        return;
    };
    let mut text = document.text.to_string();
    for change in &params.content_changes {
        text = apply_content_change(&text, change);
    }
    document.version = params.text_document.version;
    if *document.text != *text {
        document.text = text.into();
        document.is_checked = false;
        on_text_changed(connection, state, uri);
    }
}

/// Handle textDocument/didClose — forget the document. What imports it is
/// now checked against the file on disk.
fn on_document_close(state: &mut ServerState, params: lsp_types::DidCloseTextDocumentParams) {
    let uri = params.text_document.uri;
    state.store.close(&uri);
    state.schedule_checks_affected_by(&uri);
}

/// Common handler for document open/change: parse, publish parse
/// diagnostics, and ask for a check of the document and of every open one
/// that imports it.
fn on_text_changed(connection: &Connection, state: &mut ServerState, uri: Url) {
    let Some(document) = state.store.document_mut(&uri) else {
        return;
    };
    let parse = crate::syntax::rowan::parse_unit(&document.text);
    document.parse_errors = parse.errors().clone();

    // Publish parse-error diagnostics immediately.
    let diags = diagnostics::diagnostics_from_parse_errors(&document.text, &document.parse_errors);
    publish_diagnostics(connection, uri.clone(), document.version, diags);

    state.schedule_check(&uri);
    state.schedule_checks_affected_by(&uri);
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
    let cached = state.checked(uri);
    let alias_types = cached.as_ref().map(|c| &c.alias_types);
    if let Some(h) = alias_index::hover_for_alias(text, &root, position, &alias_idx, alias_types) {
        return Some(h);
    }

    let table = state.build_symbol_table(uri, text);
    let type_env = state.checked(uri).map(|c| &c.type_env);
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
    let type_env = state.checked(uri).map(|c| &c.type_env);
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

    let imports = state.imported_units(uri);
    let code_actions = actions::code_actions(
        &root,
        &params.range,
        &LineIndex::new(text),
        uri,
        &table,
        &Resolver::new(&root, &imports, &state.prelude_table),
        state
            .store
            .document(uri)
            .filter(|document| document.is_checked)
            .and_then(|document| document.checked.as_deref())
            .map(|c| (c.warnings.as_slice(), &c.source_map)),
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
    let type_env = state.checked(uri).map(|c| &c.type_env);
    let lambda_params = state.checked(uri).map(|c| &c.lambda_params);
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
    /// The open documents, which the check reads in place of their files.
    open: OpenFiles,
    tx: Sender<PipelineResult>,
    cancel: Arc<AtomicBool>,
}

/// Start the debounce thread for pipeline runs: each run that falls due
/// [`debounce::DEBOUNCE_DELAY`] after its document's last edit starts on
/// a worker thread.
fn pipeline_debouncer() -> std::io::Result<Debouncer<PipelineJob>> {
    Debouncer::new(debounce::DEBOUNCE_DELAY, start_pipeline)
}

/// Run a debounced pipeline job on a worker thread, unless it was
/// cancelled while it waited. Called on the debounce thread.
fn start_pipeline(job: PipelineJob) {
    let PipelineJob {
        uri,
        text,
        path,
        open,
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
            let check = || run_pipeline(&text, path.as_deref(), &open);
            let result = without_panic("a check", check).unwrap_or_else(|| {
                Err(PipelineError {
                    message: "internal error: this document could not be checked".to_string(),
                    range: None,
                })
            });
            if cancel.load(Ordering::SeqCst) {
                return;
            }

            let _ = tx.send(PipelineResult {
                uri,
                open,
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

/// Convert a `EucalyptError` into a `PipelineError`, with its place in the
/// open document, `document`. An error in another file, such as an import, has
/// no place there: the message gives the file, and the line and the column if
/// they are known.
fn make_pipeline_error(
    loader: &crate::driver::source::SourceLoader,
    document: &crate::syntax::input::Locator,
    e: &crate::driver::error::EucalyptError,
) -> PipelineError {
    use codespan_reporting::files::Files;
    let files = loader.files();
    let diag = e.to_diagnostic(loader.source_map());
    let label = diag.labels.first().and_then(|label| {
        let start = files.location(label.file_id, label.range.start).ok()?;
        let end = files.location(label.file_id, label.range.end).ok()?;
        Some((label.file_id, start, end))
    });
    match label {
        Some((file, start, end)) if loader.file_id_for(document) == Some(file) => {
            let position = |at: codespan_reporting::files::Location| lsp_types::Position {
                line: (at.line_number - 1) as u32,
                character: (at.column_number - 1) as u32,
            };
            PipelineError {
                message: format!("{e}"),
                range: Some(lsp_types::Range {
                    start: position(start),
                    end: position(end),
                }),
            }
        }
        Some((file, start, _)) => {
            // An error that does not know its place has an empty span at the
            // start of the file.
            let placed = diag.labels.first().is_some_and(|l| l.range != (0..0));
            let place = match files.name(file) {
                Ok(name) if placed => {
                    format!("{name}:{}:{}: ", start.line_number, start.column_number)
                }
                Ok(name) => format!("{name}: "),
                Err(_) => String::new(),
            };
            PipelineError {
                message: format!("{place}{e}"),
                range: None,
            }
        }
        None => PipelineError {
            message: format!("{e}"),
            range: None,
        },
    }
}

/// Run the full SourceLoader pipeline on the given document text.
///
/// Uses `Locator::Buffer` for the primary document so that unsaved
/// editor content is type-checked without requiring a save to disk.
/// Returns extracted data (type env, warnings, source map) since
/// `SourceLoader` is not `Send`.
fn run_pipeline(
    text: &str,
    path: Option<&std::path::Path>,
    open: &OpenFiles,
) -> Result<CheckedDocument, PipelineError> {
    use crate::driver::source::{canonical_path, SourceLoader};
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

    let document = doc_input.locator().clone();
    let mut inputs = vec![prelude, doc_input];
    let new_loader = || {
        let open = open.iter().map(|(k, (_, text))| (k.clone(), text.clone()));
        SourceLoader::new(vec![])
            .without_git_fetch()
            .with_open_files(open.collect())
    };
    let mut loader = new_loader();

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
        prelude_error = Some(make_pipeline_error(&loader, &document, &e));
        // An override that cannot be loaded (e.g. a relative path that does
        // not resolve from the server's working directory) must not cost
        // the document all its diagnostics: discard the half-set override
        // and check against the default prelude, as before.
        loader = new_loader();
    }
    for input in &inputs {
        match loader.load(input) {
            Ok(id) => {
                if std::ptr::eq(input, &inputs[1]) {
                    doc_file_id = Some(id);
                }
            }
            Err(e) => return Err(make_pipeline_error(&loader, &document, &e)),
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
            return Err(make_pipeline_error(&loader, &document, &e));
        }
    }

    if let Err(e) = loader.merge_units(&inputs) {
        return Err(make_pipeline_error(&loader, &document, &e));
    }

    if let Err(e) = loader.cook() {
        return Err(make_pipeline_error(&loader, &document, &e));
    }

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
        return Err(make_pipeline_error(&loader, &document, &e));
    }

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
            let Locator::Fs(path) = loc else {
                return None;
            };
            let source = loader.source_text(loc)?.to_string();
            let (uri, file) = match loader.source_path(loc) {
                Some(found) => {
                    let file = canonical_path(found);
                    let uri = match open.get(&file) {
                        Some((uri, _)) => uri.clone(),
                        None => documents::file_uri(found)?,
                    };
                    (uri, Some(file))
                }
                None => {
                    let library = Resources::library_for_import_path(path)?;
                    (resource_uri(library), None)
                }
            };
            Some(ImportedFile {
                path: path.clone(),
                imported_as: loader.imported_as(path),
                uri,
                file,
                source,
            })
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

    Ok(CheckedDocument {
        type_env,
        lambda_params,
        warnings: result.warnings,
        source_map,
        imports,
        alias_types,
        prelude_error,
    })
}

#[cfg(test)]
mod tests {
    /// The prelude the editor opens is in the user's own cache, where no other
    /// user can put a link in its place.
    #[test]
    fn prelude_is_written_to_the_cache() {
        let uri = write_resource_to_cache("prelude").expect("the prelude is written");
        let path = uri.to_file_path().expect("a file URI");
        let cache = crate::import::git::cache_base().expect("a cache directory");
        assert_eq!(path, cache.join("lsp").join("prelude.eu"));
        let written = std::fs::read_to_string(path).expect("the prelude is there");
        let resources = crate::driver::resources::Resources::default();
        assert_eq!(Some(&written), resources.get("prelude"));
    }

    /// Go to definition opens each imported file where it is: beside the file
    /// that imports it or, failing that, in the working directory. One that is
    /// open need not have been saved.
    #[test]
    fn imported_files_are_at_their_own_paths() {
        let dir = tempfile::tempdir().expect("temp dir");
        let sub = dir.path().join("sub");
        std::fs::create_dir(&sub).unwrap();
        std::fs::write(
            sub.join("m.eu"),
            "{ import: [\"h.eu\", \"new.eu\"] }\nm: h + n\n",
        )
        .unwrap();
        std::fs::write(sub.join("h.eu"), "h: 1\n").unwrap();
        let main = dir.path().join("main.eu");
        let here = "tests/harness/testdata/import_rules/one/h.eu";
        let new = crate::driver::source::canonical_path(&sub.join("new.eu"));
        let new_uri = Url::from_file_path(&new).unwrap();
        let entry = super::run_pipeline(
            &format!("{{ import: [\"sub/m.eu\", \"{here}\"] }}\nx: m\n"),
            Some(&main),
            &HashMap::from([(new, (new_uri.clone(), "n: 1\n".into()))]),
        )
        .unwrap_or_else(|_| panic!("the pipeline succeeds"));
        let opened: Vec<_> = entry.imports.iter().map(|i| i.uri.clone()).collect();
        let expected = [
            sub.join("m.eu"),
            sub.join("h.eu"),
            std::env::current_dir().unwrap().join(here),
        ];
        let expected = expected.map(|path| Url::from_file_path(path).unwrap());
        for uri in expected.into_iter().chain([new_uri]) {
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

    /// An error inside an import has no place in the open document: it is shown
    /// at the start, with the import's own file, line and column. One in the
    /// document is shown where it is (eu-xind0.20).
    #[test]
    fn an_error_in_an_import_is_not_placed_in_the_document() {
        let dir = std::env::temp_dir().join(format!("eu_lsp_err_import_{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("lib.json"), "{\n  \"a\": [1, 2\n}\n").unwrap();
        let main = dir.join("main.eu");
        let mut session = testing::LspTestSession::new();
        session.set_uri(&format!("file://{}", main.display()));
        session.run_pipeline("{ import: \"lib.json\" }\nresult: a\nother: 1\n");
        let diagnostic = |session: &testing::LspTestSession| {
            session
                .diagnostics()
                .into_iter()
                .find(|d| d.source.as_deref() == Some("eucalypt-pipeline"))
                .expect("the pipeline fails")
        };
        let in_import = diagnostic(&session);
        session.run_pipeline("result: 1\nother: ⟦ a: 1 ⟧\n");
        let in_document = diagnostic(&session);
        let _ = std::fs::remove_dir_all(&dir);
        assert_eq!(in_document.range.start.line, 1, "{in_document:?}");
        assert!(!in_document.message.contains("main.eu"), "{in_document:?}");
        assert_eq!(in_import.range, lsp_types::Range::default());
        assert!(
            in_import.message.contains("lib.json:3:1: "),
            "{}",
            in_import.message
        );
    }

    /// The message gives no more of an import error's place than is known: a TOML
    /// file with a `nan` has no line, and a git import not fetched no file.
    #[test]
    fn an_import_error_without_a_place_does_not_invent_one() {
        let dir = tempfile::tempdir().expect("temp dir");
        std::fs::write(dir.path().join("nan.toml"), "a = 1\nb = nan\n").unwrap();
        let main = Url::from_file_path(dir.path().join("main.eu")).unwrap();
        let mut session = testing::LspTestSession::new();
        session.set_uri(main.as_str());
        let mut message = |text: &str| {
            session.run_pipeline(text);
            session
                .diagnostics()
                .into_iter()
                .find(|d| d.source.as_deref() == Some("eucalypt-pipeline"))
                .expect("the pipeline fails")
                .message
        };
        let in_toml = message("{ import: \"nan.toml\" }\nx: 1\n");
        assert!(in_toml.contains("nan.toml: "), "{in_toml}");
        assert!(!in_toml.contains("nan.toml:1"), "{in_toml}");
        let commit = "0123456789012345678901234567890123456789";
        let of_git = message(&format!(
            "{{ import: {{ git: \"https://example.invalid/r\" commit: \"{commit}\" import: \"a.eu\" }} }}\nx: 1\n"
        ));
        assert!(of_git.contains("has not been fetched"), "{of_git}");
        assert!(!of_git.contains("prelude"), "{of_git}");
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
            open: OpenFiles::new(),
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
        state.store.open(uri.clone(), "x: 1\n".to_string(), 1);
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
        let text = "` { type-def: \"Point\" type: s\"{x: number}\" }\n\
                    origin: { x: 0 }\n\
                    ` { type: s\"Point → Pointt → number\" }\n\
                    f(p, q): p.x\n\
                    r: f({ x: 1 }, 2)\n";
        let Ok(entry) = run_pipeline(text, None, &OpenFiles::new()) else {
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
        state.store.open(uri.clone(), text.to_string(), 1);
        let Ok(entry) = run_pipeline(text, None, &OpenFiles::new()) else {
            panic!("pipeline should fall back to the default prelude");
        };
        state.apply_pipeline_result(
            &server,
            PipelineResult {
                uri: uri.clone(),
                open: OpenFiles::new(),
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
        let (mut state, _rx) = ServerState::new(RefreshSupport::default()).unwrap();
        let flags: Vec<_> = ["file:///a.eu", "file:///b.eu"]
            .into_iter()
            .map(|uri| {
                let uri = Url::parse(uri).unwrap();
                state.store.open(uri.clone(), String::new(), 1);
                state.store.document(&uri).unwrap().cancel.clone()
            })
            .collect();
        state.store.cancel_all();
        assert!(flags.iter().all(|flag| flag.load(Ordering::SeqCst)));
    }

    /// A panic in a handler is an error for its request alone.
    #[test]
    fn a_panic_in_a_handler_is_an_error_response() {
        let params = serde_json::json!({
            "textDocument": { "uri": "file:///a.eu" },
            "position": { "line": 0, "character": 0 }
        });
        let request = Request::new(7.into(), "textDocument/hover".to_string(), params);
        let response = respond::<HoverRequest, Option<Hover>>(request, |_| panic!("a bug"));
        assert_eq!(response.id, 7.into());
        let error = response.error.expect("an error");
        assert_eq!(error.code, ErrorCode::InternalError as i32);
        assert!(error.message.contains("textDocument/hover"));
    }

    #[test]
    fn server_capabilities_has_text_sync() {
        let caps = server_capabilities();
        assert!(caps.text_document_sync.is_some());
        match caps.text_document_sync.unwrap() {
            TextDocumentSyncCapability::Options(options) => {
                assert_eq!(options.change, Some(TextDocumentSyncKind::INCREMENTAL));
                assert_eq!(options.open_close, Some(true));
                assert!(options.save.is_some());
            }
            _ => panic!("expected TextDocumentSyncOptions"),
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
