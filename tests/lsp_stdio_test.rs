//! LSP lifecycle tests driving `eu lsp` over stdio.
//!
//! The in-process harness in `lsp_test.rs` calls handlers directly, so it
//! cannot see the transport, the event loop or process exit.  These tests
//! spawn the real binary and speak JSON-RPC to it, as an editor does.

use std::io::{BufReader, Read, Write};
use std::process::{Child, ChildStdin, Command, ExitStatus, Stdio};
use std::sync::{mpsc, Arc, Mutex};
use std::time::{Duration, Instant};

use lsp_server::{Message, Notification, Request, RequestId, Response};
use serde_json::{json, Value};

/// How long to wait for the server to exit once it should. Exiting joins
/// the server's threads, which may be part-way through a type check, so
/// this is as generous as [`PIPELINE_TIMEOUT`]: the 15 s it used to be ran
/// out under a parallel `cargo test` with CPU burners (eu-5zqwo). Only a
/// server that never exits waits this long.
const EXIT_TIMEOUT: Duration = Duration::from_secs(120);

/// How long to wait for a background type check (debug build, prelude
/// compiled from source).
const PIPELINE_TIMEOUT: Duration = Duration::from_secs(120);

/// How long to wait for an ordinary response.
const RESPONSE_TIMEOUT: Duration = Duration::from_secs(30);

/// A document with a type warning: a string where a number is declared.
const TYPE_WARNING_SOURCE: &str = "` { type: \"number\" }\nx: \"a\"\n";

const INLAY_REFRESH: &str = "workspace/inlayHint/refresh";
const SEMANTIC_REFRESH: &str = "workspace/semanticTokens/refresh";

/// How long to wait for the server to exit once its output has closed,
/// before reporting the closed output without an exit status.
const CLOSED_EXIT_TIMEOUT: Duration = Duration::from_secs(10);

/// A client connected to a spawned `eu lsp` process.
struct StdioClient {
    child: Child,
    stdin: Option<ChildStdin>,
    incoming: mpsc::Receiver<Message>,
    /// Why the reader thread stopped reading the server's stdout: end of
    /// file, or the error from an unreadable message. Set before the
    /// thread drops its sender, so a disconnected `incoming` finds it.
    closed: Arc<Mutex<Option<String>>>,
    /// Everything the server has written to stderr so far.
    stderr: Arc<Mutex<Vec<u8>>>,
    /// The thread draining stderr; it ends when the server's stderr closes.
    stderr_thread: Option<std::thread::JoinHandle<()>>,
    /// The capabilities the server advertised when initialised.
    capabilities: Value,
}

impl StdioClient {
    /// Spawn `eu lsp` and complete the initialise handshake, advertising
    /// `capabilities` as the client capabilities.
    fn start(capabilities: Value) -> Self {
        Self::start_with(Command::new(env!("CARGO_BIN_EXE_eu")), capabilities)
    }

    /// As [`Self::start`], with an `eu` whose environment is already set.
    fn start_with(mut eu: Command, capabilities: Value) -> Self {
        let mut child = eu
            .arg("lsp")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("failed to spawn eu lsp");
        let stdin = child.stdin.take();
        let stdout = child.stdout.take().expect("child stdout");
        let mut child_stderr = child.stderr.take().expect("child stderr");
        let stderr = Arc::new(Mutex::new(Vec::new()));
        let stderr_thread = {
            // Drain stderr continuously so the server never blocks on a
            // full pipe, keeping it for the report on a closed stdout.
            let stderr = Arc::clone(&stderr);
            std::thread::spawn(move || {
                let mut buf = [0u8; 4096];
                while let Ok(n) = child_stderr.read(&mut buf) {
                    if n == 0 {
                        break;
                    }
                    stderr.lock().unwrap().extend_from_slice(&buf[..n]);
                }
            })
        };
        let closed = Arc::new(Mutex::new(None));
        let (tx, incoming) = mpsc::channel();
        {
            let closed = Arc::clone(&closed);
            std::thread::spawn(move || {
                let mut reader = BufReader::new(stdout);
                let reason = loop {
                    match Message::read(&mut reader) {
                        Ok(Some(msg)) => {
                            if tx.send(msg).is_err() {
                                return;
                            }
                        }
                        Ok(None) => break "end of file".to_string(),
                        Err(e) => break format!("unreadable message: {e}"),
                    }
                };
                *closed.lock().unwrap() = Some(reason);
            });
        }
        let mut client = Self {
            child,
            stdin,
            incoming,
            closed,
            stderr,
            stderr_thread: Some(stderr_thread),
            capabilities: Value::Null,
        };
        client.request(
            0,
            "initialize",
            json!({ "processId": null, "rootUri": null, "capabilities": capabilities }),
        );
        let resp = client.response_to(0);
        assert!(resp.error.is_none(), "initialize failed: {:?}", resp.error);
        client.capabilities = resp.result.expect("initialize result")["capabilities"].take();
        client.notify("initialized", json!({}));
        client
    }

    fn send(&mut self, msg: Message) {
        let stdin = self.stdin.as_mut().expect("stdin already closed");
        msg.write(stdin).expect("failed to write to server");
        stdin.flush().expect("failed to flush to server");
    }

    fn request(&mut self, id: i32, method: &str, params: Value) {
        self.send(Message::Request(Request::new(
            RequestId::from(id),
            method.to_string(),
            params,
        )));
    }

    fn notify(&mut self, method: &str, params: Value) {
        self.send(Message::Notification(Notification::new(
            method.to_string(),
            params,
        )));
    }

    fn open(&mut self, uri: &str, text: &str) {
        self.notify(
            "textDocument/didOpen",
            json!({ "textDocument": {
                "uri": uri, "languageId": "eucalypt", "version": 1, "text": text
            }}),
        );
    }

    /// Next message from the server, `Err(Timeout)` if none arrives in
    /// `timeout`, or `Err(Disconnected)` once the server's stdout has closed
    /// and every message before it has been taken.
    fn recv(&self, timeout: Duration) -> Result<Message, mpsc::RecvTimeoutError> {
        self.incoming.recv_timeout(timeout)
    }

    /// Describe a server whose stdout has closed: why reading stopped, its
    /// exit status (waiting up to [`CLOSED_EXIT_TIMEOUT`] for it) and its
    /// stderr.
    fn closed_report(&mut self) -> String {
        let reason = self
            .closed
            .lock()
            .unwrap()
            .clone()
            .unwrap_or_else(|| "unknown".to_string());
        let status = match self.wait_exit(CLOSED_EXIT_TIMEOUT) {
            Some(status) => {
                // The server has exited, so its stderr is closed (`eu lsp`
                // starts no children to hold it open): join the drain thread
                // so the last of the output, which says why it stopped, is in.
                if let Some(thread) = self.stderr_thread.take() {
                    let _ = thread.join();
                }
                // `ExitStatus`'s Display differs by platform ("exit code" on
                // Windows); give the code the same way everywhere, and fall
                // back to Display only where there is none (a Unix signal).
                match status.code() {
                    Some(code) => format!("exit status: {code}"),
                    None => format!("{status}"),
                }
            }
            None => format!("exit status: still running after {CLOSED_EXIT_TIMEOUT:?}"),
        };
        let stderr = String::from_utf8_lossy(&self.stderr.lock().unwrap()).into_owned();
        format!("server output closed ({reason}); {status}; stderr:\n{stderr}")
    }

    /// Collect messages until `stop` matches one (inclusive), panicking
    /// on timeout, or with the server's exit status and stderr if its
    /// output closes first.
    fn collect_until(
        &mut self,
        timeout: Duration,
        stop: impl Fn(&Message) -> bool,
    ) -> Vec<Message> {
        let deadline = Instant::now() + timeout;
        let mut seen = vec![];
        loop {
            let remaining = deadline.saturating_duration_since(Instant::now());
            let msg = match self.recv(remaining) {
                Ok(msg) => msg,
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    panic!("timed out; messages so far: {seen:#?}")
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => {
                    let report = self.closed_report();
                    panic!("{report}\nmessages so far: {seen:#?}")
                }
            };
            let done = stop(&msg);
            seen.push(msg);
            if done {
                return seen;
            }
        }
    }

    /// Wait for the response to request `id`.
    fn response_to(&mut self, id: i32) -> Response {
        let id = RequestId::from(id);
        let msgs = self.collect_until(
            RESPONSE_TIMEOUT,
            |m| matches!(m, Message::Response(r) if r.id == id),
        );
        match msgs.into_iter().last() {
            Some(Message::Response(r)) => r,
            other => unreachable!("collect_until returned {other:?}"),
        }
    }

    /// Wait (reading nothing further from the client) for the type-check
    /// diagnostic of `uri`, returning every message seen up to it.
    fn await_type_diagnostics(&mut self, uri: &str) -> Vec<Message> {
        self.collect_until(PIPELINE_TIMEOUT, |m| is_type_diagnostic_for(m, uri))
    }

    /// Wait for the process to exit, returning its status, or `None` if
    /// it is still running after `timeout`.
    fn wait_exit(&mut self, timeout: Duration) -> Option<ExitStatus> {
        let deadline = Instant::now() + timeout;
        while Instant::now() < deadline {
            if let Some(status) = self.child.try_wait().expect("try_wait") {
                return Some(status);
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        None
    }
}

impl Drop for StdioClient {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// True if `msg` publishes a diagnostic from the type checker for `uri`.
fn is_type_diagnostic_for(msg: &Message, uri: &str) -> bool {
    let Message::Notification(n) = msg else {
        return false;
    };
    n.method == "textDocument/publishDiagnostics"
        && n.params["uri"] == uri
        && n.params["diagnostics"]
            .as_array()
            .is_some_and(|ds| ds.iter().any(|d| d["source"] == "eucalypt-types"))
}

/// Methods of the server-to-client requests among `msgs`.
fn server_request_methods(msgs: &[Message]) -> Vec<String> {
    msgs.iter()
        .filter_map(|m| match m {
            Message::Request(r) => Some(r.method.clone()),
            _ => None,
        })
        .collect()
}

/// A file URI for a document that need not exist on disk.
fn doc_uri(name: &str) -> String {
    let path = std::env::temp_dir().join("eu-lsp-stdio-test").join(name);
    lsp_types::Url::from_file_path(path)
        .expect("absolute temp path")
        .to_string()
}

fn hover_params(uri: &str) -> Value {
    json!({ "textDocument": { "uri": uri }, "position": { "line": 1, "character": 0 } })
}

// ── The client itself ────────────────────────────────────────────────────────

/// eu-nupip: a server whose stdout closes before it answers must be
/// reported as closed, with its exit status and stderr, not as a timeout,
/// so a flaky early exit under load can be diagnosed from the failure.
/// A malformed frame makes `eu lsp` stop with an error on stderr and a
/// non-zero status, which is the report's real case.
#[test]
fn closed_server_output_is_reported_with_exit_status_and_stderr() {
    let mut client = StdioClient::start(json!({}));
    {
        let stdin = client.stdin.as_mut().expect("stdin");
        stdin
            .write_all(b"Not-A-Header\r\n\r\n")
            .expect("write malformed frame");
        stdin.flush().expect("flush");
    }
    let started = Instant::now();
    let panic = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        // Nothing was asked: the only way out is the closed output.
        client.response_to(1);
    }))
    .expect_err("response_to returned although the server stopped");
    let message = panic.downcast_ref::<String>().cloned().unwrap_or_default();
    assert!(
        message.starts_with("server output closed (end of file); "),
        "unexpected panic message: {message}"
    );
    assert!(
        message.contains("; exit status: 2;"),
        "exit status not collected: {message}"
    );
    assert!(
        message.contains("LSP server error: malformed header"),
        "server stderr not in the report: {message}"
    );
    assert!(
        started.elapsed() < RESPONSE_TIMEOUT,
        "waited for the response timeout instead of seeing the close"
    );
}

// ── Exit ─────────────────────────────────────────────────────────────────────

/// Regression (eu-oaz72.9): after shutdown + exit the server hung joining
/// its I/O threads, because the main loop only borrowed the connection and
/// the stdout writer thread never ended.  Stdin stays open throughout.
#[test]
fn exits_zero_after_shutdown_and_exit() {
    let mut client = StdioClient::start(json!({}));
    client.request(1, "shutdown", Value::Null);
    let resp = client.response_to(1);
    assert!(resp.error.is_none(), "shutdown failed: {:?}", resp.error);
    client.notify("exit", Value::Null);
    let status = client
        .wait_exit(EXIT_TIMEOUT)
        .expect("server did not exit after shutdown + exit");
    assert_eq!(status.code(), Some(0));
}

/// Regression (eu-oaz72.9): closing stdin did not stop the server.
#[test]
fn exits_zero_when_stdin_closes() {
    let mut client = StdioClient::start(json!({}));
    client.stdin = None;
    let status = client
        .wait_exit(EXIT_TIMEOUT)
        .expect("server did not exit after stdin closed");
    assert_eq!(status.code(), Some(0));
}

/// The LSP specification: `exit` without a prior `shutdown` exits 1.
#[test]
fn exit_without_shutdown_exits_one() {
    let mut client = StdioClient::start(json!({}));
    client.notify("exit", Value::Null);
    let status = client
        .wait_exit(EXIT_TIMEOUT)
        .expect("server did not exit on exit notification");
    assert_eq!(status.code(), Some(1));
}

/// Requests after `shutdown` are answered with InvalidRequest, and the
/// server still exits cleanly on `exit`.
#[test]
fn requests_after_shutdown_are_rejected() {
    let mut client = StdioClient::start(json!({}));
    client.request(1, "shutdown", Value::Null);
    client.response_to(1);
    client.request(2, "textDocument/hover", hover_params(&doc_uri("after.eu")));
    let resp = client.response_to(2);
    let err = resp.error.expect("request after shutdown was not rejected");
    assert_eq!(err.code, lsp_server::ErrorCode::InvalidRequest as i32);
    client.notify("exit", Value::Null);
    let status = client.wait_exit(EXIT_TIMEOUT).expect("server did not exit");
    assert_eq!(status.code(), Some(0));
}

// ── Diagnostics ──────────────────────────────────────────────────────────────

/// Regression (eu-oaz72.9): background type-check results were only
/// applied when another client message arrived, so an idle client never
/// saw type diagnostics.  The client sends nothing after didOpen.
#[test]
fn type_diagnostics_published_without_client_traffic() {
    let mut client = StdioClient::start(json!({}));
    let uri = doc_uri("idle.eu");
    client.open(&uri, TYPE_WARNING_SOURCE);
    client.await_type_diagnostics(&uri);
}

// ── Invalid params ───────────────────────────────────────────────────────────

/// Regression (eu-oaz72.9): a request whose params did not decode
/// terminated the server.  It now gets InvalidParams and the server
/// carries on, as it does after a notification with bad params.
#[test]
fn invalid_params_answered_with_invalid_params_error() {
    let mut client = StdioClient::start(json!({}));
    client.request(1, "textDocument/hover", json!({ "bogus": true }));
    let resp = client.response_to(1);
    let err = resp.error.expect("invalid params were not rejected");
    assert_eq!(err.code, lsp_server::ErrorCode::InvalidParams as i32);

    client.notify("textDocument/didOpen", json!({ "bogus": true }));

    let uri = doc_uri("alive.eu");
    client.open(&uri, "x: 1\n");
    client.request(
        2,
        "textDocument/documentSymbol",
        json!({ "textDocument": { "uri": uri } }),
    );
    let resp = client.response_to(2);
    assert!(resp.error.is_none(), "server failed after bad params");
    let symbols = resp.result.expect("documentSymbol result");
    assert_eq!(symbols[0]["name"], "x", "unexpected symbols: {symbols}");
}

// ── Every request ────────────────────────────────────────────────────────────

/// The document the requests below are about.
const EVERY_REQUEST_SOURCE: &str = concat!(
    "one: 1\n",
    "two: ⟦ one ⟧\n",
    "three: {\n",
    "  a:   one\n",
    "}\n",
    "⟦ x ⟧: x\n",
    "f(n): n\n",
    "four: f(three.a)\n",
    "(a +++ b): a\n",
);

/// The requests that each capability stands for, with their params beyond
/// the document, and a part of the answer: a JSON pointer, in which `{uri}`
/// is the document's, and its value.
fn requests_for(capability: &str) -> Vec<(&'static str, Value, &'static str, Value)> {
    let range = |line: u32, from: u32, to: u32| {
        json!({
            "start": { "line": line, "character": from },
            "end": { "line": line, "character": to }
        })
    };
    let options = json!({ "tabSize": 2, "insertSpaces": true });
    // `one` where it is used, in line 1.
    let on_use = json!({ "position": { "line": 1, "character": 8 } });
    let whole = json!({
        "start": { "line": 0, "character": 0 },
        "end": { "line": 9, "character": 0 }
    });
    match capability {
        "documentSymbolProvider" => vec![(
            "textDocument/documentSymbol",
            json!({}),
            "/2/children/0/name",
            json!("a"),
        )],
        "foldingRangeProvider" => vec![(
            "textDocument/foldingRange",
            json!({}),
            "/0/startLine",
            json!(2),
        )],
        "selectionRangeProvider" => vec![(
            "textDocument/selectionRange",
            json!({ "positions": [{ "line": 1, "character": 8 }] }),
            "/0/range",
            range(1, 7, 10),
        )],
        "definitionProvider" => vec![("textDocument/definition", on_use, "/range", range(0, 0, 3))],
        "hoverProvider" => vec![(
            "textDocument/hover",
            on_use,
            "/contents/kind",
            json!("markdown"),
        )],
        "completionProvider" => vec![(
            "textDocument/completion",
            json!({ "position": { "line": 7, "character": 14 } }),
            "/0/label",
            json!("a"),
        )],
        "semanticTokensProvider" => vec![(
            "textDocument/semanticTokens/full",
            json!({}),
            "/data/2",
            json!(3),
        )],
        "documentFormattingProvider" => vec![(
            "textDocument/formatting",
            json!({ "options": options }),
            "/0/range/start/line",
            json!(0),
        )],
        "documentRangeFormattingProvider" => vec![(
            "textDocument/rangeFormatting",
            json!({ "options": options, "range": range(3, 0, 10) }),
            "/0/range/start/line",
            json!(2),
        )],
        "referencesProvider" => vec![(
            "textDocument/references",
            json!({
                "position": { "line": 1, "character": 8 },
                "context": { "includeDeclaration": false }
            }),
            "/0/range",
            range(1, 7, 10),
        )],
        "codeActionProvider" => vec![(
            "textDocument/codeAction",
            json!({ "range": range(0, 0, 0), "context": { "diagnostics": [] } }),
            "/0/edit/changes/{uri}/0/newText",
            json!("` { type: \"<type>\" }\n"),
        )],
        "inlayHintProvider" => vec![(
            "textDocument/inlayHint",
            json!({ "range": whole }),
            "/0/label",
            json!(": binary"),
        )],
        "documentHighlightProvider" => vec![(
            "textDocument/documentHighlight",
            json!({ "position": { "line": 1, "character": 5 } }),
            "/1/range",
            range(1, 11, 12),
        )],
        "renameProvider" => vec![
            (
                "textDocument/prepareRename",
                on_use.clone(),
                "/range",
                range(1, 7, 10),
            ),
            (
                "textDocument/rename",
                json!({ "position": on_use["position"], "newName": "uno" }),
                "/changes/{uri}/1/range",
                range(1, 7, 10),
            ),
        ],
        other => panic!("the server advertises `{other}`: add its requests here"),
    }
}

/// Every request the server advertises works over a real connection. An
/// answer is checked in one place only: what each should hold is for the
/// tests of its handler.
#[test]
fn every_advertised_request_is_answered() {
    let mut client = StdioClient::start(json!({}));
    let uri = doc_uri("every-request.eu");
    client.open(&uri, EVERY_REQUEST_SOURCE);

    let capabilities = client.capabilities.as_object().expect("capabilities");
    let advertised: Vec<String> = capabilities
        .keys()
        .filter(|name| *name != "textDocumentSync")
        .cloned()
        .collect();
    let mut id = 0;
    for capability in advertised {
        for (method, mut params, pointer, expected) in requests_for(&capability) {
            id += 1;
            params["textDocument"] = json!({ "uri": uri });
            client.request(id, method, params);
            let response = client.response_to(id);
            assert!(response.error.is_none(), "{method}: {:?}", response.error);
            let result = response.result.unwrap_or_default();
            let pointer = pointer.replace("{uri}", &uri.replace('~', "~0").replace('/', "~1"));
            let found = result
                .pointer(&pointer)
                .unwrap_or_else(|| panic!("{method}: no {pointer} in {result}"));
            assert_eq!(*found, expected, "{method}: {pointer} of {result}");
        }
    }
    assert!(id >= 15, "only {id} requests were advertised");
}

// ── Rename ───────────────────────────────────────────────────────────────────

/// Editors show the message of an error response, so a rename that is
/// refused must say why in one, from either request.
#[test]
fn rename_is_prepared_applied_and_refused_with_a_reason() {
    let mut client = StdioClient::start(json!({}));
    let uri = doc_uri("rename.eu");
    client.open(
        &uri,
        "one: 1\ntwo: one\nf(o): o.(two)\n` { type: \"[Num]\" type-def: \"Num\" } n: 1\n",
    );
    let at = |line: u32| {
        json!({
            "textDocument": { "uri": uri },
            "position": { "line": line, "character": 0 }
        })
    };
    let rename = |line: u32| {
        let mut params = at(line);
        params["newName"] = json!("uno");
        params
    };

    client.request(1, "textDocument/prepareRename", at(0));
    let prepared = client.response_to(1).result.expect("prepareRename result");
    assert_eq!(prepared["placeholder"], "one", "unexpected: {prepared}");

    client.request(2, "textDocument/rename", rename(0));
    let edit = client.response_to(2).result.expect("rename result");
    let edits = &edit["changes"][&uri];
    assert_eq!(
        edits.as_array().map(Vec::len),
        Some(2),
        "unexpected: {edit}"
    );
    assert_eq!(edits[1]["newText"], "uno");
    assert_eq!(
        edits[1]["range"],
        json!({
            "start": { "line": 1, "character": 5 },
            "end": { "line": 1, "character": 8 }
        })
    );

    client.request(3, "textDocument/prepareRename", at(1));
    client.request(4, "textDocument/rename", rename(1));
    for id in [3, 4] {
        let error = client.response_to(id).error.expect("a refusal");
        assert_eq!(error.code, lsp_server::ErrorCode::RequestFailed as i32);
        assert!(
            error.message.contains("may or may not refer"),
            "unexpected message: {}",
            error.message
        );
    }

    // A type alias, in the text of a type.
    let mut alias = at(3);
    alias["position"]["character"] = json!(12);
    client.request(5, "textDocument/prepareRename", alias.clone());
    let prepared = client.response_to(5).result.expect("prepareRename result");
    assert_eq!(prepared["placeholder"], "Num", "unexpected: {prepared}");
    alias["newName"] = json!("Number");
    client.request(6, "textDocument/rename", alias);
    let edit = client.response_to(6).result.expect("rename result");
    assert_eq!(edit["changes"][&uri].as_array().map(Vec::len), Some(2));
}

// ── Crashes ──────────────────────────────────────────────────────────────────

/// A document checked on a pipeline thread overflows that thread's stack, and
/// the crash report names the cause (eu-92f0m.8).
///
/// Nesting is limited to what the stack holds, so the thread is given a much
/// smaller one, which only a debug build allows.
#[cfg(all(any(target_os = "linux", target_os = "macos"), debug_assertions))]
#[test]
fn pipeline_stack_overflow_is_named_in_the_crash_report() {
    let mut eu = Command::new(env!("CARGO_BIN_EXE_eu"));
    eu.env("EU_TEST_LSP_STACK_KIB", "1024");
    let mut client = StdioClient::start_with(eu, json!({}));
    let source = format!("r: {}1{}\n", "[".repeat(2_000), "]".repeat(2_000));
    client.open(&doc_uri("overflow.eu"), &source);
    loop {
        match client.recv(PIPELINE_TIMEOUT) {
            Ok(_) => {}
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
            Err(mpsc::RecvTimeoutError::Timeout) => panic!("the server did not crash"),
        }
    }
    let report = client.closed_report();
    assert!(report.contains("Cause: stack overflow"), "{report}");
}

// ── Refresh requests ─────────────────────────────────────────────────────────

/// Open a document, wait for its type diagnostics, then shut down,
/// returning the methods of every server-to-client request seen before
/// the shutdown response.  The refreshes for a pipeline result are sent
/// straight after its diagnostics, so any would precede that response.
fn refresh_requests_with(capabilities: Value) -> Vec<String> {
    let mut client = StdioClient::start(capabilities);
    let uri = doc_uri("refresh.eu");
    client.open(&uri, TYPE_WARNING_SOURCE);
    let mut msgs = client.await_type_diagnostics(&uri);
    client.request(99, "shutdown", Value::Null);
    let id = RequestId::from(99);
    msgs.extend(client.collect_until(
        RESPONSE_TIMEOUT,
        |m| matches!(m, Message::Response(r) if r.id == id),
    ));
    server_request_methods(&msgs)
}

/// Regression (eu-oaz72.9): refresh requests were sent to clients that
/// had not advertised support for them.
#[test]
fn no_refresh_requests_without_client_support() {
    let methods = refresh_requests_with(json!({}));
    assert!(
        !methods
            .iter()
            .any(|m| m == INLAY_REFRESH || m == SEMANTIC_REFRESH),
        "refresh sent to a client without support: {methods:?}"
    );
}

#[test]
fn refresh_requests_sent_when_client_supports_them() {
    let methods = refresh_requests_with(json!({ "workspace": {
        "inlayHint": { "refreshSupport": true },
        "semanticTokens": { "refreshSupport": true }
    }}));
    assert!(
        methods.iter().any(|m| m == INLAY_REFRESH),
        "no inlay hint refresh: {methods:?}"
    );
    assert!(
        methods.iter().any(|m| m == SEMANTIC_REFRESH),
        "no semantic tokens refresh: {methods:?}"
    );
}

/// Each refresh is gated on its own capability.
#[test]
fn inlay_refresh_only_when_only_inlay_supported() {
    let methods = refresh_requests_with(json!({ "workspace": {
        "inlayHint": { "refreshSupport": true }
    }}));
    assert!(methods.iter().any(|m| m == INLAY_REFRESH), "{methods:?}");
    assert!(
        !methods.iter().any(|m| m == SEMANTIC_REFRESH),
        "{methods:?}"
    );
}

// ── Robustness (eu-oaz72.107) ────────────────────────────────────────────────

/// Decision (eu-oaz72.107): a failed send of diagnostics or a refresh
/// request is ignored, not fatal.  The client closes its read end of the
/// server's stdout but keeps the session open; the server must stay up
/// until stdin closes (reporting the transport failure then), rather than dying with exit 2 on
/// on the first failed diagnostics send.
#[test]
fn failed_diagnostics_send_does_not_end_server() {
    let mut child = Command::new(env!("CARGO_BIN_EXE_eu"))
        .arg("lsp")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("failed to spawn eu lsp");
    let mut stdin = child.stdin.take().expect("stdin");
    let stdout = child.stdout.take().expect("stdout");
    let mut stderr = BufReader::new(child.stderr.take().expect("stderr"));

    let mut reader = BufReader::new(stdout);
    let init = Request::new(
        RequestId::from(0),
        "initialize".to_string(),
        json!({ "processId": null, "rootUri": null, "capabilities": {} }),
    );
    Message::Request(init).write(&mut stdin).unwrap();
    let _ = Message::read(&mut reader)
        .expect("read")
        .expect("init reply");
    Message::Notification(Notification::new("initialized".to_string(), json!({})))
        .write(&mut stdin)
        .unwrap();
    // The client stops reading the server's output.
    drop(reader);

    let uri = doc_uri("send-fails.eu");
    let open = Notification::new(
        "textDocument/didOpen".to_string(),
        json!({ "textDocument": {
            "uri": uri, "languageId": "eucalypt", "version": 1, "text": TYPE_WARNING_SOURCE
        }}),
    );
    Message::Notification(open).write(&mut stdin).unwrap();
    stdin.flush().unwrap();

    // Wait for the server to report a dropped message (it has tried and
    // failed to publish), then check it is still running.
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let mut line = String::new();
        while std::io::BufRead::read_line(&mut stderr, &mut line).unwrap_or(0) > 0 {
            if line.contains("dropped message") {
                let _ = tx.send(());
            }
            line.clear();
        }
    });
    rx.recv_timeout(PIPELINE_TIMEOUT)
        .expect("server never reported a dropped send (did it exit?)");
    // Give a (wrongly) fatal send time to take the process down.
    std::thread::sleep(Duration::from_millis(500));
    assert!(
        child.try_wait().expect("try_wait").is_none(),
        "server exited after a failed diagnostics send"
    );

    drop(stdin);
    let deadline = Instant::now() + EXIT_TIMEOUT;
    let status = loop {
        if let Some(s) = child.try_wait().expect("try_wait") {
            break s;
        }
        assert!(
            Instant::now() < deadline,
            "server did not exit on stdin EOF"
        );
        std::thread::sleep(Duration::from_millis(20));
    };
    // The writer thread's broken-pipe error surfaces when the I/O threads
    // are joined, as a transport failure (exit 2, see docs/reference/cli.md).
    assert_eq!(status.code(), Some(2));
}

/// Shutdown cancels background checks still debouncing: shutdown then
/// exit straight after didOpen ends promptly with 0 and publishes no
/// type diagnostics afterwards.
#[test]
fn shutdown_with_pending_check_exits_cleanly() {
    let mut client = StdioClient::start(json!({}));
    let uri = doc_uri("pending.eu");
    client.open(&uri, TYPE_WARNING_SOURCE);
    client.request(1, "shutdown", Value::Null);
    let _ = client.response_to(1);
    client.notify("exit", Value::Null);
    let status = client.wait_exit(EXIT_TIMEOUT).expect("server did not exit");
    assert_eq!(status.code(), Some(0));
}

/// A malformed message makes the stdin reader thread fail; the server
/// then exits 2 (documented in docs/reference/cli.md).
#[test]
fn reader_thread_failure_exits_two() {
    let mut client = StdioClient::start(json!({}));
    let stdin = client.stdin.as_mut().expect("stdin");
    stdin
        .write_all(b"Content-Length: 5\r\n\r\nnot{}")
        .expect("write");
    stdin.flush().expect("flush");
    let status = client.wait_exit(EXIT_TIMEOUT).expect("server did not exit");
    assert_eq!(status.code(), Some(2));
}

/// Opening a file does not fetch its git imports: the diagnostics say that
/// one has not been fetched. Once a run has fetched it, it is read.
#[test]
fn opening_a_file_does_not_fetch_its_git_imports() {
    let git = |args: &[&str], dir: &std::path::Path| {
        let output = Command::new("git")
            .args(["-c", "user.name=test", "-c", "user.email=test@example.com"])
            .args(args)
            .current_dir(dir)
            .output()
            .expect("git runs");
        assert!(output.status.success(), "{output:?}");
        String::from_utf8(output.stdout).unwrap().trim().to_string()
    };
    let repository = tempfile::tempdir().unwrap();
    std::fs::write(repository.path().join("lib.eu"), "helper(x): x\n").unwrap();
    git(&["init", "-q"], repository.path());
    git(&["add", "lib.eu"], repository.path());
    git(&["commit", "-q", "-m", "add lib"], repository.path());
    let commit = git(&["rev-parse", "HEAD"], repository.path());
    let source = format!(
        "{{ import: {{ git: \"file://{}\" commit: \"{commit}\" import: \"lib.eu\" }} }}\n\
         ` {{ type: \"number\" }}\nx: \"a\"\ny: helper(1)\n",
        repository.path().display().to_string().replace('\\', "/")
    );

    let home = tempfile::tempdir().unwrap();
    let eu = || {
        let mut eu = Command::new(env!("CARGO_BIN_EXE_eu"));
        eu.env("EU_CACHE_HOME", home.path())
            .env("HOME", home.path());
        eu
    };
    // The diagnostics from the pipeline, which come after an empty set from
    // the parser.
    let diagnostics = || {
        let mut client = StdioClient::start_with(eu(), json!({}));
        let uri = doc_uri("git-import.eu");
        client.open(&uri, &source);
        let deadline = Instant::now() + Duration::from_secs(60);
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            let message = client.recv(left).expect("diagnostics from the pipeline");
            if let Message::Notification(n) = message {
                let found = &n.params["diagnostics"];
                if n.params["uri"] == uri.as_str()
                    && found.as_array().is_some_and(|d| !d.is_empty())
                {
                    return found.to_string();
                }
            }
        }
    };

    let before = diagnostics();
    assert!(before.contains("has not been fetched"), "{before}");
    assert!(!home.path().join(".eu/cache/git").exists());

    let subject = home.path().join("subject.eu");
    std::fs::write(&subject, &source).unwrap();
    let output = eu().arg(&subject).output().unwrap();
    assert!(output.status.success(), "{output:?}");

    let after = diagnostics();
    assert!(after.contains("eucalypt-types"), "{after}");
    assert!(!after.contains("fetched"), "{after}");
}

/// The names of a library that is built into `eu` are known even if the
/// cache, where the editor would open it from, cannot be written.
#[test]
fn a_library_is_known_without_a_cache() {
    let file = tempfile::NamedTempFile::new().unwrap();
    let mut eu = Command::new(env!("CARGO_BIN_EXE_eu"));
    eu.env("EU_CACHE_HOME", file.path().join("cache"));
    let mut client = StdioClient::start_with(eu, json!({}));
    let uri = doc_uri("library.eu");
    let source = "{ import: \"lens.eu\" }\n` { type: \"number\" }\nx: \"a\"\ny: view(1)\n";
    client.open(&uri, source);
    client.await_type_diagnostics(&uri);
    let place = json!({
        "textDocument": { "uri": uri },
        "position": { "line": 3, "character": 4 }
    });
    client.request(1, "textDocument/definition", place);
    let found = client.response_to(1).result.expect("a definition");
    assert_eq!(found["uri"], "resource:lens", "{found}");
}
