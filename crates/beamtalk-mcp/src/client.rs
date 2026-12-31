// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Async WebSocket client for the beamtalk REPL JSON protocol (ADR 0020).
//!
//! **DDD Context:** Language Service / Interactive Development
//!
//! Connects to a running REPL server and sends/receives
//! JSON messages over WebSocket with cookie authentication.

use std::sync::Arc;
use std::sync::atomic::{AtomicU16, AtomicU64, Ordering};
use std::time::Duration;

pub use beamtalk_repl_protocol::ReplResponse;
use beamtalk_repl_protocol::frame_limit;
use beamtalk_repl_protocol::handshake;
use beamtalk_repl_protocol::ws_client;
use beamtalk_repl_protocol::{Author, AuthorKind, FileChange, PropertyOptions, RequestBuilder};
use futures_util::SinkExt;
use tokio::sync::Mutex;
use tokio_tungstenite::tungstenite::Message;
use tracing::instrument;

use beamtalk_repl_protocol::call::{CallError, CallTimeouts, Link, call};
use beamtalk_repl_protocol::connection::{Connection, discard_pushes};

/// The `ChangeLog` author of an MCP `save_method` (ADR 0082: MCP saves are
/// `agent`, not the connection's own `repl`/human).
const MCP_SAVE_METHOD_AUTHOR: Author<'static> = Author {
    name: "mcp:save_method",
    kind: AuthorKind::Agent,
};

/// The `ChangeLog` author of an MCP `try_method`.
const MCP_TRY_METHOD_AUTHOR: Author<'static> = Author {
    name: "mcp:try_method",
    kind: AuthorKind::Agent,
};

/// The `ChangeLog` author of an MCP `save_class`.
const MCP_SAVE_CLASS_AUTHOR: Author<'static> = Author {
    name: "mcp:save_class",
    kind: AuthorKind::Agent,
};

/// The `ChangeLog` author of an MCP `change_class_comment`.
const MCP_CHANGE_CLASS_COMMENT_AUTHOR: Author<'static> = Author {
    name: "mcp:change_class_comment",
    kind: AuthorKind::Agent,
};

/// The `ChangeLog` author of an MCP `change_file`.
const MCP_CHANGE_FILE_AUTHOR: Author<'static> = Author {
    name: "mcp:change_file",
    kind: AuthorKind::Agent,
};

/// The `ChangeLog` authors of the MCP refactor tools (BT-5728).
const MCP_REMOVE_METHOD_AUTHOR: Author<'static> = Author {
    name: "mcp:remove_method",
    kind: AuthorKind::Agent,
};
const MCP_REMOVE_CLASS_AUTHOR: Author<'static> = Author {
    name: "mcp:remove_class",
    kind: AuthorKind::Agent,
};
const MCP_RENAME_CLASS_AUTHOR: Author<'static> = Author {
    name: "mcp:rename_class",
    kind: AuthorKind::Agent,
};
const MCP_RENAME_METHOD_AUTHOR: Author<'static> = Author {
    name: "mcp:rename_method",
    kind: AuthorKind::Agent,
};

/// Default timeout for REPL I/O operations.
const REPL_IO_TIMEOUT: Duration = Duration::from_secs(30);

/// Timeout for `load-project`, which fetches and compiles the dependencies that
/// changed. The workspace gives up on that build after 10 minutes and says so.
const LOAD_PROJECT_IO_TIMEOUT: Duration = Duration::from_mins(11);

/// Timeout for `eval` operations.
///
/// Defaults to [`REPL_IO_TIMEOUT`] (30 s); `BEAMTALK_MCP_EVAL_TIMEOUT`
/// (seconds) raises or lowers it for the whole server, and the `evaluate`
/// tool's `timeout_secs` overrides it per call.
fn eval_io_timeout() -> Duration {
    static CACHED: std::sync::OnceLock<Duration> = std::sync::OnceLock::new();
    *CACHED.get_or_init(|| {
        std::env::var("BEAMTALK_MCP_EVAL_TIMEOUT")
            .ok()
            .and_then(|s| s.parse::<u64>().ok())
            .filter(|&secs| secs > 0)
            .map_or(REPL_IO_TIMEOUT, Duration::from_secs)
    })
}

/// Timeout for a commit. It can make a branch first, and git runs the hooks of both; the
/// workspace stops each after less than a minute.
const COMMIT_TIMEOUT: Duration = Duration::from_mins(3);

/// Timeout for a push. The workspace gives the remote two minutes to answer and the push, with the
/// repository's hook, 15.
const PUSH_TIMEOUT: Duration = Duration::from_mins(20);

/// Timeout for test operations, which can run large suites.
///
/// Defaults to 120 seconds, configurable via `BEAMTALK_MCP_TEST_TIMEOUT`
/// environment variable (value in seconds).
fn test_io_timeout() -> Duration {
    static CACHED: std::sync::OnceLock<Duration> = std::sync::OnceLock::new();
    *CACHED.get_or_init(|| {
        parse_test_io_timeout(std::env::var("BEAMTALK_MCP_TEST_TIMEOUT").ok().as_deref())
    })
}

/// The request that runs the tests of `class`, of `file`, or all.
pub fn test_request(
    class: Option<&str>,
    file: Option<&str>,
    profile: bool,
    property: &PropertyOptions,
) -> serde_json::Value {
    let request = match (class, file) {
        (Some(class), _) => RequestBuilder::test_class(class),
        (_, Some(file)) => RequestBuilder::test_file(file),
        _ if property.replay.is_some() => RequestBuilder::test_replay(),
        _ => RequestBuilder::test_all(),
    };
    let request = RequestBuilder::with_property_options(request, property);
    if profile {
        RequestBuilder::profiled(request)
    } else {
        request
    }
}

/// Pure parse of the `BEAMTALK_MCP_TEST_TIMEOUT` value (seconds); unset,
/// unparsable and zero all fall back to the 120 s default.
fn parse_test_io_timeout(raw: Option<&str>) -> Duration {
    raw.and_then(|s| s.parse::<u64>().ok())
        .filter(|&secs| secs > 0)
        .map_or(Duration::from_mins(2), Duration::from_secs)
}

/// Timeout for establishing a WebSocket connection.
///
/// On Linux, connecting to a closed port fails instantly ("connection refused").
/// On Windows, TCP SYN to a closed port can block for ~21 s waiting for the
/// OS-level retransmit timeout.  A 5 s cap keeps tests and MCP startup snappy
/// on all platforms while still being generous for localhost connections.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(5);

/// Maximum time to poll for a changed port file and retry connecting during
/// workspace restart. Covers the race where the port file is updated
/// but the new listener isn't accepting connections yet.
const PORT_REDISCOVERY_WINDOW: Duration = Duration::from_secs(5);

/// Interval between WebSocket keepalive pings.
///
/// Sends a Ping frame every 30 seconds to prevent idle disconnects. The Cowboy
/// WebSocket handler now uses `idle_timeout => infinity`, but TCP intermediaries
/// (proxies, OS connection tracking) can still close idle connections. The ping
/// also acts as a health check — a failed ping causes the keepalive task to stop,
/// and the next `send` call will trigger a reconnect.
const KEEPALIVE_INTERVAL: Duration = Duration::from_secs(30);

/// Async WebSocket client for the beamtalk REPL protocol.
pub struct ReplClient {
    /// The live socket. Swapped by [`ReplClient::reconnect`]; a request holds
    /// the `Arc` it started on, so a swap never moves a request between sockets.
    conn: std::sync::Mutex<Arc<Connection>>,
    /// Serialises the requests the server cannot overlap: every request on a
    /// connection that did not opt in to `request_jobs`, and evals (one per
    /// connection, `eval_busy` otherwise) on one that did.
    gate: Arc<Mutex<()>>,
    /// Held while the socket is replaced, so two callers whose requests failed
    /// together replace it once.
    reconnecting: Mutex<()>,
    /// Source of ids for a request that has none.
    next_id: AtomicU64,
    /// Current REPL port. Updated atomically when the workspace restarts on a
    /// new port.
    port: AtomicU16,
    /// Current auth cookie. Updated when the workspace restarts with a new
    /// cookie.
    cookie: std::sync::Mutex<String>,
    session: tokio::sync::Mutex<Option<String>>,
    /// Workspace ID for re-reading the port file on reconnect.
    /// `None` when connected via explicit `--port` (no workspace discovery).
    workspace_id: Option<String>,
    /// What this server asks of each connection, again on each reconnect.
    terms: ConnectionTerms,
    /// Abort handle for the background keepalive task. Uses `std::sync::Mutex`
    /// (not tokio) so it can be aborted in the synchronous `Drop` impl.
    keepalive_abort: std::sync::Mutex<tokio::task::AbortHandle>,
    /// The Beamtalk version of the workspace on the other side.
    workspace_version: std::sync::Mutex<String>,
}

/// What `beamtalk-mcp`'s options ask of its connection to the workspace.
#[derive(Debug, Clone, Default)]
pub struct ConnectionTerms {
    /// The access classes to hold (`--access`); `None` is every one.
    pub access: Option<Vec<String>>,
    /// The workspace interrupts what a connection still evaluates when the
    /// connection ends (`--interrupt-on-disconnect`, BT-7277).
    pub interrupt_on_disconnect: bool,
    /// The key under which an IDE says which question its agent works on
    /// (`--turns`, BT-7372).
    pub turns: Option<String>,
}

impl ConnectionTerms {
    /// Whether this is the agent of an IDE that doesn't let it save or commit by itself.
    fn needs_a_permit(&self) -> bool {
        self.turns.is_some()
            && self
                .access
                .as_ref()
                .is_some_and(|held| !held.iter().any(|class| class == "save"))
    }
}

tokio::task_local! {
    /// When the tool call that runs in this task began, in milliseconds of the machine's clock.
    static CALL_BEGAN: u64;
}

/// Run the tool call `call`: each request it sends says when the call began (BT-7372). A call
/// can go on after the question it was made for has ended, and the workspace tells it by this
/// from one of the next question. Within a call that waited for the workspace, the time at
/// which that one began stays.
pub async fn in_tool_call<F: Future>(call: F) -> F::Output {
    let began = call_began().unwrap_or_else(|| {
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .ok()
            .and_then(|now| u64::try_from(now.as_millis()).ok())
            .unwrap_or(0)
    });
    CALL_BEGAN.scope(began, call).await
}

/// When the tool call began that runs in this task, if one does.
pub(crate) fn call_began() -> Option<u64> {
    CALL_BEGAN.try_with(|began| *began).ok()
}

impl std::fmt::Debug for ReplClient {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ReplClient")
            .field("port", &self.port.load(Ordering::Relaxed))
            .field("cookie", &"<redacted>")
            .field("session", &"<redacted>")
            .finish_non_exhaustive()
    }
}

/// How long [`ReplClient::abandon`] waits for the `interrupted` reply of a
/// request it has just told the server to stop.
const ABANDON_GRACE: Duration = Duration::from_secs(2);

/// The ids of the requests in flight that `interrupt` stops. One that waits for a test run isn't
/// among them: it doesn't stop the run (BT-7497).
fn interruptible(conn: &Connection) -> Vec<String> {
    conn.in_flight()
        .into_iter()
        .filter(|(_, op)| {
            !matches!(
                op.as_str(),
                "interrupt" | "cancel-tests" | "test-runs" | "close"
            )
        })
        .map(|(id, _)| id)
        .collect()
}

/// Ops the server serialises per connection even when it runs the others as
/// jobs: an eval holds the session's one eval slot (`eval_busy` otherwise).
fn is_serial_op(op: &str) -> bool {
    matches!(op, "eval" | "run-entry")
}

/// Upper bound on [`ReplClient::close_session`] (BT-5884).
const CLOSE_SESSION_TIMEOUT: Duration = Duration::from_secs(2);

impl Drop for ReplClient {
    fn drop(&mut self) {
        if let Ok(abort) = self.keepalive_abort.lock() {
            abort.abort();
        }
    }
}

impl ReplClient {
    /// The workspace this client is attached to, or `None` when connected via
    /// an explicit `--port` (BT-5080: tool output names it).
    #[must_use]
    pub fn workspace_id(&self) -> Option<&str> {
        self.workspace_id.as_deref()
    }

    /// The Beamtalk version of the workspace that this client is connected to.
    pub fn workspace_version(&self) -> String {
        match self.workspace_version.lock() {
            Ok(version) => version.clone(),
            Err(poisoned) => poisoned.into_inner().clone(),
        }
    }

    /// Connect to a REPL server at the given port on localhost with cookie auth.
    /// This variant supports optional session resume by including a `resume` field
    /// in the auth handshake which the server understands.
    ///
    /// `workspace_id` enables port re-discovery on reconnect: if the
    /// cached port fails, the client re-reads the workspace port file and retries
    /// with the new port.
    pub async fn connect_with_resume(
        port: u16,
        cookie: &str,
        resume: Option<&str>,
        workspace_id: Option<String>,
        terms: ConnectionTerms,
    ) -> Result<Self, String> {
        let url = format!("ws://127.0.0.1:{port}/ws");
        let mut ws = ws_client::connect_with_timeout(&url, CONNECT_TIMEOUT)
            .await
            .map_err(|e| match e {
                ws_client::ConnectError::TimedOut => format!(
                    "Timed out connecting to REPL at {url} ({}s)",
                    CONNECT_TIMEOUT.as_secs()
                ),
                ws_client::ConnectError::Failed(e) => {
                    format!("Failed to connect to REPL at {url}: {e}")
                }
            })?;

        let nonce = expected_nonce(workspace_id.as_deref(), port)?;
        let (session_id, request_jobs, workspace_version) = authenticate(
            &mut ws,
            port,
            cookie,
            resume,
            nonce.as_deref(),
            true,
            &terms,
        )
        .await?;

        let conn = Connection::start(ws, request_jobs, discard_pushes());
        let keepalive_abort = spawn_keepalive(Arc::clone(&conn)).abort_handle();

        Ok(Self {
            conn: std::sync::Mutex::new(conn),
            gate: Arc::new(Mutex::new(())),
            reconnecting: Mutex::new(()),
            next_id: AtomicU64::new(0),
            port: AtomicU16::new(port),
            cookie: std::sync::Mutex::new(cookie.to_string()),
            session: tokio::sync::Mutex::new(session_id),
            workspace_id,
            terms,
            keepalive_abort: std::sync::Mutex::new(keepalive_abort),
            workspace_version: std::sync::Mutex::new(workspace_version),
        })
    }

    /// Connect with a new session and every access class.
    #[cfg(test)]
    pub async fn connect(
        port: u16,
        cookie: &str,
        workspace_id: Option<String>,
    ) -> Result<Self, String> {
        Self::connect_with_resume(port, cookie, None, workspace_id, ConnectionTerms::default())
            .await
    }

    /// Gracefully close the WebSocket connection.
    ///
    /// Sends a close frame and waits up to 2 seconds for the server to
    /// acknowledge.  If the handshake times out (e.g. because the BEAM node
    /// holds the connection open), the socket is dropped without blocking.
    ///
    /// Call this before the tokio runtime shuts down to prevent the runtime
    /// teardown from hanging on the close handshake.
    #[cfg(test)]
    pub async fn close(&self) {
        // The connection task bounds the close handshake, so the BEAM node
        // holding the socket open cannot stall this.
        self.conn().close().await;
    }

    /// The socket requests currently go to.
    fn conn(&self) -> Arc<Connection> {
        match self.conn.lock() {
            Ok(conn) => Arc::clone(&conn),
            Err(poisoned) => Arc::clone(&poisoned.into_inner()),
        }
    }

    /// Whether this client's connection runs requests as jobs (ADR 0157 W1):
    /// the workspace echoed the `request_jobs` opt-in, so replies are matched
    /// by `id` and `interrupt` travels on the socket that runs the request.
    /// False against a workspace that predates the capability.
    #[cfg(test)]
    #[must_use]
    pub fn request_jobs(&self) -> bool {
        self.conn().request_jobs()
    }

    /// End this client's session on the workspace (`close`), then close the
    /// socket (BT-5884).
    ///
    /// Without it a closed MCP connection leaves its session resumable until
    /// the workspace's idle bound (hours by default), so every `beamtalk-mcp`
    /// run adds a row to `Workspace sessions`. Best effort and bounded: it
    /// uses the current connection only (no reconnect, no retry: a dead
    /// connection is reaped by the node anyway) and gives up after
    /// [`CLOSE_SESSION_TIMEOUT`] so a wedged node cannot keep the process
    /// from exiting.
    pub async fn close_session(&self) {
        let _ = tokio::time::timeout(CLOSE_SESSION_TIMEOUT, async {
            let conn = self.conn();
            if let Ok(mut closing) = conn.submit(&RequestBuilder::close()).await {
                // Wait for the reply so the node has run `close` before we
                // hang up.
                let _ = closing.wait().await;
            }
            conn.close().await;
        })
        .await;
    }

    /// Reconnect the underlying WebSocket, attempting to resume the session
    /// using the last-known session id if available.
    ///
    /// If the cached port fails and a `workspace_id` is available, re-reads the
    /// workspace port file and retries with the new port. This handles
    /// `beamtalk run .` restart cycles where the workspace comes back on a
    /// different port.
    ///
    /// Returns `true` if the previous session was successfully resumed,
    /// `false` if a fresh session was established instead.
    pub async fn reconnect(&self) -> Result<bool, String> {
        tracing::info!("MCP WebSocket reconnect initiated");
        let requested_session = { self.session.lock().await.clone() };

        // Try the cached port first.
        let cached_port = self.port.load(Ordering::Relaxed);
        let cached_url = format!("ws://127.0.0.1:{cached_port}/ws");
        let connect_result = tokio::time::timeout(
            CONNECT_TIMEOUT,
            tokio_tungstenite::connect_async(&cached_url),
        )
        .await;

        let (mut ws, connect_port) = match connect_result {
            // BT-5188: the workspace no longer owns the cached port (its port
            // file names another, or is gone): whatever answers there is not
            // it, so look for the workspace's new port instead.
            Ok(Ok(_)) if expected_nonce(self.workspace_id.as_deref(), cached_port).is_err() => {
                self.reconnect_with_new_port(&format!(
                    "Workspace is no longer on port {cached_port}"
                ))
                .await?
            }
            Ok(Ok((ws, _response))) => (ws, cached_port),
            Ok(Err(cached_err)) => {
                // Cached port failed — try re-reading the port file.
                self.reconnect_with_new_port(&cached_err.to_string())
                    .await?
            }
            Err(_timeout) => {
                // Timed out on cached port — try re-reading the port file.
                self.reconnect_with_new_port(&format!(
                    "Timed out reconnecting to REPL at {cached_url} ({}s)",
                    CONNECT_TIMEOUT.as_secs()
                ))
                .await?
            }
        };

        let cookie = self
            .cookie
            .lock()
            .map_err(|_| "Internal cookie state unavailable".to_string())?
            .clone();
        let nonce = expected_nonce(self.workspace_id.as_deref(), connect_port)?;
        // A restarted node may run a different toolchain — this re-verifies (BT-4327).
        let (session_id, request_jobs, workspace_version) = authenticate(
            &mut ws,
            connect_port,
            &cookie,
            requested_session.as_deref(),
            nonce.as_deref(),
            true,
            &self.terms,
        )
        .await?;

        let resumed =
            requested_session.is_some() && requested_session.as_deref() == session_id.as_deref();
        tracing::debug!(
            session_id = ?session_id,
            resumed,
            old_port = cached_port,
            new_port = connect_port,
            "MCP WebSocket reconnect successful"
        );

        // Swap in the new socket, port, and session. Requests still waiting on
        // the old socket fail, and the old socket closes.
        let conn = Connection::start(ws, request_jobs, discard_pushes());
        let old = {
            let mut slot = self
                .conn
                .lock()
                .map_err(|_| "Internal connection state unavailable".to_string())?;
            std::mem::replace(&mut *slot, Arc::clone(&conn))
        };
        old.close().await;
        *self
            .workspace_version
            .lock()
            .map_err(|_| "Internal version state unavailable".to_string())? = workspace_version;
        if connect_port != cached_port {
            self.port.store(connect_port, Ordering::Relaxed);
        }
        {
            let mut s = self.session.lock().await;
            *s = session_id;
        }

        // Restart the keepalive task for the new socket.
        {
            let mut abort = self
                .keepalive_abort
                .lock()
                .map_err(|_| "Internal keepalive state unavailable".to_string())?;
            abort.abort();
            *abort = spawn_keepalive(conn).abort_handle();
        }

        Ok(resumed)
    }

    /// `request` as the text to send and the `id` that matches its reply,
    /// giving it an `id` if the builder did not.
    fn prepare(&self, request: &serde_json::Value) -> Result<(serde_json::Value, String), String> {
        let mut request = request.clone();
        if request.get("id").is_none_or(serde_json::Value::is_null) {
            let n = self.next_id.fetch_add(1, Ordering::Relaxed);
            request["id"] = serde_json::Value::String(format!("mcp-{n}"));
        }
        if self.terms.turns.is_some()
            && let Some(began) = call_began()
        {
            request = RequestBuilder::with_call_began(request, began);
        }
        let text =
            serde_json::to_string(&request).map_err(|e| format!("Failed to serialize: {e}"))?;
        // BT-5780: over the workspace's frame limit the server drops the
        // connection without a reply; refuse here, before anything is sent.
        frame_limit::check_request_size(&text)?;
        Ok((request, text))
    }

    /// Re-read the workspace port file and connect to the new port.
    ///
    /// Called when the cached port fails during reconnect. If no `workspace_id`
    /// is available or the port file can't be read, falls back to the original
    /// error. Also re-reads the cookie file since the workspace may have
    /// generated a new cookie on restart.
    ///
    /// Polls the port/cookie files and retries the connection for up to
    /// [`PORT_REDISCOVERY_WINDOW`] to handle the race where the port file has
    /// been updated but the new listener isn't accepting connections yet.
    async fn reconnect_with_new_port(
        &self,
        cached_error: &str,
    ) -> Result<
        (
            tokio_tungstenite::WebSocketStream<
                tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>,
            >,
            u16,
        ),
        String,
    > {
        let workspace_id = self.workspace_id.as_deref().ok_or_else(|| {
            format!(
                "{cached_error}. \
                 The server may have restarted; try restarting the MCP server."
            )
        })?;

        let current_port = self.port.load(Ordering::Relaxed);
        let deadline = tokio::time::Instant::now() + PORT_REDISCOVERY_WINDOW;
        let mut last_error = cached_error.to_string();

        loop {
            // Read the port file — it may be temporarily missing during a restart
            // (old file deleted, new one not yet written). Keep polling on None.
            let Some(new_port) = beamtalk_workspace::read_port_file(workspace_id)
                .ok()
                .flatten()
                .map(|(port, _nonce)| port)
            else {
                last_error = format!(
                    "{cached_error}. \
                     Could not read workspace port file for '{workspace_id}'"
                );
                if tokio::time::Instant::now() >= deadline {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(200)).await;
                continue;
            };

            // Port unchanged — the workspace hasn't restarted yet (or the file
            // update is lagging). Keep polling until the deadline.
            if new_port == current_port {
                if tokio::time::Instant::now() >= deadline {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(200)).await;
                continue;
            }

            // Re-read the cookie — the workspace may have generated a new one on restart.
            if let Some(new_cookie) = beamtalk_workspace::read_cookie_file(workspace_id)
                .ok()
                .flatten()
                .filter(|c| !c.trim().is_empty())
                && let Ok(mut cookie) = self.cookie.lock()
            {
                *cookie = new_cookie;
            }

            tracing::info!(
                old_port = current_port,
                new_port,
                workspace_id,
                "Workspace port changed — reconnecting to new port"
            );

            let new_url = format!("ws://127.0.0.1:{new_port}/ws");
            match tokio::time::timeout(CONNECT_TIMEOUT, tokio_tungstenite::connect_async(&new_url))
                .await
            {
                Ok(Ok((ws, _response))) => return Ok((ws, new_port)),
                Ok(Err(e)) => {
                    last_error = format!("Failed to reconnect to REPL at {new_url}: {e}");
                }
                Err(_) => {
                    last_error = format!(
                        "Timed out reconnecting to REPL at {new_url} ({}s)",
                        CONNECT_TIMEOUT.as_secs()
                    );
                }
            }

            if tokio::time::Instant::now() >= deadline {
                break;
            }

            tokio::time::sleep(Duration::from_millis(200)).await;
        }

        Err(format!(
            "{last_error}. \
             The server may have restarted; try restarting the MCP server."
        ))
    }

    /// Send a JSON request and receive its JSON response.
    ///
    /// The request is sent once, with [`REPL_IO_TIMEOUT`] to write and to wait
    /// for the reply. When the connection fails, the shared core
    /// ([`beamtalk_repl_protocol::call::call`]) decides from the op's `access`
    /// class whether to resend it: a read-only op is resent once on a fresh
    /// connection, any other op is never resent and the error says its outcome
    /// is unknown.
    pub async fn send(&self, request: &serde_json::Value) -> Result<ReplResponse, String> {
        self.send_with_timeout(request, REPL_IO_TIMEOUT).await
    }

    /// Send an eval operation.
    ///
    /// Uses [`send`](Self::send) (never resent: not a read-only op) because eval mutates workspace bindings.
    /// A retry after reconnect would re-execute the same code if the server
    /// already processed the request before the connection dropped.
    #[cfg(test)]
    pub async fn eval(&self, code: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::eval(code)).await
    }

    /// Evaluate an expression with optional trace mode.
    ///
    /// Unified entry point used by the MCP evaluate tool. When `trace` is false,
    /// behaves identically to the plain `eval` operation. When true, sets
    /// `trace: true` in the protocol request and returns `steps` in the response.
    ///
    /// Uses [`send`](Self::send) (never resent: not a read-only op) because eval mutates workspace bindings —
    /// a retry after reconnect could re-execute code the server already ran.
    pub async fn evaluate_with_options(
        &self,
        code: &str,
        trace: bool,
    ) -> Result<ReplResponse, String> {
        self.evaluate_with_timeout(code, trace, None).await
    }

    /// [`evaluate_with_options`](Self::evaluate_with_options) with an optional
    /// per-call receive timeout (`None` = [`eval_io_timeout`]).
    pub async fn evaluate_with_timeout(
        &self,
        code: &str,
        trace: bool,
        timeout: Option<Duration>,
    ) -> Result<ReplResponse, String> {
        tracing::debug!(op = "eval", code_len = code.len(), trace, "REPL request");
        let request = RequestBuilder::eval_with_trace(code, trace);
        let result = self
            .send_with_timeout(&request, timeout.unwrap_or_else(eval_io_timeout))
            .await;
        tracing::debug!(op = "eval", ok = result.is_ok(), "REPL response");
        result
    }

    /// Send a complete operation.
    ///
    /// `code` must already be truncated to `cursor` (i.e. only the text the
    /// user has typed up to the cursor position). `cursor` is included as a
    /// field in the JSON request; its presence tells the REPL to use the
    /// context-aware chain-completion path (`get_context_completions/2`)
    /// rather than the legacy bare-prefix path. The cursor value itself is not
    /// used by the current REPL handler — only its presence matters.
    pub async fn complete(&self, code: &str, cursor: usize) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::complete_with_cursor(code, cursor))
            .await
    }

    /// Send an inspect operation.
    pub async fn inspect(&self, actor: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::inspect(actor)).await
    }

    /// Send an actors operation.
    pub async fn actors(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::actors()).await
    }

    /// Send an unload operation to remove a class from the workspace.
    ///
    /// Uses [`send`](Self::send) (never resent: not a read-only op) — a retry after the class was already
    /// unloaded would produce a not-found error.
    pub async fn unload(&self, module: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::unload(module)).await
    }

    /// Send a `save-method` operation: durably install a method (BT-5203).
    ///
    /// Uses [`send`](Self::send) (never resent: not a read-only op): the op appends a `ChangeLog` entry, so a
    /// retry after a dropped connection could record the patch twice. The patch
    /// is recorded as an agent's (ADR 0082), not as the connection's own author.
    pub async fn save_method(
        &self,
        class: &str,
        selector: &str,
        source: &str,
        class_side: bool,
        base_version: Option<&str>,
    ) -> Result<ReplResponse, String> {
        let mut request =
            RequestBuilder::save_method_by(class, selector, source, MCP_SAVE_METHOD_AUTHOR);
        if class_side {
            request = RequestBuilder::on_class_side(request);
        }
        if let Some(version) = base_version {
            request = RequestBuilder::from_version(request, version);
        }
        self.send_with_timeout(&request, eval_io_timeout()).await
    }

    /// Send a `browse-method-source` operation: a method's source and version.
    pub async fn method_source(
        &self,
        class: &str,
        selector: &str,
        class_side: bool,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::browse_method_source(
            class, selector, class_side,
        ))
        .await
    }

    /// Send a `browse-class-definition` operation: a class's definition, its comment and
    /// the comment's version.
    pub async fn class_definition(&self, class: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::browse_class_definition(class))
            .await
    }

    /// Send a `save-class-comment` operation: give a class a new comment (BT-7490).
    /// Never resent and recorded as an agent's, like [`save_method`](Self::save_method).
    pub async fn save_class_comment(
        &self,
        class: &str,
        comment: &str,
        base_version: &str,
    ) -> Result<ReplResponse, String> {
        let request = RequestBuilder::from_version(
            RequestBuilder::save_class_comment_by(class, comment, MCP_CHANGE_CLASS_COMMENT_AUTHOR),
            base_version,
        );
        self.send_with_timeout(&request, eval_io_timeout()).await
    }

    /// Send a `read-file` operation: the text of a project file that isn't code (BT-7490).
    pub async fn read_file(&self, path: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::read_file(path)).await
    }

    /// Send a `save-file` operation: change a project file that isn't code (BT-7490).
    /// `base_version` is `None` for a new file.
    pub async fn save_file(
        &self,
        path: &str,
        change: FileChange<'_>,
        base_version: Option<&str>,
    ) -> Result<ReplResponse, String> {
        let mut request = RequestBuilder::save_file_by(path, change, MCP_CHANGE_FILE_AUTHOR);
        if let Some(version) = base_version {
            request = RequestBuilder::from_version(request, version);
        }
        self.send(&request).await
    }

    /// Send a `try-method` operation: install a method that `flush` never
    /// writes. Recorded as an agent's, like [`save_method`](Self::save_method).
    pub async fn try_method(
        &self,
        class: &str,
        selector: &str,
        source: &str,
        class_side: bool,
    ) -> Result<ReplResponse, String> {
        let mut request =
            RequestBuilder::try_method_by(class, selector, source, MCP_TRY_METHOD_AUTHOR);
        if class_side {
            request = RequestBuilder::on_class_side(request);
        }
        self.send_with_timeout(&request, eval_io_timeout()).await
    }

    /// Send a `precheck-method` operation: what an edit would make stale.
    pub async fn precheck_method(
        &self,
        class: &str,
        selector: &str,
        source: &str,
    ) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::precheck_method(class, selector, source),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a `recheck-image` operation: check every live class again.
    pub async fn recheck_image(&self) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::recheck_image(), eval_io_timeout())
            .await
    }

    /// Send a `reload-class` operation: compile a class's file again.
    pub async fn reload_class(&self, class: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::reload_class(class), eval_io_timeout())
            .await
    }

    /// Send a `load-path` operation: load a `.bt` file.
    pub async fn load_path(&self, path: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::load_path(path), eval_io_timeout())
            .await
    }

    /// Send a `help` operation for a Beamtalk class, or one selector of it.
    pub async fn class_help(
        &self,
        class: &str,
        selector: Option<&str>,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::class_help(class, selector))
            .await
    }

    /// Send a `help` operation for an Erlang module, or one function of it.
    pub async fn module_help(
        &self,
        module: &str,
        function: Option<&str>,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::module_help(module, function))
            .await
    }

    /// Send a `packages` operation: the loaded packages and their details.
    pub async fn packages(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::packages()).await
    }

    /// Send a `package-classes` operation.
    pub async fn package_classes(&self, package: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::package_classes(package)).await
    }

    /// Send a `package-readme` operation. The package's authors wrote the text.
    pub async fn package_readme(&self, package: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::package_readme(package)).await
    }

    /// Send a `save-class` operation: create a class from source at a path
    /// (BT-5203). Uses [`send`](Self::send) (never resent: not a read-only op), like [`save_method`](Self::save_method).
    /// The new class is recorded as an agent's (ADR 0082).
    pub async fn save_class(&self, source: &str, path: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::save_class_by(source, path, MCP_SAVE_CLASS_AUTHOR),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a `remove-method` operation: remove an instance-side method
    /// (BT-5728). Uses [`send`](Self::send) (never resent: not a read-only op): a retry after the removal
    /// landed would answer `selector_not_found`. Recorded as an agent's.
    pub async fn remove_method(&self, class: &str, selector: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::remove_method_by(class, selector, MCP_REMOVE_METHOD_AUTHOR),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a `remove-class` operation: remove a class from memory (BT-5728).
    /// Uses [`send`](Self::send) (never resent: not a read-only op), like [`remove_method`](Self::remove_method).
    pub async fn remove_class(&self, class: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::remove_class_by(class, MCP_REMOVE_CLASS_AUTHOR),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a `rename-class` operation (BT-5728). Uses [`send`](Self::send) (never
    /// resent: not a read-only op): a retry after the rename landed would find no class to rename.
    pub async fn rename_class(&self, class: &str, new_name: &str) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::rename_class_by(class, new_name, MCP_RENAME_CLASS_AUTHOR),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a `rename-method` operation for an instance-side method (BT-5728).
    /// Uses [`send`](Self::send) (never resent: not a read-only op), like [`rename_class`](Self::rename_class).
    pub async fn rename_method(
        &self,
        class: &str,
        selector: &str,
        new_selector: &str,
    ) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::rename_method_by(
                class,
                selector,
                new_selector,
                MCP_RENAME_METHOD_AUTHOR,
            ),
            eval_io_timeout(),
        )
        .await
    }

    /// Send a supervision-tree operation (BT-5728): `process-tree`, or
    /// `process-tree-system` when `system` is set.
    pub async fn process_tree(&self, system: bool) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::process_tree(system)).await
    }

    /// Send a `nodes` operation: the connected nodes and their shape-skew
    /// counts (BT-5728).
    pub async fn nodes(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::nodes()).await
    }

    /// Send a `flush` operation: write pending `ChangeLog` entries to disk
    /// (BT-5204), optionally scoped, optionally applying the destructive tier.
    ///
    /// Uses [`send`](Self::send) (never resent: not a read-only op): a retry after a dropped connection could
    /// run a second flush after the first one landed.
    ///
    /// The agent of an IDE may not save. The IDE has asked the person about this very call, so
    /// what they allowed is carried out, whatever the scope says (ADR 0169 Amendment 6).
    pub async fn flush(
        &self,
        scope: beamtalk_repl_protocol::FlushScope<'_>,
        confirm_destructive: bool,
    ) -> Result<ReplResponse, String> {
        let request = if self.terms.needs_a_permit() {
            RequestBuilder::use_permit("save")
        } else {
            RequestBuilder::flush(scope, confirm_destructive)
        };
        self.send_with_timeout(&request, eval_io_timeout()).await
    }

    /// Whether a person has to allow each save and each commit.
    pub fn needs_a_permit(&self) -> bool {
        self.terms.needs_a_permit()
    }

    /// Have the commit carried out that the person allowed the agent of an IDE.
    pub async fn commit(&self) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::use_permit("commit"), COMMIT_TIMEOUT)
            .await
    }

    /// Have the push carried out that the person allowed the agent of an IDE.
    pub async fn push(&self) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::use_permit("push"), PUSH_TIMEOUT)
            .await
    }

    /// Send an interrupt operation to cancel a running evaluation.
    ///
    /// Against a workspace that accepted the `request_jobs` opt-in (ADR 0157
    /// W1/W9) the interrupt is sent on this client's own socket: the server
    /// answers it at once, even while an eval or a test run holds the
    /// connection. It names every request still in flight (`target`), so a test
    /// run is cancelled as well as an eval; with none in flight it is the plain
    /// `interrupt`, which answers that nothing is running.
    ///
    /// Against one that did not (an older workspace), the connection is held
    /// by the in-flight request and the interrupt travels on its own
    /// short-lived connection, as before (BT-5029): see
    /// [`Self::interrupt_second_connection`].
    pub async fn interrupt(&self) -> Result<ReplResponse, String> {
        let conn = self.conn();
        if !conn.request_jobs() {
            return self.interrupt_second_connection().await;
        }
        let mut targets = interruptible(&conn);
        targets.sort();
        let requests: Vec<serde_json::Value> = if targets.is_empty() {
            vec![RequestBuilder::interrupt()]
        } else {
            targets
                .iter()
                .map(|t| RequestBuilder::interrupt_target(t))
                .collect()
        };
        let replies = futures_util::future::join_all(requests.iter().map(|r| async {
            let mut sent = tokio::time::timeout(REPL_IO_TIMEOUT, conn.submit(r))
                .await
                .map_err(|_| "Timed out sending interrupt".to_string())?
                .map_err(|f| format!("Failed to send interrupt: {}", f.message()))?;
            tokio::time::timeout(REPL_IO_TIMEOUT, sent.wait())
                .await
                .map_err(|_| {
                    format!(
                        "REPL I/O timed out after {}s — the REPL may be unresponsive",
                        REPL_IO_TIMEOUT.as_secs()
                    )
                })?
        }))
        .await;
        // One accepted interrupt is a success: a target that finished while
        // the interrupt was in flight answers an error that does not matter.
        let mut first_failure = None;
        for reply in replies {
            match reply {
                Ok(resp) if !resp.is_error() => return Ok(resp),
                other => first_failure = first_failure.or(Some(other)),
            }
        }
        first_failure.unwrap_or_else(|| Err("no interrupt was sent".to_string()))
    }

    /// Whether a request is in flight that [`interrupt`](Self::interrupt) stops.
    pub fn evaluates(&self) -> bool {
        !interruptible(&self.conn()).is_empty()
    }

    /// The out-of-band interrupt for a connection that did not opt in to
    /// `request_jobs`.
    ///
    /// The main connection is held by the in-flight eval for its whole
    /// request, so the interrupt travels on its own short-lived authenticated
    /// connection, as the CLI REPL does. The request carries this client's
    /// `session`, which is what routes it; the connection must **not** resume that
    /// session. A resume would count it as one more shell on a session others have
    /// joined (BT-5768): it would make an untargeted interrupt look ambiguous and
    /// announce its departure to the real shells. The probe gets a session of its
    /// own and closes it. It never touches the main socket and is not
    /// retried — a retry could cancel a different evaluation that started in the
    /// meantime.
    async fn interrupt_second_connection(&self) -> Result<ReplResponse, String> {
        let port = self.port.load(Ordering::Relaxed);
        let cookie = self
            .cookie
            .lock()
            .map_err(|_| "Internal cookie state unavailable".to_string())?
            .clone();
        let session = self.session.lock().await.clone();
        let request = match session.as_deref() {
            Some(s) => RequestBuilder::interrupt_with_session(s),
            None => RequestBuilder::interrupt(),
        };

        let url = format!("ws://127.0.0.1:{port}/ws");
        let mut ws = ws_client::connect_with_timeout(&url, CONNECT_TIMEOUT)
            .await
            .map_err(|e| format!("Failed to open interrupt connection to {url}: {e:?}"))?;
        let nonce = expected_nonce(self.workspace_id.as_deref(), port)?;
        authenticate(
            &mut ws,
            port,
            &cookie,
            None,
            nonce.as_deref(),
            false,
            &self.terms,
        )
        .await?;

        let result = async {
            ws.send(Message::Text(
                serde_json::to_string(&request)
                    .map_err(|e| format!("Failed to serialize: {e}"))?
                    .into(),
            ))
            .await
            .map_err(|e| format!("Failed to send interrupt: {e}"))?;
            loop {
                let text = read_text_message_with_timeout(&mut ws, REPL_IO_TIMEOUT).await?;
                let parsed: serde_json::Value = serde_json::from_str(&text)
                    .map_err(|e| format!("Failed to parse response: {e}\nRaw: {text}"))?;
                if parsed.get("status").is_some() {
                    return serde_json::from_value(parsed)
                        .map_err(|e| format!("Failed to deserialize response: {e}\nRaw: {text}"));
                }
            }
        }
        .await;
        // End the probe's own session, then the socket.
        if let Ok(close) = serde_json::to_string(&RequestBuilder::close()) {
            let _ =
                tokio::time::timeout(Duration::from_secs(1), ws.send(Message::Text(close.into())))
                    .await;
        }
        let _ = tokio::time::timeout(Duration::from_secs(1), ws.close(None)).await;
        result
    }

    /// Send a show-codegen operation to inspect generated Core Erlang.
    pub async fn show_codegen(&self, code: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::show_codegen(code)).await
    }

    /// Send a show-codegen operation for a loaded class.
    pub async fn show_codegen_class(
        &self,
        class: &str,
        selector: Option<&str>,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::show_codegen_class(class, selector))
            .await
    }

    /// Run the tests of [`test_request`] and answer with their result. Uses
    /// [`send_with_timeout`](Self::send_with_timeout) (never resent: not a read-only op): tests
    /// may have side effects, and a retry could run the same suite twice. Waits for up to
    /// [`test_io_timeout`].
    pub async fn run_tests(&self, request: &serde_json::Value) -> Result<ReplResponse, String> {
        self.send_with_timeout(request, test_io_timeout()).await
    }

    /// Start a test run that the workspace keeps (BT-7497), and answer at once. `request`
    /// is a [`test_request`]. The run ends when `run` is cancelled and,
    /// unless `keep_running`, when this client's connection ends.
    pub async fn start_tests(
        &self,
        run: &str,
        request: &serde_json::Value,
        keep_running: bool,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::start_tests(request, run, keep_running))
            .await
    }

    /// What the workspace knows of the test run `number`, without waiting.
    pub async fn kept_test_run(&self, number: u64) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::test_run(number, 0)).await
    }

    /// Wait for the end of the test run `number`, for up to [`test_io_timeout`].
    pub async fn wait_for_test_run(&self, number: u64) -> Result<ReplResponse, String> {
        let wait = test_io_timeout();
        let wait_ms = u64::try_from(wait.as_millis()).unwrap_or(u64::MAX);
        self.send_with_timeout(
            &RequestBuilder::test_run(number, wait_ms),
            wait + REPL_IO_TIMEOUT,
        )
        .await
    }

    /// The last test runs of the workspace.
    pub async fn kept_test_runs(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::test_runs()).await
    }

    /// Stop the test run that was started under the name `run`.
    pub async fn cancel_tests(&self, run: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::cancel_tests(run)).await
    }

    /// Say that this connection doesn't want the test run any more that it asked for under the name
    /// `run`. That stops it, unless another one wants it.
    pub async fn leave_tests(&self, run: &str) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::leave_tests(run)).await
    }

    /// Send an `unsaved-files` operation: the files that a `flush` would change, with the
    /// text each would have.
    pub async fn unsaved_files(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::unsaved_files()).await
    }

    /// Send a `changes` operation: the workspace's `ChangeLog` entries.
    pub async fn changes(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::changes()).await
    }

    /// Send a describe operation for capability discovery.
    pub async fn describe(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::describe()).await
    }

    /// Send an enable-tracing operation (ADR 0069).
    pub async fn enable_tracing(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::enable_tracing()).await
    }

    /// Send a disable-tracing operation (ADR 0069).
    pub async fn disable_tracing(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::disable_tracing()).await
    }

    /// Send an enable-stats operation (BT-5984).
    pub async fn enable_stats(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::enable_stats()).await
    }

    /// Send a disable-stats operation (BT-5984).
    pub async fn disable_stats(&self) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::disable_stats()).await
    }

    /// Send a `profile` operation (BT-6061): evaluate `code` under
    /// `Tracing profile:` and report its slowest methods.
    ///
    /// Runs the code, so it is sent once and never retried. It waits as long as
    /// a test run; the workspace's own 30 s eval timeout still bounds the code.
    pub async fn profile(&self, code: &str, top: Option<u32>) -> Result<ReplResponse, String> {
        self.send_with_timeout(&RequestBuilder::profile(code, top), test_io_timeout())
            .await
    }

    /// Send a get-traces operation with optional filtering (ADR 0069).
    pub async fn get_traces(
        &self,
        actor: Option<&str>,
        selector: Option<&str>,
        class: Option<&str>,
        outcome: Option<&str>,
        min_duration_ns: Option<u64>,
        limit: Option<u32>,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::get_traces(
            actor,
            selector,
            class,
            outcome,
            min_duration_ns,
            limit,
        ))
        .await
    }

    /// Send an actor-stats operation with optional actor filter (ADR 0069).
    pub async fn actor_stats(&self, actor: Option<&str>) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::actor_stats(actor)).await
    }

    /// Send an export-traces operation with optional filters and path (ADR 0069).
    #[allow(clippy::too_many_arguments)]
    pub async fn export_traces(
        &self,
        path: Option<&str>,
        actor: Option<&str>,
        selector: Option<&str>,
        class: Option<&str>,
        outcome: Option<&str>,
        min_duration_ns: Option<u64>,
        limit: Option<u32>,
    ) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::export_traces(
            path,
            actor,
            selector,
            class,
            outcome,
            min_duration_ns,
            limit,
        ))
        .await
    }

    /// Send a load-project operation.
    ///
    /// Never resent (not a read-only op), because `load-project` loads multiple files
    /// sequentially on the server side. A retry after a partial success would
    /// re-execute already-completed file loads, causing class redefinitions and
    /// duplicate errors in the response.
    pub async fn load_project(
        &self,
        path: &str,
        include_tests: bool,
        force: bool,
    ) -> Result<ReplResponse, String> {
        self.send_with_timeout(
            &RequestBuilder::with_package_name(
                RequestBuilder::load_project_with_force(path, include_tests, force),
                beamtalk_package::manifest::package_name_for_project(path).as_deref(),
            ),
            LOAD_PROJECT_IO_TIMEOUT,
        )
        .await
    }

    /// Like [`send`](Self::send) with an explicit reply timeout, for requests
    /// that may run longer than [`REPL_IO_TIMEOUT`] (a test suite, a profile).
    /// The write timeout stays [`REPL_IO_TIMEOUT`]: sending a small JSON
    /// message is fast.
    #[instrument(skip(self, request))]
    async fn send_with_timeout(
        &self,
        request: &serde_json::Value,
        timeout: Duration,
    ) -> Result<ReplResponse, String> {
        let (request, _) = self.prepare(request)?;
        call(
            self,
            &request,
            CallTimeouts {
                write: REPL_IO_TIMEOUT,
                reply: timeout,
                abandon_grace: ABANDON_GRACE,
            },
        )
        .await
        .map_err(|e| match e {
            // The MCP server is the process the user restarts.
            CallError::ReconnectFailed { .. } => format!("{e} Try restarting the MCP server."),
            other => other.to_string(),
        })
    }

    /// Send a list-classes operation.
    ///
    /// Returns all available classes with one-line descriptions. The optional
    /// `filter` narrows results: `"stdlib"` for built-in classes, `"user"` for
    /// user-defined, or a superclass name like `"Value"` or `"Actor"`.
    pub async fn list_classes(&self, filter: Option<&str>) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::list_classes(filter)).await
    }

    /// Send a `nav-symbols` request — bulk class+method outline
    /// from the live class registry, including each class's `source_file`
    /// when it has one (`None` for a purely runtime-loaded class).
    ///
    /// Used by the `docs` tool to locate the on-disk `.bt` file
    /// backing a class before reading it locally for divider-based method
    /// categorization — the same op the LSP's `textDocument/documentSymbol`
    /// runtime-delegate path already sends (`crates/beamtalk-lsp/src/runtime.rs`).
    pub async fn nav_symbols(&self, scope: Option<&str>) -> Result<ReplResponse, String> {
        self.send(&RequestBuilder::nav_symbols(scope)).await
    }
}

// Response types (`ReplResponse`, `ActorInfo`, `ClassInfo`) are imported from
// `beamtalk_repl_protocol` and re-exported at the top of this module.

/// How [`call`] reaches this client's live socket and replaces a dead one.
impl Link for ReplClient {
    /// Begin a request: take the gate when this request must not overlap
    /// others, and return the socket to use.
    async fn begin(&self, op: &str) -> (Option<tokio::sync::OwnedMutexGuard<()>>, Arc<Connection>) {
        let conn = self.conn();
        if conn.request_jobs() && !is_serial_op(op) {
            return (None, conn);
        }
        let guard = Arc::clone(&self.gate).lock_owned().await;
        // A reconnect may have replaced the socket while this call queued.
        (Some(guard), self.conn())
    }

    /// Replace `failed` after a request on it failed, unless another request
    /// already did (several requests can be in flight on one socket, and they
    /// fail together). Returns what [`ReplClient::reconnect`] does; `true` when
    /// the socket had already been replaced.
    async fn reconnect_after(&self, failed: &Arc<Connection>) -> Result<bool, String> {
        let _replacing = self.reconnecting.lock().await;
        if !Arc::ptr_eq(&self.conn(), failed) {
            return Ok(true);
        }
        self.reconnect().await
    }
}

/// Spawn a background task that sends WebSocket Ping frames at [`KEEPALIVE_INTERVAL`].
///
/// The task exits silently when the ping fails (socket closed), allowing the
/// next RPC call to trigger a reconnect.
fn spawn_keepalive(conn: Arc<Connection>) -> tokio::task::JoinHandle<()> {
    tokio::spawn(async move {
        let mut interval = tokio::time::interval(KEEPALIVE_INTERVAL);
        interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        // Skip the first tick which fires immediately
        interval.tick().await;
        loop {
            interval.tick().await;
            match conn.ping().await {
                Ok(()) => tracing::trace!("Keepalive ping sent"),
                Err(e) => {
                    // The connection closes itself when a ping fails.
                    tracing::debug!("Keepalive ping failed: {e}");
                    break;
                }
            }
        }
    })
}

/// Authenticate on the workspace at `port` and check its protocol. Returns the
/// session, whether requests run as jobs, and the workspace's Beamtalk version.
/// A refused node comes with the unsaved edits that stopping it would cost
/// (BT-7095).
async fn authenticate<S>(
    ws: &mut tokio_tungstenite::WebSocketStream<S>,
    port: u16,
    cookie: &str,
    resume: Option<&str>,
    nonce: Option<&str>,
    request_jobs: bool,
    terms: &ConnectionTerms,
) -> Result<(Option<String>, bool, String), String>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
{
    let authenticated = async {
        let (session, request_jobs) =
            perform_auth_handshake(ws, cookie, resume, nonce, request_jobs, terms).await?;
        let version = verify_server_versions(ws).await?;
        Ok((session, request_jobs, version))
    }
    .await;
    authenticated.map_err(|e| match beamtalk_workspace::workspaces_base_dir() {
        Ok(root) => handshake::with_unsaved_edits(e, &root, cookie, port),
        Err(_) => e,
    })
}

/// Perform the ADR 0020 authentication handshake on a WebSocket connection.
///
/// Reads `auth-required`, sends `auth` (with optional `resume`), reads `auth_ok`,
/// and reads `session-started`. Returns the session ID from the server.
///
/// With `nonce` (the workspace's port-file nonce, BT-5188), the server must
/// first prove it knows it for a fresh challenge; the cookie is sent only
/// after that, so a process reusing a dead workspace's port never gets it.
async fn perform_auth_handshake<S>(
    ws: &mut tokio_tungstenite::WebSocketStream<S>,
    cookie: &str,
    resume: Option<&str>,
    nonce: Option<&str>,
    request_jobs: bool,
    terms: &ConnectionTerms,
) -> Result<(Option<String>, bool), String>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
{
    // The step sequence is shared (BT-4682); `client` tags the session
    // surface so `Workspace sessions` can show it originated from the MCP
    // server.
    let send = async |ws: &mut tokio_tungstenite::WebSocketStream<S>, text: String| {
        ws.send(Message::Text(text.into()))
            .await
            .map_err(|e| e.to_string())
    };
    let recv = async |ws: &mut tokio_tungstenite::WebSocketStream<S>| {
        read_text_message_with_timeout(ws, REPL_IO_TIMEOUT)
            .await
            .map_err(|e| {
                // A 1009 here is the pre-auth frame cap, not the request limit.
                if e == frame_limit::request_too_large_message(None) {
                    HANDSHAKE_FRAME_TOO_BIG.to_string()
                } else {
                    e
                }
            })
    };
    let mut handshake = handshake::AuthHandshake::new(cookie, "mcp", resume);
    // ADR 0157 W1: ask to have requests run as jobs and replies matched by
    // `id`. A workspace that predates it ignores the field and does not echo
    // it, and the connection then serves one request at a time.
    if request_jobs {
        handshake = handshake.with_request_jobs();
    }
    if let Some(classes) = &terms.access {
        handshake = handshake.with_access(classes);
    }
    if terms.interrupt_on_disconnect {
        handshake = handshake.with_interrupt_on_disconnect();
    }
    if let Some(key) = &terms.turns {
        handshake = handshake.with_turns(key);
    }
    if let Some(nonce) = nonce {
        handshake = handshake.with_identity_check(nonce, &fresh_challenge());
    }
    let session = handshake::drive_handshake(ws, &mut handshake, send, recv).await?;
    Ok((session, handshake.request_jobs_granted()))
}

pub use handshake::{expected_nonce, fresh_challenge};

/// What an identity probe found on a port (BT-5188).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ProbeOutcome {
    /// The workspace that wrote the port file answers there.
    Verified,
    /// Something answers, but it is not that workspace (a reused port, a
    /// restarted node with a new nonce, or a non-WebSocket listener).
    NotTheWorkspace,
    /// Nothing accepts connections on the port, or nothing answered in
    /// time (starting, busy, at its connection cap): worth retrying.
    Unreachable,
}

/// Connects to `port`, has the server prove it knows `nonce`, and hangs up
/// without authenticating — no cookie is sent (BT-5188).
pub async fn probe_workspace_identity(port: u16, nonce: &str, timeout: Duration) -> ProbeOutcome {
    // Nothing accepting connections, or nothing answering in time (a node
    // still starting, busy, or at its connection cap), is `Unreachable`:
    // the caller may retry. Only a peer that answers and is wrong — refuses
    // the WebSocket upgrade, sends something other than our welcome, or
    // fails the challenge — is `NotTheWorkspace`.
    let connected =
        tokio::time::timeout(timeout, tokio::net::TcpStream::connect(("127.0.0.1", port))).await;
    let Ok(Ok(stream)) = connected else {
        return ProbeOutcome::Unreachable;
    };
    let url = format!("ws://127.0.0.1:{port}/ws");
    let mut ws =
        match tokio::time::timeout(timeout, tokio_tungstenite::client_async(url, stream)).await {
            Err(_elapsed) => return ProbeOutcome::Unreachable,
            Ok(Err(_)) => return ProbeOutcome::NotTheWorkspace,
            Ok(Ok((ws, _response))) => ws,
        };
    let challenge = fresh_challenge();
    let outcome = async {
        let Ok(welcome) = read_text_message_with_timeout(&mut ws, timeout).await else {
            return ProbeOutcome::Unreachable;
        };
        let welcome: Option<serde_json::Value> = serde_json::from_str(&welcome).ok();
        if !welcome.as_ref().is_some_and(handshake::is_auth_required) {
            return ProbeOutcome::NotTheWorkspace;
        }
        let identify = handshake::identify_request(&challenge).to_string();
        if ws.send(Message::Text(identify.into())).await.is_err() {
            return ProbeOutcome::Unreachable;
        }
        let Ok(reply) = read_text_message_with_timeout(&mut ws, timeout).await else {
            return ProbeOutcome::Unreachable;
        };
        let verified = serde_json::from_str::<serde_json::Value>(&reply)
            .is_ok_and(|reply| handshake::verify_identity(&reply, nonce, &challenge));
        if verified {
            ProbeOutcome::Verified
        } else {
            ProbeOutcome::NotTheWorkspace
        }
    }
    .await;
    let _ = tokio::time::timeout(Duration::from_secs(1), ws.close(None)).await;
    outcome
}

/// Client side of the version lock (BT-4327, BT-7416): refuse a node of another
/// protocol via [`handshake::verify_server_versions_via_describe`], or return
/// the node's Beamtalk version. The error propagates
/// to the tool caller — tools must not swallow it into an offline fallback.
async fn verify_server_versions<S>(
    ws: &mut tokio_tungstenite::WebSocketStream<S>,
) -> Result<String, String>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
{
    handshake::verify_server_versions_via_describe(
        ws,
        REPL_IO_TIMEOUT,
        async |ws: &mut tokio_tungstenite::WebSocketStream<S>, text: String| {
            ws.send(Message::Text(text.into()))
                .await
                .map_err(|e| e.to_string())
        },
        async |ws: &mut tokio_tungstenite::WebSocketStream<S>, remaining| {
            read_text_message_with_timeout(ws, remaining).await
        },
    )
    .await
}

/// A 1009 close during the auth handshake: the workspace's pre-auth frame cap
/// (BT-5066), not the post-auth request limit.
const HANDSHAKE_FRAME_TOO_BIG: &str =
    "the workspace refused an auth handshake frame as too big (close 1009)";

/// Read the next text message from a WebSocket stream.
async fn read_text_message<S>(
    ws: &mut tokio_tungstenite::WebSocketStream<S>,
) -> Result<String, String>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
{
    ws_client::read_text(ws).await.map_err(|e| match e {
        ws_client::ReadError::Closed => "REPL WebSocket connection closed (the server may have \
             restarted or the connection timed out)"
            .to_string(),
        ws_client::ReadError::TooLarge => frame_limit::request_too_large_message(None),
        ws_client::ReadError::Ended => "WebSocket stream ended".to_string(),
        ws_client::ReadError::Failed(e) => format!("WebSocket read error: {e}"),
    })
}

/// Read the next text message with an explicit timeout.
async fn read_text_message_with_timeout<S>(
    ws: &mut tokio_tungstenite::WebSocketStream<S>,
    timeout: Duration,
) -> Result<String, String>
where
    S: tokio::io::AsyncRead + tokio::io::AsyncWrite + Unpin,
{
    tokio::time::timeout(timeout, read_text_message(ws))
        .await
        .map_err(|_| format!("WebSocket read timed out after {}s", timeout.as_secs()))?
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::workspace;
    use std::net::TcpStream as StdTcpStream;
    use std::process::{Command, Stdio};
    use std::sync::LazyLock;
    use std::time::Duration;

    /// Managed REPL workspace for integration tests.
    /// Holds the workspace ID and cookie so we can authenticate and stop it on Drop.
    struct ReplWorkspace {
        port: u16,
        cookie: String,
        workspace_id: Option<String>,
    }

    impl Drop for ReplWorkspace {
        fn drop(&mut self) {
            // Stop workspace explicitly to avoid port leaks on CI.
            if let Some(ref ws_id) = self.workspace_id
                && let Some(bin) = find_binary("beamtalk")
            {
                let _ = Command::new(bin)
                    .args(["workspace", "stop", ws_id])
                    .stdin(Stdio::null())
                    .stdout(Stdio::null())
                    .stderr(Stdio::null())
                    .spawn();
            }
        }
    }

    /// Resolve `beamtalk` as a sibling `[[bin]]` next to this test binary.
    ///
    /// Delegates to `beamtalk_workspace::resolve_sibling_binary` rather than
    /// a hardcoded `target/debug` path — see its doc comment for why that
    /// silently breaks (finds a stale, uninstrumented binary) under `cargo
    /// llvm-cov`, which these tests run under to measure their own
    /// coverage.
    fn find_binary(name: &str) -> Option<std::path::PathBuf> {
        beamtalk_workspace::resolve_sibling_binary(name).ok()
    }

    /// Maximum number of REPL startup attempts before giving up.
    /// Retries handle transient failures like resource exhaustion in CI.
    const MAX_REPL_STARTUP_ATTEMPTS: usize = 3;

    /// Auto-started REPL workspace for integration tests.
    ///
    /// Uses the same startup path as `beamtalk-mcp --start`: runs
    /// `beamtalk workspace start --format json --idle-timeout 300` with stdin
    /// closed, reads the port and workspace ID from its JSON document (via
    /// `beamtalk_workspace::WorkspaceStart::parse`), then reads the cookie from
    /// workspace storage. The workspace is stopped on `Drop`.
    ///
    /// Retries up to `MAX_REPL_STARTUP_ATTEMPTS` times to handle transient
    /// failures (e.g. resource exhaustion in CI causing the REPL to crash on
    /// startup).
    ///
    /// These tests are `#[ignore]` so they only run via `just test-mcp`
    /// (single-threaded with `--test-threads=1`), not in the regular parallel
    /// `just test` pass.
    static REPL: LazyLock<Result<ReplWorkspace, String>> = LazyLock::new(|| {
        let mut last_err = String::new();
        for attempt in 1..=MAX_REPL_STARTUP_ATTEMPTS {
            match try_start_repl(attempt) {
                Ok(ws) => return Ok(ws),
                Err(e) => {
                    eprintln!(
                        "MCP tests: REPL startup attempt {attempt}/{MAX_REPL_STARTUP_ATTEMPTS} \
                         failed: {e}"
                    );
                    last_err = e;
                    if attempt < MAX_REPL_STARTUP_ATTEMPTS {
                        // Brief pause before retry to let resources settle
                        std::thread::sleep(Duration::from_secs(2));
                    }
                }
            }
        }
        Err(format!(
            "REPL failed to start after {MAX_REPL_STARTUP_ATTEMPTS} attempts. Last error: {last_err}"
        ))
    });

    /// Single attempt to start the REPL workspace. Extracted from the
    /// `LazyLock` initializer so retry logic can call it in a loop.
    #[allow(clippy::too_many_lines)]
    fn try_start_repl(attempt: usize) -> Result<ReplWorkspace, String> {
        let bin = find_binary("beamtalk").ok_or_else(|| {
            "Could not find `beamtalk` binary — run `cargo build` first".to_string()
        })?;

        // Start REPL with stdin=null so it exits after workspace startup.
        // The workspace node remains alive as a detached BEAM process.
        // --idle-timeout 300: short idle timeout (5 min) so the workspace dies quickly
        // after the test binary exits, rather than lingering for the default 4h.
        //
        // Stdout and stderr are redirected to temp files instead of piped. On
        // Windows, piping creates a handle that the BEAM node inherits; a
        // background reader thread then blocks forever on the pipe (the BEAM
        // never closes its copy), preventing the test binary from exiting.
        // A temp file avoids this: the CLI writes to the file, we poll-read
        // it, and there's no long-lived thread.
        let pid = std::process::id();
        let stdout_file =
            std::env::temp_dir().join(format!("beamtalk-mcp-test-{pid}-{attempt}.stdout"));
        let stderr_file =
            std::env::temp_dir().join(format!("beamtalk-mcp-test-{pid}-{attempt}.stderr"));
        let stdout_writer = std::fs::File::create(&stdout_file)
            .map_err(|e| format!("Failed to create stdout temp file: {e}"))?;
        let stderr_writer = std::fs::File::create(&stderr_file)
            .map_err(|e| format!("Failed to create stderr temp file: {e}"))?;

        let mut child = Command::new(&bin)
            .args([
                "workspace",
                "start",
                "--format",
                "json",
                "--idle-timeout",
                "300",
            ])
            .stdin(Stdio::null())
            .stdout(stdout_writer)
            .stderr(stderr_writer)
            .spawn()
            .map_err(|e| format!("Failed to start workspace at {}: {e}", bin.display()))?;

        // Poll the temp file until the JSON document appears. The command
        // exits once the workspace node is up; a non-zero exit before the
        // document is a genuine failure (crash / resource error).
        let deadline = std::time::Instant::now() + Duration::from_secs(30);
        let mut started = None;
        let mut exit_status = None;
        while std::time::Instant::now() < deadline {
            let content = std::fs::read_to_string(&stdout_file).unwrap_or_default();
            if let Ok(s) = beamtalk_workspace::WorkspaceStart::parse(&content) {
                started = Some(s);
                break;
            }
            if let Ok(Some(status)) = child.try_wait() {
                exit_status = Some(status);
                break;
            }
            std::thread::sleep(Duration::from_millis(100));
        }

        let stdout = std::fs::read_to_string(&stdout_file).unwrap_or_default();
        let stderr = std::fs::read_to_string(&stderr_file).unwrap_or_default();
        let _ = std::fs::remove_file(&stdout_file);
        let _ = std::fs::remove_file(&stderr_file);

        // Don't wait for the CLI process — the workspace BEAM node is
        // independent. On Windows, dropping without wait() is fine.
        drop(child);

        let started = started.ok_or_else(|| {
            let how = exit_status.map_or_else(
                || "did not report within 30s".to_string(),
                |status| format!("exited {status} before reporting"),
            );
            format!(
                "`beamtalk workspace start` {how}.\n\
                 stdout: {stdout}\n\
                 stderr: {stderr}"
            )
        })?;
        let port = started.port;
        let workspace_id = Some(started.workspace_id);

        // Read cookie from workspace storage for WebSocket auth (ADR 0020)
        let cookie = match workspace_id.as_deref() {
            Some(ws_id) => workspace::read_cookie_file(ws_id)
                .ok_or_else(|| format!("Failed to read cookie for workspace '{ws_id}'"))?,
            None => return Err("workspace start did not report workspace ID".to_string()),
        };

        // Wait for TCP readiness (configurable; default is higher on Windows
        // because epmd + BEAM node startup is slower there, especially when
        // epmd is not already running).
        let default_timeout_ms: u64 = if cfg!(windows) { 30_000 } else { 15_000 };
        let timeout_ms: u64 = std::env::var("BEAMTALK_REPL_STARTUP_TIMEOUT_MS")
            .ok()
            .and_then(|s| s.parse().ok())
            .unwrap_or(default_timeout_ms);
        let max_attempts = timeout_ms.div_ceil(300);

        for _ in 0..max_attempts {
            if StdTcpStream::connect(format!("127.0.0.1:{port}")).is_ok() {
                eprintln!("MCP tests: REPL workspace ready on port {port}");
                return Ok(ReplWorkspace {
                    port,
                    cookie,
                    workspace_id,
                });
            }
            std::thread::sleep(Duration::from_millis(300));
        }
        Err(format!(
            "REPL reported port {port} but TCP connect failed after {timeout_ms}ms"
        ))
    }

    /// Get the port and cookie of the shared REPL, starting it if needed.
    fn test_port_and_cookie() -> Result<(u16, String), String> {
        if let Ok(port) = std::env::var("BEAMTALK_TEST_PORT")
            && let Ok(p) = port.parse()
        {
            let cookie = std::env::var("BEAMTALK_TEST_COOKIE").unwrap_or_default();
            return Ok((p, cookie));
        }
        match REPL.as_ref() {
            Ok(repl) => Ok((repl.port, repl.cookie.clone())),
            Err(e) => Err(e.clone()),
        }
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_eval_arithmetic() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.eval("2 + 3").await.unwrap();
        assert!(!resp.is_error(), "eval should succeed");
        assert_eq!(resp.value_string(), "5");
        client.close().await;
        Ok(())
    }

    /// BT-5884: `close_session` removes the session from the workspace, so
    /// opening and closing clients does not grow `Workspace sessions`.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_close_session_unregisters_session() -> Result<(), Box<dyn std::error::Error>> {
        async fn sessions(observer: &ReplClient) -> i64 {
            let resp = observer.eval("Workspace sessions size").await.unwrap();
            resp.value_string().parse().expect("integer session count")
        }
        let (port, cookie) = test_port_and_cookie()?;
        let observer = ReplClient::connect(port, &cookie, None).await?;
        let before = sessions(&observer).await;
        for _ in 0..5 {
            let client = ReplClient::connect(port, &cookie, None).await?;
            let resp = client.eval("1 + 1").await.unwrap();
            assert_eq!(resp.value_string(), "2");
            client.close_session().await;
        }
        assert_eq!(
            sessions(&observer).await,
            before,
            "closed clients must not stay registered"
        );
        observer.close().await;
        Ok(())
    }

    /// BT-7277: with `interrupt_on_disconnect` a running eval stops when the
    /// connection goes away without a `close` (as when `beamtalk-mcp` is
    /// killed); without it the workspace goes on with it.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_a_lost_connection_ends_its_eval_only_when_asked()
    -> Result<(), Box<dyn std::error::Error>> {
        /// How often the eval wrote so far. It appends one byte each time: a file
        /// it wrote anew would be empty for a moment each time (BT-7320).
        async fn writes(file: &std::path::Path) -> u64 {
            tokio::fs::metadata(file).await.map_or(0, |meta| meta.len())
        }
        let (port, cookie) = test_port_and_cookie()?;
        let dir = tempfile::tempdir()?;
        // Every way a tool of this server evaluates code: `evaluate`, with a trace,
        // and `profile`, which the workspace runs in a job of its own.
        for (how, interrupt_on_disconnect) in [
            ("eval", true),
            ("trace", true),
            ("profile", true),
            ("eval", false),
        ] {
            let case = format!("{how}, interrupt_on_disconnect: {interrupt_on_disconnect}");
            let file = dir.path().join(format!("{how}-{interrupt_on_disconnect}"));
            // At most 10 s, so that the eval nobody stops ends by itself.
            let code = format!(
                "1 to: 100 do: [:i | \
                 (File appendAll: {:?} contents: \"x\") unwrap. \
                 Erlang timer sleep: 100]",
                file.to_string_lossy()
            );
            let terms = ConnectionTerms {
                interrupt_on_disconnect,
                ..ConnectionTerms::default()
            };
            let client =
                Arc::new(ReplClient::connect_with_resume(port, &cookie, None, None, terms).await?);
            let evaluating = Arc::clone(&client);
            let eval = tokio::spawn(async move {
                match how {
                    "profile" => evaluating.profile(&code, None).await,
                    _ => {
                        evaluating
                            .evaluate_with_options(&code, how == "trace")
                            .await
                    }
                }
            });
            for _ in 0..100 {
                if writes(&file).await > 0 || eval.is_finished() {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
            // Only an eval that is still running can be seen to stop.
            assert!(
                !eval.is_finished(),
                "the eval ended by itself: {case}: {:?}",
                eval.await
            );
            assert!(
                writes(&file).await > 0,
                "the eval neither wrote nor answered: {case}"
            );
            // Not `eval.abort()`: a request that is dropped stops itself.
            client.close().await;
            tokio::time::sleep(Duration::from_millis(500)).await;
            let after = writes(&file).await;
            tokio::time::sleep(Duration::from_millis(500)).await;
            assert_eq!(
                writes(&file).await == after,
                interrupt_on_disconnect,
                "{case}"
            );
            eval.abort();
        }
        Ok(())
    }

    /// BT-6182: `list_packages` against a real workspace returns each
    /// package's version and class count (the detail query once sent `at:`,
    /// which `Package` does not understand, so only names came back).
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_list_packages_returns_version_and_class_count()
    -> Result<(), Box<dyn std::error::Error>> {
        use crate::server::{BeamtalkMcp, PathPolicy};
        use std::sync::Arc;

        let (port, cookie) = test_port_and_cookie()?;
        let client = Arc::new(ReplClient::connect(port, &cookie, None).await?);
        // Ground truth, read through the selectors `Package` defines.
        let version = client
            .eval("(Package named: \"stdlib\") version")
            .await?
            .value_string();
        let class_count = client
            .eval("(Package named: \"stdlib\") classes size printString")
            .await?
            .value_string();
        let version = version.trim_matches('"');
        let class_count = class_count.trim_matches('"');
        assert!(
            class_count.parse::<usize>()? > 0,
            "stdlib should have classes"
        );

        let mcp = BeamtalkMcp::new(Arc::clone(&client), PathPolicy::Unconfined);
        let result = mcp
            .list_packages(rmcp::handler::server::wrapper::Parameters(
                crate::server::ListPackagesParams {
                    detail: true,
                    readme: None,
                },
            ))
            .await
            .map_err(|e| e.message)?;
        let text = result
            .content
            .iter()
            .filter_map(|c| c.as_text().map(|t| t.text.as_str()))
            .collect::<Vec<_>>()
            .join("\n");
        let expected = format!("stdlib v{version} ({class_count} classes) deps: none");
        assert!(
            text.lines().any(|l| l == expected),
            "expected line `{expected}` in list_packages output, got: {text}"
        );
        assert!(
            !text.contains("unavailable"),
            "must not be the names-only fallback: {text}"
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_eval_string() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.eval("\"hello\"").await.unwrap();
        assert!(!resp.is_error(), "eval should succeed");
        // BT-4167: Strings display quoted.
        assert_eq!(resp.value_string(), "\"hello\"");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_eval_error() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.eval("42 nonexistentMethod").await.unwrap();
        assert!(resp.is_error(), "should be an error");
        assert!(resp.error_message().is_some(), "should have error message");
        client.close().await;
        Ok(())
    }

    // ADR 0081 Phase 6: the `bindings` / `clear` ops were removed.
    // Session state is read and reset via the `Session` API
    // (`Session current bindings keys`, `Session current clear`) over the
    // REPL evaluate path.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_session_bindings_via_evaluate() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Set a binding
        let resp = client.eval("testVar := 99").await.unwrap();
        assert!(!resp.is_error());

        // Read session-local binding names via the Session API
        let resp = client.eval("Session current bindings keys").await.unwrap();
        assert!(!resp.is_error());
        let keys = resp.value_string();
        assert!(
            keys.contains("testVar"),
            "testVar should be in session bindings keys: {keys}"
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_session_clear_via_evaluate() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Set a binding, then clear via the Session API
        let _ = client.eval("clearTestVar := 42").await.unwrap();
        let resp = client.eval("Session current clear").await.unwrap();
        assert!(!resp.is_error(), "Session current clear should succeed");

        // Verify the binding is gone from the session-local keys
        let resp = client.eval("Session current bindings keys").await.unwrap();
        let keys = resp.value_string();
        assert!(
            !keys.contains("clearTestVar"),
            "clearTestVar should be cleared: {keys}"
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_actors_list() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.actors().await.unwrap();
        assert!(!resp.is_error());
        assert!(resp.actors.is_some(), "should return actors list");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_supervision_tree() -> Result<(), Box<dyn std::error::Error>> {
        // ADR 0092: the supervision-tree snapshot the `supervision_tree`
        // MCP tool surfaces, driven through the shared eval seam.
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // The default-scope serialised tree round-trips without error (it is a
        // possibly-empty List, never an error).
        let resp = client
            .evaluate_with_options("ProcessNavigation default tree asDictionaries", false)
            .await
            .unwrap();
        assert!(
            !resp.is_error(),
            "supervision_tree (default) should succeed: {:?}",
            resp.error
        );

        // The privileged `system` scope is a superset of `default` — it includes
        // the runtime internals `default` filters out.
        let resp = client
            .evaluate_with_options(
                "ProcessNavigation system tree size >= ProcessNavigation default tree size",
                false,
            )
            .await
            .unwrap();
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "true");

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_complete() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let code = "Integer ";
        let resp = client.complete(code, code.len()).await.unwrap();
        assert!(!resp.is_error());
        assert!(resp.completions.is_some(), "should return completions list");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_complete_chain() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        // Chain completion: "hello" size → should resolve to Integer methods
        let code = "\"hello\" size ";
        let resp = client.complete(code, code.len()).await.unwrap();
        assert!(!resp.is_error());
        let completions = resp.completions.unwrap_or_default();
        assert!(
            completions.iter().any(|c| c == "abs"),
            "chain completions should include Integer method 'abs': {completions:?}"
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_load_file_and_spawn_actor() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Load counter
        let resp = client
            .evaluate_with_options(
                "Workspace load: \"examples/getting-started/src/counter.bt\"",
                false,
            )
            .await
            .unwrap();
        assert!(!resp.is_error(), "load should succeed: {:?}", resp.error);

        // Spawn actor
        let resp = client.eval("testCounter := Counter spawn").await.unwrap();
        assert!(!resp.is_error());
        let value = resp.value_string();
        assert!(
            value.contains("Actor"),
            "spawn should return actor ref: {value}"
        );

        // Increment
        let resp = client.eval("testCounter increment").await.unwrap();
        assert!(!resp.is_error());

        // Check actors list
        let resp = client.actors().await.unwrap();
        let actors = resp.actors.unwrap_or_default();
        assert!(
            actors.iter().any(|a| a.class == "Counter"),
            "Counter should appear in actors list"
        );

        // Inspect
        let counter = actors.iter().find(|a| a.class == "Counter").unwrap();
        let resp = client.inspect(&counter.pid).await.unwrap();
        assert!(!resp.is_error());
        assert!(resp.state.is_some(), "inspect should return state");
        client.close().await;
        Ok(())
    }

    /// BT-7298: here and not with the tools' other tests, since the shared workspace
    /// is this module's.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_every_tool_answers_an_unknown_class_in_the_same_words()
    -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        crate::server::tests::unknown_class::check_every_tool(client).await
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_docs() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client
            .evaluate_with_options("Beamtalk help: Integer", false)
            .await
            .unwrap();
        if resp.is_error() {
            // Some test environments may not have stdlib classes loaded; accept
            // a missing-class error as a soft skip.
            if let Some(err) = resp.error_message()
                && err.contains("No class is called")
            {
                eprintln!("docs skipped: {err}");
                client.close().await;
                return Ok(());
            }
        }
        assert!(!resp.is_error(), "docs should succeed: {:?}", resp.error);
        let docs = resp.value_string();
        assert!(!docs.is_empty(), "docs should not be empty");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_value_string_formats_correctly() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Integer value
        let resp = client.eval("42").await.unwrap();
        assert_eq!(resp.value_string(), "42");

        // String value (BT-4167: quoted).
        let resp = client.eval("\"test\"").await.unwrap();
        assert_eq!(resp.value_string(), "\"test\"");

        // Nil value
        let resp = client.eval("nil").await.unwrap();
        assert_eq!(resp.value_string(), "nil");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    async fn test_connection_failure() {
        // Port 1 should never have a REPL running
        let result = ReplClient::connect(1, "dummy", None).await;
        assert!(result.is_err(), "connecting to port 1 should fail");
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_show_codegen() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.show_codegen("1 + 2").await.unwrap();
        assert!(
            !resp.is_error(),
            "show_codegen should succeed: {:?}",
            resp.error
        );
        assert!(
            resp.core_erlang.is_some(),
            "should return core_erlang output"
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_describe() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let resp = client.describe().await.unwrap();
        assert!(
            !resp.is_error(),
            "describe should succeed: {:?}",
            resp.error
        );
        assert!(resp.ops.is_some(), "should return ops");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_unload_module() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Unload op is restored — stdlib classes cannot be removed.
        // Integer is a stdlib class (bt@stdlib@Integer) and must be rejected.
        let resp = client.unload("Integer").await.unwrap();
        assert!(resp.is_error(), "stdlib class cannot be unloaded");
        client.close().await;
        Ok(())
    }

    /// Concurrent loopback node for BT-5029: unlike the shared one-connection
    /// double, it serves every accepted connection on its own task so an
    /// `interrupt` arriving on a second connection can release an `eval`
    /// that is blocked on the first.
    ///
    /// `eval` blocks until an `interrupt` arrives (on any connection), then
    /// answers with an "interrupted" error; `interrupt` answers `done` and
    /// records the `session` it carried.
    struct InterruptNode {
        port: u16,
        interrupt_sessions: Arc<std::sync::Mutex<Vec<Option<String>>>>,
        /// The `resume` field of every `auth` frame received, in order.
        auth_resumes: Arc<std::sync::Mutex<Vec<Option<String>>>>,
        accepted: Arc<std::sync::atomic::AtomicUsize>,
        task: tokio::task::JoinHandle<()>,
    }

    impl Drop for InterruptNode {
        fn drop(&mut self) {
            self.task.abort();
        }
    }

    async fn spawn_interrupt_node() -> InterruptNode {
        use futures_util::StreamExt;
        use serde_json::{Value, json};
        use std::sync::atomic::AtomicUsize;

        let listener = tokio::net::TcpListener::bind("127.0.0.1:0")
            .await
            .expect("bind");
        let port = listener.local_addr().expect("addr").port();
        let released = Arc::new(tokio::sync::Notify::new());
        let interrupt_sessions = Arc::new(std::sync::Mutex::new(Vec::new()));
        let auth_resumes = Arc::new(std::sync::Mutex::new(Vec::new()));
        let accepted = Arc::new(AtomicUsize::new(0));
        let (sessions, count, notify, resumes) = (
            Arc::clone(&interrupt_sessions),
            Arc::clone(&accepted),
            Arc::clone(&released),
            Arc::clone(&auth_resumes),
        );
        let task = tokio::spawn(async move {
            while let Ok((stream, _)) = listener.accept().await {
                count.fetch_add(1, Ordering::SeqCst);
                let (sessions, notify, resumes) = (
                    Arc::clone(&sessions),
                    Arc::clone(&notify),
                    Arc::clone(&resumes),
                );
                tokio::spawn(async move {
                    let Ok(mut ws) = tokio_tungstenite::accept_async(stream).await else {
                        return;
                    };
                    let send = |v: Value| Message::Text(v.to_string().into());
                    let _ = ws.send(send(json!({"op": "auth-required"}))).await;
                    if let Some(Ok(Message::Text(auth))) = ws.next().await {
                        let auth: Value = serde_json::from_str(&auth).unwrap_or(json!({}));
                        resumes
                            .lock()
                            .unwrap()
                            .push(auth.get("resume").and_then(Value::as_str).map(String::from));
                    }
                    let _ = ws.send(send(json!({"type": "auth_ok"}))).await;
                    let _ = ws
                        .send(send(json!({"op": "session-started", "session": "sess-1"})))
                        .await;
                    while let Some(Ok(Message::Text(body))) = ws.next().await {
                        let req: Value = serde_json::from_str(&body).unwrap_or(json!({}));
                        let reply = match req.get("op").and_then(Value::as_str) {
                            Some("describe") => {
                                beamtalk_repl_protocol::test_support::describe_reply(
                                    &req,
                                    &beamtalk_repl_protocol::test_support::matching_versions(),
                                )
                            }
                            Some("eval") => {
                                notify.notified().await;
                                send(json!({"status": ["done", "error"], "error": "interrupted"}))
                            }
                            Some("interrupt") => {
                                sessions.lock().unwrap().push(
                                    req.get("session").and_then(Value::as_str).map(String::from),
                                );
                                notify.notify_waiters();
                                send(json!({"status": ["done"]}))
                            }
                            _ => send(json!({"status": ["done"]})),
                        };
                        if ws.send(reply).await.is_err() {
                            break;
                        }
                    }
                });
            }
        });
        InterruptNode {
            port,
            interrupt_sessions,
            auth_resumes,
            accepted,
            task,
        }
    }

    /// BT-5029: `interrupt` must not queue behind the eval it cancels. The
    /// 10 s guard exists only so a regression fails instead of hanging; the
    /// assertions are on outcomes, not elapsed time.
    #[tokio::test]
    async fn interrupt_cancels_in_flight_eval_over_separate_connection() {
        let node = spawn_interrupt_node().await;
        let client = Arc::new(
            ReplClient::connect(node.port, "cookie", None)
                .await
                .expect("connect"),
        );

        let eval = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.eval("[true] whileTrue").await })
        };
        // Wait until the node has actually received the eval-holding
        // connection's request, i.e. a second connection is the only way in.
        while node.accepted.load(Ordering::SeqCst) < 1 {
            tokio::task::yield_now().await;
        }

        let interrupt = tokio::time::timeout(Duration::from_secs(10), client.interrupt())
            .await
            .expect("interrupt must not wait for the in-flight eval")
            .expect("interrupt");
        assert!(!interrupt.is_error());

        let eval = tokio::time::timeout(Duration::from_secs(10), eval)
            .await
            .expect("eval must end once interrupted")
            .expect("join")
            .expect("eval response");
        assert!(eval.is_error(), "eval should report the interruption");
        assert_eq!(
            eval.error_message(),
            Some("interrupted"),
            "eval ended because of the interrupt"
        );

        assert_eq!(node.accepted.load(Ordering::SeqCst), 2, "own connection");
        // The probe must not resume the session: on a joined session it would
        // count as another shell (BT-5768).
        assert_eq!(
            *node.auth_resumes.lock().unwrap(),
            vec![None, None],
            "neither the main connection nor the interrupt probe resumes a session"
        );
        assert_eq!(
            *node.interrupt_sessions.lock().unwrap(),
            vec![Some("sess-1".to_string())],
            "interrupt targets this client's session"
        );
    }

    // --- BT-5935: id-correlated replies and same-socket interrupt (ADR 0157 W1/W9) ---

    /// A loopback node that grants the `request_jobs` opt-in and runs each
    /// request on its own task, so replies leave in whatever order the script
    /// below dictates (the way an opted-in workspace answers).
    ///
    /// `eval` and `test-all` block until an `interrupt {target}` names them,
    /// then answer `interrupted`. `list-classes` is held until `actors` has been
    /// answered, so its reply is the later one. `interrupt` is answered at once.
    struct JobsNode {
        port: u16,
        /// Every frame received after the handshake, in arrival order.
        seen: Arc<std::sync::Mutex<Vec<serde_json::Value>>>,
        /// The `auth` frames received, one per connection.
        auths: Arc<std::sync::Mutex<Vec<serde_json::Value>>>,
        /// Largest number of `eval`s the node ever had open at once.
        max_evals_open: Arc<std::sync::atomic::AtomicUsize>,
        task: tokio::task::JoinHandle<()>,
    }

    impl Drop for JobsNode {
        fn drop(&mut self) {
            self.task.abort();
        }
    }

    impl JobsNode {
        fn ops(&self) -> Vec<String> {
            self.seen
                .lock()
                .unwrap()
                .iter()
                .filter_map(|f| f.get("op").and_then(|o| o.as_str()).map(String::from))
                .collect()
        }

        /// The `target` of every `interrupt` received.
        fn interrupt_targets(&self) -> Vec<Option<String>> {
            self.seen
                .lock()
                .unwrap()
                .iter()
                .filter(|f| f.get("op").and_then(|o| o.as_str()) == Some("interrupt"))
                .map(|f| f.get("target").and_then(|t| t.as_str()).map(String::from))
                .collect()
        }

        /// The id of the first request with `op`.
        fn id_of(&self, op: &str) -> Option<String> {
            self.seen
                .lock()
                .unwrap()
                .iter()
                .find(|f| f.get("op").and_then(|o| o.as_str()) == Some(op))
                .and_then(|f| f.get("id").and_then(|i| i.as_str()).map(String::from))
        }

        async fn wait_for_op(&self, op: &str) {
            for _ in 0..500 {
                if self.ops().iter().any(|o| o == op) {
                    return;
                }
                tokio::time::sleep(Duration::from_millis(10)).await; // sleep: poll the node's inbox
            }
            panic!("node never received `{op}`; saw {:?}", self.ops());
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "one scripted node, easier to read whole"
    )]
    async fn spawn_jobs_node(grant: bool) -> JobsNode {
        use futures_util::{SinkExt, StreamExt};
        use serde_json::{Value, json};
        use std::collections::HashMap;
        use std::sync::atomic::AtomicUsize;
        use tokio::sync::{Notify, mpsc};

        let listener = tokio::net::TcpListener::bind("127.0.0.1:0")
            .await
            .expect("bind");
        let port = listener.local_addr().expect("addr").port();
        let seen = Arc::new(std::sync::Mutex::new(Vec::<Value>::new()));
        let auths = Arc::new(std::sync::Mutex::new(Vec::<Value>::new()));
        let evals_open = Arc::new(AtomicUsize::new(0));
        let max_evals_open = Arc::new(AtomicUsize::new(0));
        let (seen_t, auths_t, open_t, max_t) = (
            Arc::clone(&seen),
            Arc::clone(&auths),
            Arc::clone(&evals_open),
            Arc::clone(&max_evals_open),
        );
        let task = tokio::spawn(async move {
            while let Ok((stream, _)) = listener.accept().await {
                let (seen, auths, open, max) = (
                    Arc::clone(&seen_t),
                    Arc::clone(&auths_t),
                    Arc::clone(&open_t),
                    Arc::clone(&max_t),
                );
                tokio::spawn(async move {
                    let Ok(ws) = tokio_tungstenite::accept_async(stream).await else {
                        return;
                    };
                    let (mut sink, mut stream) = ws.split();
                    let frame = |v: Value| Message::Text(v.to_string().into());
                    let _ = sink.send(frame(json!({"op": "auth-required"}))).await;
                    let Some(Ok(Message::Text(auth))) = stream.next().await else {
                        return;
                    };
                    let auth: Value = serde_json::from_str(&auth).unwrap_or(json!({}));
                    let opted_in = auth.get("request_jobs") == Some(&json!(true));
                    auths.lock().unwrap().push(auth);
                    let mut ok = json!({"type": "auth_ok"});
                    if grant && opted_in {
                        ok["request_jobs"] = json!(true);
                    }
                    let _ = sink.send(frame(ok)).await;
                    let _ = sink
                        .send(frame(json!({"op": "session-started", "session": "sess-1"})))
                        .await;

                    // One writer, so job tasks can answer in any order.
                    let (out, mut out_rx) = mpsc::unbounded_channel::<Value>();
                    tokio::spawn(async move {
                        while let Some(v) = out_rx.recv().await {
                            if sink.send(frame(v)).await.is_err() {
                                break;
                            }
                        }
                    });
                    let waiting: Arc<std::sync::Mutex<HashMap<String, Arc<Notify>>>> =
                        Arc::default();
                    let actors_answered = Arc::new(Notify::new());

                    while let Some(Ok(Message::Text(body))) = stream.next().await {
                        let req: Value = serde_json::from_str(&body).unwrap_or(json!({}));
                        seen.lock().unwrap().push(req.clone());
                        let id = req.get("id").cloned().unwrap_or(Value::Null);
                        let key = id.as_str().unwrap_or_default().to_string();
                        let out = out.clone();
                        match req.get("op").and_then(Value::as_str) {
                            Some("describe") => {
                                let reply = beamtalk_repl_protocol::test_support::describe_reply(
                                    &req,
                                    &beamtalk_repl_protocol::test_support::matching_versions(),
                                );
                                if let Message::Text(t) = reply {
                                    let _ = out.send(serde_json::from_str(&t).unwrap());
                                }
                            }
                            Some(op @ ("eval" | "test-all")) => {
                                let released = Arc::new(Notify::new());
                                waiting.lock().unwrap().insert(key, Arc::clone(&released));
                                let is_eval = op == "eval";
                                if is_eval {
                                    let now = open.fetch_add(1, Ordering::SeqCst) + 1;
                                    max.fetch_max(now, Ordering::SeqCst);
                                }
                                let open = Arc::clone(&open);
                                tokio::spawn(async move {
                                    released.notified().await;
                                    if is_eval {
                                        open.fetch_sub(1, Ordering::SeqCst);
                                    }
                                    let _ = out.send(json!({
                                        "id": id, "status": ["done", "error"],
                                        "error": "interrupted"
                                    }));
                                });
                            }
                            Some("list-classes") => {
                                let answered = Arc::clone(&actors_answered);
                                tokio::spawn(async move {
                                    answered.notified().await;
                                    let _ = out.send(json!({
                                        "id": id, "status": ["done"], "value": "classes"
                                    }));
                                });
                            }
                            Some("actors") => {
                                // A chunk and a push between the replies: neither is one.
                                let _ = out.send(json!({"id": "other", "out": "chunk"}));
                                let _ = out.send(json!({"push": "actors"}));
                                let _ = out.send(json!({
                                    "id": id, "status": ["done"], "value": "actors"
                                }));
                                actors_answered.notify_one();
                            }
                            Some("interrupt") => {
                                if let Some(target) = req.get("target").and_then(Value::as_str)
                                    && let Some(job) = waiting.lock().unwrap().get(target)
                                {
                                    job.notify_one();
                                }
                                let _ = out.send(json!({"id": id, "status": ["done"]}));
                            }
                            _ => {
                                let _ = out.send(json!({"id": id, "status": ["done"]}));
                            }
                        }
                    }
                });
            }
        });
        JobsNode {
            port,
            seen,
            auths,
            max_evals_open,
            task,
        }
    }

    async fn connect_jobs(node: &JobsNode) -> Arc<ReplClient> {
        Arc::new(
            ReplClient::connect(node.port, "cookie", None)
                .await
                .expect("connect"),
        )
    }

    #[tokio::test]
    async fn opts_in_to_request_jobs_and_reads_the_echo() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;
        assert!(client.request_jobs(), "the node echoed the opt-in");
        assert_eq!(node.auths.lock().unwrap()[0]["request_jobs"], true);

        // A node that predates the field sends no echo: one request at a time.
        let old = spawn_jobs_node(false).await;
        let client = connect_jobs(&old).await;
        assert!(!client.request_jobs());
    }

    /// The first reply to leave is the second request's: each caller still gets
    /// its own, and the `out` chunk and push between them are not replies.
    #[tokio::test]
    async fn interleaved_replies_reach_the_request_they_answer() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;

        let slow = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.list_classes(None).await })
        };
        node.wait_for_op("list-classes").await;
        let fast = client.actors().await.expect("actors reply");
        assert_eq!(fast.value_string(), "actors");

        let slow = slow.await.expect("join").expect("list-classes reply");
        assert_eq!(
            slow.value_string(),
            "classes",
            "got the other request's reply"
        );
        assert_eq!(node.auths.lock().unwrap().len(), 1, "one socket throughout");
    }

    /// W9: the interrupt travels on the socket the eval is blocking, and names it.
    #[tokio::test]
    async fn interrupt_cancels_an_in_flight_eval_on_the_same_socket() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;

        let eval = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.eval("[true] whileTrue").await })
        };
        node.wait_for_op("eval").await;

        let interrupt = tokio::time::timeout(Duration::from_secs(10), client.interrupt())
            .await
            .expect("interrupt must not wait for the eval")
            .expect("interrupt");
        assert!(!interrupt.is_error());
        let eval = tokio::time::timeout(Duration::from_secs(10), eval)
            .await
            .expect("eval ends once interrupted")
            .expect("join")
            .expect("eval reply");
        assert_eq!(eval.error_message(), Some("interrupted"));

        assert_eq!(node.auths.lock().unwrap().len(), 1, "no second connection");
        assert_eq!(node.interrupt_targets(), vec![node.id_of("eval")]);
    }

    /// A test run is a job: `interrupt` cancels it by id as well as an eval.
    #[tokio::test]
    async fn interrupt_cancels_a_test_run_on_the_same_socket() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;

        let tests = {
            let client = Arc::clone(&client);
            tokio::spawn(async move {
                client
                    .run_tests(&test_request(
                        None,
                        None,
                        false,
                        &PropertyOptions::default(),
                    ))
                    .await
            })
        };
        node.wait_for_op("test-all").await;
        client.interrupt().await.expect("interrupt");
        let tests = tokio::time::timeout(Duration::from_secs(10), tests)
            .await
            .expect("the run ends once interrupted")
            .expect("join")
            .expect("test reply");
        assert!(tests.is_error());
        assert_eq!(node.auths.lock().unwrap().len(), 1);
        assert_eq!(node.interrupt_targets(), vec![node.id_of("test-all")]);
    }

    #[tokio::test]
    async fn interrupt_with_nothing_running_sends_the_plain_interrupt() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;
        client.interrupt().await.expect("interrupt");
        assert_eq!(node.interrupt_targets(), vec![None]);
    }

    /// A tool call cancelled by the MCP client drops its future: the work it
    /// started must stop on the workspace too, not run on unseen.
    #[tokio::test]
    async fn dropping_a_request_interrupts_it_on_the_server() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;

        let tests = {
            let client = Arc::clone(&client);
            tokio::spawn(async move {
                client
                    .run_tests(&test_request(
                        None,
                        None,
                        false,
                        &PropertyOptions::default(),
                    ))
                    .await
            })
        };
        node.wait_for_op("test-all").await;
        tests.abort();
        let _ = tests.await;
        node.wait_for_op("interrupt").await;
        assert_eq!(node.interrupt_targets(), vec![node.id_of("test-all")]);

        // The socket is still good for the next request.
        let next = client.actors().await.expect("actors reply");
        assert_eq!(next.value_string(), "actors");
        assert_eq!(node.auths.lock().unwrap().len(), 1);
    }

    /// An eval that outlives its timeout is interrupted and the connection kept,
    /// instead of being closed and re-dialled.
    #[tokio::test]
    async fn a_timed_out_eval_is_interrupted_and_the_socket_kept() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;
        let err = client
            .evaluate_with_timeout("1", false, Some(Duration::from_millis(100)))
            .await
            .expect_err("a silent eval must time out");
        assert!(err.contains("timed out"), "got: {err}");
        assert_eq!(node.interrupt_targets(), vec![node.id_of("eval")]);

        // The interrupted eval's slot is free again, on the same connection.
        let next = client.actors().await.expect("actors reply");
        assert_eq!(next.value_string(), "actors");
        assert_eq!(node.auths.lock().unwrap().len(), 1, "no reconnect");
    }

    /// The node runs other ops as jobs but an eval holds the session's one eval
    /// slot, so the client must not put two on the wire at once.
    #[tokio::test]
    async fn evals_are_sent_one_at_a_time_on_a_jobs_connection() {
        let node = spawn_jobs_node(true).await;
        let client = connect_jobs(&node).await;
        let first = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.eval("1").await })
        };
        node.wait_for_op("eval").await;
        let second = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.eval("2").await })
        };
        tokio::time::sleep(Duration::from_millis(100)).await; // sleep: give a wrong second send time to arrive
        assert_eq!(node.ops().iter().filter(|o| *o == "eval").count(), 1);

        // Interrupting releases the first, which lets the second go out.
        client.interrupt().await.expect("interrupt");
        first.await.expect("join").expect("first reply");
        node.wait_for_op("eval").await;
        while node.ops().iter().filter(|o| *o == "eval").count() < 2 {
            tokio::time::sleep(Duration::from_millis(10)).await; // sleep: poll the node's inbox
        }
        client.interrupt().await.expect("interrupt");
        second.await.expect("join").expect("second reply");
        assert_eq!(node.max_evals_open.load(Ordering::SeqCst), 1);
    }

    /// Against a workspace that did not grant the opt-in the client keeps the
    /// one-request-at-a-time rule and the out-of-band interrupt (the fallback).
    #[tokio::test]
    async fn without_the_grant_interrupt_uses_a_second_connection() {
        let node = spawn_jobs_node(false).await;
        let client = connect_jobs(&node).await;
        assert!(!client.request_jobs());

        let eval = {
            let client = Arc::clone(&client);
            tokio::spawn(async move { client.eval("[true] whileTrue").await })
        };
        node.wait_for_op("eval").await;
        client.interrupt().await.expect("interrupt");
        // The probe's interrupt names the session, not the request.
        assert_eq!(node.interrupt_targets(), vec![None]);
        assert_eq!(node.auths.lock().unwrap().len(), 2, "a second connection");
        // The fake only releases evals named by `target`, so release it the
        // way the connection's owner would: by closing the client.
        eval.abort();
    }

    /// BT-5029: the eval timeout is selectable per call.
    #[tokio::test]
    async fn evaluate_with_timeout_honours_per_call_timeout() {
        let node = spawn_interrupt_node().await; // `eval` never answers on its own
        let client = ReplClient::connect(node.port, "cookie", None)
            .await
            .expect("connect");
        let err = client
            .evaluate_with_timeout("1", false, Some(Duration::from_millis(100)))
            .await
            .expect_err("a silent eval must time out");
        assert!(err.contains("timed out"), "got: {err}");
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_interrupt() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        // Interrupt when nothing is running should still succeed
        let resp = client.interrupt().await.unwrap();
        // It's OK if this returns an error (nothing to interrupt) — we just verify it doesn't crash
        let _ = resp;
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_test_all() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Load a test fixture first so there is at least one test class to run
        let load_resp = client
            .evaluate_with_options("Workspace load: \"stdlib/test/arithmetic_test.bt\"", false)
            .await
            .unwrap();
        assert!(
            !load_resp.is_error(),
            "load should succeed: {:?}",
            load_resp.error
        );

        let resp = client
            .run_tests(&test_request(
                None,
                None,
                false,
                &PropertyOptions::default(),
            ))
            .await
            .unwrap();
        assert!(
            !resp.is_error(),
            "test-all should succeed: {:?}",
            resp.error
        );
        assert!(
            resp.results.is_some(),
            "test-all should return a results map"
        );
        assert!(
            !resp.has_test_error(),
            "test-all should pass: status={:?} results={:?}",
            resp.status,
            resp.results
        );
        client.close().await;
        Ok(())
    }

    /// BT-6061: a profiled test run carries the `profile` report.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_test_class_profiled() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let load_resp = client
            .evaluate_with_options("Workspace load: \"stdlib/test/arithmetic_test.bt\"", false)
            .await
            .unwrap();
        assert!(!load_resp.is_error(), "load: {:?}", load_resp.error);

        let resp = client
            .run_tests(&test_request(
                Some("ArithmeticTest"),
                None,
                true,
                &PropertyOptions::default(),
            ))
            .await
            .unwrap();
        assert!(!resp.is_error(), "test should succeed: {:?}", resp.error);
        let results = resp.results.expect("results");
        let profile = &results["profile"];
        assert!(profile["wall_ms"].as_f64().is_some(), "{results}");
        assert!(profile["methods"].is_array(), "{results}");

        // Not asked for: no profile.
        let plain = client
            .run_tests(&test_request(
                Some("ArithmeticTest"),
                None,
                false,
                &PropertyOptions::default(),
            ))
            .await
            .unwrap();
        assert!(plain.results.expect("results").get("profile").is_none());
        client.close().await;
        Ok(())
    }

    /// ADR 0163 decision 3 (BT-6454): a replay token reproduces its failure
    /// through the `test` op, which runs that one test and no other; the seed
    /// and case count are the request's alone.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_property_replay_reproduces_a_failure() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let defined = client
            .evaluate_with_options(
                "TestCase subclass: McpPropertyReplayTest\n  \
                 testBelowTen => self forAll: Arbitrary integer check: [:n | n < 10]",
                false,
            )
            .await
            .unwrap();
        assert!(!defined.is_error(), "define: {:?}", defined.error);

        // The class fails on purpose and the workspace is shared with other
        // tests (`test_test_all` runs every loaded test), so every request is
        // made first, the class is unloaded, and only then is anything asserted.
        let seeded = client
            .run_tests(&test_request(
                Some("McpPropertyReplayTest"),
                None,
                false,
                &PropertyOptions {
                    seed: Some(3),
                    cases: Some(50),
                    replay: None,
                },
            ))
            .await
            .unwrap();
        let token = seeded
            .results
            .as_ref()
            .and_then(|r| r["tests"][0]["error"].as_str())
            .and_then(|e| e.split("--property-replay \"").nth(1))
            .and_then(|rest| rest.split('"').next())
            .map(str::to_string);
        let replayed = client
            .run_tests(&test_request(
                None,
                None,
                false,
                &PropertyOptions {
                    replay: token.clone(),
                    ..PropertyOptions::default()
                },
            ))
            .await
            .unwrap();
        let refused = client
            .run_tests(&test_request(
                Some("McpPropertyReplayTest"),
                None,
                false,
                &PropertyOptions {
                    replay: Some("McpPropertyReplayTest>>testBelowTen#1=p1.AA".to_string()),
                    ..PropertyOptions::default()
                },
            ))
            .await
            .unwrap();
        let _ = client.unload("McpPropertyReplayTest").await;
        client.close().await;

        let results = seeded.results.expect("results");
        assert_eq!(results["failed"], 1, "{results}");
        let error = results["tests"][0]["error"].as_str().expect("an error");
        assert!(
            error.contains("(base seed 3)"),
            "the request's seed: {error}"
        );
        assert!(error.contains("of 50"), "the request's case count: {error}");
        assert!(token.is_some(), "a replay token in {error}");

        let results = replayed.results.expect("results");
        assert_eq!(results["total"], 1, "{results}");
        assert_eq!(results["failed"], 1, "{results}");
        let error = results["tests"][0]["error"].as_str().expect("an error");
        assert!(
            error.contains("property replayed: the case fails again"),
            "{error}"
        );
        assert!(error.contains("\n    10\n"), "{error}");

        // A token with a scope is refused.
        assert!(refused.is_error(), "{refused:?}");
        Ok(())
    }

    /// BT-6061: the `profile` op runs `Tracing profile:` and answers
    /// `{value, wall_ms, methods}`; stats go back as they were.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_profile_op() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;
        let load = client
            .evaluate_with_options(
                "Workspace load: \"examples/getting-started/src/counter.bt\"",
                false,
            )
            .await
            .unwrap();
        assert!(!load.is_error(), "load should succeed: {:?}", load.error);
        let _ = client.disable_stats().await.unwrap();

        let resp = client
            .profile("Counter spawn increment", Some(3))
            .await
            .unwrap();
        assert!(!resp.is_error(), "profile should succeed: {:?}", resp.error);
        let report = resp.value.expect("value");
        assert_eq!(report["value"], 1, "{report}");
        assert!(report["wall_ms"].as_f64().is_some(), "{report}");
        let methods = report["methods"].as_array().expect("methods");
        assert!(methods.len() <= 3, "{report}");
        let increment = methods
            .iter()
            .find(|m| m["selector"] == "increment")
            .unwrap_or_else(|| panic!("no increment row in {report}"));
        assert_eq!(increment["class"], "Counter");
        assert_eq!(increment["calls"], 1);
        assert_eq!(increment["errors"], 0);

        // The stats are off again after the run.
        let stats = client.actor_stats(None).await.unwrap();
        assert!(
            stats
                .warnings
                .as_ref()
                .is_some_and(|w| w.iter().any(|m| m.starts_with("stats are off"))),
            "stats should be off after a profile: {stats:?}"
        );

        // A syntax error in the code is an error, not a report.
        let bad = client.profile("Counter spawn nope", None).await.unwrap();
        assert!(bad.is_error(), "{bad:?}");
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_test_class() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // Load BUnit test fixture first
        let load_resp = client
            .evaluate_with_options("Workspace load: \"stdlib/test/arithmetic_test.bt\"", false)
            .await
            .unwrap();
        assert!(
            !load_resp.is_error(),
            "load should succeed: {:?}",
            load_resp.error
        );

        // Run tests for the loaded class — must succeed and return structured results
        let resp = client
            .run_tests(&test_request(
                Some("ArithmeticTest"),
                None,
                false,
                &PropertyOptions::default(),
            ))
            .await
            .unwrap();
        assert!(!resp.is_error(), "test should succeed: {:?}", resp.error);
        assert!(resp.results.is_some(), "should return test results");
        assert!(
            !resp.has_test_error(),
            "ArithmeticTest should pass without failures: status={:?} results={:?} error={:?}",
            resp.status,
            resp.results,
            resp.error
        );
        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_reconnect_resumes_session() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let result: Result<(), Box<dyn std::error::Error>> = async {
            // Establish a binding that should survive a reconnect
            let _ = client.eval("reconnectTest := 4242").await?;

            // Close the underlying websocket to simulate a network drop
            client.conn().close().await;

            // Now perform an operation which should trigger reconnect and resume
            let resp = client.eval("Session current bindings keys").await?;
            assert!(
                !resp.is_error(),
                "bindings should be returned after reconnect"
            );
            let keys = resp.value_string();
            assert!(
                keys.contains("reconnectTest"),
                "reconnectTest binding should persist after reconnect: {keys}"
            );
            Ok(())
        }
        .await;
        client.close().await;
        result
    }

    /// Verifies that mutating operations automatically reconnect when the WebSocket
    /// is closed between requests.
    ///
    /// Before the fix, closing the socket and calling `evaluate_with_options` would
    /// return "Trying to work with closed connection" permanently — requiring Claude
    /// Code to be restarted. After the fix, `send` detects a stale-before-send
    /// connection, reconnects once, and succeeds transparently.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_send_once_reconnects_on_stale_connection()
    -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let result: Result<(), Box<dyn std::error::Error>> = async {
            // Establish a binding before the forced connection drop.
            let resp = client
                .evaluate_with_options("staleOnce := 77", false)
                .await?;
            assert!(!resp.is_error(), "initial evaluate should succeed");

            // Force-close the underlying WebSocket to simulate a stale connection
            // (e.g. idle timeout, cowboy restart, or session process crash).
            client.conn().close().await;

            // evaluate_with_options goes through send.  It must reconnect
            // transparently and return the correct result.
            let resp = client.evaluate_with_options("staleOnce + 1", false).await?;
            assert!(
                !resp.is_error(),
                "evaluate_with_options should succeed after reconnect on stale connection: {:?}",
                resp.error
            );
            assert_eq!(
                resp.value_string(),
                "78",
                "result should be correct after send_once reconnect"
            );

            // Confirm the session was resumed and the earlier binding is still visible.
            let resp = client.eval("Session current bindings keys").await?;
            assert!(!resp.is_error(), "bindings should work after reconnect");
            let keys = resp.value_string();
            assert!(
                keys.contains("staleOnce"),
                "staleOnce binding should persist across send_once reconnect: {keys}"
            );
            Ok(())
        }
        .await;
        client.close().await;
        result
    }

    /// ADR 0169: an agent's save from the version it read is refused once
    /// somebody else has changed the method, and nothing is lost.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_save_method_from_an_old_version_is_refused()
    -> Result<(), Box<dyn std::error::Error>> {
        const CLASS: &str = "McpStaleSaveTarget";
        let version = |resp: &ReplResponse| {
            resp.value.as_ref().expect("a value")["version"]
                .as_str()
                .expect("a version")
                .to_string()
        };
        let (port, cookie) = test_port_and_cookie()?;
        let agent = ReplClient::connect(port, &cookie, None).await?;
        let person = ReplClient::connect(port, &cookie, None).await?;
        let resp = person
            .eval("Object subclass: McpStaleSaveTarget\n  class answer => 1")
            .await?;
        assert!(!resp.is_error(), "{:?}", resp.error_message());

        let read = version(&agent.method_source(CLASS, "answer", true).await?);
        let resp = person
            .eval("McpStaleSaveTarget class >> answer => 2")
            .await?;
        assert!(!resp.is_error(), "{:?}", resp.error_message());

        let source = "class answer => 3";
        let resp = agent
            .save_method(CLASS, "answer", source, true, Some(&read))
            .await?;
        assert_eq!(resp.error_kind(), Some("stale_edit"));
        let resp = person.eval("McpStaleSaveTarget answer").await?;
        assert_eq!(resp.value_string(), "2");

        let now = version(&agent.method_source(CLASS, "answer", true).await?);
        let resp = agent
            .save_method(CLASS, "answer", source, true, Some(&now))
            .await?;
        assert!(!resp.is_error(), "{:?}", resp.error_message());
        assert_eq!(resp.value.as_ref().expect("a value")["replaced"], now);
        assert_ne!(version(&resp), now);

        agent.close().await;
        person.close().await;
        Ok(())
    }

    // --- ADR 0112 Phase 4: remove_method MCP tool round-trip ---
    //
    // These exercise the `remove-method` operation the `remove_method` MCP
    // tool sends (BT-5728), and the `removeSelector:ifAbsent:` expression its
    // `if_absent` form still evaluates, against a live workspace — the
    // underlying `removeSelector:` / `removeSelector:ifAbsent:` primitive
    // itself has full E2E coverage in
    // `tests/repl-protocol/cases/remove_selector.btscript`.

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_remove_method_success() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // `Object subclass:` classes are not instantiable (class-methods-only,
        // see "Kinds of Class" in docs/guide-classes-and-values.md) —
        // use `Actor subclass:` + `spawn` for a real instance to message,
        // mirroring `remove_selector.btscript`'s instance-side removal case.
        let resp = client
            .eval("Actor subclass: McpRemoveMethodTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .eval("mcpRemoveMethodTarget := McpRemoveMethodTarget spawn")
            .await?;
        assert!(!resp.is_error(), "spawn should succeed");

        let resp = client.eval("mcpRemoveMethodTarget greet").await?;
        assert!(!resp.is_error());
        // BT-4167: Strings display quoted.
        assert_eq!(resp.value_string(), "\"hi\"");

        let resp = client
            .remove_method("McpRemoveMethodTarget", "greet")
            .await?;
        assert!(
            !resp.is_error(),
            "remove-method should succeed: {:?}",
            resp.error
        );
        assert_eq!(
            resp.value.as_ref().and_then(|v| v.get("class")),
            Some(&serde_json::json!("McpRemoveMethodTarget"))
        );

        let resp = client
            .eval("McpRemoveMethodTarget includesSelector: #greet")
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "false");

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_remove_method_absent_selector_errors() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpRemoveMethodAbsentTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .remove_method("McpRemoveMethodAbsentTarget", "bogus")
            .await?;
        assert!(resp.is_error(), "removing an absent selector should error");
        assert!(
            resp.error_message().is_some(),
            "should carry an error message"
        );

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_remove_method_absent_selector_names_its_kind()
    -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpRemoveMethodIfAbsentTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        // BT-5802: the `remove_method` tool's `if_absent` runs its fallback
        // when the `remove-method` reply names `selector_not_found`; the reply
        // must carry that kind on the wire.
        let resp = client
            .remove_method("McpRemoveMethodIfAbsentTarget", "bogus")
            .await?;
        assert!(resp.is_error(), "removing an absent selector should error");
        assert!(
            resp.is_selector_not_found(),
            "the reply names its kind: {:?}",
            resp.error_kind()
        );

        // A defined selector is removed, so no fallback runs.
        let resp = client
            .remove_method("McpRemoveMethodIfAbsentTarget", "greet")
            .await?;
        assert!(!resp.is_error());
        assert!(!resp.is_selector_not_found());

        client.close().await;
        Ok(())
    }

    // --- ADR 0113 Phase 4: remove_class + destructive-flush MCP
    // tool round-trip ---
    //
    // These exercise the `remove-class` operation the `remove_class` MCP
    // tool sends (BT-5728) and the destructive flush expressions
    // (`Workspace flush: ... confirmDestructive: true` /
    // `flushIncludingDestructive`, written out here) against a live
    // workspace — the underlying `removeFromSystem` ChangeLog-logging and
    // `flushIncludingDestructive`/`confirmDestructive:` staged-delete
    // mechanics have full E2E coverage in
    // `tests/repl-protocol/cases/remove_from_system.btscript` and
    // `workspace_flush_destructive.btscript`; these tests pin that
    // the MCP tools' constructed expressions round-trip correctly through
    // the same `evaluate` path the tools use.

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_remove_class_success() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpRemoveClassTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        // Save a reference before removal, mirroring
        // `remove_from_system.btscript`'s post-removal check.
        let resp = client
            .eval("mcpRemoveClassTargetRef := McpRemoveClassTarget")
            .await?;
        assert!(!resp.is_error());

        let resp = client
            .eval("Object allSubclasses includes: McpRemoveClassTarget")
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "true");

        let resp = client.remove_class("McpRemoveClassTarget").await?;
        assert!(
            !resp.is_error(),
            "remove-class should succeed: {:?}",
            resp.error
        );
        assert!(
            resp.value
                .as_ref()
                .and_then(|v| v.get("flushable"))
                .is_some_and(serde_json::Value::is_boolean),
            "result should report the remove-class entry's flushable flag: {:?}",
            resp.value
        );

        let resp = client
            .eval("Object allSubclasses includes: mcpRemoveClassTargetRef")
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "false");

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_remove_class_refuses_stdlib_class() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // `removeFromSystem` refuses a stdlib class, a refusal `remove_method`
        // does not have (unchanged by ADR 0113).
        let resp = client.remove_class("Integer").await?;
        assert!(resp.is_error(), "removing a stdlib class should error");
        assert!(
            resp.error_message().is_some(),
            "should carry an error message"
        );

        client.close().await;
        Ok(())
    }

    // --- ADR 0114 Phase 5: rename_class/rename_method MCP tool
    // round-trip ---
    //
    // These exercise the `rename-class` / `rename-method` operations the
    // `rename_class`/`rename_method` MCP tools send (BT-5728) against a live
    // workspace — the underlying `renameTo:`/
    // `renameSelector:to:` mutation + xref-driven site discovery +
    // ChangeLog-logging mechanics have full unit/e2e coverage in
    // `stdlib/test/rename_to_test.bt`/`rename_selector_to_test.bt`
    // and `tests/repl-protocol/cases/rename_class_flush_roundtrip
    // .btscript`/`rename_method_flush_roundtrip.btscript`;
    // these tests pin that the operations round-trip and that the resulting
    // ChangeLog entry has the expected `rename-class`/`rename-method` kind.

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_rename_class_success() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpRenameClassTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .rename_class("McpRenameClassTarget", "McpRenameClassRenamed")
            .await?;
        assert!(
            !resp.is_error(),
            "rename-class should succeed: {:?}",
            resp.error
        );
        assert_eq!(
            resp.value.as_ref().and_then(|v| v.get("class")),
            Some(&serde_json::json!("McpRenameClassRenamed"))
        );

        let resp = client
            .eval("Object allSubclasses includes: McpRenameClassRenamed")
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "true");

        // The old name no longer resolves.
        let resp = client.eval("McpRenameClassTarget").await?;
        assert!(resp.is_error(), "old name should no longer resolve");

        // A durable `rename-class` ChangeLog entry was appended.
        let resp = client
            .eval(
                "((Workspace changes select: [:e | e className =:= #McpRenameClassRenamed]) last) kind",
            )
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "#'rename-class'");

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_rename_class_refuses_stdlib_class() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client.rename_class("Integer", "Whole").await?;
        assert!(resp.is_error(), "renaming a stdlib class should error");
        assert!(
            resp.error_message().is_some(),
            "should carry an error message"
        );

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_rename_method_success() -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        // `Value subclass:`, not `Object subclass:` — this test instantiates
        // via `new` below, and `Object` subclasses are not instantiable.
        let resp = client
            .eval("Value subclass: McpRenameMethodTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .rename_method("McpRenameMethodTarget", "greet", "sayHi")
            .await?;
        assert!(
            !resp.is_error(),
            "rename-method should succeed: {:?}",
            resp.error
        );
        assert_eq!(
            resp.value.as_ref().and_then(|v| v.get("selector")),
            Some(&serde_json::json!("sayHi"))
        );

        let resp = client.eval("McpRenameMethodTarget new sayHi").await?;
        assert!(
            !resp.is_error(),
            "new sayHi should succeed: {:?}",
            resp.error
        );
        // BT-4167: Strings display quoted.
        assert_eq!(resp.value_string(), "\"hi\"");

        // The old selector is gone.
        let resp = client.eval("McpRenameMethodTarget new greet").await?;
        assert!(resp.is_error(), "old selector should no longer resolve");

        // A durable `rename-method` ChangeLog entry was appended.
        let resp = client
            .eval(
                "((Workspace changes select: [:e | e className =:= #McpRenameMethodTarget]) last) kind",
            )
            .await?;
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "#'rename-method'");

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_rename_method_refuses_absent_selector() -> Result<(), Box<dyn std::error::Error>>
    {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpRenameMethodAbsentTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .rename_method("McpRenameMethodAbsentTarget", "bogus", "stillBogus")
            .await?;
        assert!(resp.is_error(), "renaming an absent selector should error");
        assert!(
            resp.error_message().is_some(),
            "should carry an error message"
        );

        client.close().await;
        Ok(())
    }

    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_flush_confirm_destructive_expressions_round_trip()
    -> Result<(), Box<dyn std::error::Error>> {
        let (port, cookie) = test_port_and_cookie()?;
        let client = ReplClient::connect(port, &cookie, None).await?;

        let resp = client
            .eval("Object subclass: McpFlushDestructiveTarget\n  greet => \"hi\"")
            .await?;
        assert!(!resp.is_error(), "class definition should succeed");

        let resp = client
            .evaluate_with_options("McpFlushDestructiveTarget removeFromSystem", false)
            .await?;
        assert!(!resp.is_error(), "removeFromSystem should succeed");

        // The scoped destructive flush, as `Workspace flush:confirmDestructive:`.
        // Scoped by *Symbol* (`#McpFlushDestructiveTarget`), not the bare
        // class name: `removeFromSystem` above already unbound that name, so
        // a bare identifier here would fail to evaluate (unresolved class)
        // before the `flush:` send ever runs. `normalise_filter/1`
        // (`beamtalk_workspace_flush.erl`) matches a Symbol against the
        // ChangeLog entry's recorded `class` field by name — no live class
        // needed — exactly the case scoping a destructive flush to an
        // already-removed class requires. This class was never backed by an
        // on-disk file (dynamically defined in this test session), so its
        // `remove-class` entry is `flushable: false` — a safe no-op to
        // flush, not a real delete.
        let resp = client
            .evaluate_with_options(
                "Workspace flush: #McpFlushDestructiveTarget confirmDestructive: true",
                false,
            )
            .await?;
        assert!(
            !resp.is_error(),
            "scoped confirmDestructive: true flush should not error: {:?}",
            resp.error
        );

        // `Workspace flushIncludingDestructive` — the unscoped destructive tier reaches every pending entry, including
        // any left over from other tests in this shared workspace, so it
        // must not error even when nothing new is pending for this class.
        let resp = client
            .evaluate_with_options("Workspace flushIncludingDestructive", false)
            .await?;
        assert!(
            !resp.is_error(),
            "Workspace flushIncludingDestructive should not error: {:?}",
            resp.error
        );

        client.close().await;
        Ok(())
    }

    /// Cleanup test that runs last (alphabetically after all other `test_*` tests).
    ///
    /// Stops the test workspace so the BEAM node doesn't linger for 5 minutes
    /// after the test run. Unlike the previous version, this does NOT call
    /// `process::exit()` — all WebSocket connections are properly closed via
    /// `ReplClient::close()` in each test.
    #[tokio::test]
    #[ignore = "integration test"]
    async fn test_zzz_cleanup() {
        if let Ok(repl) = REPL.as_ref()
            && let Some(ref ws_id) = repl.workspace_id
            && let Some(bin) = find_binary("beamtalk")
        {
            let _ = Command::new(bin)
                .args(["workspace", "stop", ws_id])
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .stderr(Stdio::null())
                .status();
        }
    }

    #[test]
    fn test_io_timeout_default_is_120s() {
        // Tests the pure parser, not the env var / `OnceLock`, so the result
        // does not depend on the caller's environment (BT-5035).
        assert_eq!(parse_test_io_timeout(None), Duration::from_mins(2));
        assert_eq!(parse_test_io_timeout(Some("")), Duration::from_mins(2));
        assert_eq!(parse_test_io_timeout(Some("abc")), Duration::from_mins(2));
        assert_eq!(parse_test_io_timeout(Some("0")), Duration::from_mins(2));
    }

    #[test]
    fn test_io_timeout_honours_override_seconds() {
        assert_eq!(parse_test_io_timeout(Some("30")), Duration::from_secs(30));
    }
}
