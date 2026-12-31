// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! REPL TCP client for communicating with the Beamtalk backend.
//!
//! **DDD Context:** REPL — Client Communication

use beamtalk_process::{errln, out, styled::AsIs};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use miette::{Result, miette};

use beamtalk_repl_protocol::{RequestBuilder, frame_limit};

use super::ReplResponse;
use crate::commands::protocol::ProtocolClient;

/// How a REPL calls itself in [`ReplClient::other_build_note`].
pub(crate) const THIS_REPL: &str = "this REPL";

/// How long `:exit` / Ctrl-D wait for the node to answer `close` (BT-5199).
const CLOSE_REPLY_TIMEOUT: Duration = Duration::from_secs(2);

/// REPL client that wraps [`ProtocolClient`] with REPL-specific operations.
pub(crate) struct ReplClient {
    inner: ProtocolClient,
    /// The `workspaces/` directory the node-identity check reads port files
    /// from (`BeamtalkPaths::workspaces_base_dir`), kept for reconnects.
    workspaces_root: PathBuf,
    /// Session ID assigned by the server
    session_id: Option<String>,
    /// Host address for this connection
    host: String,
    /// Port used for this connection (needed for interrupt connection)
    port: u16,
    /// Cookie used for this connection (needed for interrupt reconnection)
    cookie: String,
    /// `:raw-mfa` (BT-4821): render error stacks with raw MFAs and hidden
    /// frames. A render option of this client alone: it is never sent to the
    /// node, so no other session or client is affected.
    raw_mfa: bool,
    /// Message id of the last streaming eval this shell sent (BT-5768): what
    /// `:interrupt` names, so it never reaches a peer's eval on a joined session.
    last_eval_id: Option<String>,
    /// The workspace's Beamtalk version, as last told to the person.
    workspace_version: Option<String>,
}

impl ReplClient {
    /// Connect to the REPL backend.
    pub(crate) fn connect(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
    ) -> Result<Self> {
        Self::connect_with_handshake_timeout(
            workspaces_root,
            host,
            port,
            cookie,
            crate::commands::protocol::HANDSHAKE_TIMEOUT,
        )
    }

    /// [`connect`](Self::connect) with an explicit handshake deadline (BT-5029).
    ///
    /// Bounds the WebSocket upgrade, auth and `describe` exchange so a listener
    /// that accepts TCP but never answers cannot hang the caller. Once the
    /// handshake completes the connection has no read timeout (evals can run
    /// arbitrarily long).
    pub(crate) fn connect_with_handshake_timeout(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        handshake_timeout: Duration,
    ) -> Result<Self> {
        let inner = ProtocolClient::connect_with_handshake_timeout(
            workspaces_root,
            host,
            port,
            cookie,
            None,
            None,
            handshake_timeout,
        )?;
        let inner = Self::tolerate_restarts(inner);
        let session_id = inner.session_id().map(String::from);

        Ok(Self {
            workspace_version: inner.workspace_version(),
            inner,
            workspaces_root: workspaces_root.to_path_buf(),
            session_id,
            host: host.to_string(),
            port,
            cookie: cookie.to_string(),
            raw_mfa: false,
            last_eval_id: None,
        })
    }

    /// Whether this session renders error stacks in raw form (`:raw-mfa`).
    pub(crate) fn raw_mfa(&self) -> bool {
        self.raw_mfa
    }

    /// Set this session's raw-output render option. Client-side only.
    pub(crate) fn set_raw_mfa(&mut self, on: bool) {
        self.raw_mfa = on;
    }

    /// Connect by joining the live session `session` (BT-5768): this shell
    /// shares that session's bindings and eval queue instead of getting its own.
    /// An unknown, ended or malformed id is a structured error from the node.
    pub(crate) fn connect_joined(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        session: &str,
    ) -> Result<Self> {
        let inner =
            ProtocolClient::connect_join(workspaces_root, host, port, cookie, None, session)?;
        let inner = Self::tolerate_restarts(inner);
        let session_id = inner.session_id().map(String::from);
        Ok(Self {
            workspace_version: inner.workspace_version(),
            inner,
            workspaces_root: workspaces_root.to_path_buf(),
            session_id,
            host: host.to_string(),
            port,
            cookie: cookie.to_string(),
            raw_mfa: false,
            last_eval_id: None,
        })
    }

    /// Reconnect to the REPL backend, attempting to resume the previous session if possible.
    ///
    /// Returns `true` if the previous session was resumed, `false` if a fresh
    /// session was established.
    pub(crate) fn reconnect(&mut self) -> Result<bool> {
        self.reconnect_with_retries(super::MAX_CONNECT_RETRIES, super::RETRY_DELAY_MS)
    }

    /// [`reconnect`](Self::reconnect)'s retry loop, parameterized on attempt
    /// count/delay so tests can exhaust retries against a dead server without
    /// paying `MAX_CONNECT_RETRIES * RETRY_DELAY_MS` of real wall-clock time.
    fn reconnect_with_retries(&mut self, max_retries: u32, retry_delay_ms: u64) -> Result<bool> {
        let requested_session = self.session_id.clone();
        for attempt in 1..=max_retries {
            match ProtocolClient::connect_with_resume(
                &self.workspaces_root,
                &self.host,
                self.port,
                &self.cookie,
                None,
                requested_session.as_deref(),
            ) {
                Ok(inner) => {
                    self.inner = Self::tolerate_restarts(inner);
                    self.session_id = self.inner.session_id().map(String::from);
                    let resumed = requested_session.is_some()
                        && requested_session.as_deref() == self.session_id.as_deref();
                    if !resumed {
                        // A fresh session: the old session's eval ids mean nothing here.
                        self.last_eval_id = None;
                    }
                    self.tell_changed_version();
                    return Ok(resumed);
                }
                Err(e) => {
                    if attempt == max_retries {
                        return Err(e);
                    }
                    std::thread::sleep(std::time::Duration::from_millis(retry_delay_ms));
                }
            }
        }
        unreachable!("reconnect loop always returns on final attempt")
    }

    /// Send a protocol request and receive the response.
    ///
    /// Retry policy lives in [`ProtocolClient::send_request`] and follows the
    /// op's access class (BT-5907): a read-only op is resent once after a
    /// reconnect; every other op is sent at most once, and a transport error
    /// is reported as an unknown outcome.
    pub(crate) fn send_request(&mut self, request: &serde_json::Value) -> Result<ReplResponse> {
        let result = self.inner.send_request::<ReplResponse>(request);
        self.sync_after_reconnect();
        result
    }

    /// Ride out a short node restart when `send_request` reconnects, as
    /// [`reconnect`](Self::reconnect) does.
    fn tolerate_restarts(mut inner: ProtocolClient) -> ProtocolClient {
        inner.set_reconnect_policy(
            super::MAX_CONNECT_RETRIES,
            Duration::from_millis(super::RETRY_DELAY_MS),
        );
        inner
    }

    /// The inner client may have reconnected inside `send_request`: adopt its
    /// session id, and forget the last eval id when the session was not
    /// resumed (the old session's eval ids mean nothing in a fresh one).
    fn sync_after_reconnect(&mut self) {
        let current = self.inner.session_id();
        if current != self.session_id.as_deref() {
            self.session_id = current.map(String::from);
            self.last_eval_id = None;
        }
        self.tell_changed_version();
    }

    /// The workspace's Beamtalk version.
    pub(crate) fn workspace_version(&self) -> Option<&str> {
        self.workspace_version.as_deref()
    }

    /// What to tell the person at the start if the workspace is of another
    /// build than `program`, which is this one (BT-7416).
    pub(crate) fn other_build_note(&self, program: &str) -> Option<String> {
        self.inner.other_build_note(program)
    }

    /// [`ProtocolClient::started_other_build`].
    pub(crate) fn started_other_build(&self) -> Option<String> {
        self.inner.started_other_build()
    }

    /// A workspace that came back may be of another build than before: say so.
    fn tell_changed_version(&mut self) {
        let version = self.inner.workspace_version();
        if version == self.workspace_version {
            return;
        }
        self.workspace_version = version;
        if let Some(note) = self.other_build_note(THIS_REPL) {
            errln!("{note}");
        }
    }

    /// Finish the transcript line a command left open, so the next prompt
    /// starts its own line (BT-6220).
    pub(crate) fn end_transcript_line(&self) {
        self.inner.end_transcript_line();
    }

    /// Returns the session ID assigned by the server, if known.
    pub(crate) fn session_id(&self) -> Option<&str> {
        self.session_id.as_deref()
    }

    /// Send an eval request and receive the response.
    pub(crate) fn eval(&mut self, expression: &str) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::eval(expression))
    }

    /// Send an eval request that can be interrupted by Ctrl-C.
    ///
    /// Sets a read timeout on the socket and polls for the response while
    /// checking the `interrupted` flag. If the flag is set, sends an
    /// interrupt op on a separate connection to the backend.
    ///
    /// Handles multi-message streaming responses. Intermediate
    /// messages with `out` field are printed incrementally. The final
    /// message with `status: ["done"]` is returned as the result.
    pub(crate) fn eval_interruptible(
        &mut self,
        expression: &str,
        interrupted: &Arc<AtomicBool>,
    ) -> Result<ReplResponse> {
        self.send_streaming(&RequestBuilder::eval(expression), interrupted)
    }

    /// Dispatch a class entry method (`ClassName selector [args]`) in the
    /// connected session and stream its output (ADR 0099 §3).
    ///
    /// The connected-mode `beamtalk run … --connect` consumer: sends a
    /// `run-entry` op carrying `class` / `selector` / `args`, streams `Console`
    /// output incrementally, and returns the terminal response. When the entry
    /// called `Program exit: N`, the response's `exit_code` is `Some(N)` and the
    /// session has ended on the server; the shared node stays up.
    pub(crate) fn dispatch_entry(
        &mut self,
        class: &str,
        selector: &str,
        args: &[String],
        interrupted: &Arc<AtomicBool>,
    ) -> Result<ReplResponse> {
        self.send_streaming(
            &RequestBuilder::run_entry(class, selector, args),
            interrupted,
        )
    }

    /// Send a request that streams incremental `out` chunks, then return the
    /// terminal response. Shared by [`eval_interruptible`] and [`dispatch_entry`]
    /// — both consume the same streaming + `need-input` + interrupt
    /// protocol; only the request op differs.
    fn send_streaming(
        &mut self,
        request: &serde_json::Value,
        interrupted: &Arc<AtomicBool>,
    ) -> Result<ReplResponse> {
        let mut submitted = self.inner.submit(request)?;
        self.last_eval_id = request.get("id").and_then(|v| v.as_str()).map(String::from);

        // `need-input` prompts come to this loop while the eval runs.
        self.inner.set_prompts(true);

        // Track whether we received streaming output chunks
        let mut streamed = false;

        let result = loop {
            // Poll in short ticks so Ctrl-C is noticed. Pushes and `out`
            // chunks are printed as they arrive, in order, by the thread that
            // waits here.
            let inner = &self.inner;
            let mut prompt_failed: Option<miette::Report> = None;
            let reply = inner.wait_tick(&mut submitted, Duration::from_millis(200), &mut |frame| {
                if frame.get("status").is_none() {
                    // Streaming output chunk
                    if let Some(chunk) = frame.get("out").and_then(|o| o.as_str()) {
                        out!("{}", AsIs(chunk));
                        let _ = std::io::Write::flush(&mut std::io::stdout());
                        streamed = true;
                    }
                } else if prompt_failed.is_none()
                    && let Err(e) = Self::answer_prompt(inner, &frame)
                {
                    prompt_failed = Some(e);
                }
            });
            if let Some(e) = prompt_failed {
                break Err(e);
            }
            match reply {
                Some(Ok(raw)) => {
                    // Final response with status
                    let mut response: ReplResponse = match serde_json::from_value(raw.clone()) {
                        Ok(response) => response,
                        Err(e) => break Err(miette!("Failed to parse response: {e}\nRaw: {raw}")),
                    };
                    // Clear output field if already streamed to avoid double-printing
                    if streamed {
                        response.output = None;
                    }
                    break Ok(response);
                }
                Some(Err(e)) => break Err(miette!("Communication error: {e}")),
                None => {
                    // Timeout — check if interrupted
                    if interrupted.swap(false, Ordering::SeqCst) {
                        // Send interrupt on a separate connection, naming this
                        // eval so a joined session cancels only ours (BT-5768).
                        self.send_interrupt(request.get("id").and_then(|v| v.as_str()));
                        // Continue waiting for the eval response (which should now be an error)
                    }
                }
            }
        };

        // Prompts end a request again, as they do for every other call.
        self.inner.set_prompts(false);
        result
    }

    /// Handle a need-input request from the server: show its prompt, read a
    /// line of stdin and send it back, with its line end, as the result of the
    /// server's `get_line`. End of input or a read error sends `eof`.
    ///
    /// The line is read by `input::read_answer`, so piped stdin is split into
    /// lines the same way the REPL's own prompt splits it (BT-5764).
    fn answer_prompt(inner: &ProtocolClient, parsed: &serde_json::Value) -> Result<()> {
        let prompt = parsed.get("prompt").and_then(|p| p.as_str()).unwrap_or("");
        // Reuse the eval request id for correlation
        let req_id = parsed
            .get("id")
            .and_then(|v| v.as_str())
            .map_or_else(beamtalk_repl_protocol::next_msg_id, str::to_string);

        let mut request = match super::input::read_answer(prompt) {
            Ok(Some(line)) => RequestBuilder::stdin(&req_id, &format!("{line}\n")),
            Ok(None) => RequestBuilder::stdin(&req_id, "eof"),
            Err(e) => {
                errln!("Error reading stdin: {e}");
                RequestBuilder::stdin(&req_id, "eof")
            }
        };
        // BT-5780: an answer over the frame limit would be refused unsent and
        // leave the server's `get_line` waiting forever; answer `eof` instead.
        if let Err(e) = frame_limit::check_request_size(&request.to_string()) {
            errln!("{e}");
            request = RequestBuilder::stdin(&req_id, "eof");
        }
        inner.send_only(&request)?;
        Ok(())
    }

    /// Send an interrupt op, for use from the `:interrupt` meta-command.
    ///
    /// Like the internal [`send_interrupt`] (used by Ctrl-C during eval), this
    /// opens a **separate** connection so it works even when the main connection
    /// is blocked. Unlike `send_interrupt`, this variant reports errors to the
    /// caller instead of swallowing them (best-effort is fine for Ctrl-C, but
    /// the user typing `:interrupt` deserves feedback).
    ///
    /// Names this shell's last eval and never sends an untargeted interrupt: on a
    /// session other shells share, that would cancel whatever a peer is running
    /// (BT-5768). Returns `Ok(false)` without sending when this shell has not
    /// evaluated anything on its current session, since it has nothing to cancel.
    pub(crate) fn interrupt(&self) -> Result<bool> {
        let Some(target) = self.last_eval_id.as_deref() else {
            return Ok(false);
        };
        let interrupt_req = self.interrupt_request(Some(target));
        match ProtocolClient::connect_with_resume(
            &self.workspaces_root,
            &self.host,
            self.port,
            &self.cookie,
            Some(Duration::from_secs(5)),
            None,
        ) {
            Ok(mut int_client) => {
                int_client
                    .send_request::<serde_json::Value>(&interrupt_req)
                    .map_err(|e| miette!("Failed to send interrupt: {e}"))?;
                let _ = int_client.send_raw(&RequestBuilder::close());
                Ok(true)
            }
            Err(e) => Err(miette!("Failed to send interrupt: {e}")),
        }
    }

    /// A second connection with its own session, for a request that must not
    /// hold up this one: the workspace serves a connection one request at a
    /// time, so a slow reply given up on here would still delay the next eval.
    /// `limit` bounds the handshake and each reply until the caller changes it.
    pub(crate) fn side_connection(&self, limit: Duration) -> Result<ProtocolClient> {
        let mut side = ProtocolClient::connect_with_handshake_timeout(
            &self.workspaces_root,
            &self.host,
            self.port,
            &self.cookie,
            Some(limit),
            None,
            limit,
        )?;
        side.set_print_transcript(false);
        Ok(side)
    }

    /// Send an interrupt request on a separate WebSocket connection.
    ///
    /// `target` is the message id of the eval to cancel (BT-5768). The probe
    /// connection is not resumed into the session: on a joined session that
    /// would count it as a connection and announce its departure to the other
    /// shells. It gets a session of its own and closes it after the interrupt.
    fn send_interrupt(&self, target: Option<&str>) {
        let interrupt_req = self.interrupt_request(target);
        // Open a new connection and send interrupt — best effort
        if let Ok(mut interrupt_client) = ProtocolClient::connect_with_resume(
            &self.workspaces_root,
            &self.host,
            self.port,
            &self.cookie,
            Some(Duration::from_secs(2)),
            None,
        ) {
            let _ = interrupt_client.send_request::<serde_json::Value>(&interrupt_req);
            let _ = interrupt_client.send_raw(&RequestBuilder::close());
        }
    }

    /// The `interrupt` request for this client's session, naming `target`.
    fn interrupt_request(&self, target: Option<&str>) -> serde_json::Value {
        match (self.session_id.as_deref(), target) {
            (Some(session), Some(target)) => RequestBuilder::interrupt_eval(session, target),
            (Some(session), None) => RequestBuilder::interrupt_with_session(session),
            (None, _) => RequestBuilder::interrupt(),
        }
    }

    /// Ask what a `:` line means (`command` op, BT-7358).
    pub(crate) fn command(&mut self, line: &str) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::command(line))
    }

    /// Evaluate a line of a command that is shown in a form of its own, such as
    /// `:bindings`. Unlike [`eval`](Self::eval) it streams nothing, and
    /// `:interrupt` keeps the evaluation it knew.
    pub(crate) fn eval_quietly(&mut self, code: &str) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::eval(code))
    }

    /// Join the live session `session` as an additional shell (BT-5768), then
    /// let go of the session this shell had (`:join`).
    ///
    /// The new connection is made first, so a refused join — an unknown, ended
    /// or malformed id — leaves this client on its own session. A shell that
    /// joins its own session is a no-op.
    pub(crate) fn join_session(&mut self, session: &str) -> Result<()> {
        if self.session_id.as_deref() == Some(session) {
            return Ok(());
        }
        let joined = ProtocolClient::connect_join(
            &self.workspaces_root,
            &self.host,
            self.port,
            &self.cookie,
            None,
            session,
        )?;
        // Leave the old session: `close` stops a plain one, and only disconnects
        // this shell from one it shares.
        self.close_session();
        self.inner = Self::tolerate_restarts(joined);
        self.session_id = self.inner.session_id().map(String::from);
        self.last_eval_id = None;
        Ok(())
    }

    /// End this client's session on the node (`close`), for `:exit` and Ctrl-D
    /// (BT-5199). Without it the session stays resumable until the idle bound
    /// (4 h by default) after the REPL has gone. Best effort and bounded: sent
    /// on the current connection only (a dead connection is not reconnected
    /// just to close a session the node reaps anyway), and each read of the
    /// reply is bounded by [`CLOSE_REPLY_TIMEOUT`], so a wedged node or a
    /// half-open socket cannot keep the REPL from exiting. (Push frames that
    /// arrive first each start a fresh read; the node sends none while it runs
    /// the `close` op.)
    pub(crate) fn close_session(&mut self) {
        if self
            .inner
            .set_read_timeout(Some(CLOSE_REPLY_TIMEOUT))
            .is_err()
        {
            return;
        }
        let _ = self.inner.send_raw(&RequestBuilder::close());
    }

    /// Get help for an Erlang module or function.
    ///
    /// Sends `erlang-help` op to the backend with `module` and optional `function`.
    /// Returns combined type signatures and EEP-48 documentation.
    pub(crate) fn get_erlang_help(
        &mut self,
        module: &str,
        function: Option<&str>,
    ) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::erlang_help(module, function))
    }

    /// Show generated Core Erlang for an expression.
    pub(crate) fn show_codegen(&mut self, code: &str) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::show_codegen(code))
    }

    /// Load/sync a project, optionally including test files from `test/`.
    ///
    /// Uses `send_raw` (no retry) because `load-project` is not idempotent —
    /// a partial load followed by a retry would cause duplicate loads.
    pub(crate) fn load_project(&mut self, path: &str, include_tests: bool) -> Result<ReplResponse> {
        let raw = self.inner.send_raw(&RequestBuilder::with_package_name(
            RequestBuilder::load_project(path, include_tests),
            beamtalk_package::manifest::package_name_for_project(path).as_deref(),
        ))?;
        serde_json::from_value(raw)
            .map_err(|e| miette::miette!("Failed to parse load-project response: {e}"))
    }

    /// Unload a class from the workspace by name.
    pub(crate) fn unload(&mut self, class_name: &str) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::unload(class_name))
    }

    /// Send the `flush` operation (BT-5204): the one implementation the REPL,
    /// MCP and LiveView share, including the destructive-tier confirmation
    /// rule. `confirm_destructive` also applies Tier 2 entries.
    pub(crate) fn flush(
        &mut self,
        scope: beamtalk_repl_protocol::FlushScope<'_>,
        confirm_destructive: bool,
    ) -> Result<ReplResponse> {
        self.send_request(&RequestBuilder::flush(scope, confirm_destructive))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{
        answer_describe, closed_port, empty_workspaces_root as empty_root, fake_node_handshake,
        read_auth_frame, read_json, send_json, spawn_auth_error_server, spawn_auth_ok_server,
    };
    use std::net::TcpListener;
    use tungstenite::Message;

    #[test]
    fn connect_to_unbound_port_fails_with_connect_error() {
        // `closed_port` never has a listener (BT-4058): no bind/drop
        // window for a parallel test to steal the port through, so one
        // attempt is deterministic — this replaces the BT-3628 retry loop.
        let Err(err) = ReplClient::connect(&empty_root(), "127.0.0.1", closed_port(), "cookie")
        else {
            panic!("expected connect to fail against an unbound port");
        };
        assert!(err.to_string().contains("Failed to connect"), "got: {err}");
    }

    /// A listener that accepts TCP and then says nothing must produce a
    /// timeout error, not hang (BT-5029). The 200 ms deadline is injected; the
    /// test only asserts that the call returns with a timeout error (the
    /// pre-fix code blocks forever, which the harness reports as a hang).
    #[test]
    fn connect_to_silent_listener_times_out() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("addr").port();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
        let server = std::thread::spawn(move || {
            // Hold the accepted socket open and silent until the test is done.
            let _conn = listener.accept();
            let _ = release_rx.recv();
        });
        let result = ReplClient::connect_with_handshake_timeout(
            &empty_root(),
            "127.0.0.1",
            port,
            "cookie",
            Duration::from_millis(200),
        );
        let _ = release_tx.send(());
        server.join().expect("server thread");
        let Err(err) = result else {
            panic!("expected a timeout against a silent listener");
        };
        assert!(err.to_string().contains("Timed out"), "got: {err}");
    }

    /// Same, but the upgrade succeeds and the node never sends `auth-required`.
    #[test]
    fn connect_to_listener_that_stalls_after_upgrade_times_out() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("addr").port();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
        let server = std::thread::spawn(move || {
            let (stream, _) = listener.accept().expect("accept");
            let _ws = tungstenite::accept(stream).expect("upgrade");
            let _ = release_rx.recv();
        });
        let result = ReplClient::connect_with_handshake_timeout(
            &empty_root(),
            "127.0.0.1",
            port,
            "cookie",
            Duration::from_millis(200),
        );
        let _ = release_tx.send(());
        server.join().expect("server thread");
        let Err(err) = result else {
            panic!("expected a timeout against a stalled handshake");
        };
        assert!(err.to_string().contains("Timed out"), "got: {err}");
    }

    #[test]
    fn connect_with_bad_cookie_surfaces_auth_error_message() {
        let port = spawn_auth_error_server("bad cookie");
        let Err(err) = ReplClient::connect(&empty_root(), "127.0.0.1", port, "wrong-cookie") else {
            panic!("expected connect to fail on auth_error");
        };
        assert!(err.to_string().contains("bad cookie"));
    }

    /// BT-5934 (ADR 0157 Part B): the CLI does not opt in to request jobs. It
    /// sends one request at a time and takes the first non-push frame as the
    /// reply, with no `id` correlation, so it could not tell out-of-order
    /// replies apart. Its `:interrupt` and Ctrl-C use a second connection, which
    /// needs no opt-in. Opting in is a decision to revisit with `id` correlation.
    #[test]
    fn connect_does_not_opt_in_to_request_jobs() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("addr").port();
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let Ok((stream, _)) = listener.accept() else {
                return;
            };
            let Ok(mut ws) = tungstenite::accept(stream) else {
                return;
            };
            send_json(&mut ws, &serde_json::json!({"op": "auth-required"}));
            let Some(auth) = read_auth_frame(&mut ws) else {
                return;
            };
            let versions = serde_json::json!({
                "beamtalk": auth.get("beamtalk_version").cloned().unwrap_or_default(),
                "protocol": auth.get("protocol_version").cloned().unwrap_or_default(),
            });
            let _ = tx.send(auth);
            send_json(&mut ws, &serde_json::json!({"type": "auth_ok"}));
            send_json(
                &mut ws,
                &serde_json::json!({"op": "session-started", "session": "sess-test"}),
            );
            while let Some(req) = read_json(&mut ws) {
                answer_describe(&mut ws, &req, Some(&versions));
            }
        });
        let _client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let auth = rx
            .recv_timeout(Duration::from_secs(10))
            .expect("auth frame");
        assert_eq!(auth["type"], "auth");
        assert!(auth.get("request_jobs").is_none(), "{auth}");
    }

    #[test]
    fn connect_success_assigns_server_session_id() {
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        assert_eq!(client.session_id(), Some("sess-test"));
    }

    #[test]
    fn eval_roundtrip_returns_server_value() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("eval") {
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"], "value": "42"})
                        .to_string()
                        .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let resp = client.eval("21 + 21").expect("eval should succeed");
        assert_eq!(resp.value, Some(serde_json::json!("42")));
    }

    #[test]
    fn list_actors_roundtrip_returns_actor_list() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("actors") {
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"], "actors": []})
                        .to_string()
                        .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let resp = client
            .send_request(&RequestBuilder::actors())
            .expect("list_actors should succeed");
        assert!(resp.actors.is_some_and(|a| a.is_empty()));
    }

    /// BT-5199: `:exit` / Ctrl-D end the session with a `close` request.
    #[test]
    fn close_session_sends_close_on_the_current_connection() {
        let close_seen = Arc::new(AtomicBool::new(false));
        let close_seen_srv = Arc::clone(&close_seen);
        let port = spawn_auth_ok_server(move |req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("close") {
                close_seen_srv.store(true, Ordering::SeqCst);
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"], "value": "ok"})
                        .to_string()
                        .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        client.close_session();
        assert!(
            close_seen.load(Ordering::SeqCst),
            "no `close` request reached the node"
        );
    }

    /// A node that never answers `close` must not keep the REPL from exiting.
    #[test]
    fn close_session_returns_when_the_node_never_answers() {
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let started = std::time::Instant::now();
        client.close_session();
        assert!(
            started.elapsed() < CLOSE_REPLY_TIMEOUT + Duration::from_secs(3),
            "close_session waited {:?}",
            started.elapsed()
        );
    }

    /// BT-5907: a node that receives an `eval`, `unload` or `flush` and then drops
    /// the connection sees it exactly once. The user gets an unknown-outcome
    /// error, and the next command still works on the fresh connection.
    #[test]
    fn mutating_ops_are_never_resent_after_a_dropped_connection() {
        for op in ["eval", "unload", "flush"] {
            let seen = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
            let log = Arc::clone(&seen);
            let first = Arc::new(AtomicBool::new(true));
            let port = spawn_auth_ok_server(move |req, ws| {
                let name = req["op"].as_str().unwrap_or_default().to_owned();
                log.lock().expect("log").push(name);
                if first.swap(false, Ordering::SeqCst) {
                    let _ = ws.close(None); // received, never answered
                } else {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": 1})
                            .to_string()
                            .into(),
                    ));
                }
            });
            let mut client =
                ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
            let result = match op {
                "eval" => client.eval("Counter increment"),
                "unload" => client.unload("Counter"),
                _ => client.flush(beamtalk_repl_protocol::FlushScope::All, false),
            };
            let msg = result
                .expect_err("a dropped request is an error")
                .to_string();
            assert!(msg.contains("result is unknown"), "{op}: {msg}");
            assert_eq!(*seen.lock().expect("log"), vec![op.to_string()], "{op}");
            client
                .send_request(&RequestBuilder::actors())
                .expect("the next command reconnects and runs");
            assert_eq!(
                seen.lock().expect("log").len(),
                2,
                "{op}: only `actors` followed"
            );
        }
    }

    #[test]
    fn read_only_ops_are_resent_once_after_a_dropped_connection() {
        let seen = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
        let log = Arc::clone(&seen);
        let first = Arc::new(AtomicBool::new(true));
        let port = spawn_auth_ok_server(move |req, ws| {
            log.lock()
                .expect("log")
                .push(req["op"].as_str().unwrap_or_default().to_owned());
            if first.swap(false, Ordering::SeqCst) {
                let _ = ws.close(None);
            } else {
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"]}).to_string().into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        client
            .send_request(&RequestBuilder::actors())
            .expect("a read op is retried transparently");
        assert_eq!(*seen.lock().expect("log"), ["actors", "actors"]);
    }

    /// BT-5907 review: when `send_request` reconnects into a fresh session the
    /// client adopts the new session id and drops the old session's eval id; a
    /// resumed session keeps both.
    #[test]
    fn a_reconnect_inside_send_request_refreshes_session_state() {
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        client.last_eval_id = Some("msg-ab12cd34-001".to_string());
        client.sync_after_reconnect();
        assert!(client.last_eval_id.is_some(), "same session: kept");

        client.session_id = Some("sess-old".to_string());
        client.sync_after_reconnect();
        assert_eq!(client.session_id(), Some("sess-test"));
        assert!(
            client.last_eval_id.is_none(),
            "fresh session: eval id dropped"
        );
    }

    #[test]
    fn interrupt_names_this_shells_last_eval_never_a_peers() {
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let session = client.session_id().expect("session").to_string();
        // Nothing sent yet: `:interrupt` carries no target.
        let req = client.interrupt_request(client.last_eval_id.as_deref());
        assert!(req.get("target").is_none(), "{req}");
        // After an eval, it names that eval.
        client.last_eval_id = Some("msg-ab12cd34-007".to_string());
        let req = client.interrupt_request(client.last_eval_id.as_deref());
        assert_eq!(req["target"], "msg-ab12cd34-007");
        assert_eq!(req["session"], session.as_str());
    }

    #[test]
    fn interrupt_opens_separate_connection_and_succeeds() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("interrupt") {
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"]}).to_string().into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        // It names this shell's own eval, so it needs one.
        client.last_eval_id = Some("msg-ab12cd34-001".to_string());
        assert!(client.interrupt().expect("interrupt should succeed"));
    }

    #[test]
    fn interrupt_with_no_eval_of_its_own_sends_nothing() {
        // After `:join`, or on a shell that has not evaluated yet, an untargeted
        // interrupt would cancel a peer's eval on a shared session (BT-5768).
        let (tx, rx) = std::sync::mpsc::channel::<String>();
        let port = spawn_auth_ok_server(move |req, _ws| {
            if let Some(op) = req.get("op").and_then(|v| v.as_str()) {
                let _ = tx.send(op.to_string());
            }
        });
        let client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        assert!(
            !client.interrupt().expect("no eval is not an error"),
            "nothing of this shell's to interrupt"
        );
        assert!(
            rx.recv_timeout(Duration::from_millis(300)).is_err(),
            "no request may reach the node"
        );
    }

    #[test]
    fn a_resumed_reconnect_keeps_the_eval_id() {
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        client.last_eval_id = Some("msg-ab12cd34-001".to_string());
        // Resumed (the fake node gives the session back): the id still names our eval.
        assert!(client.reconnect().expect("reconnect"));
        assert!(client.last_eval_id.is_some());
    }

    #[test]
    fn reconnect_resumes_previous_session() {
        // The fake server gives the session back that the client asks to resume.
        let port = spawn_auth_ok_server(|_req, _ws| {});
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        assert_eq!(client.session_id(), Some("sess-test"));

        let resumed = client.reconnect().expect("reconnect should succeed");
        assert!(resumed, "same session id should be reported as resumed");
        assert_eq!(client.session_id(), Some("sess-test"));
    }

    #[test]
    fn reconnect_against_dead_server_fails_after_retries() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        // Accept once so the initial `connect()` succeeds...
        let handler_port = port;
        let accepted = std::thread::spawn(move || {
            let (stream, _) = listener.accept().expect("accept");
            let mut ws = tungstenite::accept(stream).expect("accept ws");
            // Answer the connect-time `describe` version check so the
            // initial `connect` succeeds, then drop the connection and
            // stop listening entirely.
            if let Some(versions) = fake_node_handshake(&mut ws)
                && let Some(req) = read_json(&mut ws)
            {
                answer_describe(&mut ws, &req, Some(&versions));
            }
        });
        let mut client = ReplClient::connect(&empty_root(), "127.0.0.1", handler_port, "cookie")
            .expect("connect");
        accepted.join().expect("server thread");
        // The server thread is gone, so its port is free again — and a
        // parallel test could grab it before the retries below run (BT-4058).
        // Repoint at `closed_port()` (nothing can be listening there) so
        // every attempt fails with a connect error. Uses
        // `reconnect_with_retries` directly (2 attempts, 5ms apart) rather
        // than the real `reconnect()` — which would otherwise pay
        // `MAX_CONNECT_RETRIES * RETRY_DELAY_MS` (10 * 500ms) of real
        // wall-clock time to exercise the same exhausted-retry path this
        // test cares about.
        client.port = closed_port();
        let err = client
            .reconnect_with_retries(2, 5)
            .expect_err("reconnect should exhaust retries and fail");
        assert!(err.to_string().contains("Failed to connect"));
    }

    #[test]
    fn eval_interruptible_sends_interrupt_on_timeout_then_returns_final_response() {
        // The fake server delays its eval response well past the 200ms
        // per-read poll timeout `send_streaming` sets, and replies to the
        // separate `interrupt` connection so the loop's timeout branch has
        // something to observe alongside `interrupted`.
        let interrupt_seen = Arc::new(AtomicBool::new(false));
        let interrupt_seen_srv = Arc::clone(&interrupt_seen);
        let port = spawn_auth_ok_server(move |req, ws| {
            match req.get("op").and_then(|v| v.as_str()) {
                Some("interrupt") => {
                    interrupt_seen_srv.store(true, Ordering::SeqCst);
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"]}).to_string().into(),
                    ));
                }
                Some("eval") => {
                    // Wait long enough for the client's 200ms poll to time
                    // out and observe `interrupted` at least once before
                    // this connection's response arrives.
                    std::thread::sleep(Duration::from_millis(350));
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"status": ["done"], "value": "interrupted-result"})
                            .to_string()
                            .into(),
                    ));
                }
                _ => {}
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");

        let interrupted = Arc::new(AtomicBool::new(true));
        let resp = client
            .eval_interruptible("1 + 1", &interrupted)
            .expect("eval_interruptible should still return the final response");
        assert_eq!(resp.value, Some(serde_json::json!("interrupted-result")));
        // The interrupt flag is consumed (swapped back to false) once observed.
        assert!(!interrupted.load(Ordering::SeqCst));
        assert!(
            interrupt_seen.load(Ordering::SeqCst),
            "server should have received a separate interrupt request"
        );
    }

    #[test]
    fn load_project_sends_include_tests_false() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("load-project") {
                let include_tests = req
                    .get("include_tests")
                    .and_then(serde_json::Value::as_bool);
                let _ = ws.send(Message::Text(
                    serde_json::json!({
                        "status": ["done"],
                        "value": include_tests,
                    })
                    .to_string()
                    .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let resp = client
            .load_project("/tmp/some-project", false)
            .expect("load_project should succeed");
        assert_eq!(resp.value, Some(serde_json::json!(false)));
    }

    #[test]
    fn load_project_sends_include_tests_true() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("load-project") {
                let include_tests = req
                    .get("include_tests")
                    .and_then(serde_json::Value::as_bool);
                let _ = ws.send(Message::Text(
                    serde_json::json!({
                        "status": ["done"],
                        "value": include_tests,
                    })
                    .to_string()
                    .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let resp = client
            .load_project("/tmp/some-project", true)
            .expect("load_project should succeed");
        assert_eq!(resp.value, Some(serde_json::json!(true)));
    }

    #[test]
    fn unload_roundtrip_returns_response() {
        let port = spawn_auth_ok_server(|req, ws| {
            if req.get("op").and_then(|v| v.as_str()) == Some("unload") {
                let _ = ws.send(Message::Text(
                    serde_json::json!({"status": ["done"], "value": "Counter"})
                        .to_string()
                        .into(),
                ));
            }
        });
        let mut client =
            ReplClient::connect(&empty_root(), "127.0.0.1", port, "cookie").expect("connect");
        let resp = client.unload("Counter").expect("unload should succeed");
        assert_eq!(resp.value, Some(serde_json::json!("Counter")));
    }
}
