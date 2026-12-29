// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared JSON-over-WebSocket protocol client for workspace communication.
//!
//! **DDD Context:** REPL — Protocol Transport
//!
//! Both the REPL and transcript viewer communicate with the workspace
//! BEAM node using JSON messages over WebSocket (ADR 0020). This module
//! provides the shared transport layer with cookie-based authentication.

use beamtalk_process::errln;
use std::cell::Cell;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Duration;

use beamtalk_repl_protocol::blocking::{Blocking, ConnectSpec, IdentityCheck};
use beamtalk_repl_protocol::call::{CallError, Retry};
use beamtalk_repl_protocol::connection::Submitted;
use beamtalk_repl_protocol::{frame_limit, handshake};
use miette::{IntoDiagnostic, Result, miette};

/// Default deadline for the WebSocket upgrade, auth and `describe` exchange
/// that follows a successful TCP connect (BT-5029).
///
/// A listener that accepts TCP but never answers (e.g. a reused stale port)
/// would otherwise block these blocking reads forever. The deadline applies
/// only to the handshake; the caller's `read_timeout` governs the connection
/// afterwards, so long-running evals are unaffected.
pub const HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(10);

/// The port-file nonce the node on `port` must prove before it gets
/// `cookie` (BT-5731): that of the workspace whose cookie file holds
/// `cookie`, under [`handshake::expected_nonce`]'s rules. A node that does
/// not understand `identify` (older than BT-5188, though its port file has a
/// nonce) is refused too, even on the shutdown surface: falling back to a
/// plain `auth` would hand the cookie to any impostor that rejects
/// `identify`. `workspace stop` then stops it by its recorded pid instead. `None` when no
/// local workspace owns the cookie (an explicit `--port`/`--cookie`, a
/// release node): nothing to check against. With `allow_legacy`, a port file
/// that names `port` but has no nonce is `None` too rather than an error.
///
/// # Errors
/// The workspace's port file names another port, is missing, or (without
/// `allow_legacy`) has no nonce: the cookie must not be sent.
fn expected_identity(
    workspaces_root: &Path,
    port: u16,
    cookie: &str,
    allow_legacy: bool,
) -> Result<Option<String>> {
    let port_file = |id: &str| beamtalk_workspace::read_port_file_under(workspaces_root, id);
    let Some(id) = beamtalk_workspace::workspace_with_cookie_in(workspaces_root, cookie, port)
    else {
        return Ok(None);
    };
    if allow_legacy
        && matches!(
            port_file(&id),
            Ok(Some((file_port, None))) if file_port == port
        )
    {
        return Ok(None);
    }
    handshake::nonce_for_dialled_port(&id, port_file(&id).ok().flatten(), port)
        .map(Some)
        .map_err(|e| miette!("{e}"))
}

/// How `connect_impl` performs the handshake.
#[derive(Clone)]
struct HandshakeOpts {
    /// Verify the node's `describe` versions after auth.
    verify_versions: bool,
    /// Surface tag sent in the `auth` frame.
    client_surface: &'static str,
    /// Deadline for the upgrade + auth exchange.
    timeout: Duration,
    /// The `resume` id is a strict `join` of a live session (BT-5768).
    join: bool,
    /// The `workspaces/` directory the identity check reads port files from.
    workspaces_root: PathBuf,
}

/// Low-level JSON-over-WebSocket protocol client (ADR 0020).
///
/// Handles connection, cookie authentication, and JSON message framing
/// over WebSocket. The connection itself (handshake, reply matching, the
/// retry rule) is the shared core in `beamtalk_repl_protocol::blocking`; what
/// stays here is what is specific to the CLI: the workspace identity check,
/// and how pushes are rendered. Higher-level clients wrap this to add typed
/// response parsing and domain-specific methods.
pub struct ProtocolClient {
    /// The shared connection core.
    link: Blocking,
    /// Session ID from the server welcome message.
    session_id: Option<String>,
    /// Whether the transcript output cursor is at the beginning of a line.
    /// Used to insert the `│ ` gutter prefix only at line starts.
    transcript_bol: Cell<bool>,
    /// When `false`, transcript push messages are silently discarded instead of
    /// being printed. Set to `false` for completion-only connections that must
    /// not re-print transcript output already shown on the main connection.
    print_transcript: Cell<bool>,
}

impl ProtocolClient {
    /// Connect to a workspace backend at `ws://{host}:{port}/ws` and
    /// authenticate with the given cookie. The identity check reads port
    /// files under `workspaces_root` (`BeamtalkPaths::workspaces_base_dir`),
    /// resolved once by the caller (BT-6056).
    ///
    /// `read_timeout` bounds how long a request waits for its reply (None to
    /// wait indefinitely).
    pub fn connect(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
    ) -> Result<Self> {
        // Delegate to connect_with_resume with no resume requested.
        Self::connect_with_resume(workspaces_root, host, port, cookie, read_timeout, None)
    }

    /// Connect with optional session resume. If `resume` is `Some(session_id)`,
    /// the auth handshake will request session resumption on the server side.
    pub fn connect_with_resume(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
        resume: Option<&str>,
    ) -> Result<Self> {
        Self::connect_with_handshake_timeout(
            workspaces_root,
            host,
            port,
            cookie,
            read_timeout,
            resume,
            HANDSHAKE_TIMEOUT,
        )
    }

    /// [`connect_with_resume`](Self::connect_with_resume) with an explicit
    /// handshake deadline (injectable so tests need not wait out the default).
    pub fn connect_with_handshake_timeout(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
        resume: Option<&str>,
        handshake_timeout: Duration,
    ) -> Result<Self> {
        Self::connect_impl(
            host,
            port,
            cookie,
            read_timeout,
            resume,
            HandshakeOpts {
                verify_versions: true,
                client_surface: "repl",
                timeout: handshake_timeout,
                join: false,
                workspaces_root: workspaces_root.to_path_buf(),
            },
        )
    }

    /// Connect and join the live session `session` as an additional shell
    /// (BT-5768): it shares that session's bindings and eval queue.
    ///
    /// Unlike a resume this never falls back to a fresh session. An unknown,
    /// ended or malformed id fails with the server's structured refusal, which
    /// names the id and points at `workspace status`.
    pub fn connect_join(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
        session: &str,
    ) -> Result<Self> {
        Self::connect_impl(
            host,
            port,
            cookie,
            read_timeout,
            Some(session),
            HandshakeOpts {
                verify_versions: true,
                client_surface: "repl",
                timeout: HANDSHAKE_TIMEOUT,
                join: true,
                workspaces_root: workspaces_root.to_path_buf(),
            },
        )
    }

    /// Connect for workspace shutdown (BT-4327), the identity check reading
    /// port files under `workspaces_root` as [`connect`](Self::connect).
    ///
    /// The `shutdown` admin surface is exempt from the version lock on both
    /// sides: the server skips its auth gate for it (and restricts the
    /// connection to the `shutdown` op, so the exemption grants no
    /// compilation or eval capability), and this client skips the post-auth
    /// `describe` check. Stopping a stale node must succeed precisely when
    /// its versions do not match this client's.
    pub fn connect_for_shutdown_in(
        workspaces_root: &Path,
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
    ) -> Result<Self> {
        Self::connect_impl(
            host,
            port,
            cookie,
            read_timeout,
            None,
            HandshakeOpts {
                verify_versions: false,
                client_surface: "shutdown",
                timeout: HANDSHAKE_TIMEOUT,
                join: false,
                workspaces_root: workspaces_root.to_path_buf(),
            },
        )
    }

    /// Shared constructor: `verify_versions` selects the post-auth
    /// `describe` version check, `client_surface` tags the `auth` frame.
    fn connect_impl(
        host: &str,
        port: u16,
        cookie: &str,
        read_timeout: Option<Duration>,
        resume: Option<&str>,
        opts: HandshakeOpts,
    ) -> Result<Self> {
        let HandshakeOpts {
            verify_versions,
            client_surface,
            timeout,
            join,
            workspaces_root,
        } = opts;
        // BT-5731: the node must prove it is the workspace this cookie
        // belongs to before the cookie is sent. The version-exempt shutdown
        // surface also accepts a port file without any nonce.
        let identity: IdentityCheck = {
            let workspaces_root = workspaces_root.clone();
            let cookie = cookie.to_string();
            Arc::new(move || {
                expected_identity(&workspaces_root, port, &cookie, !verify_versions)
                    .map_err(|e| e.to_string())
            })
        };
        let spec = ConnectSpec {
            host: host.to_string(),
            port,
            cookie: cookie.to_string(),
            client: client_surface,
            verify_versions,
            join,
            handshake_timeout: timeout,
            identity,
        };
        let link = Blocking::connect(spec, resume).map_err(|e| {
            let e = super::runtime_version::with_dist_advice(e);
            let e = handshake::with_unsaved_edits(e, &workspaces_root, cookie, port);
            miette!("{e}")
        })?;
        link.set_reply_timeout(read_timeout);
        let session_id = link.session_id();
        Ok(Self {
            link,
            session_id,
            transcript_bol: Cell::new(true),
            print_transcript: Cell::new(true),
        })
    }

    /// Let `send_request`'s reconnect after a transport failure make up to
    /// `attempts` tries, `delay` apart, so a short node restart is ridden out.
    pub fn set_reconnect_policy(&mut self, attempts: u32, delay: Duration) {
        self.link.set_reconnect_policy(attempts, delay);
    }

    /// Attempt to reconnect the underlying WebSocket and resume the session
    /// using the last-known session id if present.
    ///
    /// Returns `true` if the previous session was successfully resumed,
    /// `false` if a fresh session was established instead.
    #[cfg(test)]
    pub fn reconnect(&mut self) -> Result<bool> {
        tracing::debug!("Attempting WebSocket reconnect");
        // Reset transcript_bol: the display context is fresh regardless of
        // whether the session was resumed, so the next chunk always gets a prefix.
        // print_transcript is kept: the caller's intent doesn't change on reconnect.
        let resumed = self.link.reconnect().map_err(|e| {
            tracing::warn!(error = %e, "Reconnect failed");
            miette!("{e}")
        })?;
        self.transcript_bol.set(true);
        self.session_id = self.link.session_id();
        Ok(resumed)
    }

    /// Get the session ID assigned by the server during connection.
    pub fn session_id(&self) -> Option<&str> {
        self.session_id.as_deref()
    }

    /// The Beamtalk version of the workspace, if it was asked for it (always,
    /// but on the `shutdown` surface).
    pub fn workspace_version(&self) -> Option<String> {
        self.link.workspace_version()
    }

    /// What to tell the person once if the workspace is of another build than
    /// `program`, which is this one (BT-7416).
    pub fn other_build_note(&self, program: &str) -> Option<String> {
        handshake::other_build_note(&self.workspace_version()?, program)
    }

    /// The two versions, if this command started the node and yet it is of another
    /// build. That is a mistake, though the command may use a workspace of another
    /// build that ran before (BT-7416).
    pub fn started_other_build(&self) -> Option<String> {
        let node = self.workspace_version()?;
        let own = handshake::beamtalk_version();
        (node != own).then(|| {
            format!(
                "Version mismatch: this command is beamtalk {own}, the node that it started is \
                 beamtalk {node}."
            )
        })
    }

    /// Bound how long a request waits for its reply (`None`: no bound).
    #[allow(
        clippy::unnecessary_wraps,
        reason = "callers (and their tests) handle the setter's Result, as when it set a socket option"
    )]
    pub fn set_read_timeout(&self, timeout: Option<Duration>) -> Result<()> {
        self.link.set_reply_timeout(timeout);
        Ok(())
    }

    /// Control whether transcript push messages are printed to stdout.
    ///
    /// Set to `false` for connections that must not re-display transcript output
    /// already shown on the main REPL connection (e.g. the completion client).
    pub fn set_print_transcript(&mut self, val: bool) {
        self.print_transcript.set(val);
    }

    /// Handle a server-initiated push message (ADR 0017).
    ///
    /// Transcript push messages are printed inline to stdout with a `│ `
    /// gutter prefix at the start of each line so they are visually distinct
    /// from eval results. `reload_check`/`completed` pushes (ADR 0105
    /// Phase 1) render the reload-induced re-check notice the same way
    /// the ADR's demo shows it — asynchronous, interleaved with whatever the
    /// REPL is doing, since the re-check that produced it runs on the
    /// install path of a *different* session's save as easily as this one's.
    /// Both are gated on `print_transcript`, same as transcript pushes: when
    /// multiple clients share a session (e.g. a completion client alongside
    /// the main REPL connection), only the one client showing transcript
    /// output should also print reload-check notices, or they double-print.
    /// Other push types (actor lifecycle, etc.) are silently ignored.
    ///
    /// Runs on the calling thread, as the core hands each queued frame over
    /// while a call waits (pushes are drained on read).
    ///
    /// Returns `true` if the message was a push and should be skipped for
    /// response parsing.
    fn handle_push(&self, parsed: &serde_json::Value) -> bool {
        let is_push = parsed.get("push").is_some()
            || parsed.get("type").and_then(|v| v.as_str()) == Some("push");
        if !is_push {
            return false;
        }
        let print = self.print_transcript.get();
        if print
            && parsed.get("push").and_then(|v| v.as_str()) == Some("transcript")
            && let Some(text) = parsed.get("text").and_then(|v| v.as_str())
        {
            use std::io::Write;
            let mut bol = self.transcript_bol.get();
            let formatted = format_transcript_chunk(text, &mut bol);
            self.transcript_bol.set(bol);
            let mut out = beamtalk_process::console::Stdout;
            if let Err(err) = out
                .write_all(formatted.as_bytes())
                .and_then(|()| out.flush())
            {
                errln!("warning: failed to write transcript output: {err}");
            }
        }
        if print
            && parsed.get("channel").and_then(|v| v.as_str()) == Some("session")
            && parsed.get("event").and_then(|v| v.as_str()) == Some("peer-left")
        {
            use std::io::Write;
            let notice = format_peer_left_notice(
                parsed
                    .get("data")
                    .and_then(|d| d.get("connections"))
                    .and_then(serde_json::Value::as_u64),
            );
            let mut out = beamtalk_process::console::Stdout;
            if let Err(err) = writeln!(out, "{notice}").and_then(|()| out.flush()) {
                errln!("warning: failed to write peer-left notice: {err}");
            }
            self.transcript_bol.set(true);
        }
        if print
            && parsed.get("channel").and_then(|v| v.as_str()) == Some("reload_check")
            && parsed.get("event").and_then(|v| v.as_str()) == Some("completed")
            && let Some(data) = parsed.get("data")
            && let Some(notice) = format_reload_check_notice(data)
        {
            use std::io::Write;
            let mut out = beamtalk_process::console::Stdout;
            if let Err(err) = writeln!(out, "{notice}").and_then(|()| out.flush()) {
                errln!("warning: failed to write reload check notice: {err}");
            }
            // A fresh notice always starts at its own line start; the
            // next transcript chunk (if any) should get the gutter
            // prefix rather than gluing onto this notice's last line.
            self.transcript_bol.set(true);
        }
        true
    }

    /// End the transcript's last line when it was left unfinished (BT-6220).
    ///
    /// Transcript text is pushed as the author wrote it, so `Transcript show:`
    /// without a `cr` leaves the cursor mid-line, and the next prompt would be
    /// drawn after it. A caller that knows it is done printing transcript text
    /// (`:help <Class>`) calls this so the prompt starts a line of its own.
    pub fn end_transcript_line(&self) {
        use std::io::Write;
        if !self.transcript_bol.get() && self.print_transcript.get() {
            let mut out = beamtalk_process::console::Stdout;
            let _ = writeln!(out).and_then(|()| out.flush());
            self.transcript_bol.set(true);
        }
    }

    /// Send a JSON request without reading the response.
    pub fn send_only(&self, request: &serde_json::Value) -> Result<()> {
        serialize_request(request)?;
        self.link.write(request).map_err(|e| miette!("{e}"))
    }

    /// Write `request` and return the handle for its reply, for a request
    /// that streams: wait for it with [`wait_tick`](Self::wait_tick).
    pub fn submit(&self, request: &serde_json::Value) -> Result<Submitted> {
        serialize_request(request)?;
        self.link
            .submit(request)
            .map_err(|e| miette!("WebSocket send error: {e}"))
    }

    /// Wait up to `tick` for `submitted`'s reply. Pushes are printed as they
    /// arrive; every other frame that is not the reply (`out` chunks, and
    /// `need-input` prompts once [`set_prompts`](Self::set_prompts) is on) goes to
    /// `on_frame`. `None` when the tick elapsed first.
    pub fn wait_tick(
        &self,
        submitted: &mut Submitted,
        tick: Duration,
        on_frame: &mut dyn FnMut(serde_json::Value),
    ) -> Option<std::result::Result<serde_json::Value, String>> {
        self.link.wait_tick(submitted, tick, &mut |frame| {
            if !self.handle_push(&frame) {
                on_frame(frame);
            }
        })
    }

    /// While `true`, a `need-input` frame is handed to the `on_frame` of
    /// [`wait_tick`](Self::wait_tick) instead of ending the request.
    pub fn set_prompts(&self, on: bool) {
        self.link.set_prompts_to_frames(on);
    }

    /// Send a JSON request and receive a raw JSON response, **once**: this
    /// never reconnects or resends, whatever the op.
    pub fn send_raw(&mut self, request: &serde_json::Value) -> Result<serde_json::Value> {
        serialize_request(request)?;
        self.exchange(request, Retry::Never)
            .map_err(|e| miette!("{e}"))
    }

    /// Send a JSON request and deserialize the response into a typed struct.
    ///
    /// The policy comes from the op's access class, decided by the shared
    /// connection core (BT-5907, BT-6057), not from the caller:
    ///
    /// * a `read` op that hits a transport failure reconnects (resuming the
    ///   session) and is sent once more;
    /// * any other op is sent **at most once**. The server may already have run
    ///   it, so after a transport failure this returns an error saying the
    ///   outcome is unknown; the next command finds a fresh connection.
    ///
    /// A response that does not parse, a protocol error, and a request over the
    /// frame limit are never retried.
    pub fn send_request<T: serde::de::DeserializeOwned>(
        &mut self,
        request: &serde_json::Value,
    ) -> Result<T> {
        // Refused before any send: a request over the frame limit would fail
        // the same way after a reconnect.
        serialize_request(request)?;
        let frame = self
            .exchange(request, Retry::ByAccess)
            .map_err(|e| miette!("{e}"))?;
        serde_json::from_value(frame.clone())
            .map_err(|e| miette!("Failed to parse response: {e}\nRaw: {frame}"))
    }

    /// One call on the core, then adopt whatever session it ended on (a
    /// reconnect inside it may have started a fresh one).
    fn exchange(
        &mut self,
        request: &serde_json::Value,
        retry: Retry,
    ) -> std::result::Result<serde_json::Value, CallError> {
        let result = self.link.call(request, retry, &mut |frame| {
            self.handle_push(&frame);
        });
        let session = self.link.session_id();
        if session != self.session_id {
            // A new connection: its display context is fresh.
            self.transcript_bol.set(true);
            self.session_id = session;
        }
        result
    }
}

/// The one-line notice a shell prints when another shell leaves its session
/// (BT-5768): how many shells are still connected, when the node said.
fn format_peer_left_notice(connections: Option<u64>) -> String {
    match connections {
        Some(1) => "[beamtalk] a peer left this session (you are the only shell connected)".into(),
        Some(n) => format!("[beamtalk] a peer left this session ({n} shells still connected)"),
        None => "[beamtalk] a peer left this session".into(),
    }
}

/// Serialize a request, refusing one over the workspace's frame limit
/// (BT-5780): the server would drop the connection without a reply.
fn serialize_request(request: &serde_json::Value) -> Result<String> {
    let request_str = serde_json::to_string(request).into_diagnostic()?;
    frame_limit::check_request_size(&request_str).map_err(|e| miette!("{e}"))?;
    Ok(request_str)
}

/// Apply `│ ` gutter prefix to transcript text at each line start.
///
/// `bol` tracks whether the cursor is at the beginning of a line across
/// successive calls (since `show:` and `cr` arrive as separate push chunks).
/// Returns the formatted string ready to write to stdout.
pub fn format_transcript_chunk(text: &str, bol: &mut bool) -> String {
    let mut out = String::with_capacity(text.len() + 3);
    for ch in text.chars() {
        if *bol && ch != '\n' {
            out.push_str("│ ");
        }
        out.push(ch);
        *bol = ch == '\n';
    }
    out
}

/// Render a `reload_check`/`completed` push frame's `data` payload as the
/// REPL notice (ADR 0105 §"The demo"). Returns `None` if `data`
/// is missing the fields the notice needs (defensive — a malformed push
/// should never crash the REPL; it just prints nothing).
///
/// Mirrors the ADR's demo shape:
/// ```text
/// ⚠ reload check: Counter>>getCount signature changed; 2 callers re-checked, 1 stale
///    Dashboard>>refresh (line 14): `+` expects a number, `getCount` now returns String
/// ```
/// `removal` uses `ℹ` (informational — Hint severity per ADR 0100 Rule 1);
/// `signature_change` and `shape_change` (ADR 0105 Phase 2) use
/// `⚠`. A `self_edit` classification means no dependent re-check ran at all
/// — this call only exists because clearing this class's own stale findings
/// (its source just changed) was itself worth telling the user about, so
/// the notice is a single clearing line with no caller list.
pub fn format_reload_check_notice(data: &serde_json::Value) -> Option<String> {
    use std::fmt::Write as _;

    let changed_class = data.get("changedClass")?.as_str()?;
    let changed_selector = data.get("changedSelector")?.as_str()?;
    let classification = data
        .get("classification")
        .and_then(serde_json::Value::as_str)
        .unwrap_or("signature_change");

    if classification == "self_edit" {
        return Some(format!(
            "✓ reload check: {changed_class}>>{changed_selector} — cleared stale reload-induced finding(s)"
        ));
    }

    let checked = data
        .get("checked")
        .and_then(serde_json::Value::as_u64)
        .unwrap_or(0);
    let cap_note = data.get("capNote").and_then(|v| v.as_str());
    let findings: Vec<&serde_json::Value> = data
        .get("findings")
        .and_then(|v| v.as_array())
        .map(|a| a.iter().collect())
        .unwrap_or_default();
    let stale = findings.len();

    let icon = if classification == "removal" {
        "ℹ"
    } else {
        "⚠"
    };
    let verb = match classification {
        "removal" => "was removed",
        "shape_change" => "state shape changed",
        _ => "signature changed",
    };

    let mut out = format!("{icon} reload check: {changed_class}>>{changed_selector} {verb}");
    if checked > 0 {
        let caller_word = if checked == 1 { "caller" } else { "callers" };
        let _ = write!(out, "; {checked} {caller_word} re-checked, {stale} stale");
    }
    if let Some(note) = cap_note {
        let _ = write!(out, " ({note})");
    }

    for finding in findings {
        let owner = finding.get("owner").and_then(|v| v.as_str()).unwrap_or("?");
        let message = finding
            .get("message")
            .and_then(|v| v.as_str())
            .unwrap_or("");
        let sites: Vec<&serde_json::Value> = finding
            .get("sites")
            .and_then(|v| v.as_array())
            .map(|a| a.iter().collect())
            .unwrap_or_default();
        if sites.is_empty() {
            let _ = write!(out, "\n   {owner}: {message}");
            continue;
        }
        for site in sites {
            let method = site.get("method").and_then(|v| v.as_str()).unwrap_or("?");
            let line = site
                .get("line")
                .and_then(serde_json::Value::as_u64)
                .unwrap_or(0);
            let _ = write!(out, "\n   {owner}>>{method} (line {line}): {message}");
        }
    }

    Some(out)
}

#[cfg(test)]
mod tests {
    use super::format_peer_left_notice;

    #[test]
    fn peer_left_notice_says_how_many_shells_remain() {
        assert!(format_peer_left_notice(Some(1)).contains("only shell"));
        assert!(format_peer_left_notice(Some(3)).contains("3 shells still connected"));
        assert_eq!(
            format_peer_left_notice(None),
            "[beamtalk] a peer left this session"
        );
    }

    /// Every protocol request the CLI sends comes from `RequestBuilder`, whose
    /// ops and params are checked against the server's op table in
    /// `beamtalk-repl-protocol`. A hand-built `{"op": …}` literal in non-test
    /// CLI code bypasses that check, so this scan fails on one.
    #[test]
    fn non_test_cli_code_builds_no_raw_op_literals() {
        fn rust_files(dir: &std::path::Path, out: &mut Vec<std::path::PathBuf>) {
            for entry in std::fs::read_dir(dir).unwrap().flatten() {
                let path = entry.path();
                if path.is_dir() {
                    rust_files(&path, out);
                } else if path.extension().is_some_and(|e| e == "rs") {
                    out.push(path);
                }
            }
        }

        let src = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src");
        let mut files = Vec::new();
        rust_files(&src, &mut files);
        assert!(
            !files.is_empty(),
            "no sources found under {}",
            src.display()
        );

        let mut offenders = Vec::new();
        for path in files {
            let name = path.file_name().unwrap().to_string_lossy().into_owned();
            let in_tests_dir = path.components().any(|c| c.as_os_str() == "tests");
            if in_tests_dir || name == "tests.rs" || name == "test_support.rs" {
                continue;
            }
            let text = std::fs::read_to_string(&path).unwrap();
            let lines: Vec<&str> = text.lines().collect();
            for (n, line) in lines.iter().enumerate() {
                let trimmed = line.trim();
                // Everything from `#[cfg(test)] mod …` on is test code.
                if trimmed == "#[cfg(test)]"
                    && lines.get(n + 1).is_some_and(|next| {
                        let next = next.trim_start();
                        next.starts_with("mod ")
                            || next.starts_with("pub mod ")
                            || next.starts_with("pub(crate) mod ")
                    })
                {
                    break;
                }
                if trimmed.starts_with("//") {
                    continue;
                }
                if trimmed.replace(' ', "").contains("\"op\":") {
                    offenders.push(format!("{}:{}: {trimmed}", path.display(), n + 1));
                }
            }
        }
        assert!(
            offenders.is_empty(),
            "build requests with `RequestBuilder`, not a raw `{{\"op\": …}}` literal:\n{}",
            offenders.join("\n")
        );
    }

    use super::format_transcript_chunk;

    mod protocol_client {
        use crate::commands::test_support::empty_workspaces_root as empty_root;
        use std::net::TcpListener;
        use std::time::Duration;

        use tungstenite::Message;

        use super::super::ProtocolClient;
        use crate::commands::test_support::{
            answer_describe, closed_port, fake_node_handshake, read_json, send_json,
            spawn_auth_error_server, spawn_auth_ok_server, stale_versions,
        };

        #[test]
        fn connect_to_unbound_port_fails_with_connect_error() {
            // `closed_port` never has a listener (BT-4058): no bind/drop
            // window for a parallel test to steal the port through.
            let Err(err) =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", closed_port(), "cookie", None)
            else {
                panic!("expected connect to fail against an unbound port");
            };
            assert!(err.to_string().contains("Failed to connect"));
        }

        #[test]
        fn connect_with_bad_cookie_surfaces_auth_error_message() {
            let port = spawn_auth_error_server("nope");
            let Err(err) =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "wrong-cookie", None)
            else {
                panic!("expected connect to fail on auth_error");
            };
            assert!(err.to_string().contains("nope"));
        }

        #[test]
        fn connect_success_assigns_server_session_id() {
            let port = spawn_auth_ok_server(|_req, _ws| {});
            let client = ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                .expect("connect");
            assert_eq!(client.session_id(), Some("sess-test"));
        }

        #[test]
        fn reconnect_swaps_in_a_fresh_connection_and_reports_resumed() {
            let port = spawn_auth_ok_server(|_req, _ws| {});
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                    .expect("connect");
            let resumed = client.reconnect().expect("reconnect should succeed");
            assert!(resumed, "fake server always assigns the same session id");
            assert_eq!(client.session_id(), Some("sess-test"));
        }

        #[test]
        fn reconnect_against_an_unbound_port_fails() {
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            let handshake_port = port;
            let server = std::thread::spawn(move || {
                let (stream, _) = listener.accept().expect("accept");
                let mut ws = tungstenite::accept(stream).expect("accept ws");
                // Answer the connect-time `describe` version check (BT-4327)
                // so `connect` succeeds; the test then points the client at
                // a closed port for the actual reconnect assertion.
                if let Some(versions) = fake_node_handshake(&mut ws)
                    && let Some(req) = read_json(&mut ws)
                {
                    answer_describe(&mut ws, &req, Some(&versions));
                }
            });
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", handshake_port, "cookie", None)
                    .expect("connect");
            server.join().expect("server thread");

            // BT-3608/BT-4058: `handshake_port` is free again here, and
            // under a full parallel `cargo test` run a sibling test's own
            // `TcpListener::bind("127.0.0.1:0")` can grab that exact
            // ephemeral port before `reconnect()` below runs. Point the
            // client at `closed_port()` (a port no test can be listening
            // on — see its doc comment) instead of reusing `handshake_port`.
            client.link.set_port(closed_port());
            let err = client
                .reconnect()
                .expect_err("reconnect against a closed port should fail");
            assert!(err.to_string().contains("Failed to connect"));
        }

        #[test]
        fn connect_fails_when_node_reports_a_stale_toolchain_version() {
            // The node answers the connect-time `describe` with versions
            // older than this client's (BT-4327): `connect` must refuse
            // the stale node with a rebuild hint instead of attaching.
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            std::thread::spawn(move || {
                let (stream, _) = listener.accept().expect("accept");
                let mut ws = tungstenite::accept(stream).expect("accept ws");
                if fake_node_handshake(&mut ws).is_none() {
                    return;
                }
                while let Some(req) = read_json(&mut ws) {
                    answer_describe(&mut ws, &req, Some(&stale_versions()));
                }
            });
            let Err(err) =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
            else {
                panic!("connect against a stale node should fail");
            };
            let msg = err.to_string();
            assert!(msg.contains("version mismatch"), "got: {msg}");
            assert!(msg.contains("0.0.0-stale"), "got: {msg}");
            assert!(msg.contains("beamtalk workspace stop"), "got: {msg}");
        }

        #[test]
        fn send_request_roundtrips_a_typed_response() {
            let port = spawn_auth_ok_server(|req, ws| {
                if req.get("op").and_then(|v| v.as_str()) == Some("ping") {
                    let _ = ws.send(Message::Text(
                        serde_json::json!({"pong": true}).to_string().into(),
                    ));
                }
            });
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                    .expect("connect");
            let resp: serde_json::Value = client
                .send_request(&serde_json::json!({"op": "ping"}))
                .expect("send_request should succeed");
            assert_eq!(resp, serde_json::json!({"pong": true}));
        }

        #[test]
        fn send_request_reconnects_and_retries_once_after_server_closes_connection() {
            // First connection: reply to auth, then close without answering
            // `health` at all (the client's read sees `Message::Close`).
            // Second connection (post-reconnect): answers `health` for real.
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            std::thread::spawn(move || {
                for (i, stream) in listener.incoming().flatten().enumerate() {
                    std::thread::spawn(move || {
                        let Ok(mut ws) = tungstenite::accept(stream) else {
                            return;
                        };
                        let Some(versions) = fake_node_handshake(&mut ws) else {
                            return;
                        };
                        if i == 0 {
                            // Answer the connect-time `describe` version
                            // check, then read (and discard) the health request and
                            // close without ever replying to it — the
                            // client's `send_request` sees this as a
                            // transport failure and retries.
                            if let Some(req) = read_json(&mut ws) {
                                answer_describe(&mut ws, &req, Some(&versions));
                            }
                            let _ = ws.read();
                            let _ = ws.close(None);
                        } else {
                            while let Some(req) = read_json(&mut ws) {
                                if !answer_describe(&mut ws, &req, Some(&versions))
                                    && req.get("op").and_then(|v| v.as_str()) == Some("health")
                                {
                                    send_json(&mut ws, &serde_json::json!({"pong": true}));
                                }
                            }
                        }
                    });
                    if i >= 1 {
                        break;
                    }
                }
            });
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                    .expect("connect");
            let resp: serde_json::Value = client
                .send_request(&serde_json::json!({"op": "health"}))
                .expect("send_request should transparently reconnect and retry");
            assert_eq!(resp, serde_json::json!({"pong": true}));
        }

        /// Spawns a node whose first connection reads one request after the
        /// handshake and then drops without answering; any later connection
        /// answers every request. Returns the port and a log of every
        /// non-handshake op the node received.
        fn spawn_node_that_drops_first_request()
        -> (u16, std::sync::Arc<std::sync::Mutex<Vec<String>>>) {
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            let seen = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
            let log = std::sync::Arc::clone(&seen);
            std::thread::spawn(move || {
                for (i, stream) in listener.incoming().flatten().enumerate() {
                    let log = std::sync::Arc::clone(&log);
                    std::thread::spawn(move || {
                        let Ok(mut ws) = tungstenite::accept(stream) else {
                            return;
                        };
                        let Some(versions) = fake_node_handshake(&mut ws) else {
                            return;
                        };
                        let answers = i > 0;
                        while let Some(req) = read_json(&mut ws) {
                            if answer_describe(&mut ws, &req, Some(&versions)) {
                                continue;
                            }
                            let op = req["op"].as_str().unwrap_or_default().to_owned();
                            log.lock().expect("log").push(op);
                            if answers {
                                send_json(&mut ws, &serde_json::json!({"status": ["done"]}));
                            } else {
                                // Received, never answered: the node may have run it.
                                let _ = ws.close(None);
                                return;
                            }
                        }
                    });
                }
            });
            (port, seen)
        }

        #[test]
        fn a_mutating_request_is_sent_once_and_reports_an_unknown_outcome() {
            let (port, seen) = spawn_node_that_drops_first_request();
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                    .expect("connect");
            let err = client
                .send_request::<serde_json::Value>(&beamtalk_repl_protocol::RequestBuilder::eval(
                    "Transcript show: 'x'",
                ))
                .expect_err("a dropped eval must not be resent");
            let msg = err.to_string();
            assert!(msg.contains("result is unknown"), "got: {msg}");
            assert!(msg.contains("not resent"), "got: {msg}");
            assert_eq!(
                *seen.lock().expect("log"),
                vec!["eval".to_string()],
                "the node must see exactly one eval"
            );
            // The connection was re-established for the next command.
            let next: serde_json::Value = client
                .send_request(&beamtalk_repl_protocol::RequestBuilder::health())
                .expect("next command uses the fresh connection");
            assert_eq!(next["status"], serde_json::json!(["done"]));
        }

        #[test]
        fn send_request_fails_when_reconnect_hits_version_mismatch() {
            // The node restarts at a stale toolchain between connections:
            // the first connection verifies fine, then the server drops the
            // health; on reconnect the `describe` check reports stale versions
            // and the version error must surface (not retry, not eval).
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            std::thread::spawn(move || {
                for (i, stream) in listener.incoming().flatten().enumerate() {
                    std::thread::spawn(move || {
                        let mut ws = tungstenite::accept(stream).expect("accept ws");
                        let Some(mut versions) = fake_node_handshake(&mut ws) else {
                            return;
                        };
                        // Second connection: the restarted node is stale.
                        if i == 1 {
                            versions = stale_versions();
                        }
                        // Answer the connect-time `describe` (echo on the
                        // first connection, stale on the second).
                        if let Some(req) = read_json(&mut ws) {
                            answer_describe(&mut ws, &req, Some(&versions));
                        }
                        if i == 0 {
                            // Drop the health without replying: forces the
                            // client onto its reconnect path.
                            let _ = ws.read();
                            let _ = ws.close(None);
                        }
                    });
                    if i >= 1 {
                        break;
                    }
                }
            });
            let mut client =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                    .expect("connect");
            let Err(err) = client.send_request::<serde_json::Value>(&serde_json::json!({
                "op": "health"
            })) else {
                panic!("send_request against a stale restarted node should fail");
            };
            let msg = err.to_string();
            assert!(msg.contains("version mismatch"), "got: {msg}");
            assert!(msg.contains("0.0.0-stale"), "got: {msg}");
        }

        #[test]
        fn connect_fails_when_describe_reports_no_versions() {
            // A node predating the version handshake answers `describe`
            // without a versions map: the client must refuse it as stale
            // rather than attaching silently.
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("local_addr").port();
            std::thread::spawn(move || {
                let (stream, _) = listener.accept().expect("accept");
                let mut ws = tungstenite::accept(stream).expect("accept ws");
                if fake_node_handshake(&mut ws).is_none() {
                    return;
                }
                while let Some(req) = read_json(&mut ws) {
                    answer_describe(&mut ws, &req, None);
                }
            });
            let Err(err) =
                ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
            else {
                panic!("connect against a version-less node should fail");
            };
            let msg = err.to_string();
            assert!(msg.contains("predates"), "got: {msg}");
            assert!(msg.contains("beamtalk workspace stop"), "got: {msg}");
        }

        #[test]
        fn set_read_timeout_applies_to_underlying_socket() {
            let port = spawn_auth_ok_server(|_req, _ws| {});
            let client = ProtocolClient::connect(&empty_root(), "127.0.0.1", port, "cookie", None)
                .expect("connect");
            // No direct getter exists; success (no error) is the assertion —
            // this exercises the pass-through to the underlying TcpStream.
            client
                .set_read_timeout(Some(Duration::from_millis(50)))
                .expect("setting a read timeout should succeed");
            client
                .set_read_timeout(None)
                .expect("clearing the read timeout should succeed");
        }

        /// A one-connection fake node that answers `identify` with a proof
        /// for `proves` (BT-5731), then completes auth and the version check.
        /// Returns its port and every frame it received.
        fn spawn_identity_server(
            proves: &'static str,
        ) -> (
            u16,
            std::sync::Arc<std::sync::Mutex<Vec<serde_json::Value>>>,
        ) {
            let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
            let port = listener.local_addr().expect("addr").port();
            let seen = std::sync::Arc::new(std::sync::Mutex::new(Vec::new()));
            let log = std::sync::Arc::clone(&seen);
            std::thread::spawn(move || {
                let Ok((stream, _)) = listener.accept() else {
                    return;
                };
                let Ok(mut ws) = tungstenite::accept(stream) else {
                    return;
                };
                send_json(&mut ws, &serde_json::json!({"op": "auth-required"}));
                while let Some(frame) = read_json(&mut ws) {
                    log.lock().unwrap().push(frame.clone());
                    if let Some(reply) =
                        beamtalk_repl_protocol::test_ports::identity_reply_to(&frame, proves)
                    {
                        send_json(&mut ws, &reply);
                        continue;
                    }
                    if frame["type"] == "auth" {
                        send_json(&mut ws, &serde_json::json!({"type": "auth_ok"}));
                        send_json(
                            &mut ws,
                            &serde_json::json!({"op": "session-started", "session": "s"}),
                        );
                    } else {
                        let versions = beamtalk_repl_protocol::test_versions::matching_versions();
                        answer_describe(&mut ws, &frame, Some(&versions));
                    }
                }
            });
            (port, seen)
        }

        /// A workspace under `root` owning `cookie`, whose port file names
        /// `port` (with `nonce`, if any).
        fn seed_workspace(
            root: &std::path::Path,
            id: &str,
            cookie: &str,
            port: u16,
            nonce: Option<&str>,
        ) {
            let dir = beamtalk_workspace::workspace_dir_in(root, id).expect("workspace dir");
            std::fs::create_dir_all(&dir).expect("mkdir");
            std::fs::write(dir.join("cookie"), cookie).expect("cookie");
            let port_file = match nonce {
                Some(nonce) => format!("{port}\n{nonce}\n"),
                None => format!("{port}\n"),
            };
            std::fs::write(dir.join("port"), port_file).expect("port");
        }

        fn sent_cookie(seen: &std::sync::Mutex<Vec<serde_json::Value>>) -> bool {
            seen.lock()
                .unwrap()
                .iter()
                .any(|f| f.get("cookie").is_some())
        }

        /// BT-5731: a node on a workspace's port that cannot prove the
        /// workspace's port-file nonce (its port was reused) never receives
        /// the cookie; the real workspace authenticates as before.
        #[test]
        fn connect_verifies_the_workspace_identity_before_sending_the_cookie() {
            let tmp = tempfile::TempDir::new().expect("tempdir");
            let root = tmp.path().join("workspaces");

            let (port, seen) = spawn_identity_server("someone-else");
            seed_workspace(
                &root,
                "ws-impostor",
                "cookie-impostor",
                port,
                Some("the-nonce"),
            );
            let Err(err) =
                ProtocolClient::connect(&root, "127.0.0.1", port, "cookie-impostor", None)
            else {
                panic!("an impostor must fail the identity check");
            };
            assert!(err.to_string().contains("identity check failed"), "{err}");
            assert!(!sent_cookie(&seen), "the cookie was not sent");

            let (port, seen) = spawn_identity_server("the-nonce");
            seed_workspace(&root, "ws-real", "cookie-real", port, Some("the-nonce"));
            ProtocolClient::connect(&root, "127.0.0.1", port, "cookie-real", None)
                .expect("the real workspace authenticates");
            let frames = seen.lock().unwrap().clone();
            assert_eq!(frames[0]["type"], "identify", "{frames:?}");
            assert_eq!(frames[1]["cookie"], "cookie-real", "{frames:?}");
        }

        /// BT-5731: a workspace whose port file has no nonce cannot be
        /// verified, so ordinary connections fail closed; only the
        /// version-exempt shutdown surface still reaches it, so a legacy node
        /// can be stopped. A cookie no workspace owns (an explicit
        /// `--cookie`) is not verified.
        #[test]
        fn legacy_port_file_fails_closed_except_for_shutdown() {
            let tmp = tempfile::TempDir::new().expect("tempdir");
            let root = tmp.path().join("workspaces");

            let (port, seen) = spawn_identity_server("unused");
            seed_workspace(&root, "ws-legacy", "cookie-legacy", port, None);
            let Err(err) = ProtocolClient::connect(&root, "127.0.0.1", port, "cookie-legacy", None)
            else {
                panic!("a nonce-less port file must fail closed");
            };
            assert!(err.to_string().contains("no nonce"), "{err}");
            assert!(seen.lock().unwrap().is_empty(), "nothing was sent: {err}");

            let (port, seen) = spawn_identity_server("unused");
            seed_workspace(&root, "ws-legacy-stop", "cookie-legacy-stop", port, None);
            ProtocolClient::connect_for_shutdown_in(
                &root,
                "127.0.0.1",
                port,
                "cookie-legacy-stop",
                None,
            )
            .expect("shutdown reaches a legacy node");
            assert!(sent_cookie(&seen));

            let (port, seen) = spawn_identity_server("unused");
            ProtocolClient::connect(&root, "127.0.0.1", port, "explicit-cookie", None)
                .expect("an explicit cookie is not verified");
            assert_eq!(seen.lock().unwrap()[0]["type"], "auth");
        }
    }

    #[test]
    fn prefix_at_start_of_line() {
        let mut bol = true;
        assert_eq!(format_transcript_chunk("hello", &mut bol), "│ hello");
        assert!(!bol);
    }

    #[test]
    fn no_prefix_mid_line() {
        let mut bol = false;
        assert_eq!(format_transcript_chunk(" world", &mut bol), " world");
        assert!(!bol);
    }

    #[test]
    fn show_then_cr_as_separate_chunks() {
        // Simulates `Transcript show: "hello"` followed by `Transcript cr`
        let mut bol = true;
        let s1 = format_transcript_chunk("hello", &mut bol);
        assert_eq!(s1, "│ hello");
        assert!(!bol);
        let s2 = format_transcript_chunk("\n", &mut bol);
        assert_eq!(s2, "\n");
        assert!(bol);
    }

    #[test]
    fn multiline_in_single_chunk() {
        let mut bol = true;
        assert_eq!(
            format_transcript_chunk("hello\nworld", &mut bol),
            "│ hello\n│ world"
        );
        assert!(!bol);
    }

    #[test]
    fn trailing_newline_leaves_bol_true() {
        let mut bol = true;
        assert_eq!(format_transcript_chunk("hello\n", &mut bol), "│ hello\n");
        assert!(bol);
    }

    #[test]
    fn reconnect_mid_line_state_resets_on_reconnect() {
        // After a reconnect the display context is fresh — even if the old
        // connection dropped mid-line (bol=false), the next chunk must prefix.
        // We simulate this by calling format_transcript_chunk with bol=false
        // (mid-line state), then manually resetting bol as reconnect() does,
        // and verifying the next chunk gets the │ prefix.
        let mut bol = true;
        let _ = format_transcript_chunk("partial", &mut bol);
        assert!(!bol, "mid-line after partial chunk");
        // reconnect() resets to true
        bol = true;
        assert_eq!(
            format_transcript_chunk("next line", &mut bol),
            "│ next line"
        );
    }

    #[test]
    fn empty_chunk_is_noop() {
        let mut bol = true;
        assert_eq!(format_transcript_chunk("", &mut bol), "");
        assert!(bol); // unchanged
    }

    #[test]
    fn newline_only_chunk_does_not_prefix() {
        // A bare `cr` push: starts mid-line, just a newline — no prefix
        let mut bol = false;
        assert_eq!(format_transcript_chunk("\n", &mut bol), "\n");
        assert!(bol);
    }

    mod reload_check_notice {
        use super::super::format_reload_check_notice;
        use serde_json::json;

        #[test]
        fn signature_change_with_one_stale_caller() {
            let data = json!({
                "changedClass": "Counter",
                "changedSelector": "getCount",
                "classification": "signature_change",
                "checked": 2,
                "notChecked": 0,
                "capNote": null,
                "checkedOwners": ["Dashboard", "StatsView"],
                "findings": [{
                    "owner": "Dashboard",
                    "changedClass": "Counter",
                    "selector": "getCount",
                    "classification": "signature_change",
                    "severity": "warning",
                    "category": "Dnu",
                    "message": "String does not understand '+'",
                    "note": null,
                    "sites": [{"method": "refresh", "line": 14}],
                    "start": 0,
                    "end": 10
                }]
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert_eq!(
                notice,
                "⚠ reload check: Counter>>getCount signature changed; 2 callers re-checked, 1 stale\n   Dashboard>>refresh (line 14): String does not understand '+'"
            );
        }

        #[test]
        fn removal_uses_info_icon() {
            let data = json!({
                "changedClass": "Counter",
                "changedSelector": "reset",
                "classification": "removal",
                "checked": 1,
                "notChecked": 0,
                "capNote": null,
                "checkedOwners": ["AdminPanel"],
                "findings": [{
                    "owner": "AdminPanel",
                    "changedClass": "Counter",
                    "selector": "reset",
                    "classification": "removal",
                    "severity": "hint",
                    "category": "Dnu",
                    "message": "'Counter' does not understand 'reset'",
                    "note": "removed by the reload of Counter",
                    "sites": [{"method": "onClick", "line": 9}],
                    "start": 0,
                    "end": 5
                }]
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert!(notice.starts_with("ℹ reload check: Counter>>reset was removed"));
            assert!(notice.contains("1 caller re-checked, 1 stale"));
            assert!(notice.contains("AdminPanel>>onClick (line 9)"));
        }

        /// ADR 0105 Phase 2: a shape change has no single changed
        /// selector — `changedSelector` carries the comma-joined affected
        /// slot names instead (`beamtalk_repl_loader_recheck:shape_change_summary/1`).
        #[test]
        fn shape_change_uses_warning_icon_and_shape_verb() {
            let data = json!({
                "changedClass": "Counter",
                "changedSelector": "count",
                "classification": "shape_change",
                "checked": 1,
                "notChecked": 0,
                "capNote": null,
                "checkedOwners": ["Dashboard"],
                "findings": [{
                    "owner": "Dashboard",
                    "changedClass": "Counter",
                    "selector": "count",
                    "classification": "shape_change",
                    "severity": "warning",
                    "category": "Type",
                    "message": "unknown state key `count` for `Counter`",
                    "note": "state field `count` removed by the reload of Counter",
                    "sites": [{"method": "build", "line": 7}],
                    "start": 0,
                    "end": 5
                }]
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert!(notice.starts_with("⚠ reload check: Counter>>count state shape changed"));
            assert!(notice.contains("1 caller re-checked, 1 stale"));
            assert!(notice.contains("Dashboard>>build (line 7)"));
        }

        #[test]
        fn clean_recheck_has_no_stale_findings() {
            // reload-fixes-reload: a recheck ran (checked=1) but produced no
            // findings — the caller was clean against the new generation.
            let data = json!({
                "changedClass": "Counter",
                "changedSelector": "getCount",
                "classification": "signature_change",
                "checked": 1,
                "notChecked": 0,
                "capNote": null,
                "checkedOwners": ["Dashboard"],
                "findings": []
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert_eq!(
                notice,
                "⚠ reload check: Counter>>getCount signature changed; 1 caller re-checked, 0 stale"
            );
        }

        #[test]
        fn cap_note_is_appended() {
            let data = json!({
                "changedClass": "Counter",
                "changedSelector": "size",
                "classification": "signature_change",
                "checked": 20,
                "notChecked": 5,
                "capNote": "5 more not checked",
                "checkedOwners": [],
                "findings": []
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert!(notice.ends_with("(5 more not checked)"));
        }

        #[test]
        fn self_edit_classification_is_a_single_clearing_line() {
            let data = json!({
                "changedClass": "Dashboard",
                "changedSelector": "refresh",
                "classification": "self_edit",
                "checked": 0,
                "notChecked": 0,
                "capNote": null,
                "checkedOwners": ["Dashboard"],
                "findings": []
            });
            let notice = format_reload_check_notice(&data).expect("notice");
            assert_eq!(
                notice,
                "✓ reload check: Dashboard>>refresh — cleared stale reload-induced finding(s)"
            );
        }

        #[test]
        fn missing_required_field_returns_none() {
            let data = json!({"changedClass": "Counter"});
            assert!(format_reload_check_notice(&data).is_none());
        }
    }
}
