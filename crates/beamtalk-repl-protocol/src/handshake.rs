// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared wire contract for the workspace WebSocket auth handshake (ADR 0020).
//!
//! Every Rust surface that connects directly to a workspace over WebSocket —
//! `beamtalk-lsp`, `beamtalk-mcp`, `beamtalk-cli`, and the parity test
//! harness's REPL driver — performs the same four-message sequence before
//! the connection is usable:
//!
//! 1. Server → client: `{"op": "auth-required"}` (`websocket_init/1`).
//! 2. Client → server: `{"type": "auth", "cookie": ..., "client": ..., "resume": ...}`.
//! 3. Server → client: `{"type": "auth_ok"}` or `{"type": "auth_error", "message": ...}`
//!    (`handle_auth/2` in `beamtalk_ws_handler.erl`).
//! 4. Server → client, on success only: `{"op": "session-started", "session": ...}`
//!    (`create_session/3` / `start_or_resume_session/3`).
//!
//! Each of the four callers hand-transcribing this literal JSON shape
//! independently would leave nothing pinning any of them to the Erlang
//! server's actual frame shapes — a rename on the Erlang side (e.g.
//! `auth_ok` → `authOk`) could break every client at runtime with no
//! test failing first. This module is instead the single Rust-side source of
//! truth: every caller builds/recognises these frames through the functions
//! below instead of re-matching JSON fields itself, and the `tests` module
//! below pins this module's behaviour to
//! `runtime/apps/beamtalk_workspace/test/fixtures/ws_auth_handshake_wire_corpus.json`
//! — the same fixture `beamtalk_ws_handler_tests`'s
//! `handshake_pre_auth_frame_matches_shared_wire_corpus_test/0`,
//! `handshake_auth_error_matches_shared_wire_corpus_test/0`, and
//! `handshake_success_matches_shared_wire_corpus/0` pin the *Erlang*
//! production code to. Neither side hand-derives the other's expected
//! values; both read the same file
//! (`docs/development/architecture-principles.md` §6: a rule crossing the
//! Rust/Erlang boundary needs a shared conformance fixture, not a comment).
//!
//! I/O (reading/writing frames, timeouts, reconnect policy) stays with each
//! caller, since the callers use different transports (async
//! `tokio-tungstenite` vs. sync `tungstenite`) and different retry/timeout
//! policies. The step order itself is shared as the transport-free
//! [`AuthHandshake`] state machine; [`perform_auth_sequence`] drives it over
//! any async transport (BT-4682).

use serde_json::Value;

/// The `op` value on the pre-auth welcome frame the workspace sends
/// immediately on connect (`beamtalk_ws_handler:websocket_init/1`).
pub const OP_AUTH_REQUIRED: &str = "auth-required";

/// The `type` value on the client's auth request.
pub const TYPE_AUTH: &str = "auth";

/// The `type` value on a successful auth response.
pub const TYPE_AUTH_OK: &str = "auth_ok";

/// The `type` value on a failed auth response.
pub const TYPE_AUTH_ERROR: &str = "auth_error";

/// The prefix of the error a client reports when the node answers its `auth`
/// with `auth_error` (a refused cookie, a stale toolchain). `workspace stop`
/// reads it to tell a node that *refused* from one that did not answer.
pub const AUTH_REJECTED_PREFIX: &str = "workspace authentication failed";

/// The `type` value on a client's pre-auth identity challenge (BT-5188).
pub const TYPE_IDENTIFY: &str = "identify";

/// The `type` value on the workspace's reply to [`TYPE_IDENTIFY`].
pub const TYPE_IDENTITY: &str = "identity";

/// The `op` value on the post-auth session frame.
pub const OP_SESSION_STARTED: &str = "session-started";

/// The REPL/workspace wire protocol version this client speaks.
///
/// Must stay identical to `?PROTOCOL_VERSION` in
/// `runtime/apps/beamtalk_runtime/include/beamtalk.hrl` — the workspace node
/// rejects an `auth` request whose `protocol_version` differs, and the client
/// likewise rejects a `describe` response whose `protocol` differs. The
/// header is canonical: `protocol_version_matches_erlang_macro` reads it and
/// fails if this constant drifts (as does the VS Code extension's own test
/// for its `WORKSPACE_PROTOCOL_VERSION`).
pub const PROTOCOL_VERSION: &str = "2.0";

/// The connecting toolchain's Beamtalk version (`BEAMTALK_VERSION`, verbatim —
/// e.g. `0.4.0`, or `0.4.0-dev+<sha>` off a release tag).
///
/// Baked in at compile time from the workspace `VERSION` file + git state (see
/// this crate's `build.rs`), the same source the workspace node's Erlang app
/// `vsn` comes from (`scripts/version.escript`). The server requires an exact
/// match — including the `-dev+<sha>` suffix — so a stale binary can never
/// attach to a node built from a different commit.
#[must_use]
pub fn beamtalk_version() -> &'static str {
    env!("BEAMTALK_VERSION")
}

/// The human-facing build identity (`BEAMTALK_BUILD_ID`, BT-4812) — e.g.
/// `0.4.0` for a tagged release, `0.4.0-edge+2ce49a8 (2026-11-14)` for an edge
/// build, `0.4.0-dev+2ce49a8.dirty (2026-11-14)` for a local checkout.
///
/// Display only: it starts with the same `VERSION` as [`beamtalk_version`] but
/// adds the channel, `dirty` marker and commit date, so it must never be
/// compared across the wire. The handshake keeps matching on
/// [`beamtalk_version`], whose `-dev+<sha>` suffix already names the commit.
#[must_use]
pub fn build_id() -> &'static str {
    env!("BEAMTALK_BUILD_ID")
}

/// True when `frame` is the pre-auth `{"op": "auth-required"}` welcome the
/// workspace sends immediately on connect, before any auth message is sent.
#[must_use]
pub fn is_auth_required(frame: &Value) -> bool {
    frame.get("op").and_then(Value::as_str) == Some(OP_AUTH_REQUIRED)
}

/// Build the client's `auth` request frame.
///
/// `client_surface` tags the connecting surface (`"repl"`, `"mcp"`, `"lsp"`)
/// so `Workspace sessions` can show where a session originated
/// (`beamtalk_ws_handler:handle_auth/2`'s `Meta.kind`). `resume`, when
/// present, requests resuming a previous session by id.
///
/// `beamtalk_version` is the connecting toolchain's `BEAMTALK_VERSION`
/// (see [`beamtalk_version`]) and `protocol_version` is [`PROTOCOL_VERSION`];
/// the server rejects the request when either differs from its own, so mixed
/// toolchains fail fast with a rebuild hint instead of silently miscompiling.
/// Pass [`beamtalk_version()`] and [`PROTOCOL_VERSION`] — never a hardcoded
/// version string, which would go stale on the next bump.
#[must_use]
pub fn auth_request(
    cookie: &str,
    client_surface: &str,
    resume: Option<&str>,
    beamtalk_version: &str,
    protocol_version: &str,
) -> Value {
    let mut msg = serde_json::json!({
        "type": TYPE_AUTH,
        "cookie": cookie,
        "client": client_surface,
        "beamtalk_version": beamtalk_version,
        "protocol_version": protocol_version,
    });
    if let Some(session) = resume {
        msg["resume"] = Value::String(session.to_string());
    }
    msg
}

/// Build the client's pre-auth `identify` frame carrying `challenge`
/// (BT-5188). A client that knows the workspace's port-file nonce sends this
/// before `auth`, so a process that merely reuses a dead workspace's port
/// never receives the cookie.
#[must_use]
pub fn identify_request(challenge: &str) -> Value {
    serde_json::json!({"type": TYPE_IDENTIFY, "challenge": challenge})
}

/// The proof a workspace returns for `challenge`: lowercase hex SHA-256 of
/// `beamtalk-workspace-identity`, the port-file `nonce` and `challenge`,
/// newline-separated. Only a process that knows the nonce (the workspace
/// that wrote the port file) can produce it, and a fresh challenge per
/// connection means an observed proof cannot be replayed. The Erlang side
/// (`beamtalk_ws_handler:identity_proof/2`) is pinned to the same vector in
/// the shared wire corpus.
#[must_use]
pub fn identity_proof(nonce: &str, challenge: &str) -> String {
    use sha2::{Digest, Sha256};
    let digest = Sha256::digest(format!("beamtalk-workspace-identity\n{nonce}\n{challenge}"));
    beamtalk_workspace::hex_encode(&digest)
}

/// True when `frame` is an `identity` reply proving knowledge of `nonce` for
/// `challenge` (see [`identity_proof`]).
#[must_use]
pub fn verify_identity(frame: &Value, nonce: &str, challenge: &str) -> bool {
    frame.get("type").and_then(Value::as_str) == Some(TYPE_IDENTITY)
        && frame.get("proof").and_then(Value::as_str)
            == Some(identity_proof(nonce, challenge).as_str())
}

/// A fresh, unpredictable identity challenge: 16 random bytes, hex.
#[must_use]
pub fn fresh_challenge() -> String {
    use rand::Rng;
    let mut bytes = [0u8; 16];
    rand::rng().fill_bytes(&mut bytes);
    beamtalk_workspace::hex_encode(&bytes)
}

/// The nonce a server on `port` must prove it knows before it gets the
/// cookie (BT-5188). Shared by every verifying client (BT-5731).
///
/// `Ok(None)` without a workspace id (an explicit `--port`: nothing to check
/// against). With one, the port file must name `port` and carry a nonce;
/// otherwise this is an error and the cookie is not sent — the workspace
/// moved or stopped, and whatever now listens on `port` is unverified.
///
/// # Errors
/// The workspace moved, stopped, or has a port file without a nonce.
pub fn expected_nonce(workspace_id: Option<&str>, port: u16) -> Result<Option<String>, String> {
    let Some(id) = workspace_id else {
        return Ok(None);
    };
    let port_file = beamtalk_workspace::read_port_file(id).ok().flatten();
    nonce_for_dialled_port(id, port_file, port).map(Some)
}

/// The rule [`expected_nonce`] applies to workspace `id`'s parsed port file
/// (`None`: missing or unparseable) when dialling `port` (BT-5731): it must
/// name `port` and carry a nonce. Pinned, with the TypeScript client's
/// `expectedIdentityFromPortFile`, to
/// `tests/conformance/expected_nonce_conformance.json`.
///
/// # Errors
/// The workspace moved, stopped, or has a port file without a nonce.
pub fn nonce_for_dialled_port(
    id: &str,
    port_file: Option<(u16, Option<String>)>,
    port: u16,
) -> Result<String, String> {
    match port_file {
        Some((file_port, Some(nonce))) if file_port == port => Ok(nonce),
        Some((file_port, _)) if file_port != port => Err(format!(
            "Workspace '{id}' is no longer on port {port} (its port file names {file_port}); \
             the cookie was not sent."
        )),
        Some(_) => Err(format!(
            "Workspace '{id}' has no nonce in its port file, so it cannot be verified; the \
             cookie was not sent. Restart it with `beamtalk workspace stop {id}`."
        )),
        None => Err(format!(
            "Workspace '{id}' has no port file (it is not running); the cookie was not sent."
        )),
    }
}

/// The error when a workspace fails the identity check: the cookie was not
/// sent.
pub const IDENTITY_MISMATCH: &str = "the process on this port did not prove it is the workspace \
     the port file names (a dead workspace's port may have been reused); the cookie was not sent";

/// Verify a workspace node's `describe` versions against this client's, and
/// return the node's Beamtalk version.
///
/// `versions` is the `versions` map from a `describe` response (`protocol`
/// and `beamtalk` keys). The server refuses a client of another protocol at
/// `auth`, but a node predating that gate ignores the `auth` fields, so the
/// client must refuse it itself here.
///
/// Only the protocol must be the same (BT-7416): the workspace compiles and
/// answers, so what counts is that the two understand each other. A client
/// that needs the same build, because it starts the node or answers with a
/// compiler of its own, checks the returned version with
/// [`require_same_build`]; the others tell the person ([`other_build_note`]).
///
/// # Errors
///
/// Returns a version-mismatch message (naming both sides, how to stop the
/// stale node, and how to get matching toolchains — see
/// [`version_mismatch_remedy`]) when `versions` is absent, a version is
/// missing or the protocol differs.
pub fn verify_server_versions(
    versions: Option<&Value>,
    beamtalk_version: &str,
    protocol_version: &str,
) -> Result<String, String> {
    let versions = versions.ok_or_else(|| {
        format!(
            "{NODE_WITHOUT_VERSIONS} (describe has no versions map) — \
             the node predates the version handshake. Client is beamtalk \
             {beamtalk_version}. {}",
            version_mismatch_remedy(beamtalk_version, None)
        )
    })?;
    let server_beamtalk = versions.get("beamtalk").and_then(Value::as_str);
    let server_protocol = versions.get("protocol").and_then(Value::as_str);
    match (server_beamtalk, server_protocol) {
        (Some(server), Some(p)) if p == protocol_version => Ok(server.to_string()),
        _ => Err(client_version_mismatch(
            server_beamtalk,
            server_protocol,
            beamtalk_version,
            protocol_version,
        )),
    }
}

fn client_version_mismatch(
    server_beamtalk: Option<&str>,
    server_protocol: Option<&str>,
    beamtalk_version: &str,
    protocol_version: &str,
) -> String {
    format!(
        "{CLIENT_VERSION_MISMATCH} node reports beamtalk {}, protocol {}; \
         this client is beamtalk {beamtalk_version}, protocol {protocol_version}. {}",
        server_beamtalk.unwrap_or("<missing>"),
        server_protocol.unwrap_or("<missing>"),
        version_mismatch_remedy(beamtalk_version, server_beamtalk),
    )
}

/// For a client that needs a workspace of its own build: `workspace_version`,
/// from [`verify_server_versions`], must be this toolchain's.
///
/// # Errors
///
/// The version-mismatch message, if the builds differ.
pub fn require_same_build(workspace_version: &str) -> Result<(), String> {
    if workspace_version == beamtalk_version() {
        return Ok(());
    }
    Err(client_version_mismatch(
        Some(workspace_version),
        Some(PROTOCOL_VERSION),
        beamtalk_version(),
        PROTOCOL_VERSION,
    ))
}

/// What to tell the person once if the workspace, of `workspace_version`, is
/// of another build than `program` ("this REPL"). `None` if it is the same.
#[must_use]
pub fn other_build_note(workspace_version: &str, program: &str) -> Option<String> {
    let own = beamtalk_version();
    (workspace_version != own).then(|| {
        format!(
            "Workspace runs Beamtalk {workspace_version}, {program} is {own}. \
             {COMPILED_WITH} {workspace_version}."
        )
    })
}

const COMPILED_WITH: &str = "Your code is compiled and run with";

/// The part of an [`other_build_note`] that names the two versions, for a command
/// that stops because of them.
#[must_use]
pub fn versions_of_note(note: &str) -> &str {
    let end = note.find(COMPILED_WITH).unwrap_or(note.len());
    note[..end].trim_end()
}

/// How a node's own version-mismatch refusal starts
/// (`beamtalk_ws_handler:check_client_versions/2`, a node of any version).
const NODE_VERSION_MISMATCH: &str = "Version mismatch:";

/// How [`verify_server_versions`]'s errors start.
const CLIENT_VERSION_MISMATCH: &str = "Workspace version mismatch:";
const NODE_WITHOUT_VERSIONS: &str = "Workspace did not report versions";

/// What `error`, a failed connection's message, says of the versions of the two
/// sides, without what to do about it, or `None` if it is another error. A node
/// of another version stays one, so there is no use in trying again (BT-7352).
#[must_use]
pub fn version_mismatch(error: &str) -> Option<&str> {
    let reason = error
        .strip_prefix(AUTH_REJECTED_PREFIX)
        .map_or(error, |rest| rest.trim_start_matches([':', ' ']));
    [
        NODE_VERSION_MISMATCH,
        CLIENT_VERSION_MISMATCH,
        NODE_WITHOUT_VERSIONS,
    ]
    .iter()
    .any(|start| reason.starts_with(start))
    // Both sides go on with "Stop this node ..." or "Stop the stale node ...".
    .then(|| {
        reason
            .split_once(" Stop th")
            .map_or(reason, |(facts, _)| facts)
    })
}

/// `error`, a failed connection's message, with the workspace's unsaved edits
/// added when it is a version mismatch (BT-7095): that message says to stop the
/// node, and the edits go with it. Any other error is returned as it is.
///
/// The workspace is the one under `workspaces_root` that owns `cookie`. Its
/// edits are read from disk, as the node has refused this client.
#[must_use]
pub fn with_unsaved_edits(
    error: String,
    workspaces_root: &std::path::Path,
    cookie: &str,
    port: u16,
) -> String {
    if version_mismatch(&error).is_none() {
        return error;
    }
    beamtalk_workspace::workspace_with_cookie_in(workspaces_root, cookie, port)
        .and_then(|id| beamtalk_workspace::workspace_dir_in(workspaces_root, &id).ok())
        .and_then(|dir| beamtalk_workspace::unsaved_edits::unsaved_edits_notice(&dir))
        .map_or_else(|| error.clone(), |notice| format!("{error}\n\n{notice}"))
}

/// The "what to do" half of a client-side version-mismatch message.
///
/// Always names `beamtalk workspace stop <id>` (the client does not learn
/// the node's workspace id from `describe`; `beamtalk workspace list` shows
/// it). Suggests `just build` only when either side is a `-dev` build — a
/// source checkout, where rebuilding is the fix; between released
/// toolchains the fix is installing the same release on both sides.
fn version_mismatch_remedy(client_beamtalk: &str, server_beamtalk: Option<&str>) -> String {
    let rebuild = if is_dev_version(client_beamtalk) || server_beamtalk.is_some_and(is_dev_version)
    {
        "rebuild from the same checkout (`just build`)"
    } else {
        "install the same beamtalk release for both"
    };
    format!(
        "Stop the stale node with `beamtalk workspace stop <id>` \
         (`beamtalk workspace list` shows the id), then {rebuild}."
    )
}

/// True for a source-checkout build's version (`0.4.0-dev+<sha>`), as
/// opposed to a release (`0.4.0`).
fn is_dev_version(version: &str) -> bool {
    version.contains("-dev")
}

/// Client side of the version check over any async transport (BT-4327,
/// BT-4382): send a `describe` request, wait for the reply echoing its id,
/// and check its versions with [`verify_server_versions`] and
/// [`require_same_build`]: the callers answer with a compiler of their own.
///
/// A node predating the server gate ignores the `auth` version fields, so
/// without this check a new client would silently compile against a stale
/// toolchain. The node queues actor-snapshot push frames ahead of the reply,
/// so frames with any other id are skipped. The whole wait is bounded by
/// `timeout`: a node emitting a continuous push stream would otherwise delay
/// connect indefinitely.
///
/// The I/O stays with the caller (this crate has no async runtime in its
/// production build): `send` writes one text frame to `io`, and `recv` reads
/// the next text frame, giving up after the `Duration` it is passed (the
/// time left before the deadline).
///
/// # Errors
///
/// Returns the first transport error from `send`/`recv`, a parse error for
/// an undecodable frame, a timeout message, or the version-mismatch message
/// from [`verify_server_versions`].
pub async fn verify_server_versions_via_describe<T>(
    io: &mut T,
    timeout: std::time::Duration,
    send: impl AsyncFnOnce(&mut T, String) -> Result<(), String>,
    mut recv: impl AsyncFnMut(&mut T, std::time::Duration) -> Result<String, String>,
) -> Result<(), String> {
    let describe = crate::RequestBuilder::describe();
    let want_id = describe
        .get("id")
        .and_then(Value::as_str)
        .map(str::to_string);
    let describe_str = serde_json::to_string(&describe)
        .map_err(|e| format!("failed to serialise describe: {e}"))?;
    send(io, describe_str)
        .await
        .map_err(|e| format!("failed to send describe: {e}"))?;
    let deadline = std::time::Instant::now() + timeout;
    loop {
        let remaining = deadline.saturating_duration_since(std::time::Instant::now());
        if remaining.is_zero() {
            return Err("timed out waiting for the describe version check".to_string());
        }
        let response = recv(io, remaining).await?;
        let parsed: crate::ReplResponse = serde_json::from_str(&response)
            .map_err(|e| format!("failed to decode describe response: {e}"))?;
        if want_id.is_some() && parsed.id == want_id {
            let workspace_version = verify_server_versions(
                parsed.versions.as_ref(),
                beamtalk_version(),
                PROTOCOL_VERSION,
            )?;
            return require_same_build(&workspace_version);
        }
        // Anything else (actor-snapshot pushes queued ahead of our reply)
        // is not our answer — keep waiting.
    }
}

/// The server's response to an `auth` request.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AuthAck {
    /// `{"type": "auth_ok"}`.
    Ok,
    /// `{"type": "auth_error", "message": ...}`. `message` is `None` when the
    /// server omitted it — every real `handle_auth/2` branch sets one, but a
    /// caller should not panic on a hypothetical future server that doesn't.
    Error {
        /// The server's failure reason, when present.
        message: Option<String>,
    },
}

/// Classify `frame` as an auth response, or `None` if it is neither
/// `auth_ok` nor `auth_error` (an unexpected frame the caller should reject).
#[must_use]
pub fn parse_auth_ack(frame: &Value) -> Option<AuthAck> {
    match frame.get("type").and_then(Value::as_str) {
        Some(TYPE_AUTH_OK) => Some(AuthAck::Ok),
        Some(TYPE_AUTH_ERROR) => Some(AuthAck::Error {
            message: frame
                .get("message")
                .and_then(Value::as_str)
                .map(String::from),
        }),
        _ => None,
    }
}

/// True when `frame` is the post-auth `{"op": "session-started", ...}` frame.
#[must_use]
pub fn is_session_started(frame: &Value) -> bool {
    frame.get("op").and_then(Value::as_str) == Some(OP_SESSION_STARTED)
}

/// Extract the `session` id from a `session-started` frame, if present.
#[must_use]
pub fn session_id(frame: &Value) -> Option<String> {
    frame
        .get("session")
        .and_then(Value::as_str)
        .map(String::from)
}

/// What the caller does after feeding a frame to an [`AuthHandshake`].
#[derive(Clone, PartialEq, Eq)]
pub enum AuthStep {
    /// Write this text frame to the server, then read the next frame.
    Send(String),
    /// Nothing to send; read the next frame.
    Continue,
    /// The handshake is complete. Carries the `session-started` session id.
    Done(Option<String>),
}

/// `Send` holds the auth JSON (the cookie), so `Debug` never prints it.
impl std::fmt::Debug for AuthStep {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Send(_) => f.write_str("Send(<redacted>)"),
            Self::Continue => f.write_str("Continue"),
            Self::Done(id) => f.debug_tuple("Done").field(id).finish(),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum AuthPhase {
    AuthRequired,
    Identity,
    AuthAck,
    SessionStarted,
}

/// The client side of the auth sequence as a transport-free state machine
/// (BT-4682): feed it each frame the server sends, do what the returned
/// [`AuthStep`] says. Sync (`tungstenite`) and async (`tokio-tungstenite`)
/// clients drive the same machine, so the step order and error wording live
/// in one place; [`perform_auth_sequence`] is the async closure-style driver.
#[allow(clippy::struct_excessive_bools)] // independent options of the `auth` frame
pub struct AuthHandshake {
    phase: AuthPhase,
    cookie: String,
    client: String,
    resume: Option<String>,
    /// Send `resume` as a strict `join` (BT-5768): attach to that live session
    /// or fail, never fall back to a fresh one.
    join: bool,
    /// Opt in to per-request jobs (ADR 0157 Part B, W1): the server may run
    /// this connection's requests at once and answer them out of order.
    request_jobs: bool,
    /// The server's `auth_ok` echoed `"request_jobs": true`: it will serve
    /// this connection's requests as jobs. Only ever true after an opt-in.
    request_jobs_granted: bool,
    /// The access classes to ask for (ADR 0169 Decision 3); `None` asks for
    /// none by name and gets every class.
    access: Option<Vec<String>>,
    /// Have the workspace interrupt what this connection still evaluates when
    /// it ends, instead of keeping it for a `resume` (BT-7277).
    interrupt_on_disconnect: bool,
    /// The key under which the IDE says which question its agent works on (BT-7372).
    turns: Option<String>,
    /// `(nonce, challenge)` when the workspace must prove its identity
    /// before the cookie is sent (BT-5188).
    identity: Option<(String, String)>,
}

/// Hand-written so the cookie never reaches a log line or panic message
/// through `{:?}` (BT-5070). The resume token is a session credential too.
impl std::fmt::Debug for AuthHandshake {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("AuthHandshake")
            .field("phase", &self.phase)
            .field("cookie", &"<redacted>")
            .field("client", &self.client)
            .field("resume", &self.resume.as_ref().map(|_| "<redacted>"))
            .field("join", &self.join)
            .field("request_jobs", &self.request_jobs)
            .field("request_jobs_granted", &self.request_jobs_granted)
            .field("access", &self.access)
            .field("interrupt_on_disconnect", &self.interrupt_on_disconnect)
            .field("turns", &self.turns)
            .field("identity_check", &self.identity.is_some())
            .finish()
    }
}

impl AuthHandshake {
    /// A handshake that authenticates with `cookie`, tagging the session
    /// surface as `client` (`"lsp"`, `"mcp"`, `"repl"`, ...) and optionally
    /// resuming session `resume`.
    #[must_use]
    pub fn new(cookie: &str, client: &str, resume: Option<&str>) -> Self {
        Self {
            phase: AuthPhase::AuthRequired,
            cookie: cookie.to_string(),
            client: client.to_string(),
            resume: resume.map(String::from),
            join: false,
            request_jobs: false,
            request_jobs_granted: false,
            access: None,
            interrupt_on_disconnect: false,
            turns: None,
            identity: None,
        }
    }

    /// Treat the session id given to [`Self::new`] as a `join` rather than a
    /// `resume` (BT-5768): the server attaches to that live session or
    /// refuses with a structured `auth_error`, and never creates a new one.
    #[must_use]
    pub fn with_join(mut self) -> Self {
        self.join = true;
        self
    }

    /// Opt in to per-request jobs (ADR 0157 Part B, W1): sends
    /// `"request_jobs": true` in the `auth` frame. The client must then match
    /// every reply to its request by `id`, because replies may arrive in any
    /// order. Left off, the server answers one request at a time as before.
    #[must_use]
    pub fn with_request_jobs(mut self) -> Self {
        self.request_jobs = true;
        self
    }

    /// Hold only these access classes (`"read"`, `"change"`, `"save"`,
    /// `"admin"`) on this connection: the server refuses an op of any other
    /// class. Without it the connection holds them all.
    #[must_use]
    pub fn with_access(mut self, classes: &[String]) -> Self {
        self.access = Some(classes.to_vec());
        self
    }

    /// Have the workspace interrupt what this connection still evaluates as
    /// soon as the connection is gone, however it ended (BT-7277). Without it
    /// the eval goes on, and a `resume` finds its session.
    #[must_use]
    pub fn with_interrupt_on_disconnect(mut self) -> Self {
        self.interrupt_on_disconnect = true;
        self
    }

    /// Have the edits of this connection recorded with the question that is open under `key`
    /// (BT-7372). The IDE that hosts an agent opens it. A request must then say when its call
    /// began ([`crate::RequestBuilder::with_call_began`]), or its edits have no question.
    #[must_use]
    pub fn with_turns(mut self, key: &str) -> Self {
        self.turns = Some(key.to_string());
        self
    }

    /// True once the server's `auth_ok` echoed `"request_jobs": true`, i.e. it
    /// accepted the opt-in of [`Self::with_request_jobs`]. A node that predates
    /// the field, or one that refused it, leaves this false, and the client
    /// must keep one request in flight at a time.
    #[must_use]
    pub fn request_jobs_granted(&self) -> bool {
        self.request_jobs_granted
    }

    /// Require the workspace to prove it knows `nonce` (its port-file nonce)
    /// for a fresh `challenge` before the cookie is sent (BT-5188).
    #[must_use]
    pub fn with_identity_check(mut self, nonce: &str, challenge: &str) -> Self {
        self.identity = Some((nonce.to_string(), challenge.to_string()));
        self
    }

    /// The `auth` frame, moving to [`AuthPhase::AuthAck`].
    fn send_auth(&mut self) -> Result<AuthStep, String> {
        // The version fields let the node reject a mismatched
        // toolchain (BT-4327) before any session exists.
        let mut auth = auth_request(
            &self.cookie,
            &self.client,
            if self.join {
                None
            } else {
                self.resume.as_deref()
            },
            beamtalk_version(),
            PROTOCOL_VERSION,
        );
        if self.join
            && let Some(session) = &self.resume
        {
            auth["join"] = Value::String(session.clone());
        }
        if self.request_jobs {
            auth["request_jobs"] = Value::Bool(true);
        }
        if let Some(classes) = &self.access {
            auth["access"] = Value::from(classes.clone());
        }
        if self.interrupt_on_disconnect {
            auth["interrupt_on_disconnect"] = Value::Bool(true);
        }
        if let Some(key) = &self.turns {
            auth["turns"] = Value::from(key.as_str());
        }
        let text =
            serde_json::to_string(&auth).map_err(|e| format!("failed to serialise auth: {e}"))?;
        self.phase = AuthPhase::AuthAck;
        Ok(AuthStep::Send(text))
    }

    /// Feed the next text frame from the server.
    ///
    /// # Errors
    /// An undecodable or unexpected frame, or an `auth_error` from the server.
    pub fn on_frame(&mut self, text: &str) -> Result<AuthStep, String> {
        let what = match self.phase {
            AuthPhase::AuthRequired => "auth-required",
            AuthPhase::Identity => "identity",
            AuthPhase::AuthAck => "auth response",
            AuthPhase::SessionStarted => "session-started",
        };
        let frame: Value =
            serde_json::from_str(text).map_err(|e| format!("failed to parse {what}: {e}"))?;
        self.on_value(&frame)
    }

    /// As [`Self::on_frame`], for a caller that has already decoded the JSON.
    ///
    /// # Errors
    /// An unexpected frame, or an `auth_error` from the server.
    pub fn on_value(&mut self, frame: &Value) -> Result<AuthStep, String> {
        match self.phase {
            AuthPhase::AuthRequired => {
                if !is_auth_required(frame) {
                    return Err(format!("unexpected pre-auth message: {frame}"));
                }
                if let Some((_, challenge)) = &self.identity {
                    let identify = serde_json::to_string(&identify_request(challenge))
                        .map_err(|e| format!("failed to serialise identify: {e}"))?;
                    self.phase = AuthPhase::Identity;
                    return Ok(AuthStep::Send(identify));
                }
                self.send_auth()
            }
            AuthPhase::Identity => {
                let verified = self
                    .identity
                    .as_ref()
                    .is_some_and(|(nonce, challenge)| verify_identity(frame, nonce, challenge));
                if !verified {
                    // A node that does not know `identify` (an older
                    // toolchain) rejects it as a bad auth message: say so,
                    // rather than suggest a reused port.
                    if let Some(AuthAck::Error { message }) = parse_auth_ack(frame) {
                        return Err(format!(
                            "workspace identity check failed: the workspace rejected it ({}); \
                             it may be running a different beamtalk version — restart it with \
                             `beamtalk workspace stop <id>`. The cookie was not sent.",
                            message.as_deref().unwrap_or("no reason given")
                        ));
                    }
                    return Err(format!(
                        "workspace identity check failed: {IDENTITY_MISMATCH}"
                    ));
                }
                self.send_auth()
            }
            AuthPhase::AuthAck => match parse_auth_ack(frame) {
                Some(AuthAck::Ok) => {
                    self.request_jobs_granted = self.request_jobs
                        && frame.get("request_jobs").and_then(Value::as_bool) == Some(true);
                    self.phase = AuthPhase::SessionStarted;
                    Ok(AuthStep::Continue)
                }
                Some(AuthAck::Error { message }) => {
                    let msg = message.as_deref().unwrap_or("authentication failed");
                    Err(format!("{AUTH_REJECTED_PREFIX}: {msg}"))
                }
                None => Err(format!("unexpected auth response: {frame}")),
            },
            AuthPhase::SessionStarted => {
                if !is_session_started(frame) {
                    return Err(format!("unexpected post-auth message: {frame}"));
                }
                Ok(AuthStep::Done(session_id(frame)))
            }
        }
    }
}

/// Run the whole auth sequence over any transport, closure style (as
/// [`verify_server_versions_via_describe`]): `send` writes one text frame,
/// `recv` reads the next one. Returns the `session-started` session id.
///
/// # Errors
/// The first transport error from `send`/`recv`, or any [`AuthHandshake`] error.
pub async fn perform_auth_sequence<T>(
    io: &mut T,
    cookie: &str,
    client: &str,
    resume: Option<&str>,
    send: impl AsyncFnMut(&mut T, String) -> Result<(), String>,
    recv: impl AsyncFnMut(&mut T) -> Result<String, String>,
) -> Result<Option<String>, String> {
    drive_auth(io, AuthHandshake::new(cookie, client, resume), send, recv).await
}

/// [`perform_auth_sequence`] that first has the workspace prove it knows
/// `nonce` (its port-file nonce) for `challenge`, and only then sends the
/// cookie (BT-5188). `challenge` must be fresh and unpredictable per
/// connection.
///
/// # Errors
/// As [`perform_auth_sequence`], plus an identity-check failure (the cookie
/// is not sent).
#[allow(
    clippy::too_many_arguments,
    reason = "the closure-style driver's shape"
)]
pub async fn perform_verified_auth_sequence<T>(
    io: &mut T,
    cookie: &str,
    client: &str,
    resume: Option<&str>,
    (nonce, challenge): (&str, &str),
    send: impl AsyncFnMut(&mut T, String) -> Result<(), String>,
    recv: impl AsyncFnMut(&mut T) -> Result<String, String>,
) -> Result<Option<String>, String> {
    let handshake =
        AuthHandshake::new(cookie, client, resume).with_identity_check(nonce, challenge);
    drive_auth(io, handshake, send, recv).await
}

async fn drive_auth<T>(
    io: &mut T,
    mut handshake: AuthHandshake,
    send: impl AsyncFnMut(&mut T, String) -> Result<(), String>,
    recv: impl AsyncFnMut(&mut T) -> Result<String, String>,
) -> Result<Option<String>, String> {
    drive_handshake(io, &mut handshake, send, recv).await
}

/// Run `handshake` to completion over any transport, closure style, and leave
/// it with the caller afterwards so it can read what the server granted
/// ([`AuthHandshake::request_jobs_granted`]). [`perform_auth_sequence`] is this
/// with a default handshake.
///
/// # Errors
/// The first transport error from `send`/`recv`, or any [`AuthHandshake`] error.
pub async fn drive_handshake<T>(
    io: &mut T,
    handshake: &mut AuthHandshake,
    mut send: impl AsyncFnMut(&mut T, String) -> Result<(), String>,
    mut recv: impl AsyncFnMut(&mut T) -> Result<String, String>,
) -> Result<Option<String>, String> {
    loop {
        let frame = recv(io).await?;
        match handshake.on_frame(&frame)? {
            AuthStep::Send(text) => send(io, text)
                .await
                .map_err(|e| format!("failed to send auth: {e}"))?,
            AuthStep::Continue => {}
            AuthStep::Done(session) => return Ok(session),
        }
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn auth_step_debug_redacts_the_auth_frame() {
        let dbg = format!(
            "{:?}",
            super::AuthStep::Send("{\"cookie\":\"hunter2\"}".into())
        );
        assert!(!dbg.contains("hunter2"), "{dbg}");
    }

    #[test]
    fn auth_handshake_debug_redacts_cookie_and_resume_token() {
        let hs = super::AuthHandshake::new("s3cret-cookie-value", "repl", Some("resume-tok-123"));
        let dbg = format!("{hs:?}");
        assert!(!dbg.contains("s3cret-cookie-value"), "{dbg}");
        assert!(!dbg.contains("resume-tok-123"), "{dbg}");
        assert!(dbg.contains("<redacted>"), "{dbg}");
        assert!(dbg.contains("repl"), "{dbg}");
    }

    use super::*;

    #[test]
    fn is_auth_required_true_for_matching_op() {
        assert!(is_auth_required(
            &serde_json::json!({"op": "auth-required"})
        ));
    }

    #[test]
    fn is_auth_required_false_for_other_op() {
        assert!(!is_auth_required(
            &serde_json::json!({"op": "session-started"})
        ));
        assert!(!is_auth_required(&serde_json::json!({"type": "auth_ok"})));
        assert!(!is_auth_required(&serde_json::json!({})));
    }

    #[test]
    fn auth_request_without_resume_omits_field() {
        let req = auth_request("cookie-1", "repl", None, "0.4.0", PROTOCOL_VERSION);
        assert_eq!(req["type"], "auth");
        assert_eq!(req["cookie"], "cookie-1");
        assert_eq!(req["client"], "repl");
        assert_eq!(req["beamtalk_version"], "0.4.0");
        assert_eq!(req["protocol_version"], PROTOCOL_VERSION);
        assert!(req.get("resume").is_none());
    }

    #[test]
    fn auth_request_with_resume_includes_field() {
        let req = auth_request("cookie-1", "mcp", Some("sess-42"), "0.4.0", "9.9");
        assert_eq!(req["type"], "auth");
        assert_eq!(req["cookie"], "cookie-1");
        assert_eq!(req["client"], "mcp");
        assert_eq!(req["resume"], "sess-42");
        assert_eq!(req["beamtalk_version"], "0.4.0");
        assert_eq!(req["protocol_version"], "9.9");
    }

    #[test]
    fn protocol_version_matches_erlang_macro() {
        // `?PROTOCOL_VERSION` in beamtalk.hrl is the canonical value; read it
        // from the header so bumping only one side fails here. The VS Code
        // extension's `WORKSPACE_PROTOCOL_VERSION` is pinned to the same
        // header by `editors/vscode/src/__tests__/workspaceClient.test.ts`.
        let hrl_path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_runtime/include/beamtalk.hrl");
        let hrl = std::fs::read_to_string(&hrl_path)
            .unwrap_or_else(|e| panic!("read {}: {e}", hrl_path.display()));
        let erlang_value = hrl
            .lines()
            .find_map(|line| {
                line.trim()
                    .strip_prefix("-define(PROTOCOL_VERSION, <<\"")?
                    .strip_suffix("\">>).")
            })
            .expect("beamtalk.hrl defines ?PROTOCOL_VERSION as a binary literal");
        assert_eq!(PROTOCOL_VERSION, erlang_value);
    }

    #[test]
    fn verify_server_versions_accepts_match() {
        let versions = serde_json::json!({"protocol": "2.0", "beamtalk": "0.4.0"});
        assert!(verify_server_versions(Some(&versions), "0.4.0", "2.0").is_ok());
    }

    /// BT-7416: another build is told, not refused, in both directions.
    #[test]
    fn another_build_of_the_same_protocol_is_accepted_and_named() {
        for other in ["0.0.1", "99.0.0-dev+abc1234"] {
            let versions = serde_json::json!({"protocol": PROTOCOL_VERSION, "beamtalk": other});
            let found =
                verify_server_versions(Some(&versions), beamtalk_version(), PROTOCOL_VERSION)
                    .unwrap();
            assert_eq!(found, other);
            let note = other_build_note(&found, "this REPL").unwrap();
            assert!(note.contains(other), "{note}");
            let own = beamtalk_version();
            let versions = format!("Workspace runs Beamtalk {other}, this REPL is {own}.");
            assert_eq!(versions_of_note(&note), versions);
            let rest = format!(" Your code is compiled and run with {other}.");
            assert_eq!(note, versions + &rest);
            let refused = require_same_build(&found).unwrap_err();
            assert!(version_mismatch(&refused).is_some(), "{refused}");
            assert!(refused.contains(other), "{refused}");
        }
        assert_eq!(other_build_note(beamtalk_version(), "this REPL"), None);
        assert_eq!(require_same_build(beamtalk_version()), Ok(()));
    }

    /// In-memory transport for [`verify_server_versions_via_describe`]: the
    /// frames the "node" will answer with, and the frames the client sent.
    struct ScriptedIo {
        replies: std::collections::VecDeque<String>,
        sent: Vec<Value>,
    }

    /// Run the shared describe check against `reply_for(describe_id)`'s
    /// frames, in order.
    fn run_describe_check(reply_for: impl Fn(&str) -> Vec<Value>) -> Result<(), String> {
        let mut io = ScriptedIo {
            replies: std::collections::VecDeque::new(),
            sent: Vec::new(),
        };
        let runtime = tokio::runtime::Builder::new_current_thread()
            .enable_time()
            .build()
            .expect("runtime");
        runtime.block_on(verify_server_versions_via_describe(
            &mut io,
            std::time::Duration::from_secs(5),
            async |io: &mut ScriptedIo, text: String| {
                let sent: Value = serde_json::from_str(&text).map_err(|e| e.to_string())?;
                let id = sent["id"].as_str().unwrap_or_default().to_string();
                io.replies
                    .extend(reply_for(&id).iter().map(Value::to_string));
                io.sent.push(sent);
                Ok(())
            },
            async |io: &mut ScriptedIo, _remaining| {
                io.replies
                    .pop_front()
                    .ok_or_else(|| "stream ended".to_string())
            },
        ))
    }

    /// BT-4382: the one shared describe loop (MCP and LSP) skips push frames
    /// queued ahead of the reply and checks the reply echoing its own id.
    #[test]
    fn verify_server_versions_via_describe_skips_pushes_and_checks_the_reply() {
        let matching = serde_json::json!({
            "beamtalk": beamtalk_version(),
            "protocol": PROTOCOL_VERSION,
        });
        let result = run_describe_check(|id| {
            vec![
                serde_json::json!({"push": "actors", "id": "someone-else"}),
                serde_json::json!({"id": id, "status": ["done"], "versions": matching}),
            ]
        });
        assert_eq!(result, Ok(()));

        let result = run_describe_check(|id| {
            vec![serde_json::json!({
                "id": id,
                "status": ["done"],
                "versions": crate::test_versions::stale_versions(),
            })]
        });
        let err = result.unwrap_err();
        assert!(err.contains("0.0.0-stale"), "{err}");

        // No reply ever arrives: the transport's own error surfaces.
        let err = run_describe_check(|_| Vec::new()).unwrap_err();
        assert_eq!(err, "stream ended");
    }

    /// BT-4382: `just build` is a source-checkout remedy — suggested only
    /// when either side is a `-dev` build, never between two releases.
    #[test]
    fn verify_server_versions_suggests_just_build_only_for_dev_versions() {
        let release = serde_json::json!({"protocol": "1.0", "beamtalk": "0.3.0"});
        let err = verify_server_versions(Some(&release), "0.4.0", "2.0").unwrap_err();
        assert!(!err.contains("just build"), "{err}");
        assert!(err.contains("same beamtalk release"), "{err}");

        let err = verify_server_versions(Some(&release), "0.4.0-dev+abc1234", "2.0").unwrap_err();
        assert!(err.contains("just build"), "{err}");

        let dev_node = serde_json::json!({"protocol": "1.0", "beamtalk": "0.4.0-dev+abc1234"});
        let err = verify_server_versions(Some(&dev_node), "0.4.0", "2.0").unwrap_err();
        assert!(err.contains("just build"), "{err}");

        let err = verify_server_versions(None, "0.4.0", "2.0").unwrap_err();
        assert!(!err.contains("just build"), "{err}");
        let err = verify_server_versions(None, "0.4.0-dev+abc1234", "2.0").unwrap_err();
        assert!(err.contains("just build"), "{err}");
    }

    #[test]
    fn verify_server_versions_rejects_protocol_mismatch() {
        let versions = serde_json::json!({"protocol": "1.0", "beamtalk": "0.4.0"});
        let err = verify_server_versions(Some(&versions), "0.4.0", "2.0").unwrap_err();
        assert!(err.contains("1.0"), "{err}");
    }

    #[test]
    fn verify_server_versions_rejects_absent_versions() {
        let err = verify_server_versions(None, "0.4.0", "2.0").unwrap_err();
        assert!(err.contains("predates"), "{err}");
    }

    #[test]
    fn parse_auth_ack_recognises_ok() {
        assert_eq!(
            parse_auth_ack(&serde_json::json!({"type": "auth_ok"})),
            Some(AuthAck::Ok)
        );
    }

    #[test]
    fn parse_auth_ack_recognises_error_with_message() {
        assert_eq!(
            parse_auth_ack(&serde_json::json!({"type": "auth_error", "message": "nope"})),
            Some(AuthAck::Error {
                message: Some("nope".to_string())
            })
        );
    }

    #[test]
    fn parse_auth_ack_recognises_error_without_message() {
        assert_eq!(
            parse_auth_ack(&serde_json::json!({"type": "auth_error"})),
            Some(AuthAck::Error { message: None })
        );
    }

    #[test]
    fn parse_auth_ack_rejects_unrelated_frame() {
        assert_eq!(
            parse_auth_ack(&serde_json::json!({"type": "eval-result"})),
            None
        );
        assert_eq!(parse_auth_ack(&serde_json::json!({})), None);
    }

    #[test]
    fn is_session_started_true_for_matching_op() {
        assert!(is_session_started(
            &serde_json::json!({"op": "session-started", "session": "abc"})
        ));
    }

    #[test]
    fn is_session_started_false_for_other_op() {
        assert!(!is_session_started(
            &serde_json::json!({"op": "auth-required"})
        ));
    }

    #[test]
    fn session_id_extracts_value() {
        assert_eq!(
            session_id(&serde_json::json!({"op": "session-started", "session": "abc"})),
            Some("abc".to_string())
        );
    }

    #[test]
    fn session_id_absent_returns_none() {
        assert_eq!(
            session_id(&serde_json::json!({"op": "session-started"})),
            None
        );
    }

    /// A wire-corpus case: one example frame, plus which of its fields carry
    /// a value that legitimately varies at runtime (a cookie, a session id) —
    /// see `dynamic_fields` in the fixture.
    struct Case {
        id: String,
        frame: Value,
        dynamic_fields: Vec<String>,
        /// Known inputs for a computed frame (`identity_reply`, BT-5188).
        vector: Value,
    }

    fn load_corpus() -> Vec<Case> {
        let path = beamtalk_workspace::cargo_workspace_root!().join(
            "runtime/apps/beamtalk_workspace/test/fixtures/ws_auth_handshake_wire_corpus.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        cases
            .into_iter()
            .map(|case| Case {
                id: case["id"]
                    .as_str()
                    .expect("case.id is a string")
                    .to_string(),
                frame: case["frame"].clone(),
                vector: case["vector"].clone(),
                dynamic_fields: case["dynamic_fields"]
                    .as_array()
                    .expect("case.dynamic_fields is an array")
                    .iter()
                    .map(|v| {
                        v.as_str()
                            .expect("dynamic field name is a string")
                            .to_string()
                    })
                    .collect(),
            })
            .collect()
    }

    fn find<'a>(cases: &'a [Case], id: &str) -> &'a Case {
        cases
            .iter()
            .find(|c| c.id == id)
            .unwrap_or_else(|| panic!("corpus is missing case {id:?}"))
    }

    /// Check one `auth_request`-shaped corpus case: rebuild the frame from
    /// its own field values via [`auth_request`] and require an exact match,
    /// plus presence of every dynamic field. `resume` is passed through when
    /// the case carries one.
    fn check_auth_request_case(cases: &[Case], id: &str) {
        let case = find(cases, id);
        let field = |key: &str| {
            case.frame[key]
                .as_str()
                .unwrap_or_else(|| panic!("{id}.frame.{key} is a string"))
        };
        let resume = case.frame.get("resume").and_then(Value::as_str);
        assert_eq!(
            auth_request(
                field("cookie"),
                field("client"),
                resume,
                field("beamtalk_version"),
                field("protocol_version"),
            ),
            case.frame,
            "corpus mismatch for {id:?}",
        );
        for dynamic in ["cookie", "client", "beamtalk_version", "protocol_version"] {
            assert!(
                case.dynamic_fields.contains(&dynamic.to_string()),
                "{id:?} must list {dynamic:?} as dynamic"
            );
        }
    }

    /// Conformance: this module's frame recognition/construction must
    /// agree with the shared corpus the Erlang side (`beamtalk_ws_handler`'s
    /// production code) is pinned to as well — see the module doc comment.
    #[test]
    fn matches_shared_wire_corpus() {
        let corpus = load_corpus();

        let auth_required = find(&corpus, "auth_required");
        assert!(
            is_auth_required(&auth_required.frame),
            "corpus mismatch for {:?}",
            auth_required.id
        );
        assert!(!is_auth_required(&serde_json::json!({"op": "not-it"})));

        check_auth_request_case(&corpus, "auth_request");
        check_auth_request_case(&corpus, "auth_request_with_resume");

        let auth_ok = find(&corpus, "auth_ok");
        assert_eq!(
            parse_auth_ack(&auth_ok.frame),
            Some(AuthAck::Ok),
            "corpus mismatch for {:?}",
            auth_ok.id
        );

        let auth_error = find(&corpus, "auth_error");
        let expected_message = auth_error.frame["message"]
            .as_str()
            .expect("auth_error.frame.message is a string")
            .to_string();
        assert_eq!(
            parse_auth_ack(&auth_error.frame),
            Some(AuthAck::Error {
                message: Some(expected_message)
            }),
            "corpus mismatch for {:?}",
            auth_error.id
        );

        let session_started = find(&corpus, "session_started");
        assert!(
            is_session_started(&session_started.frame),
            "corpus mismatch for {:?}",
            session_started.id
        );
        assert_eq!(
            session_id(&session_started.frame),
            session_started.frame["session"].as_str().map(String::from),
            "corpus mismatch for {:?}",
            session_started.id
        );
        assert!(
            session_started
                .dynamic_fields
                .contains(&"session".to_string())
        );
    }

    /// BT-5188: the identify frame and the identity proof agree with the
    /// shared corpus, including the proof vector the Erlang side checks.
    #[test]
    fn identity_frames_match_shared_wire_corpus() {
        let corpus = load_corpus();
        let identify = find(&corpus, "identify_request");
        let challenge = identify.frame["challenge"].as_str().expect("challenge");
        assert_eq!(identify_request(challenge), identify.frame);
        assert!(identify.dynamic_fields.contains(&"challenge".to_string()));
        let reply = find(&corpus, "identity_reply");
        let nonce = reply.vector["nonce"].as_str().expect("vector.nonce");
        let vector_challenge = reply.vector["challenge"]
            .as_str()
            .expect("vector.challenge");
        assert_eq!(
            Some(identity_proof(nonce, vector_challenge).as_str()),
            reply.frame["proof"].as_str()
        );
        assert!(verify_identity(&reply.frame, nonce, vector_challenge));
        assert!(!verify_identity(
            &reply.frame,
            "other-nonce",
            vector_challenge
        ));
        assert!(!verify_identity(
            &reply.frame,
            nonce,
            "other-challenge-0000"
        ));
    }

    /// BT-5188: with an identity check, the cookie goes out only after a
    /// valid proof.
    #[test]
    fn identity_check_sends_the_cookie_only_after_a_valid_proof() {
        let mut hs = AuthHandshake::new("cookie-1", "mcp", None)
            .with_identity_check("nonce-1", "challenge-0123456789");
        let Ok(AuthStep::Send(first)) = hs.on_value(&serde_json::json!({"op": OP_AUTH_REQUIRED}))
        else {
            panic!("identify expected");
        };
        assert!(
            !first.contains("cookie-1"),
            "the first frame carries no cookie"
        );
        assert_eq!(
            serde_json::from_str::<Value>(&first).unwrap(),
            identify_request("challenge-0123456789")
        );
        let proof = serde_json::json!({
            "type": TYPE_IDENTITY,
            "proof": identity_proof("nonce-1", "challenge-0123456789"),
        });
        let Ok(AuthStep::Send(auth)) = hs.on_value(&proof) else {
            panic!("auth expected after a valid proof");
        };
        assert!(auth.contains("cookie-1"));
    }

    /// BT-5188: a wrong proof (another process on a reused port) fails the
    /// handshake without sending the cookie.
    #[test]
    fn identity_check_refuses_a_wrong_proof() {
        let refuse = |reply: Value| {
            let mut hs = AuthHandshake::new("cookie-1", "mcp", None)
                .with_identity_check("nonce-1", "challenge-0123456789");
            let _ = hs.on_value(&serde_json::json!({"op": OP_AUTH_REQUIRED}));
            hs.on_value(&reply).expect_err("must refuse")
        };
        let err = refuse(serde_json::json!({
            "type": TYPE_IDENTITY,
            "proof": identity_proof("other", "challenge-0123456789"),
        }));
        assert!(err.contains("cookie was not sent"), "{err}");
        assert!(
            err.contains("reused"),
            "a wrong proof suggests a reused port: {err}"
        );
        // An older node rejects `identify` itself: a version hint instead.
        let err =
            refuse(serde_json::json!({"type": TYPE_AUTH_ERROR, "message": "Invalid auth message"}));
        assert!(err.contains("cookie was not sent"), "{err}");
        assert!(err.contains("different beamtalk version"), "{err}");
    }

    /// Drive an [`AuthHandshake`] with `frames`, returning what it asked to send.
    fn drive(frames: &[Value]) -> (Vec<Value>, Result<Option<String>, String>) {
        let mut handshake = AuthHandshake::new("cookie-1", "test", Some("sess-9"));
        let mut sent = Vec::new();
        for frame in frames {
            match handshake.on_value(frame) {
                Ok(AuthStep::Send(text)) => sent.push(serde_json::from_str(&text).unwrap()),
                Ok(AuthStep::Continue) => {}
                Ok(AuthStep::Done(session)) => return (sent, Ok(session)),
                Err(e) => return (sent, Err(e)),
            }
        }
        (sent, Err("ran out of frames".to_string()))
    }

    #[test]
    fn auth_handshake_with_join_sends_join_and_no_resume() {
        let mut handshake = AuthHandshake::new("cookie-1", "repl", Some("sess-9")).with_join();
        let Ok(AuthStep::Send(text)) = handshake.on_value(&serde_json::json!({
            "op": OP_AUTH_REQUIRED
        })) else {
            panic!("expected the auth frame");
        };
        let auth: Value = serde_json::from_str(&text).unwrap();
        assert_eq!(auth["join"], "sess-9");
        assert!(auth.get("resume").is_none(), "{auth}");
    }

    #[test]
    fn auth_handshake_request_jobs_is_opt_in() {
        let (sent, _) = drive(&[serde_json::json!({"op": OP_AUTH_REQUIRED})]);
        assert!(sent[0].get("request_jobs").is_none(), "{}", sent[0]);

        let mut handshake = AuthHandshake::new("cookie-1", "repl", None).with_request_jobs();
        let Ok(AuthStep::Send(text)) = handshake.on_value(&serde_json::json!({
            "op": OP_AUTH_REQUIRED
        })) else {
            panic!("expected the auth frame");
        };
        let auth: Value = serde_json::from_str(&text).unwrap();
        assert_eq!(auth["request_jobs"], true);
    }

    /// Feed `auth-required`, `auth_ok` (with `ack_extra` merged in) to a handshake.
    fn granted_after_auth_ok(mut handshake: AuthHandshake, ack_extra: &Value) -> bool {
        handshake
            .on_value(&serde_json::json!({"op": OP_AUTH_REQUIRED}))
            .expect("auth frame");
        let mut ack = serde_json::json!({"type": TYPE_AUTH_OK});
        if let (Some(ack), Some(extra)) = (ack.as_object_mut(), ack_extra.as_object()) {
            ack.extend(extra.clone());
        }
        handshake.on_value(&ack).expect("auth_ok");
        handshake.request_jobs_granted()
    }

    /// ADR 0169 Decision 3: the classes a client asks for reach the `auth`
    /// frame, and a client that asks for none sends no `access` at all.
    #[test]
    fn auth_frame_carries_the_access_asked_for() {
        let auth = |mut h: AuthHandshake| {
            let Ok(AuthStep::Send(text)) = h.on_frame(r#"{"op":"auth-required"}"#) else {
                panic!("expected the auth frame");
            };
            serde_json::from_str::<Value>(&text).unwrap()
        };
        let plain = AuthHandshake::new("c", "mcp", None);
        assert!(auth(plain).get("access").is_none());
        let narrow = AuthHandshake::new("c", "mcp", None)
            .with_access(&["read".to_string(), "change".to_string()]);
        assert_eq!(
            auth(narrow)["access"],
            serde_json::json!(["read", "change"])
        );
    }

    /// BT-7277: only a client that asks for it has its eval end with it.
    #[test]
    fn auth_frame_asks_for_the_interrupt_on_disconnect() {
        let auth = |mut h: AuthHandshake| {
            let Ok(AuthStep::Send(text)) = h.on_frame(r#"{"op":"auth-required"}"#) else {
                panic!("expected the auth frame");
            };
            serde_json::from_str::<Value>(&text).unwrap()
        };
        let plain = AuthHandshake::new("c", "mcp", None);
        assert!(auth(plain).get("interrupt_on_disconnect").is_none());
        let ending = AuthHandshake::new("c", "mcp", None).with_interrupt_on_disconnect();
        assert_eq!(auth(ending)["interrupt_on_disconnect"], true);
    }

    /// BT-7372: the key of the IDE that hosts the agent, and only when there is one.
    #[test]
    fn auth_frame_carries_the_key_of_the_questions() {
        let auth = |mut h: AuthHandshake| {
            let Ok(AuthStep::Send(text)) = h.on_frame(r#"{"op":"auth-required"}"#) else {
                panic!("expected the auth frame");
            };
            serde_json::from_str::<Value>(&text).unwrap()
        };
        let plain = AuthHandshake::new("c", "mcp", None);
        assert!(auth(plain).get("turns").is_none());
        let hosted = AuthHandshake::new("c", "mcp", None).with_turns("k1");
        assert_eq!(auth(hosted)["turns"], "k1");
    }

    #[test]
    fn request_jobs_granted_only_when_asked_and_echoed() {
        let opted = || AuthHandshake::new("c", "mcp", None).with_request_jobs();
        assert!(granted_after_auth_ok(
            opted(),
            &serde_json::json!({"request_jobs": true})
        ));
        // A node that predates the field sends no echo.
        assert!(!granted_after_auth_ok(opted(), &serde_json::json!({})));
        assert!(!granted_after_auth_ok(
            opted(),
            &serde_json::json!({"request_jobs": false})
        ));
        // Never granted to a client that did not ask.
        assert!(!granted_after_auth_ok(
            AuthHandshake::new("c", "mcp", None),
            &serde_json::json!({"request_jobs": true})
        ));
    }

    #[test]
    fn auth_handshake_without_join_never_sends_join() {
        let (sent, _) = drive(&[serde_json::json!({"op": OP_AUTH_REQUIRED})]);
        assert_eq!(sent[0]["resume"], "sess-9");
        assert!(sent[0].get("join").is_none(), "{}", sent[0]);
    }

    #[test]
    fn auth_handshake_reports_a_refused_join() {
        let mut handshake = AuthHandshake::new("cookie-1", "repl", Some("sess-9")).with_join();
        handshake
            .on_value(&serde_json::json!({"op": OP_AUTH_REQUIRED}))
            .unwrap();
        let err = handshake
            .on_value(&serde_json::json!({
                "type": TYPE_AUTH_ERROR,
                "message": "Session not found: 'sess-9'. Run `beamtalk workspace status` to list session ids.",
                "kind": "session_not_found",
                "session": "sess-9"
            }))
            .unwrap_err();
        assert!(err.contains("sess-9"), "{err}");
        assert!(err.contains("workspace status"), "{err}");
    }

    #[test]
    fn auth_handshake_runs_the_four_message_sequence() {
        let (sent, result) = drive(&[
            serde_json::json!({"op": OP_AUTH_REQUIRED}),
            serde_json::json!({"type": TYPE_AUTH_OK}),
            serde_json::json!({"op": OP_SESSION_STARTED, "session": "s-1"}),
        ]);
        assert_eq!(result, Ok(Some("s-1".to_string())));
        assert_eq!(
            sent.len(),
            1,
            "exactly one frame (the auth request) is sent"
        );
        assert_eq!(sent[0]["type"], TYPE_AUTH);
        assert_eq!(sent[0]["cookie"], "cookie-1");
        assert_eq!(sent[0]["client"], "test");
        assert_eq!(sent[0]["resume"], "sess-9");
    }

    #[test]
    fn auth_handshake_rejects_each_unexpected_frame() {
        let (_, result) = drive(&[serde_json::json!({"op": "nope"})]);
        assert!(
            result
                .unwrap_err()
                .starts_with("unexpected pre-auth message")
        );

        let (_, result) = drive(&[
            serde_json::json!({"op": OP_AUTH_REQUIRED}),
            serde_json::json!({"type": "weird"}),
        ]);
        assert!(result.unwrap_err().starts_with("unexpected auth response"));

        let (_, result) = drive(&[
            serde_json::json!({"op": OP_AUTH_REQUIRED}),
            serde_json::json!({"type": TYPE_AUTH_OK}),
            serde_json::json!({"op": "nope"}),
        ]);
        assert!(
            result
                .unwrap_err()
                .starts_with("unexpected post-auth message")
        );
    }

    #[test]
    fn auth_handshake_reports_the_servers_auth_error() {
        let (_, result) = drive(&[
            serde_json::json!({"op": OP_AUTH_REQUIRED}),
            serde_json::json!({"type": TYPE_AUTH_ERROR, "message": "invalid cookie"}),
        ]);
        assert_eq!(
            result.unwrap_err(),
            "workspace authentication failed: invalid cookie"
        );
        let (_, result) = drive(&[
            serde_json::json!({"op": OP_AUTH_REQUIRED}),
            serde_json::json!({"type": TYPE_AUTH_ERROR}),
        ]);
        assert_eq!(
            result.unwrap_err(),
            "workspace authentication failed: authentication failed"
        );
    }

    #[test]
    fn auth_handshake_reports_an_undecodable_frame() {
        let mut handshake = AuthHandshake::new("c", "test", None);
        let err = handshake.on_frame("not json").unwrap_err();
        assert!(err.starts_with("failed to parse auth-required"), "{err}");
    }

    #[test]
    fn perform_auth_sequence_drives_the_machine_over_closures() {
        struct Io {
            replies: std::collections::VecDeque<String>,
            sent: Vec<String>,
        }
        let mut io = Io {
            replies: [
                serde_json::json!({"op": OP_AUTH_REQUIRED}),
                serde_json::json!({"type": TYPE_AUTH_OK}),
                serde_json::json!({"op": OP_SESSION_STARTED, "session": "s-2"}),
            ]
            .iter()
            .map(Value::to_string)
            .collect(),
            sent: Vec::new(),
        };
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .expect("runtime");
        let session = runtime.block_on(perform_auth_sequence(
            &mut io,
            "c",
            "test",
            None,
            async |io: &mut Io, text: String| {
                io.sent.push(text);
                Ok(())
            },
            async |io: &mut Io| io.replies.pop_front().ok_or_else(|| "ended".to_string()),
        ));
        assert_eq!(session, Ok(Some("s-2".to_string())));
        assert_eq!(io.sent.len(), 1);
    }

    /// BT-5731: [`nonce_for_dialled_port`] against the fixture the
    /// TypeScript client is pinned to.
    #[test]
    fn nonce_for_dialled_port_matches_the_shared_conformance_fixture() {
        let raw = std::fs::read_to_string(
            beamtalk_workspace::cargo_workspace_root!()
                .join("tests/conformance/expected_nonce_conformance.json"),
        )
        .unwrap();
        let fixture: Value = serde_json::from_str(&raw).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let name = case["name"].as_str().unwrap();
            // Parsed by the one port-file parser, as `expected_nonce` reads it.
            let tmp = tempfile::TempDir::new().unwrap();
            let dir = tmp.path().join("ws");
            std::fs::create_dir_all(&dir).unwrap();
            if let Some(content) = case["port_file"].as_str() {
                std::fs::write(dir.join("port"), content).unwrap();
            }
            let parsed = beamtalk_workspace::read_port_file_under(tmp.path(), "ws").unwrap();
            let port = u16::try_from(case["dialled_port"].as_u64().unwrap()).unwrap();
            let got = nonce_for_dialled_port("ws", parsed, port);
            match (case["nonce"].as_str(), case["error_contains"].as_str()) {
                (Some(nonce), None) => assert_eq!(got.as_deref(), Ok(nonce), "{name}"),
                (None, Some(fragment)) => {
                    let err = got.expect_err(name);
                    assert!(err.contains(fragment), "{name}: {err}");
                }
                _ => panic!("{name}: a case names a nonce or an error"),
            }
        }
    }

    /// BT-7095: every way a version mismatch is reported gains the unsaved
    /// edits of the workspace that owns the cookie; no other error does.
    #[test]
    fn a_version_mismatch_names_the_unsaved_edits() {
        let root = tempfile::tempdir().unwrap();
        for id in ["shop", "other"] {
            let changes = root.path().join(id).join("changes");
            std::fs::create_dir_all(&changes).unwrap();
            std::fs::write(root.path().join(id).join("cookie"), format!("c-{id}")).unwrap();
            let line = format!(
                r#"{{"epoch":1,"intent":"durable","flushed":false,"class":"{id}","selector":"total"}}"#
            );
            std::fs::write(changes.join("changes.jsonl"), line).unwrap();
        }
        let add = |e: &str| with_unsaved_edits(e.to_string(), root.path(), "c-shop", 1);
        // The words of a 0.9.0 node.
        let node = format!(
            "{AUTH_REJECTED_PREFIX}: Version mismatch: client is beamtalk 0.10.0 protocol 3, \
             this workspace node is beamtalk 0.9.0 protocol 3."
        );
        for error in [
            node,
            verify_server_versions(None, "0.10.0", "3").unwrap_err(),
            verify_server_versions(Some(&serde_json::json!({})), "0.10.0", "3").unwrap_err(),
        ] {
            let said = add(&error);
            assert!(said.starts_with(&error), "{said}");
            assert!(
                said.contains("1 change isn't in your files yet:\n  shop >> total"),
                "{said}"
            );
        }
        let refused = format!("{AUTH_REJECTED_PREFIX}: invalid cookie");
        assert_eq!(add(&refused), refused);
        assert_eq!(version_mismatch(&refused), None);
    }

    #[test]
    fn a_version_mismatch_is_told_without_its_advice() {
        let facts = "Version mismatch: client is beamtalk 0.10.0 protocol 3, this workspace node \
                     is beamtalk 0.9.0 protocol 3.";
        let node = format!(
            "{AUTH_REJECTED_PREFIX}: {facts} Stop this node with `beamtalk workspace stop a`, \
             then install the same beamtalk release for both and restart the workspace."
        );
        assert_eq!(version_mismatch(&node), Some(facts));
        let old = verify_server_versions(None, "0.10.0", "3").unwrap_err();
        let told = version_mismatch(&old).unwrap();
        assert!(told.ends_with("Client is beamtalk 0.10.0."), "{told}");
    }
}
