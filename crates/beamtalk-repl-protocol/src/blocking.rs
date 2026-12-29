// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The connection core for a synchronous client (BT-6057).
//!
//! **DDD Context:** REPL — Protocol Transport
//!
//! [`Blocking`] runs the async [`Connection`] on a private one-thread runtime
//! and gives the calling thread blocking calls, so the CLI shares the
//! connect-and-handshake, id matching and retry rule of [`crate::call`] with
//! the async clients instead of carrying its own.
//!
//! **Pushes are drained on read.** The socket task never prints. Every frame
//! that is not a reply (`out` chunks, transcript and other pushes) goes into a
//! queue, and the calling thread hands each one, in arrival order, to the
//! callback of the call it is blocked in, so output appears while the call
//! waits and in the same order as the replies. Frames that arrive while no
//! call is running wait in the queue for the next one.

use std::future::Future;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use futures_util::SinkExt;
use tokio::net::TcpStream;
use tokio::sync::mpsc;
use tokio_tungstenite::MaybeTlsStream;
use tokio_tungstenite::tungstenite::Message;

use crate::call::{CallError, CallTimeouts, Link, Retry, SingleConnection, call_raw};
use crate::connection::{Connection, RawReply, StartOptions, Submitted, Ws, decode_reply};
use crate::handshake::{self, AuthHandshake};
use crate::{ReplResponse, RequestBuilder, frame_limit, ws_client};

/// Bound on the TCP connect.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(5);

/// How long a timed-out request is given to answer its `interrupted` reply.
const ABANDON_GRACE: Duration = Duration::from_secs(2);

/// Where the node's port-file nonce for the dialled workspace comes from: the
/// client's rule, asked before each cookie is sent. `Ok(None)` when no local
/// workspace owns the cookie.
pub type IdentityCheck = Arc<dyn Fn() -> Result<Option<String>, String> + Send + Sync>;

/// What it takes to open an authenticated connection.
#[derive(Clone)]
#[allow(missing_debug_implementations, reason = "holds a closure")]
pub struct ConnectSpec {
    /// Workspace host.
    pub host: String,
    /// Workspace port.
    pub port: u16,
    /// The workspace cookie.
    pub cookie: String,
    /// Surface tag sent in the `auth` frame (`repl`, `shutdown`).
    pub client: &'static str,
    /// Check the node's `describe` versions after auth: its protocol must be
    /// this client's.
    pub verify_versions: bool,
    /// The `resume` id is a strict `join` of a live session.
    pub join: bool,
    /// Deadline for the upgrade, auth and `describe` exchange.
    pub handshake_timeout: Duration,
    /// The workspace identity check, run after the upgrade.
    pub identity: IdentityCheck,
}

/// A connection that has authenticated and passed the version check.
struct Established {
    conn: Arc<Connection>,
    session: Option<String>,
    /// The node's Beamtalk version, if it was asked.
    workspace_version: Option<String>,
}

fn read_text_error(e: ws_client::ReadError) -> String {
    match e {
        ws_client::ReadError::Closed => "WebSocket connection closed by server".to_string(),
        ws_client::ReadError::TooLarge => frame_limit::request_too_large_message(None),
        ws_client::ReadError::Ended => "WebSocket stream ended".to_string(),
        ws_client::ReadError::Failed(e) => format!("WebSocket read error: {e}"),
    }
}

/// Open a connection to `spec`'s workspace and authenticate it. `resume`
/// names a session to resume (or join).
async fn establish(
    spec: &ConnectSpec,
    resume: Option<&str>,
    frames: &mpsc::UnboundedSender<serde_json::Value>,
    prompts: &Arc<AtomicBool>,
) -> Result<Established, String> {
    let addr = format!("{}:{}", spec.host, spec.port);
    let tcp = match tokio::time::timeout(CONNECT_TIMEOUT, TcpStream::connect(&addr)).await {
        Ok(Ok(tcp)) => tcp,
        Ok(Err(e)) => return Err(format!("Failed to connect to workspace at {addr}: {e}")),
        Err(_) => {
            return Err(format!(
                "Failed to connect to workspace at {addr}: connection timed out"
            ));
        }
    };
    let deadline = spec.handshake_timeout;
    let secs = deadline.as_secs_f64();
    let mut ws: Ws = match tokio::time::timeout(
        deadline,
        tokio_tungstenite::client_async(format!("ws://{addr}/ws"), MaybeTlsStream::Plain(tcp)),
    )
    .await
    {
        Ok(Ok((ws, _response))) => ws,
        Ok(Err(e)) => return Err(format!("WebSocket handshake failed: {e}")),
        Err(_) => {
            return Err(format!(
                "Timed out after {secs}s waiting for the workspace at {addr} to answer the \
                 WebSocket upgrade"
            ));
        }
    };

    let session = match tokio::time::timeout(deadline, authenticate(&mut ws, spec, resume)).await {
        Ok(session) => session?,
        Err(_) => {
            return Err(format!(
                "Timed out after {secs}s waiting for the workspace at {addr} to finish \
                 authenticating: WebSocket read timed out"
            ));
        }
    };
    // A node that predates `join` ignores the field and starts a fresh
    // session: refuse that rather than leave the user in a session that
    // shares nothing with the one they named.
    if spec.join && resume != session.as_deref() {
        // Close the fresh session that node made, so it is not left
        // resumable until the idle bound.
        let close = serde_json::to_string(&RequestBuilder::close()).unwrap_or_default();
        let _ = ws.send(Message::Text(close.into())).await;
        let _ = tokio::time::timeout(Duration::from_secs(1), ws_client::read_text(&mut ws)).await;
        return Err(format!(
            "The workspace did not join session '{}': it may be running an older beamtalk. \
             Restart it with `beamtalk workspace stop`.",
            resume.unwrap_or_default()
        ));
    }

    let sink = {
        let frames = frames.clone();
        Arc::new(move |frame| {
            let _ = frames.send(frame);
        })
    };
    let conn = Connection::start_with(
        ws,
        StartOptions {
            request_jobs: false,
            sink,
            prompts_to_sink: Arc::clone(prompts),
            untagged_replies: true,
            strict_ids: false,
        },
    );
    // A node predating the server's version gate ignores the `auth` fields, so
    // verify its `describe` versions before issuing any work (BT-4327). Pushes
    // that arrive first stay in the queue.
    let workspace_version = if spec.verify_versions {
        match verify_versions(&conn, deadline).await {
            Ok(version) => Some(version),
            Err(e) => {
                conn.close().await;
                return Err(e);
            }
        }
    } else {
        None
    };
    Ok(Established {
        conn,
        session,
        workspace_version,
    })
}

async fn authenticate(
    ws: &mut Ws,
    spec: &ConnectSpec,
    resume: Option<&str>,
) -> Result<Option<String>, String> {
    let mut auth = AuthHandshake::new(&spec.cookie, spec.client, resume);
    if spec.join {
        auth = auth.with_join();
    }
    // BT-5731: the node must prove it is the workspace this cookie belongs to
    // before the cookie is sent: a dead workspace's reused port must not get
    // it.
    if let Some(nonce) = (spec.identity)()? {
        auth = auth.with_identity_check(&nonce, &handshake::fresh_challenge());
    }
    handshake::drive_handshake(
        ws,
        &mut auth,
        async |ws: &mut Ws, text: String| {
            ws.send(Message::Text(text.into()))
                .await
                .map_err(|e| format!("WebSocket send error: {e}"))
        },
        async |ws: &mut Ws| ws_client::read_text(ws).await.map_err(read_text_error),
    )
    .await
}

async fn verify_versions(conn: &Arc<Connection>, deadline: Duration) -> Result<String, String> {
    let timeouts = CallTimeouts {
        write: deadline,
        reply: deadline,
        abandon_grace: ABANDON_GRACE,
    };
    // Never retried: a reconnect would run this handshake again.
    let raw = call_raw(
        &SingleConnection(Arc::clone(conn)),
        &RequestBuilder::describe(),
        timeouts,
        Retry::Never,
    )
    .await
    .map_err(|e| e.to_string())?;
    let response: ReplResponse = decode_reply(&raw)?;
    handshake::verify_server_versions(
        response.versions.as_ref(),
        handshake::beamtalk_version(),
        handshake::PROTOCOL_VERSION,
    )
}

/// State shared between the blocking calls and the reconnect they trigger.
struct Shared {
    conn: Mutex<Arc<Connection>>,
    session: Mutex<Option<String>>,
    workspace_version: Mutex<Option<String>>,
    spec: ConnectSpec,
    /// The port reconnects dial (it starts as `spec.port`).
    port: std::sync::atomic::AtomicU16,
    frames: mpsc::UnboundedSender<serde_json::Value>,
    prompts: Arc<AtomicBool>,
    /// How many times, `delay` apart, a reconnect is tried.
    policy: Mutex<(u32, Duration)>,
    /// Held while the connection is replaced.
    replacing: tokio::sync::Mutex<()>,
    /// Frames queued while no call was waiting.
    pending_frames: Mutex<Option<mpsc::UnboundedReceiver<serde_json::Value>>>,
}

impl Shared {
    fn conn(&self) -> Arc<Connection> {
        Arc::clone(
            &self
                .conn
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner),
        )
    }

    fn session(&self) -> Option<String> {
        self.session
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Replace the connection, resuming the session. Returns whether the
    /// session was resumed.
    async fn replace(&self) -> Result<bool, String> {
        let requested = self.session();
        let fresh = establish(
            &self.spec_for_reconnect(),
            requested.as_deref(),
            &self.frames,
            &self.prompts,
        )
        .await?;
        let resumed = requested.is_some() && requested == fresh.session;
        let old = {
            let mut slot = self
                .conn
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            std::mem::replace(&mut *slot, fresh.conn)
        };
        *self
            .session
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = fresh.session;
        *self
            .workspace_version
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = fresh.workspace_version;
        old.close().await;
        Ok(resumed)
    }

    /// A reconnect re-verifies, never `join`s (the session is already ours)
    /// and keeps the surface.
    fn spec_for_reconnect(&self) -> ConnectSpec {
        ConnectSpec {
            join: false,
            port: self.port.load(Ordering::Relaxed),
            ..self.spec.clone()
        }
    }
}

impl Link for Shared {
    async fn begin(
        &self,
        _op: &str,
    ) -> (Option<tokio::sync::OwnedMutexGuard<()>>, Arc<Connection>) {
        // One request at a time by construction: the blocking calls take `&mut`.
        (None, self.conn())
    }

    async fn reconnect_after(&self, failed: &Arc<Connection>) -> Result<bool, String> {
        let _replacing = self.replacing.lock().await;
        if !Arc::ptr_eq(&self.conn(), failed) {
            return Ok(true);
        }
        let (attempts, delay) = *self
            .policy
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let mut attempt = 1;
        loop {
            match self.replace().await {
                Err(_) if attempt < attempts => {
                    attempt += 1;
                    tokio::time::sleep(delay).await;
                }
                other => return other,
            }
        }
    }
}

/// `request`, given an `id` if the builder did not (replies are matched by it).
fn with_id(request: &serde_json::Value) -> serde_json::Value {
    let mut request = request.clone();
    if request.get("id").is_none_or(serde_json::Value::is_null) {
        request["id"] = serde_json::Value::String(crate::next_msg_id());
    }
    request
}

/// One turn of [`Blocking::drive`]: a queued frame, or the call finished.
enum Step<R> {
    Frame(serde_json::Value),
    Done(R),
}

/// A blocking REPL connection. See the module docs for how pushes are
/// delivered.
#[allow(missing_debug_implementations, reason = "owns a runtime")]
pub struct Blocking {
    rt: tokio::runtime::Runtime,
    shared: Arc<Shared>,
    timeouts: Mutex<CallTimeouts>,
}

impl Blocking {
    /// Connect and authenticate.
    ///
    /// # Errors
    /// The failure, worded for the user.
    pub fn connect(spec: ConnectSpec, resume: Option<&str>) -> Result<Self, String> {
        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(1)
            .enable_all()
            .build()
            .map_err(|e| format!("Failed to start the connection runtime: {e}"))?;
        let (frames, queue) = mpsc::unbounded_channel();
        let prompts = Arc::new(AtomicBool::new(false));
        let first = rt.block_on(establish(&spec, resume, &frames, &prompts))?;
        let shared = Arc::new(Shared {
            conn: Mutex::new(first.conn),
            session: Mutex::new(first.session),
            workspace_version: Mutex::new(first.workspace_version),
            port: std::sync::atomic::AtomicU16::new(spec.port),
            spec,
            frames,
            prompts,
            policy: Mutex::new((1, Duration::ZERO)),
            replacing: tokio::sync::Mutex::new(()),
            pending_frames: Mutex::new(Some(queue)),
        });
        Ok(Self {
            rt,
            shared,
            timeouts: Mutex::new(CallTimeouts {
                write: Duration::from_secs(30),
                reply: Duration::MAX,
                abandon_grace: ABANDON_GRACE,
            }),
        })
    }

    /// The session id the server assigned.
    #[must_use]
    pub fn session_id(&self) -> Option<String> {
        self.shared.session()
    }

    /// The Beamtalk version of the workspace this is connected to (it can be
    /// another one after a reconnect). `None` if it was not asked.
    #[must_use]
    pub fn workspace_version(&self) -> Option<String> {
        self.shared
            .workspace_version
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Let a reconnect after a transport failure make up to `attempts` tries,
    /// `delay` apart.
    pub fn set_reconnect_policy(&self, attempts: u32, delay: Duration) {
        *self
            .shared
            .policy
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = (attempts.max(1), delay);
    }

    /// Bound how long a call waits for its reply (`None`: no bound).
    pub fn set_reply_timeout(&self, timeout: Option<Duration>) {
        self.timeouts().reply = timeout.unwrap_or(Duration::MAX);
    }

    /// Point later reconnects at `port`: the workspace came back on another
    /// one.
    pub fn set_port(&self, port: u16) {
        self.shared.port.store(port, Ordering::Relaxed);
    }

    fn timeouts(&self) -> std::sync::MutexGuard<'_, CallTimeouts> {
        self.timeouts
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Replace the connection now, resuming the session. `true` when the
    /// previous session was resumed.
    ///
    /// # Errors
    /// Why the connection could not be replaced.
    pub fn reconnect(&self) -> Result<bool, String> {
        let failed = self.shared.conn();
        self.rt.block_on(self.shared.reconnect_after(&failed))
    }

    /// Run `fut` on the runtime, handing each queued non-reply frame to
    /// `on_frame` as it arrives, in order; frames that arrived before `fut`
    /// finished are handed over before this returns.
    pub fn drive<R>(
        &self,
        fut: impl Future<Output = R>,
        on_frame: &mut dyn FnMut(serde_json::Value),
    ) -> R {
        let taken = self
            .shared
            .pending_frames
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        // `&self` calls are one at a time (the CLI is one thread); a nested
        // one has no queue to read and just runs.
        let Some(mut queue) = taken else {
            return self.rt.block_on(fut);
        };
        // `on_frame` runs here, between `block_on`s, never inside one: it may
        // itself call back into this client (answering a prompt is a `write`),
        // and a runtime cannot be entered from within itself.
        let mut fut = std::pin::pin!(fut);
        let result = loop {
            let step = self.rt.block_on(async {
                tokio::select! {
                    biased;
                    Some(frame) = queue.recv() => Step::Frame(frame),
                    result = &mut fut => Step::Done(result),
                }
            });
            match step {
                Step::Frame(frame) => on_frame(frame),
                Step::Done(result) => break result,
            }
        };
        while let Ok(frame) = queue.try_recv() {
            on_frame(frame);
        }
        *self
            .shared
            .pending_frames
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(queue);
        result
    }

    /// Send `request` and return its reply frame, retrying per `retry`.
    ///
    /// # Errors
    /// A [`CallError`].
    pub fn call(
        &self,
        request: &serde_json::Value,
        retry: Retry,
        on_frame: &mut dyn FnMut(serde_json::Value),
    ) -> Result<serde_json::Value, CallError> {
        let request = &with_id(request);
        self.drive(
            call_raw(&*self.shared, request, *self.timeouts(), retry),
            on_frame,
        )
    }

    /// Write `request` and return the handle for its reply, for a request
    /// that streams (see [`Self::wait_tick`]).
    ///
    /// # Errors
    /// The send failure.
    pub fn submit(&self, request: &serde_json::Value) -> Result<Submitted, String> {
        let request = &with_id(request);
        let conn = self.shared.conn();
        let write = self.timeouts().write;
        self.rt
            .block_on(async { tokio::time::timeout(write, conn.submit(request)).await })
            .map_err(|_| "REPL write timed out".to_string())?
            .map_err(|f| f.message().to_string())
    }

    /// Wait up to `tick` for `submitted`'s reply: `Some` when it arrived,
    /// `None` when the tick elapsed first.
    pub fn wait_tick(
        &self,
        submitted: &mut Submitted,
        tick: Duration,
        on_frame: &mut dyn FnMut(serde_json::Value),
    ) -> Option<RawReply> {
        self.drive(
            async { tokio::time::timeout(tick, submitted.wait_raw()).await.ok() },
            on_frame,
        )
    }

    /// Write `request` without waiting for a reply of its own (the answer to
    /// a prompt).
    ///
    /// # Errors
    /// The send failure.
    pub fn write(&self, request: &serde_json::Value) -> Result<(), String> {
        let conn = self.shared.conn();
        self.rt
            .block_on(conn.write(request))
            .map_err(|f| f.message().to_string())
    }

    /// While `true`, `need-input` frames go to the frame callback instead of
    /// ending the request that is waiting for input.
    pub fn set_prompts_to_frames(&self, on: bool) {
        self.shared.prompts.store(on, Ordering::Relaxed);
    }
}

#[cfg(test)]
mod tests {
    //! The blocking client against a fake workspace served from its own
    //! runtime, so the calls under test really block this thread.

    use serde_json::{Value, json};
    use tokio_tungstenite::tungstenite::Message;

    use super::*;
    use crate::test_support::{HandshakeMode, Responder, spawn_sequence, text};

    fn spec(port: u16) -> ConnectSpec {
        ConnectSpec {
            host: "127.0.0.1".to_string(),
            port,
            cookie: "cookie".to_string(),
            client: "test",
            verify_versions: false,
            join: false,
            handshake_timeout: Duration::from_secs(5),
            identity: Arc::new(|| Ok(None)),
        }
    }

    fn reply(req: &Value, value: &str) -> Message {
        text(&json!({"id": req["id"], "status": ["done"], "value": value}))
    }

    fn serve(
        connections: Vec<Responder>,
    ) -> (
        tokio::runtime::Runtime,
        u16,
        Vec<crate::test_support::FakeWsServer>,
    ) {
        let rt = tokio::runtime::Runtime::new().expect("runtime");
        let server = rt.block_on(spawn_sequence(
            "sess-1",
            connections
                .into_iter()
                .map(|r| (HandshakeMode::Ok, r))
                .collect(),
        ));
        let port = server.port;
        (rt, port, vec![server])
    }

    #[test]
    fn frames_before_the_reply_reach_the_callback_in_order() {
        let (_rt, port, _server) = serve(vec![Box::new(|req| {
            vec![
                text(&json!({"push": "transcript", "text": "hello"})),
                text(&json!({"id": req["id"], "out": "chunk"})),
                reply(req, "done"),
            ]
        })]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        assert_eq!(client.session_id().as_deref(), Some("sess-1"));
        let mut frames = Vec::new();
        let frame = client
            .call(&RequestBuilder::describe(), Retry::ByAccess, &mut |f| {
                frames.push(f);
            })
            .expect("reply");
        assert_eq!(frame["value"], "done");
        assert_eq!(frames.len(), 2, "{frames:?}");
        assert_eq!(frames[0]["push"], "transcript");
        assert_eq!(frames[1]["out"], "chunk");
    }

    fn prompting() -> Responder {
        Box::new(|req| {
            vec![
                text(&json!({"id": req["id"], "status": ["need-input"], "prompt": "name? "})),
                reply(req, "done"),
            ]
        })
    }

    #[test]
    fn a_prompt_ends_the_request_for_a_client_that_cannot_answer() {
        let (_rt, port, _server) = serve(vec![prompting()]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        let frame = client
            .call(&RequestBuilder::eval("x"), Retry::Never, &mut |_| {})
            .expect("reply");
        assert_eq!(frame["status"], json!(["need-input"]));
    }

    #[test]
    fn a_prompt_goes_to_the_callback_while_prompts_are_on() {
        let (_rt, port, _server) = serve(vec![prompting()]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        client.set_prompts_to_frames(true);
        let mut submitted = client.submit(&RequestBuilder::eval("y")).expect("submit");
        let mut prompts = Vec::new();
        let reply = loop {
            if let Some(r) =
                client.wait_tick(&mut submitted, Duration::from_millis(100), &mut |f| {
                    prompts.push(f);
                })
            {
                break r.expect("reply");
            }
        };
        assert_eq!(prompts.len(), 1);
        assert_eq!(prompts[0]["prompt"], "name? ");
        assert_eq!(reply["value"], "done");
    }

    #[test]
    fn a_prompt_can_be_answered_from_the_callback() {
        // The answer is a `write`, which enters the runtime: it must not run
        // inside the `block_on` that delivers the prompt.
        let (rt, port, server) = serve(vec![Box::new(|req| {
            if req["op"] == "stdin" {
                vec![reply(req, "answered")]
            } else {
                vec![text(
                    &json!({"id": req["id"], "status": ["need-input"], "prompt": "name? "}),
                )]
            }
        })]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        client.set_prompts_to_frames(true);
        let mut submitted = client.submit(&RequestBuilder::eval("y")).expect("submit");
        let reply = loop {
            let answered = client.wait_tick(&mut submitted, Duration::from_millis(100), &mut |f| {
                let id = f["id"].as_str().expect("prompt id").to_string();
                client
                    .write(&RequestBuilder::stdin(&id, "Ada\n"))
                    .expect("answer");
            });
            if let Some(r) = answered {
                break r.expect("reply");
            }
        };
        assert_eq!(reply["value"], "answered");
        let stdins = rt
            .block_on(server[0].seen.lock())
            .iter()
            .filter(|v| v["op"] == "stdin")
            .count();
        assert_eq!(stdins, 1);
    }

    #[test]
    fn a_read_only_op_is_resent_after_a_drop_and_a_mutating_one_is_not() {
        let drop_then_answer = |first: bool| -> Responder {
            Box::new(move |req| {
                if first {
                    vec![Message::Close(None)]
                } else {
                    vec![reply(req, "ok")]
                }
            })
        };
        let (rt, port, server) = serve(vec![drop_then_answer(true), drop_then_answer(false)]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        let frame = client
            .call(&RequestBuilder::describe(), Retry::ByAccess, &mut |_| {})
            .expect("a read is resent on the fresh connection");
        assert_eq!(frame["value"], "ok");
        let ops = |i: usize| {
            rt.block_on(server[0].seen_per_connection[i].lock())
                .iter()
                .filter_map(|v| v["op"].as_str().map(str::to_string))
                .collect::<Vec<_>>()
        };
        assert!(ops(0).contains(&"describe".to_string()));
        assert!(ops(1).contains(&"describe".to_string()));
    }

    #[test]
    fn a_mutating_op_reports_an_unknown_outcome_and_is_not_resent() {
        let (rt, port, server) = serve(vec![
            Box::new(|_| vec![Message::Close(None)]),
            Box::new(|req| vec![reply(req, "ok")]),
        ]);
        let client = Blocking::connect(spec(port), None).expect("connect");
        let err = client
            .call(
                &RequestBuilder::eval("x := 1"),
                Retry::ByAccess,
                &mut |_| {},
            )
            .expect_err("not resent");
        assert!(matches!(err, CallError::ConnectionLost { .. }), "{err:?}");
        let evals = rt
            .block_on(server[0].seen.lock())
            .iter()
            .filter(|v| v["op"] == "eval")
            .count();
        assert_eq!(evals, 1, "the node saw it exactly once");
    }
}
