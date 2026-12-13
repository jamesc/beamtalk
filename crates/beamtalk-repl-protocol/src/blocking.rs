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

use crate::call::{CallError, CallTimeouts, Link, Retry, call_raw};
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
    /// Check the node's `describe` versions after auth (the version lock).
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
}

/// The one-connection [`Link`] used before a connection is shared.
struct Fixed(Arc<Connection>);

impl Link for Fixed {
    async fn begin(
        &self,
        _op: &str,
    ) -> (Option<tokio::sync::OwnedMutexGuard<()>>, Arc<Connection>) {
        (None, Arc::clone(&self.0))
    }

    async fn reconnect_after(&self, _failed: &Arc<Connection>) -> Result<bool, String> {
        Err("not reconnecting".to_string())
    }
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
        },
    );
    // Client side of the version lock (BT-4327): a node predating the server
    // gate ignores the new `auth` fields, so verify its `describe` versions
    // before issuing any work. Pushes that arrive first stay in the queue.
    if spec.verify_versions
        && let Err(e) = verify_versions(&conn, deadline).await
    {
        conn.close().await;
        return Err(e);
    }
    Ok(Established { conn, session })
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

async fn verify_versions(conn: &Arc<Connection>, deadline: Duration) -> Result<(), String> {
    let timeouts = CallTimeouts {
        write: deadline,
        reply: deadline,
        abandon_grace: ABANDON_GRACE,
    };
    // Never retried: a reconnect would run this handshake again.
    let raw = call_raw(
        &Fixed(Arc::clone(conn)),
        &RequestBuilder::describe(),
        timeouts,
        Retry::Never,
    )
    .await
    .map_err(|e| e.to_string())?;
    let response: ReplResponse = decode_reply(raw)?;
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
    spec: ConnectSpec,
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
        old.close().await;
        Ok(resumed)
    }

    /// A reconnect re-verifies, never `join`s (the session is already ours)
    /// and keeps the surface.
    fn spec_for_reconnect(&self) -> ConnectSpec {
        ConnectSpec {
            join: false,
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

/// A blocking REPL connection. See the module docs for how pushes are
/// delivered.
#[allow(missing_debug_implementations, reason = "owns a runtime")]
pub struct Blocking {
    rt: tokio::runtime::Runtime,
    shared: Arc<Shared>,
    timeouts: CallTimeouts,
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
            timeouts: CallTimeouts {
                write: Duration::from_secs(30),
                reply: Duration::MAX,
                abandon_grace: ABANDON_GRACE,
            },
        })
    }

    /// The session id the server assigned.
    #[must_use]
    pub fn session_id(&self) -> Option<String> {
        self.shared.session()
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
    pub fn set_reply_timeout(&mut self, timeout: Option<Duration>) {
        self.timeouts.reply = timeout.unwrap_or(Duration::MAX);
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
        let mut queue = self
            .shared
            .pending_frames
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take()
            .expect("one call at a time");
        let result = self.rt.block_on(async {
            let mut fut = std::pin::pin!(fut);
            loop {
                tokio::select! {
                    biased;
                    Some(frame) = queue.recv() => on_frame(frame),
                    result = &mut fut => break result,
                }
            }
        });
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
        self.drive(
            call_raw(&*self.shared, request, self.timeouts, retry),
            on_frame,
        )
    }

    /// Write `request` and return the handle for its reply, for a request
    /// that streams (see [`Self::wait_tick`]).
    ///
    /// # Errors
    /// The send failure.
    pub fn submit(&self, request: &serde_json::Value) -> Result<Submitted, String> {
        let conn = self.shared.conn();
        self.rt
            .block_on(tokio::time::timeout(
                self.timeouts.write,
                conn.submit(request),
            ))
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
