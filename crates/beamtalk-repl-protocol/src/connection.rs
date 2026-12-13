// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The async REPL connection core shared by the Rust clients (BT-6057):
//! a WebSocket that matches replies to requests by `id` (ADR 0157 W1/W9).
//!
//! **DDD Context:** REPL — Protocol Transport
//!
//! One task owns the socket. Callers hand it a request and get back a handle
//! that resolves with the reply carrying the same `id`; frames for other
//! requests, in whatever order they arrive, go to their own callers, and
//! frames that are not replies (`out` chunks, pushes) go to the [`PushSink`]
//! the connection was started with. Nothing
//! here assumes one request in flight, which is what lets the client opt in
//! to `request_jobs` and send `interrupt {target}` on the socket that is
//! running the request.
//!
//! A connection that did **not** opt in (a workspace that predates the
//! capability, or one that refused it) is served one request at a time. The
//! caller serialises its requests, so there is exactly one pending request and
//! the first reply frame with a `status` belongs to it, as before ids were
//! matched; [`Connection::request_jobs`] says which kind this is.

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

use crate::{ReplResponse, RequestBuilder, frame_limit, ws_client};
use futures_util::SinkExt;
use tokio::sync::{mpsc, oneshot};
use tokio_tungstenite::tungstenite::{
    Error as WsError, Message, error::ProtocolError as WsProtocolError,
};

/// The socket type the REPL client dials.
pub type Ws =
    tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>>;

/// Bound on writing one frame (or a ping) to the socket: a half-open TCP
/// connection must not wedge the task, and with it every other request.
const WRITE_TIMEOUT: Duration = Duration::from_secs(30);

/// Bound on the keepalive ping.
const PING_TIMEOUT: Duration = Duration::from_secs(5);

/// Bound on the close handshake before the socket is dropped regardless.
const CLOSE_TIMEOUT: Duration = Duration::from_secs(1);

/// Why a request could not be written.
#[derive(Debug)]
pub enum SendFailure {
    /// The socket was already closed, so the server cannot have seen the
    /// request: safe to reconnect and send it again.
    Closed(String),
    /// A write error or timeout: part of the request may have gone out.
    Other(String),
}

impl SendFailure {
    #[must_use]
    pub fn message(&self) -> &str {
        match self {
            Self::Closed(m) | Self::Other(m) => m,
        }
    }
}

/// What a request resolves to: the decoded reply, or why there is none.
pub type Reply = Result<ReplResponse, String>;

/// A reply as the frame the server sent, for a client that reads fields
/// [`ReplResponse`] does not model.
pub type RawReply = Result<serde_json::Value, String>;

/// Decode a reply frame, with the message every client reports for one that
/// does not decode.
///
/// # Errors
/// `Failed to deserialize response: …` when `frame` is not a [`ReplResponse`].
pub fn decode_reply(frame: &serde_json::Value) -> Reply {
    serde_json::from_value(frame.clone())
        .map_err(|e| format!("Failed to deserialize response: {e}\nRaw: {frame}"))
}

/// Receives every frame that is not a reply (no `status`): streaming `out`
/// chunks and server pushes (transcript, announcements), in arrival order,
/// from the connection's socket task. It must not block.
pub type PushSink = Arc<dyn Fn(serde_json::Value) + Send + Sync>;

/// How a [`Connection`] starts.
#[allow(missing_debug_implementations, reason = "holds a closure")]
pub struct StartOptions {
    /// Whether the server echoed the `request_jobs` opt-in.
    pub request_jobs: bool,
    /// Where non-reply frames go.
    pub sink: PushSink,
    /// While `true`, a `need-input` status frame is a prompt for the sink, not
    /// the request's final reply: the request is still running and waits for
    /// an answer (`stdin`, see [`Connection::write`]). A client that cannot
    /// answer leaves it `false`, and the prompt ends the request as its reply.
    pub prompts_to_sink: Arc<std::sync::atomic::AtomicBool>,
    /// On a connection that did not opt in to `request_jobs`, take a frame
    /// with no `status` that is not an `out` chunk or a push as the reply of
    /// the one request in flight, as clients did before replies were matched
    /// by `id`. Only the blocking client sets it.
    pub untagged_replies: bool,
    /// Deliver a reply only to the request whose `id` it carries, even
    /// without `request_jobs`: a reply for an unknown id, or an unparseable
    /// frame, is dropped rather than given to the one request in flight. A
    /// client that pipelines requests on one socket (the language server)
    /// sets it, and giving up on one request then leaves the socket open: a
    /// late reply is dropped by id instead of being taken for the next
    /// request's.
    pub strict_ids: bool,
}

/// A sink that drops every push, for a client that renders none.
#[must_use]
pub fn discard_pushes() -> PushSink {
    Arc::new(|_| {})
}

enum Command {
    Request {
        key: String,
        text: String,
        sent: oneshot::Sender<Result<(), SendFailure>>,
        reply: oneshot::Sender<RawReply>,
    },
    /// Write a frame that has no reply of its own (the answer to a prompt).
    Write {
        text: String,
        sent: oneshot::Sender<Result<(), SendFailure>>,
    },
    /// The caller stopped waiting: drop the pending entry so a late reply is
    /// discarded instead of delivered to nobody.
    Forget(String),
    Ping(oneshot::Sender<Result<(), String>>),
    Close(oneshot::Sender<()>),
}

/// Ops the server answers in the socket process, never as a job
/// (`beamtalk_ws_handler:job_op/1`). They are not cancelled by `interrupt`.
fn is_uncancellable(op: &str) -> bool {
    matches!(op, "interrupt" | "cancel-tests" | "close")
}

/// The map key for a request or reply `id`: a string, or a number as text
/// (the server matches both).
fn id_key(id: Option<&serde_json::Value>) -> Option<String> {
    match id? {
        serde_json::Value::String(s) => Some(s.clone()),
        serde_json::Value::Number(n) => Some(n.to_string()),
        _ => None,
    }
}

/// A live, authenticated REPL socket.
///
/// Cheap to share: callers hold an `Arc<Connection>`. Dropping the last handle
/// closes the socket.
#[derive(Debug)]
pub struct Connection {
    commands: mpsc::UnboundedSender<Command>,
    request_jobs: bool,
    strict_ids: bool,
    /// Request id -> op, for every request that has been written and not yet
    /// answered or given up on. Read by [`Self::in_flight`].
    in_flight: Arc<std::sync::Mutex<HashMap<String, String>>>,
}

impl Connection {
    /// Take over an authenticated socket. `request_jobs` is whether the server
    /// echoed the opt-in; without it no reply is trusted unless it is the only
    /// request in flight.
    pub fn start(ws: Ws, request_jobs: bool, sink: PushSink) -> Arc<Self> {
        Self::start_with(
            ws,
            StartOptions {
                request_jobs,
                sink,
                prompts_to_sink: Arc::default(),
                untagged_replies: false,
                strict_ids: false,
            },
        )
    }

    /// [`Self::start`] with every option.
    pub fn start_with(ws: Ws, options: StartOptions) -> Arc<Self> {
        let (request_jobs, strict_ids) = (options.request_jobs, options.strict_ids);
        let (commands, inbox) = mpsc::unbounded_channel();
        tokio::spawn(run(ws, inbox, options));
        Arc::new(Self {
            commands,
            request_jobs,
            strict_ids,
            in_flight: Arc::default(),
        })
    }

    /// True when the server runs this connection's requests as jobs: replies
    /// may arrive in any order and `interrupt` is answered at once.
    pub fn request_jobs(&self) -> bool {
        self.request_jobs
    }

    /// Whether giving up on a request leaves the socket usable: replies are
    /// matched by `id` alone (jobs, or `strict_ids`), so a late reply for the
    /// abandoned request is dropped. Otherwise the socket must be closed.
    #[must_use]
    pub fn keeps_socket_when_abandoned(&self) -> bool {
        self.request_jobs || self.strict_ids
    }

    /// Whether the socket task has ended: the connection was closed or lost.
    #[must_use]
    pub fn is_closed(&self) -> bool {
        self.commands.is_closed()
    }

    /// `(id, op)` of every request written and not yet answered.
    pub fn in_flight(&self) -> Vec<(String, String)> {
        self.in_flight
            .lock()
            .map(|m| m.iter().map(|(k, v)| (k.clone(), v.clone())).collect())
            .unwrap_or_default()
    }

    /// Write `request` and return the handle that resolves with its reply.
    ///
    /// The request must carry an `id` (every `RequestBuilder` request does).
    ///
    /// # Errors
    /// [`SendFailure::Closed`] when the socket was closed before the write,
    /// [`SendFailure::Other`] when the write failed, timed out, or the request
    /// has no usable `id`.
    pub async fn submit(
        self: &Arc<Self>,
        request: &serde_json::Value,
    ) -> Result<Submitted, SendFailure> {
        let key = id_key(request.get("id"))
            .ok_or_else(|| SendFailure::Other("request has no usable `id`".to_string()))?;
        let op = request
            .get("op")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_default()
            .to_string();
        let text = serde_json::to_string(request)
            .map_err(|e| SendFailure::Other(format!("Failed to serialize: {e}")))?;
        let (sent_tx, sent_rx) = oneshot::channel();
        let (reply_tx, reply_rx) = oneshot::channel();
        let closed = || SendFailure::Closed("REPL WebSocket connection closed".to_string());
        self.commands
            .send(Command::Request {
                key: key.clone(),
                text,
                sent: sent_tx,
                reply: reply_tx,
            })
            .map_err(|_| closed())?;
        // The task dropping `sent` unanswered means it ended before writing.
        sent_rx.await.map_err(|_| closed())??;
        if let Ok(mut map) = self.in_flight.lock() {
            map.insert(key.clone(), op.clone());
        }
        Ok(Submitted {
            conn: Arc::clone(self),
            key,
            cancellable: !is_uncancellable(&op),
            reply: Some(reply_rx),
            finished: false,
            cancelled: false,
        })
    }

    /// Write `request` without waiting for, or expecting, a reply of its own:
    /// the answer (`stdin`) to a `need-input` prompt on a request that is
    /// still pending, which carries that request's `id`.
    ///
    /// # Errors
    /// [`SendFailure`] as for [`Self::submit`].
    pub async fn write(&self, request: &serde_json::Value) -> Result<(), SendFailure> {
        let text = serde_json::to_string(request)
            .map_err(|e| SendFailure::Other(format!("Failed to serialize: {e}")))?;
        let (sent_tx, sent_rx) = oneshot::channel();
        let closed = || SendFailure::Closed("REPL WebSocket connection closed".to_string());
        self.commands
            .send(Command::Write {
                text,
                sent: sent_tx,
            })
            .map_err(|_| closed())?;
        sent_rx.await.map_err(|_| closed())?
    }

    /// Send a ping.
    ///
    /// # Errors
    /// When the socket is gone or did not take it.
    pub async fn ping(&self) -> Result<(), String> {
        let (tx, rx) = oneshot::channel();
        self.commands
            .send(Command::Ping(tx))
            .map_err(|_| "connection closed".to_string())?;
        rx.await.map_err(|_| "connection closed".to_string())?
    }

    /// Close the socket and wait for the task to finish (bounded by the close
    /// handshake timeout). Pending requests fail.
    pub async fn close(&self) {
        let (tx, rx) = oneshot::channel();
        if self.commands.send(Command::Close(tx)).is_ok() {
            let _ = rx.await;
        }
    }

    /// Queue a close without waiting (for `Drop`).
    fn close_detached(&self) {
        let (tx, _rx) = oneshot::channel();
        let _ = self.commands.send(Command::Close(tx));
    }

    /// Queue `interrupt {target}` for `key` without waiting for its reply:
    /// the server's answer is discarded. Only meaningful on a connection that
    /// opted in, where `interrupt` is answered at once.
    fn interrupt_detached(&self, key: &str) {
        let request = RequestBuilder::interrupt_target(key);
        let Some(interrupt_key) = id_key(request.get("id")) else {
            return;
        };
        let Ok(text) = serde_json::to_string(&request) else {
            return;
        };
        let (sent, _sent_rx) = oneshot::channel();
        let (reply, _reply_rx) = oneshot::channel();
        let _ = self.commands.send(Command::Request {
            key: interrupt_key,
            text,
            sent,
            reply,
        });
    }
}

/// A request that has been written and is waiting for its reply.
///
/// Dropping it before the reply arrived means the caller gave up (a timeout,
/// or the tool call was cancelled). On a connection that opted in, the server
/// is told to stop the work with `interrupt {target}`; on one that did not,
/// the socket is closed, because the next reply on it could not be told apart
/// from this request's late one.
#[derive(Debug)]
pub struct Submitted {
    conn: Arc<Connection>,
    key: String,
    cancellable: bool,
    reply: Option<oneshot::Receiver<RawReply>>,
    /// The reply (or the connection's failure) was delivered.
    finished: bool,
    /// The server was already told to stop this request ([`Self::cancel`]).
    cancelled: bool,
}

impl Submitted {
    /// Wait for the reply. Cancel-safe: dropping the future is the same as
    /// dropping the handle.
    ///
    /// # Errors
    /// The reason there is no reply: the connection ended, the reply did not
    /// decode, or it was already taken.
    pub async fn wait(&mut self) -> Reply {
        self.wait_raw().await.and_then(|frame| decode_reply(&frame))
    }

    /// [`Self::wait`] for the reply frame itself, undecoded.
    ///
    /// # Errors
    /// The connection ended, or the reply was already taken.
    pub async fn wait_raw(&mut self) -> RawReply {
        let Some(rx) = self.reply.as_mut() else {
            return Err("reply already taken".to_string());
        };
        let result = rx
            .await
            .unwrap_or_else(|_| Err("REPL WebSocket connection closed".to_string()));
        self.reply = None;
        self.finish();
        result
    }

    /// Stop the request on the server now, as dropping the handle would, but
    /// keep the handle so the caller can wait briefly for the `interrupted`
    /// reply. Idempotent.
    pub fn cancel(&mut self) {
        if self.finished || self.cancelled {
            return;
        }
        self.cancelled = true;
        if !self.cancellable {
            return;
        }
        if self.conn.request_jobs {
            self.conn.interrupt_detached(&self.key);
        } else if !self.conn.strict_ids {
            self.conn.close_detached();
        }
    }

    fn finish(&mut self) {
        self.finished = true;
        if let Ok(mut map) = self.conn.in_flight.lock() {
            map.remove(&self.key);
        }
    }

    fn forget(&self) {
        if let Ok(mut map) = self.conn.in_flight.lock() {
            map.remove(&self.key);
        }
        let _ = self.conn.commands.send(Command::Forget(self.key.clone()));
    }
}

impl Drop for Submitted {
    fn drop(&mut self) {
        if !self.finished {
            self.cancel();
            self.forget();
        }
    }
}

/// The socket task: write what callers submit, route what the server sends.
#[allow(
    clippy::too_many_lines,
    reason = "one select loop over the socket and the commands it serves"
)]
async fn run(mut ws: Ws, mut inbox: mpsc::UnboundedReceiver<Command>, options: StartOptions) {
    let StartOptions {
        request_jobs,
        sink,
        prompts_to_sink,
        untagged_replies,
        strict_ids,
    } = options;
    // Without `request_jobs`, no reply is guessed unless it is the only
    // request in flight; `strict_ids` turns the guess off too.
    let match_by_id_only = request_jobs || strict_ids;
    let mut pending: HashMap<String, oneshot::Sender<RawReply>> = HashMap::new();
    let ended: String = loop {
        tokio::select! {
            command = inbox.recv() => {
                let Some(command) = command else {
                    close_socket(&mut ws).await;
                    break "REPL connection dropped".to_string();
                };
                match command {
                    Command::Request { key, text, sent, reply } => {
                        if pending.contains_key(&key) {
                            let _ = sent.send(Err(SendFailure::Other(format!(
                                "request id {key} is already in flight"
                            ))));
                            continue;
                        }
                        match tokio::time::timeout(
                            WRITE_TIMEOUT,
                            ws.send(Message::Text(text.into())),
                        )
                        .await
                        {
                            Ok(Ok(())) => {
                                pending.insert(key, reply);
                                let _ = sent.send(Ok(()));
                            }
                            Ok(Err(e)) => {
                                let closed = matches!(
                                    e,
                                    WsError::ConnectionClosed
                                        | WsError::AlreadyClosed
                                        | WsError::Protocol(WsProtocolError::SendAfterClosing)
                                );
                                tracing::warn!("REPL send failed ({e}); closing socket");
                                let failure = if closed {
                                    SendFailure::Closed(format!("Failed to send: {e}"))
                                } else {
                                    SendFailure::Other(format!("Failed to send: {e}"))
                                };
                                let _ = sent.send(Err(failure));
                                close_socket(&mut ws).await;
                                break format!("Failed to send: {e}");
                            }
                            Err(_) => {
                                tracing::warn!("REPL send timed out; closing socket");
                                let timeout = format!(
                                    "REPL I/O timed out after {}s — the REPL may be unresponsive",
                                    WRITE_TIMEOUT.as_secs()
                                );
                                let _ = sent.send(Err(SendFailure::Other(timeout.clone())));
                                close_socket(&mut ws).await;
                                break timeout;
                            }
                        }
                    }
                    Command::Write { text, sent } => {
                        match tokio::time::timeout(
                            WRITE_TIMEOUT,
                            ws.send(Message::Text(text.into())),
                        )
                        .await
                        {
                            Ok(Ok(())) => {
                                let _ = sent.send(Ok(()));
                            }
                            Ok(Err(e)) => {
                                let _ = sent.send(Err(SendFailure::Other(format!(
                                    "Failed to send: {e}"
                                ))));
                                close_socket(&mut ws).await;
                                break format!("Failed to send: {e}");
                            }
                            Err(_) => {
                                let _ = sent.send(Err(SendFailure::Other(
                                    "REPL write timed out".to_string(),
                                )));
                                close_socket(&mut ws).await;
                                break "REPL write timed out".to_string();
                            }
                        }
                    }
                    Command::Forget(key) => {
                        pending.remove(&key);
                    }
                    Command::Ping(done) => {
                        let result = match tokio::time::timeout(
                            PING_TIMEOUT,
                            ws.send(Message::Ping(Vec::new().into())),
                        )
                        .await
                        {
                            Ok(Ok(())) => Ok(()),
                            Ok(Err(e)) => Err(format!("ping failed: {e}")),
                            Err(_) => Err("ping timed out".to_string()),
                        };
                        let failed = result.is_err();
                        let _ = done.send(result);
                        if failed {
                            close_socket(&mut ws).await;
                            break "REPL keepalive ping failed".to_string();
                        }
                    }
                    Command::Close(done) => {
                        close_socket(&mut ws).await;
                        let _ = done.send(());
                        break "REPL connection closed".to_string();
                    }
                }
            }
            frame = ws_client::read_text(&mut ws) => match frame {
                Ok(text) => route(
                    &mut pending,
                    match_by_id_only,
                    (&sink, &prompts_to_sink, untagged_replies),
                    &text,
                ),
                Err(e) => break read_error_message(e),
            },
        }
    };
    for (_, reply) in pending.drain() {
        let _ = reply.send(Err(ended.clone()));
    }
    // Late `Request`s are answered by the closed channel, not left hanging.
    inbox.close();
}

async fn close_socket(ws: &mut Ws) {
    let _ = tokio::time::timeout(CLOSE_TIMEOUT, ws.close(None)).await;
}

fn read_error_message(e: ws_client::ReadError) -> String {
    match e {
        ws_client::ReadError::Closed => "REPL WebSocket connection closed (the server may have \
             restarted or the connection timed out)"
            .to_string(),
        ws_client::ReadError::TooLarge => frame_limit::request_too_large_message(None),
        ws_client::ReadError::Ended => "WebSocket stream ended".to_string(),
        ws_client::ReadError::Failed(e) => format!("WebSocket read error: {e}"),
    }
}

/// Whether a reply frame is the server asking for input (`need-input`) rather
/// than finishing the request.
fn is_prompt(frame: &serde_json::Value) -> bool {
    frame
        .get("status")
        .and_then(serde_json::Value::as_array)
        .is_some_and(|s| s.iter().any(|v| v.as_str() == Some("need-input")))
}

/// Deliver one text frame to the request it answers.
fn route(
    pending: &mut HashMap<String, oneshot::Sender<RawReply>>,
    match_by_id_only: bool,
    (sink, prompts_to_sink, untagged_replies): (&PushSink, &std::sync::atomic::AtomicBool, bool),
    text: &str,
) {
    let parsed: serde_json::Value = match serde_json::from_str(text) {
        Ok(v) => v,
        Err(e) => {
            // With one request in flight the garbage is that request's reply.
            if !match_by_id_only
                && pending.len() == 1
                && let Some(key) = pending.keys().next().cloned()
                && let Some(reply) = pending.remove(&key)
            {
                let _ = reply.send(Err(format!("Failed to parse response: {e}\nRaw: {text}")));
            } else {
                tracing::warn!("dropping unparseable REPL frame: {e}");
            }
            return;
        }
    };
    // Replies carry a `status`; `out` chunks and pushes do not: those go to
    // the sink, never to a waiting request.
    let untagged_reply = untagged_replies
        && !match_by_id_only
        && pending.len() == 1
        && parsed.get("out").is_none()
        && parsed.get("push").is_none()
        && parsed.get("type").and_then(serde_json::Value::as_str) != Some("push");
    if parsed.get("status").is_none() && !untagged_reply {
        sink(parsed);
        return;
    }
    if prompts_to_sink.load(std::sync::atomic::Ordering::Relaxed) && is_prompt(&parsed) {
        sink(parsed);
        return;
    }
    let by_id = id_key(parsed.get("id")).filter(|k| pending.contains_key(k));
    let key = by_id.or_else(|| {
        // Not opted in: exactly one request is in flight, so the reply is its,
        // whatever `id` it echoes (or omits).
        (!match_by_id_only && pending.len() == 1)
            .then(|| pending.keys().next().cloned())
            .flatten()
    });
    let Some(reply) = key.and_then(|k| pending.remove(&k)) else {
        tracing::debug!("dropping a reply no request is waiting for: {text}");
        return;
    };
    let _ = reply.send(Ok(parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pending_for(
        keys: &[&str],
    ) -> (
        HashMap<String, oneshot::Sender<RawReply>>,
        Vec<oneshot::Receiver<RawReply>>,
    ) {
        let mut map = HashMap::new();
        let mut rxs = Vec::new();
        for k in keys {
            let (tx, rx) = oneshot::channel();
            map.insert((*k).to_string(), tx);
            rxs.push(rx);
        }
        (map, rxs)
    }

    #[test]
    fn route_matches_a_reply_to_its_request_whatever_the_order() {
        let (mut pending, mut rxs) = pending_for(&["a", "b"]);
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"id":"b","status":["done"],"value":"B"}"#,
        );
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"id":"a","status":["done"],"value":"A"}"#,
        );
        let b = decode_reply(&rxs.pop().unwrap().try_recv().unwrap().unwrap()).unwrap();
        let a = decode_reply(&rxs.pop().unwrap().try_recv().unwrap().unwrap()).unwrap();
        assert_eq!(a.value_string(), "A");
        assert_eq!(b.value_string(), "B");
        assert!(pending.is_empty());
    }

    #[test]
    fn route_ignores_streaming_frames_and_pushes() {
        let (mut pending, mut rxs) = pending_for(&["a"]);
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"id":"a","out":"chunk"}"#,
        );
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"push":"actors","id":"a"}"#,
        );
        assert!(rxs[0].try_recv().is_err(), "no reply yet");
        assert_eq!(pending.len(), 1);
    }

    #[test]
    fn route_does_not_guess_when_jobs_are_on() {
        // A reply with an unknown or missing id is never given to the one
        // request that happens to be waiting.
        let (mut pending, mut rxs) = pending_for(&["a"]);
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"id":"zzz","status":["done"]}"#,
        );
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"status":["done"]}"#,
        );
        assert!(rxs[0].try_recv().is_err());
        assert_eq!(pending.len(), 1);
    }

    #[test]
    fn route_gives_the_only_request_any_reply_when_jobs_are_off() {
        let (mut pending, mut rxs) = pending_for(&["a"]);
        route(
            &mut pending,
            false,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"status":["done"],"value":"1"}"#,
        );
        let reply = decode_reply(&rxs.pop().unwrap().try_recv().unwrap().unwrap()).unwrap();
        assert_eq!(reply.value_string(), "1");
    }

    #[test]
    fn route_reports_an_undecodable_reply_to_its_request() {
        let (mut pending, mut rxs) = pending_for(&["a"]);
        route(
            &mut pending,
            true,
            (
                &discard_pushes(),
                &std::sync::atomic::AtomicBool::new(false),
                false,
            ),
            r#"{"id":"a","status":"not-a-list"}"#,
        );
        let err = decode_reply(&rxs.pop().unwrap().try_recv().unwrap().unwrap()).unwrap_err();
        assert!(err.starts_with("Failed to deserialize"), "{err}");
    }

    #[test]
    fn id_key_accepts_strings_and_numbers_only() {
        use serde_json::json;
        assert_eq!(id_key(Some(&json!("msg-1"))).as_deref(), Some("msg-1"));
        assert_eq!(id_key(Some(&json!(7))).as_deref(), Some("7"));
        assert_eq!(id_key(Some(&json!(null))), None);
        assert_eq!(id_key(None), None);
    }
}
