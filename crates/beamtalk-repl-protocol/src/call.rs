// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! One request, one retry rule, for every async REPL client (BT-6057).
//!
//! **DDD Context:** REPL — Protocol Transport
//!
//! [`call`] sends a request on a [`Connection`], waits for the reply with the
//! same `id`, and decides in one place whether a failure may be retried. The
//! decision comes from the op's `access` class ([`is_resend_safe`]), never
//! from the caller:
//!
//! * a **read-only** op that fails on the transport (write error, dropped
//!   connection, timeout) is resent once on a fresh connection;
//! * any other op is sent **at most once**. If it was certainly never written
//!   (the socket was already closed) it is sent on the fresh connection; if it
//!   may have reached the server, the caller gets
//!   [`CallError::ConnectionLost`] — "connection lost, outcome unknown" — and
//!   the op is not resent.
//!
//! Replies that do not parse, and a request over the frame limit, are never
//! retried: reconnecting would fail the same way.
//!
//! What stays with the client is the [`Link`]: how it picks its live
//! connection, serialises requests the server cannot overlap, and replaces a
//! dead connection (port rediscovery, cookie, session resume).
//!
//! Cancellation: dropping the future returned by [`call`] drops the request's
//! [`Submitted`] handle, which tells the server to stop it (`interrupt
//! {target}`) on a connection that opted in to `request_jobs`, or closes the
//! connection otherwise. A call that outlives its timeout is cancelled the
//! same way.

use std::fmt;
use std::future::Future;
use std::sync::Arc;
use std::time::Duration;

use tokio::sync::OwnedMutexGuard;

use crate::connection::{Connection, SendFailure, decode_reply};
use crate::{ReplResponse, frame_limit, is_resend_safe};

/// How a client reaches its live connection and replaces a dead one.
pub trait Link: Sync {
    /// Begin a request for `op`: take whatever gate keeps the server from
    /// seeing overlapping requests it cannot run concurrently, and return the
    /// connection to use. The guard is released before any reconnect.
    fn begin(
        &self,
        op: &str,
    ) -> impl Future<Output = (Option<OwnedMutexGuard<()>>, Arc<Connection>)> + Send;

    /// Replace `failed` with a fresh authenticated connection, unless another
    /// request already did. `Ok(true)` when the previous session was resumed.
    fn reconnect_after(
        &self,
        failed: &Arc<Connection>,
    ) -> impl Future<Output = Result<bool, String>> + Send;
}

/// A [`Link`] over one connection that is never replaced: for a client that
/// does not reconnect (the language server, the handshake's own `describe`).
/// [`Link::reconnect_after`] always fails, so pair it with [`Retry::Never`].
#[derive(Debug, Clone)]
pub struct SingleConnection(pub Arc<Connection>);

impl Link for SingleConnection {
    async fn begin(&self, _op: &str) -> (Option<OwnedMutexGuard<()>>, Arc<Connection>) {
        (None, Arc::clone(&self.0))
    }

    async fn reconnect_after(&self, _failed: &Arc<Connection>) -> Result<bool, String> {
        Err("this connection is not replaced".to_string())
    }
}

/// Per-call time limits.
#[derive(Debug, Clone, Copy)]
pub struct CallTimeouts {
    /// Bound on writing the request: a half-open TCP connection must not
    /// block the call forever.
    pub write: Duration,
    /// Bound on waiting for the reply once the request is written.
    pub reply: Duration,
    /// How long a timed-out mutating request is given to answer its
    /// `interrupted` reply, with the gate still held, so the next request does
    /// not find the session busy.
    pub abandon_grace: Duration,
}

/// Why a [`call`] failed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CallError {
    /// A reply that did not decode, or a request over the frame limit. Never
    /// retried; the text is the client-facing message.
    Fatal(String),
    /// No reply within the reply (or write) timeout.
    Timeout {
        /// The limit that expired, in whole seconds.
        secs: u64,
    },
    /// The connection failed after the request may have reached the server
    /// and the op is not read-only, so it was **not** resent: its outcome is
    /// unknown.
    ConnectionLost {
        /// The request's `op`.
        op: String,
        /// What the transport reported.
        cause: String,
    },
    /// The connection failed and replacing it failed too.
    ReconnectFailed {
        /// The failure that triggered the reconnect, when it is not the plain
        /// "connection lost".
        cause: Option<String>,
        /// Why the reconnect failed.
        reconnect: String,
    },
    /// The request was never written (the socket was already closed, again
    /// after a reconnect, or retrying was off), so it did not run.
    NotSent(String),
    /// The connection was replaced and the resent request failed again.
    ///
    /// Also used for a failure that no policy retries.
    Failed(String),
}

impl fmt::Display for CallError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Fatal(m) | Self::Failed(m) | Self::NotSent(m) => f.write_str(m),
            Self::Timeout { secs } => write!(
                f,
                "REPL I/O timed out after {secs}s — the REPL may be unresponsive"
            ),
            Self::ConnectionLost { op, cause } => write!(
                f,
                "Connection lost while running `{op}` ({cause}). The result is unknown: \
                 the node may or may not have processed it. It was not resent; check \
                 the workspace state before running it again."
            ),
            Self::ReconnectFailed {
                cause: None,
                reconnect,
            } => write!(
                f,
                "REPL connection lost. Attempted reconnect but failed: {reconnect}."
            ),
            Self::ReconnectFailed {
                cause: Some(cause),
                reconnect,
            } => write!(f, "{cause}. Attempted reconnect but failed: {reconnect}."),
        }
    }
}

impl std::error::Error for CallError {}

/// Whether an error from a reply is one no reconnect can fix: the reply did
/// not decode, or the server closed with 1009 over the frame limit (BT-5780).
fn is_never_retried(e: &str) -> bool {
    e.starts_with("Failed to parse")
        || e.starts_with("Failed to deserialize")
        || e == frame_limit::request_too_large_message(None)
}

/// The reason a request that may have been sent is not being resent.
fn lost(op: &str, cause: &str) -> CallError {
    CallError::ConnectionLost {
        op: if op.is_empty() { "request" } else { op }.to_string(),
        cause: cause.to_string(),
    }
}

/// Whether [`call_with`] may replace the connection and send again.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Retry {
    /// The access-class rule in the module docs.
    ByAccess,
    /// Send once on the current connection, whatever the op: a request for
    /// which a reconnect is wrong (the handshake's own `describe`, a `close`).
    Never,
}

/// Send `request` (which must carry an `id`) and return its reply, applying
/// the access-class retry rule described in the module docs.
///
/// # Errors
/// A [`CallError`]; see its variants.
pub async fn call<L: Link>(
    link: &L,
    request: &serde_json::Value,
    timeouts: CallTimeouts,
) -> Result<ReplResponse, CallError> {
    call_with(link, request, timeouts, Retry::ByAccess).await
}

/// [`call`] with an explicit [`Retry`] rule.
///
/// # Errors
/// A [`CallError`]; see its variants.
pub async fn call_with<L: Link>(
    link: &L,
    request: &serde_json::Value,
    timeouts: CallTimeouts,
    retry: Retry,
) -> Result<ReplResponse, CallError> {
    let frame = call_raw(link, request, timeouts, retry).await?;
    decode_reply(&frame).map_err(CallError::Fatal)
}

/// [`call_with`] returning the reply frame as the server sent it, for a
/// client that reads fields [`ReplResponse`] does not model.
///
/// # Errors
/// A [`CallError`]; see its variants.
pub async fn call_raw<L: Link>(
    link: &L,
    request: &serde_json::Value,
    timeouts: CallTimeouts,
    retry: Retry,
) -> Result<serde_json::Value, CallError> {
    let op = request
        .get("op")
        .and_then(serde_json::Value::as_str)
        .unwrap_or_default();
    let may_reconnect = retry == Retry::ByAccess;
    let resend_safe = may_reconnect && is_resend_safe(request);
    let mut reconnected = !may_reconnect;

    loop {
        let (gate, conn) = link.begin(op).await;

        // Write phase.
        let mut submitted = match tokio::time::timeout(timeouts.write, conn.submit(request)).await {
            Ok(Ok(submitted)) => submitted,
            // The socket was already closed: the server cannot have seen the
            // request, so any op may go again on a fresh connection.
            Ok(Err(SendFailure::Closed(e))) if !reconnected => {
                tracing::warn!("send: connection closed ({e}), attempting reconnect");
                drop(gate);
                reconnect(link, &conn, None).await?;
                reconnected = true;
                continue;
            }
            // Closed again after a reconnect (or reconnecting is off): it
            // was still never written, so the outcome is known.
            Ok(Err(SendFailure::Closed(e))) => return Err(CallError::NotSent(e)),
            Ok(Err(failure)) => {
                // Part of the request may have gone out. Close the socket so
                // the next call is forced onto a fresh connection.
                tracing::warn!("send failed ({}); closing socket", failure.message());
                conn.close().await;
                let cause = failure.message().to_string();
                if resend_safe && !reconnected {
                    drop(gate);
                    reconnect(link, &conn, Some(&cause)).await?;
                    reconnected = true;
                    continue;
                }
                return Err(settled(op, resend_safe, &cause));
            }
            Err(_) => {
                tracing::warn!("send timed out; closing socket");
                conn.close().await;
                let timeout = CallError::Timeout {
                    secs: timeouts.write.as_secs(),
                };
                if resend_safe && !reconnected {
                    drop(gate);
                    reconnect(link, &conn, Some(&timeout.to_string())).await?;
                    reconnected = true;
                    continue;
                }
                return Err(if resend_safe {
                    timeout
                } else {
                    lost(op, &timeout.to_string())
                });
            }
        };

        // Receive phase: the request is in flight.
        match tokio::time::timeout(timeouts.reply, submitted.wait_raw()).await {
            Ok(Ok(resp)) => return Ok(resp),
            Ok(Err(e)) if is_never_retried(&e) => return Err(CallError::Fatal(e)),
            Ok(Err(e)) => {
                if !conn.keeps_socket_when_abandoned() {
                    // Quarantine the socket: a late reply for this failed
                    // request must not reach the next call.
                    tracing::warn!("receive failed ({e}); closing socket");
                    conn.close().await;
                }
                if resend_safe && !reconnected {
                    drop(gate);
                    tracing::warn!("read-only request failed, reconnecting to resend once: {e}");
                    reconnect(link, &conn, Some(&e)).await?;
                    reconnected = true;
                    continue;
                }
                return Err(settled(op, resend_safe, &e));
            }
            Err(_) => {
                let timeout = CallError::Timeout {
                    secs: timeouts.reply.as_secs(),
                };
                if resend_safe && !reconnected {
                    // Dropping `submitted` stops the request on the server.
                    drop(submitted);
                    drop(gate);
                    tracing::warn!("{timeout} — attempting reconnect");
                    reconnect(link, &conn, Some(&timeout.to_string())).await?;
                    reconnected = true;
                    continue;
                }
                // Stop the request, keeping the gate until the server has
                // answered (or the grace expires) so the next one finds the
                // session free.
                submitted.cancel();
                let _ = tokio::time::timeout(timeouts.abandon_grace, submitted.wait_raw()).await;
                drop(gate);
                if !conn.keeps_socket_when_abandoned() {
                    conn.close().await;
                }
                return Err(timeout);
            }
        }
    }
}

/// The error for a failure that is not retried (again): the plain failure for
/// a read that was already resent, "outcome unknown" for an op that may have
/// run.
fn settled(op: &str, resend_safe: bool, cause: &str) -> CallError {
    if resend_safe {
        CallError::Failed(format!(
            "REPL connection was restored but the operation failed: {cause}"
        ))
    } else {
        lost(op, cause)
    }
}

/// Replace `failed`, mapping a failure to [`CallError::ReconnectFailed`].
async fn reconnect<L: Link>(
    link: &L,
    failed: &Arc<Connection>,
    cause: Option<&str>,
) -> Result<(), CallError> {
    link.reconnect_after(failed)
        .await
        .map(|_resumed| ())
        .map_err(|reconnect| CallError::ReconnectFailed {
            cause: cause.map(str::to_string),
            reconnect,
        })
}

#[cfg(test)]
mod tests {
    //! The core against a fake workspace: a scripted WebSocket server that
    //! records every frame it is sent, so each test can say what the server
    //! saw as well as what the caller got.

    use std::sync::Mutex;

    use futures_util::{SinkExt, StreamExt};
    use serde_json::{Value, json};
    use tokio::net::TcpListener;
    use tokio_tungstenite::tungstenite::Message;

    use super::*;
    use crate::RequestBuilder;
    use crate::connection::{PushSink, Ws, discard_pushes};
    use crate::ws_client::connect_with_timeout;

    type Server = tokio_tungstenite::WebSocketStream<tokio::net::TcpStream>;

    /// What the fake server was sent, in order, across all its connections.
    #[derive(Default, Clone)]
    struct Seen(Arc<Mutex<Vec<Value>>>);

    impl Seen {
        fn ops(&self) -> Vec<String> {
            self.0
                .lock()
                .unwrap()
                .iter()
                .map(|v| v["op"].as_str().unwrap_or_default().to_string())
                .collect()
        }
        fn count(&self, op: &str) -> usize {
            self.ops().iter().filter(|o| *o == op).count()
        }
    }

    async fn next_request(ws: &mut Server, seen: &Seen) -> Option<Value> {
        loop {
            match ws.next().await? {
                Ok(Message::Text(t)) => {
                    let v: Value = serde_json::from_str(&t).unwrap();
                    seen.0.lock().unwrap().push(v.clone());
                    return Some(v);
                }
                Ok(_) => {}
                Err(_) => return None,
            }
        }
    }

    async fn reply(ws: &mut Server, id: &Value, value: &str) {
        let frame = json!({"id": id, "status": ["done"], "value": value});
        ws.send(Message::Text(frame.to_string().into()))
            .await
            .unwrap();
    }

    /// Run `script(connection_index, ws, seen)` for each connection the fake
    /// server accepts. Returns its address.
    async fn serve<F, Fut>(seen: Seen, script: F) -> String
    where
        F: Fn(usize, Server, Seen) -> Fut + Send + Sync + 'static,
        Fut: Future<Output = ()> + Send + 'static,
    {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("ws://{}/ws", listener.local_addr().unwrap());
        let script = Arc::new(script);
        tokio::spawn(async move {
            let mut index = 0;
            while let Ok((stream, _)) = listener.accept().await {
                let ws = tokio_tungstenite::accept_async(stream).await.unwrap();
                let (script, seen) = (Arc::clone(&script), seen.clone());
                tokio::spawn(async move { script(index, ws, seen).await });
                index += 1;
            }
        });
        url
    }

    /// A client of the fake server: one live connection, replaced on demand.
    struct TestLink {
        url: String,
        jobs: bool,
        sink: PushSink,
        conn: Mutex<Arc<Connection>>,
        gate: Arc<tokio::sync::Mutex<()>>,
        reconnects: Mutex<usize>,
        /// Hand back a fresh connection that is already closed.
        close_fresh: std::sync::atomic::AtomicBool,
    }

    impl TestLink {
        async fn dial(url: &str) -> Ws {
            connect_with_timeout(url, Duration::from_secs(5))
                .await
                .unwrap()
        }

        async fn new(url: String, jobs: bool, sink: PushSink) -> Self {
            let conn = Connection::start(Self::dial(&url).await, jobs, Arc::clone(&sink));
            Self {
                url,
                jobs,
                sink,
                conn: Mutex::new(conn),
                gate: Arc::default(),
                reconnects: Mutex::new(0),
                close_fresh: std::sync::atomic::AtomicBool::default(),
            }
        }

        fn conn(&self) -> Arc<Connection> {
            Arc::clone(&self.conn.lock().unwrap())
        }
    }

    impl Link for TestLink {
        async fn begin(&self, _op: &str) -> (Option<OwnedMutexGuard<()>>, Arc<Connection>) {
            if self.conn().request_jobs() {
                return (None, self.conn());
            }
            let guard = Arc::clone(&self.gate).lock_owned().await;
            (Some(guard), self.conn())
        }

        async fn reconnect_after(&self, failed: &Arc<Connection>) -> Result<bool, String> {
            if !Arc::ptr_eq(&self.conn(), failed) {
                return Ok(true);
            }
            let fresh = Connection::start(
                Self::dial(&self.url).await,
                self.jobs,
                Arc::clone(&self.sink),
            );
            if self.close_fresh.load(std::sync::atomic::Ordering::Relaxed) {
                fresh.close().await;
            }
            *self.conn.lock().unwrap() = fresh;
            *self.reconnects.lock().unwrap() += 1;
            Ok(false)
        }
    }

    const TIMEOUTS: CallTimeouts = CallTimeouts {
        write: Duration::from_secs(5),
        reply: Duration::from_secs(5),
        abandon_grace: Duration::from_millis(200),
    };

    fn quick(reply: Duration) -> CallTimeouts {
        CallTimeouts { reply, ..TIMEOUTS }
    }

    #[tokio::test]
    async fn replies_are_matched_by_id_whatever_the_order() {
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            let a = next_request(&mut ws, &seen).await.unwrap();
            let b = next_request(&mut ws, &seen).await.unwrap();
            // Answer the second request first.
            reply(&mut ws, &b["id"], "second").await;
            reply(&mut ws, &a["id"], "first").await;
            let _ = ws.next().await;
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let (describe, actors) = (RequestBuilder::describe(), RequestBuilder::actors());
        let (a, b) = tokio::join!(
            call(&link, &describe, TIMEOUTS),
            call(&link, &actors, TIMEOUTS),
        );
        // `describe` is submitted first; each gets the reply for its own id.
        assert_eq!(a.unwrap().value_string(), "first");
        assert_eq!(b.unwrap().value_string(), "second");
    }

    #[tokio::test]
    async fn a_push_between_request_and_reply_goes_to_the_sink_not_the_caller() {
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            let req = next_request(&mut ws, &seen).await.unwrap();
            for frame in [
                json!({"push": "transcript", "text": "hello"}),
                json!({"id": req["id"], "out": "chunk"}),
            ] {
                ws.send(Message::Text(frame.to_string().into()))
                    .await
                    .unwrap();
            }
            reply(&mut ws, &req["id"], "done").await;
            let _ = ws.next().await;
        })
        .await;
        let pushed = Arc::new(Mutex::new(Vec::<Value>::new()));
        let sink: PushSink = {
            let pushed = Arc::clone(&pushed);
            Arc::new(move |v| pushed.lock().unwrap().push(v))
        };
        let link = TestLink::new(url, true, sink).await;
        let resp = call(&link, &RequestBuilder::describe(), TIMEOUTS)
            .await
            .unwrap();
        assert_eq!(resp.value_string(), "done");
        let pushed = pushed.lock().unwrap();
        assert_eq!(pushed.len(), 2, "{pushed:?}");
        assert_eq!(pushed[0]["push"], "transcript");
        assert_eq!(pushed[1]["out"], "chunk");
    }

    /// A server whose first connection drops after reading the first request,
    /// and whose later connections answer every request.
    async fn drops_first_connection(seen: Seen) -> String {
        serve(seen, |index, mut ws, seen| async move {
            while let Some(req) = next_request(&mut ws, &seen).await {
                if index == 0 {
                    return; // drop the socket without replying
                }
                reply(&mut ws, &req["id"], "ok").await;
            }
        })
        .await
    }

    #[tokio::test]
    async fn a_read_only_op_is_resent_after_the_connection_drops() {
        let seen = Seen::default();
        let url = drops_first_connection(seen.clone()).await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let resp = call(&link, &RequestBuilder::describe(), TIMEOUTS)
            .await
            .unwrap();
        assert_eq!(resp.value_string(), "ok");
        assert_eq!(seen.count("describe"), 2, "sent, then resent once");
        assert_eq!(*link.reconnects.lock().unwrap(), 1);
    }

    #[tokio::test]
    async fn a_mutating_op_is_never_resent_after_the_connection_drops() {
        let seen = Seen::default();
        let url = drops_first_connection(seen.clone()).await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let err = call(&link, &RequestBuilder::eval("x := 1"), TIMEOUTS)
            .await
            .unwrap_err();
        assert!(
            matches!(&err, CallError::ConnectionLost { op, .. } if op == "eval"),
            "{err:?}"
        );
        let text = err.to_string();
        assert!(text.contains("result is unknown"), "{text}");
        assert!(text.contains("not resent"), "{text}");
        assert_eq!(seen.count("eval"), 1, "the server saw it exactly once");
    }

    #[tokio::test]
    async fn an_op_outside_the_read_only_table_is_not_resent_either() {
        // `enable-tracing` is idempotent in effect but is not `access: read`.
        let seen = Seen::default();
        let url = drops_first_connection(seen.clone()).await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let err = call(&link, &RequestBuilder::enable_tracing(), TIMEOUTS)
            .await
            .unwrap_err();
        assert!(matches!(err, CallError::ConnectionLost { .. }), "{err:?}");
        assert_eq!(seen.count("enable-tracing"), 1);
    }

    #[tokio::test]
    async fn a_request_that_never_reached_a_closed_socket_is_sent_on_the_fresh_one() {
        // The socket is closed before the write, so the server cannot have
        // seen the request: even a mutating op goes again.
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            while let Some(req) = next_request(&mut ws, &seen).await {
                reply(&mut ws, &req["id"], "ok").await;
            }
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        link.conn().close().await;
        let resp = call(&link, &RequestBuilder::eval("1"), TIMEOUTS)
            .await
            .unwrap();
        assert_eq!(resp.value_string(), "ok");
        assert_eq!(seen.count("eval"), 1);
        assert_eq!(*link.reconnects.lock().unwrap(), 1);
    }

    #[tokio::test]
    async fn closed_again_after_a_reconnect_is_not_sent_not_unknown() {
        // Never written, so the outcome is known: not "result is unknown".
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            while let Some(req) = next_request(&mut ws, &seen).await {
                reply(&mut ws, &req["id"], "ok").await;
            }
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        link.close_fresh
            .store(true, std::sync::atomic::Ordering::Relaxed);
        link.conn().close().await;
        let err = call(&link, &RequestBuilder::eval("1"), TIMEOUTS)
            .await
            .unwrap_err();
        assert!(matches!(err, CallError::NotSent(_)), "{err:?}");
        assert_eq!(seen.count("eval"), 0, "the server never saw it");
    }

    #[tokio::test]
    async fn a_timed_out_mutating_op_is_interrupted_and_not_resent() {
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            // Never answers `eval`; answers the interrupt.
            while let Some(req) = next_request(&mut ws, &seen).await {
                if req["op"] == "interrupt" {
                    reply(&mut ws, &req["id"], "interrupted").await;
                }
            }
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let err = call(
            &link,
            &RequestBuilder::eval("loop"),
            quick(Duration::from_millis(150)),
        )
        .await
        .unwrap_err();
        assert!(matches!(err, CallError::Timeout { .. }), "{err:?}");
        assert_eq!(seen.count("eval"), 1);
        assert_eq!(seen.count("interrupt"), 1, "the server is told to stop it");
        assert_eq!(*link.reconnects.lock().unwrap(), 0);
    }

    #[tokio::test]
    async fn a_timed_out_read_only_op_is_resent_once_then_gives_up() {
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            while next_request(&mut ws, &seen).await.is_some() {}
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let err = call(
            &link,
            &RequestBuilder::describe(),
            quick(Duration::from_millis(150)),
        )
        .await
        .unwrap_err();
        assert!(matches!(err, CallError::Timeout { .. }), "{err:?}");
        assert_eq!(seen.count("describe"), 2);
    }

    #[tokio::test]
    async fn strict_ids_keep_the_socket_after_a_timeout_and_drop_the_late_reply() {
        // A client that pipelines on one socket without `request_jobs` (the
        // language server): giving up on a request must not close the socket,
        // and the abandoned request's late reply must not be taken for the
        // next request's.
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            let slow = next_request(&mut ws, &seen).await.unwrap();
            let fast = next_request(&mut ws, &seen).await.unwrap();
            // The abandoned request answers late, then the live one.
            reply(&mut ws, &slow["id"], "late").await;
            reply(&mut ws, &fast["id"], "fast").await;
            let _ = ws.next().await;
        })
        .await;
        let conn = Connection::start_with(
            TestLink::dial(&url).await,
            crate::connection::StartOptions {
                request_jobs: false,
                sink: discard_pushes(),
                prompts_to_sink: Arc::default(),
                untagged_replies: false,
                strict_ids: true,
            },
        );
        let link = SingleConnection(Arc::clone(&conn));
        let slow = RequestBuilder::describe();
        let timed_out = call_with(
            &link,
            &slow,
            CallTimeouts {
                reply: Duration::from_millis(100),
                abandon_grace: Duration::ZERO,
                ..TIMEOUTS
            },
            Retry::Never,
        )
        .await
        .unwrap_err();
        assert!(
            matches!(timed_out, CallError::Timeout { .. }),
            "{timed_out:?}"
        );
        assert!(!conn.is_closed(), "the socket survives a timeout");

        let fast = RequestBuilder::actors();
        let resp = call_with(&link, &fast, TIMEOUTS, Retry::Never)
            .await
            .unwrap();
        assert_eq!(
            resp.value_string(),
            "fast",
            "not the abandoned request's reply"
        );
    }

    #[tokio::test]
    async fn dropping_a_call_cancels_the_request_on_the_server() {
        let seen = Seen::default();
        let url = serve(seen.clone(), |_, mut ws, seen| async move {
            while let Some(req) = next_request(&mut ws, &seen).await {
                if req["op"] == "interrupt" {
                    reply(&mut ws, &req["id"], "interrupted").await;
                }
            }
        })
        .await;
        let link = TestLink::new(url, true, discard_pushes()).await;
        let eval = RequestBuilder::eval("loop");
        let pending = call(&link, &eval, TIMEOUTS);
        let _ = tokio::time::timeout(Duration::from_millis(150), pending).await;
        // The interrupt is written by the socket task after the drop.
        for _ in 0..100 {
            if seen.count("interrupt") == 1 {
                break;
            }
            tokio::time::sleep(Duration::from_millis(20)).await;
        }
        assert_eq!(seen.count("interrupt"), 1);
        assert_eq!(seen.count("eval"), 1);
    }

    #[test]
    fn the_retry_rule_follows_the_op_table_not_the_caller() {
        assert!(is_resend_safe(&RequestBuilder::describe()));
        assert!(!is_resend_safe(&RequestBuilder::eval("1")));
        assert!(!is_resend_safe(&RequestBuilder::enable_tracing()));
    }
}
