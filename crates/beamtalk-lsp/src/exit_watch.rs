// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Exit the process on the LSP `exit` notification (BT-5413).
//!
//! **DDD Context:** Language Service
//!
//! LSP 3.17 `exit`: "A notification to ask the server to exit its process.
//! The server should exit with success code 0 if the shutdown request has
//! been received before; otherwise with error code 1."
//!
//! `tower-lsp` 0.20 marks its service exited on `exit`, but its
//! `Server::serve` loop only notices on the *next* inbound message, so the
//! process kept running until the client closed stdin. [`ExitWatch`] wraps
//! the service: it records a `shutdown` request that succeeded, and signals
//! `exit` on a oneshot channel. `main` then exits with [`ExitWatch`]'s
//! [`ExitStatus::code`].

use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::task::{Context, Poll};

use tokio::sync::oneshot;
use tower::Service;
use tower_lsp::jsonrpc::{Request, Response};

/// Whether a `shutdown` request has succeeded, shared between the service
/// wrapper and `main`.
#[derive(Clone, Default)]
pub(crate) struct ExitStatus(Arc<AtomicBool>);

impl ExitStatus {
    /// The process exit code for `exit`: 0 once a `shutdown` request has
    /// succeeded, 1 otherwise.
    #[must_use]
    pub(crate) fn code(&self) -> i32 {
        i32::from(!self.0.load(Ordering::SeqCst))
    }
}

/// A `tower::Service` around the LSP service that records a successful
/// `shutdown` and signals the `exit` notification.
pub(crate) struct ExitWatch<S> {
    inner: S,
    status: ExitStatus,
    exit_tx: Option<oneshot::Sender<()>>,
}

impl<S> ExitWatch<S> {
    /// Wrap `inner`. The receiver fires once `exit` has been handed to
    /// `inner`; the [`ExitStatus`] then gives the exit code.
    pub(crate) fn new(inner: S) -> (Self, oneshot::Receiver<()>, ExitStatus) {
        let (exit_tx, exit_rx) = oneshot::channel();
        let status = ExitStatus::default();
        (
            Self {
                inner,
                status: status.clone(),
                exit_tx: Some(exit_tx),
            },
            exit_rx,
            status,
        )
    }
}

type BoxedResponse<E> = Pin<Box<dyn Future<Output = Result<Option<Response>, E>> + Send>>;

impl<S> Service<Request> for ExitWatch<S>
where
    S: Service<Request, Response = Option<Response>>,
    S::Future: Send + 'static,
{
    type Response = Option<Response>;
    type Error = S::Error;
    type Future = BoxedResponse<S::Error>;

    fn poll_ready(&mut self, cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
        self.inner.poll_ready(cx)
    }

    fn call(&mut self, req: Request) -> Self::Future {
        let method = req.method().to_owned();
        let fut = self.inner.call(req);
        match method.as_str() {
            // Count `shutdown` only once it has answered successfully: one
            // the server rejected (say, before `initialize`) was not received.
            "shutdown" => {
                let done = Arc::clone(&self.status.0);
                Box::pin(async move {
                    let res = fut.await;
                    if matches!(&res, Ok(Some(r)) if r.is_ok()) {
                        done.store(true, Ordering::SeqCst);
                    }
                    res
                })
            }
            "exit" => {
                if let Some(tx) = self.exit_tx.take() {
                    let _ = tx.send(());
                }
                Box::pin(fut)
            }
            _ => Box::pin(fut),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tower::ServiceExt;
    use tower_lsp::jsonrpc::Error;

    /// A service that answers every request with success, or with an error
    /// when `fail` is set.
    #[derive(Clone, Copy)]
    struct Fake {
        fail: bool,
    }

    impl Service<Request> for Fake {
        type Response = Option<Response>;
        type Error = std::convert::Infallible;
        type Future = std::future::Ready<Result<Self::Response, Self::Error>>;

        fn poll_ready(&mut self, _cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
            Poll::Ready(Ok(()))
        }

        fn call(&mut self, req: Request) -> Self::Future {
            let body = if self.fail {
                Err(Error::internal_error())
            } else {
                Ok(serde_json::Value::Null)
            };
            std::future::ready(Ok(req
                .id()
                .cloned()
                .map(|id| Response::from_parts(id, body))))
        }
    }

    async fn send(svc: &mut ExitWatch<Fake>, method: &'static str, id: Option<i64>) {
        let req = match id {
            Some(id) => Request::build(method).id(id).finish(),
            None => Request::build(method).finish(),
        };
        svc.ready()
            .await
            .expect("ready")
            .call(req)
            .await
            .expect("call");
    }

    #[tokio::test]
    async fn exit_after_shutdown_signals_with_code_0() {
        let (mut svc, mut rx, status) = ExitWatch::new(Fake { fail: false });
        send(&mut svc, "initialize", Some(1)).await;
        send(&mut svc, "shutdown", Some(2)).await;
        assert!(rx.try_recv().is_err(), "no exit before `exit`");
        send(&mut svc, "exit", None).await;
        assert_eq!(rx.try_recv(), Ok(()));
        assert_eq!(status.code(), 0);
    }

    #[tokio::test]
    async fn exit_without_shutdown_has_code_1() {
        let (mut svc, mut rx, status) = ExitWatch::new(Fake { fail: false });
        send(&mut svc, "initialize", Some(1)).await;
        send(&mut svc, "exit", None).await;
        assert_eq!(rx.try_recv(), Ok(()));
        assert_eq!(status.code(), 1);
    }

    #[tokio::test]
    async fn a_rejected_shutdown_does_not_count() {
        let (mut svc, mut rx, status) = ExitWatch::new(Fake { fail: true });
        send(&mut svc, "shutdown", Some(1)).await;
        send(&mut svc, "exit", None).await;
        assert_eq!(rx.try_recv(), Ok(()));
        assert_eq!(status.code(), 1);
    }
}
