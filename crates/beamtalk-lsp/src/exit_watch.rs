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
//! the service, sees `shutdown` and `exit` go through it, and reports the
//! exit code the protocol asks for on a oneshot channel; `main` exits on it.

use std::task::{Context, Poll};

use tokio::sync::oneshot;
use tower::Service;
use tower_lsp::jsonrpc::Request;

/// The process exit code for an `exit` notification: 0 after a `shutdown`
/// request, 1 without one.
#[must_use]
pub(crate) const fn exit_code(shutdown_requested: bool) -> i32 {
    if shutdown_requested { 0 } else { 1 }
}

/// A `tower::Service` around the LSP service that reports the `exit`
/// notification (with its exit code) on a oneshot channel.
pub(crate) struct ExitWatch<S> {
    inner: S,
    shutdown_requested: bool,
    exit_tx: Option<oneshot::Sender<i32>>,
}

impl<S> ExitWatch<S> {
    /// Wrap `inner`; the returned receiver yields the exit code once `exit`
    /// has been handed to `inner`.
    pub(crate) fn new(inner: S) -> (Self, oneshot::Receiver<i32>) {
        let (exit_tx, exit_rx) = oneshot::channel();
        (
            Self {
                inner,
                shutdown_requested: false,
                exit_tx: Some(exit_tx),
            },
            exit_rx,
        )
    }
}

impl<S: Service<Request>> Service<Request> for ExitWatch<S> {
    type Response = S::Response;
    type Error = S::Error;
    type Future = S::Future;

    fn poll_ready(&mut self, cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
        self.inner.poll_ready(cx)
    }

    fn call(&mut self, req: Request) -> Self::Future {
        let method = req.method().to_owned();
        let fut = self.inner.call(req);
        match method.as_str() {
            "shutdown" => self.shutdown_requested = true,
            "exit" => {
                if let Some(tx) = self.exit_tx.take() {
                    let _ = tx.send(exit_code(self.shutdown_requested));
                }
            }
            _ => {}
        }
        fut
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tower::ServiceExt;

    /// A service that answers every request with `None`.
    #[derive(Clone, Copy)]
    struct Null;

    impl Service<Request> for Null {
        type Response = Option<tower_lsp::jsonrpc::Response>;
        type Error = std::convert::Infallible;
        type Future = std::future::Ready<Result<Self::Response, Self::Error>>;

        fn poll_ready(&mut self, _cx: &mut Context<'_>) -> Poll<Result<(), Self::Error>> {
            Poll::Ready(Ok(()))
        }

        fn call(&mut self, _req: Request) -> Self::Future {
            std::future::ready(Ok(None))
        }
    }

    async fn send(svc: &mut ExitWatch<Null>, method: &'static str, id: Option<i64>) {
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
    async fn exit_after_shutdown_reports_code_0() {
        let (mut svc, mut rx) = ExitWatch::new(Null);
        send(&mut svc, "initialize", Some(1)).await;
        send(&mut svc, "shutdown", Some(2)).await;
        assert!(rx.try_recv().is_err(), "no exit before `exit`");
        send(&mut svc, "exit", None).await;
        assert_eq!(rx.try_recv(), Ok(0));
    }

    #[tokio::test]
    async fn exit_without_shutdown_reports_code_1() {
        let (mut svc, mut rx) = ExitWatch::new(Null);
        send(&mut svc, "initialize", Some(1)).await;
        send(&mut svc, "exit", None).await;
        assert_eq!(rx.try_recv(), Ok(1));
    }
}
