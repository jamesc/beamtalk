// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Test suite for the MCP server (`beamtalk-mcp`'s tool handlers and their
//! supporting helpers).
//!
//! Tests are organized into feature-focused sub-modules:
//! - [`lint_diagnostics`] — near-miss dividers, module-name mismatches,
//!   stub-file suppression, native-declaration locations, and the FFI /
//!   native-type-registry fixtures they exercise
//! - [`lint_dependency_fixtures`] — cross-file visibility leaks (E0402),
//!   git and transitive git dependencies, unreadable package files
//! - [`search`] — `search_examples` / `search_classes` / `list_classes`
//! - [`validation`] — `validate_class_name` / `validate_erlang_module_name`
//!   / `validate_selector`
//! - [`tool_registration`] — tool-router registration checks and the small
//!   offline handlers
//! - [`read_access`] — every read-only tool works on a connection with `read` only
//! - [`unknown_class`] — every tool that takes a class answers an unknown one alike
//! - [`repl_query_tools`] — MCP tool handlers that query a live REPL,
//!   driven through the [`fake_mcp`] harness below
//! - [`repl_offline_tools`] — the offline (no-REPL) lint/search paths,
//!   tracing tools, and `describe/list_packages/package_classes`
//! - [`repl_editing_tools`] — tool handlers that mutate the live image,
//!   plus the `tool_router` and `ServerHandler::get_info` dispatch surface

pub use super::*;

/// True when the test process is running as Unix root. Root bypasses
/// POSIX permission bits, so `chmod 000` fixtures cannot produce the
/// expected `permission_denied` errors. Tests that rely on those
/// fixtures bail early when this returns true (e.g. CI sandboxes).
#[cfg(unix)]
pub(crate) fn running_as_root() -> bool {
    std::process::Command::new("id")
        .arg("-u")
        .output()
        .ok()
        .and_then(|o| String::from_utf8(o.stdout).ok())
        .is_some_and(|s| s.trim() == "0")
}

// ------------------------------------------------------------------
// MCP tool handlers against a fake REPL
// ------------------------------------------------------------------
//
// `server.rs`'s tool handlers take a concrete `Arc<ReplClient>`, not a
// trait object — the same shape `beamtalk-lsp`'s
// runtime.rs has, with no mockable seam to introduce. Rather than add one
// neither the CLI nor the REPL wire protocol needs, this fake stands in
// for a real REPL server: a loopback WebSocket listener that performs the
// ADR 0020 auth handshake and then answers requests through a per-test
// responder closure, so a real `ReplClient` connects to it exactly as it
// would to `beamtalk repl` — and the tool handler methods below run
// as ordinary async fns against it, unignored and BEAM-free.
// The loopback WS server performing the ADR 0020 handshake
// (listener bind, handshake frames, request/response loop) is
// shared with `beamtalk-lsp`'s equivalent
// fake workspace via `beamtalk_repl_protocol::test_support` (see that
// module's doc comment for the full extraction rationale). `FakeRepl`
// aliases the shared server type under this file's existing name, so
// every call site below (`fake.port`) is unchanged.
pub(crate) use beamtalk_repl_protocol::test_support::{
    HandshakeMode, describe_reply, matching_versions, other_build_versions, spawn as spawn_ws,
    spawn_sequence, stale_versions, text,
};

pub(crate) type FakeRepl = beamtalk_repl_protocol::test_support::FakeWsServer;

/// Frame the fake REPL sends back for one received request.
pub(crate) type FakeReplResponder =
    Box<dyn Fn(&serde_json::Value) -> serde_json::Value + Send + Sync>;

/// Spawn a fake REPL on an ephemeral loopback port. Performs the ADR 0020
/// handshake (`auth-required` -> client `auth` -> `auth_ok` ->
/// `session-started`) unconditionally — handshake robustness itself is
/// `client.rs`'s concern (covered live via `just test-mcp`) — then
/// answers every subsequent request via `responder`, defaulting `id`
/// (echoed from the request) and `status` (`["done"]`) when the
/// responder didn't set them.
///
/// The fake models a version-matching node (BT-4327): the *first*
/// `describe` — the client's connect-time version check — is answered
/// here with this test binary's own toolchain versions, so per-test
/// responders only model the operation under test. Later `describe`
/// requests (e.g. the `describe` tool itself) pass through to `responder`.
pub(crate) async fn spawn_fake_repl(responder: FakeReplResponder) -> FakeRepl {
    spawn_ws(HandshakeMode::Ok, "fake-session", fake_responder(responder)).await
}

/// The per-connection responder behind [`spawn_fake_repl`]: answers the first
/// `describe` with matching versions and defaults `id`/`status`.
fn fake_responder(responder: FakeReplResponder) -> beamtalk_repl_protocol::test_support::Responder {
    use std::sync::Arc;
    use std::sync::atomic::{AtomicBool, Ordering};

    let version_check_done = Arc::new(AtomicBool::new(false));
    Box::new(move |request| {
        let is_first_describe = request.get("op").and_then(|v| v.as_str()) == Some("describe")
            && !version_check_done.swap(true, Ordering::SeqCst);
        if is_first_describe {
            return vec![describe_reply(request, &matching_versions())];
        }
        let mut reply = responder(request);
        if reply.get("id").is_none() {
            reply["id"] = request
                .get("id")
                .cloned()
                .unwrap_or(serde_json::Value::Null);
        }
        if reply.get("status").is_none() {
            reply["status"] = serde_json::json!(["done"]);
        }
        vec![text(&reply)]
    })
}

/// Like [`fake_mcp`], but the fake also accepts a second connection — the
/// short-lived one `interrupt` opens (BT-5029) — answering it with a fresh
/// responder from `make_responder`.
pub(crate) async fn fake_mcp_with_interrupt_connection(
    make_responder: impl Fn() -> FakeReplResponder + Send + 'static,
) -> (FakeRepl, BeamtalkMcp) {
    let fake = beamtalk_repl_protocol::test_support::spawn_concurrent("fake-session", move || {
        fake_responder(make_responder())
    })
    .await;
    let client = ReplClient::connect(fake.port, "test-cookie", None)
        .await
        .expect("fake REPL handshake should succeed");
    (
        fake,
        BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined),
    )
}

/// A responder that always answers with `value` in the response's
/// top-level `value` field (the shape every `evaluate`-backed tool reads).
pub(crate) fn respond_value(value: serde_json::Value) -> FakeReplResponder {
    Box::new(move |_req| serde_json::json!({"value": value.clone()}))
}

/// A responder that returns an arbitrary response object verbatim, for
/// shaping fields `respond_value` doesn't cover (`class_list`, `actors`,
/// `completions`, `errors`, …).
pub(crate) fn respond(response: serde_json::Value) -> FakeReplResponder {
    Box::new(move |_req| response.clone())
}

/// A run as `start-tests` and `test-runs` tell it, with these `results`.
pub(crate) fn kept_run(
    number: u64,
    run: &serde_json::Value,
    state: &str,
    planned: u64,
    results: &serde_json::Value,
) -> serde_json::Value {
    let mut row = results.clone();
    row["number"] = number.into();
    row["run"] = run.clone();
    row["of"] = serde_json::json!(["CounterTest"]);
    row["state"] = state.into();
    row["planned"] = planned.into();
    row
}

/// A workspace whose test run 1 finds `results`.
pub(crate) fn respond_run(results: serde_json::Value) -> FakeReplResponder {
    respond_run_with(move |_| results.clone())
}

/// A workspace whose test run 1 finds what `results` answers to the request that starts it.
pub(crate) fn respond_run_with(
    results: impl Fn(&serde_json::Value) -> serde_json::Value + Send + Sync + 'static,
) -> FakeReplResponder {
    let start = std::sync::Mutex::new(serde_json::Value::Null);
    Box::new(move |req| match req["op"].as_str() {
        Some("start-tests") => {
            *start.lock().unwrap() = req.clone();
            let nothing = serde_json::json!({
                "duration": 0.0, "total": 0, "passed": 0, "failed": 0, "skipped": 0, "tests": []
            });
            let row = kept_run(1, &req["run"], "running", 1, &nothing);
            serde_json::json!({"value": {"test_run": row, "already": false}})
        }
        Some("test-runs") => {
            let start = start.lock().unwrap();
            let row = kept_run(1, &start["run"], "finished", 1, &results(&start));
            serde_json::json!({"value": {"test_run": row}})
        }
        op => panic!("unexpected op {op:?}"),
    })
}

/// A responder that always errors with `message`.
pub(crate) fn respond_error(message: &'static str) -> FakeReplResponder {
    Box::new(move |_req| serde_json::json!({"status": ["done", "error"], "error": message}))
}

/// A fake REPL that answers only the exact request `expected` (compared on
/// every field but the per-request `id`): any other request, such as an `eval`
/// carrying a spliced expression, gets an error reply.
pub(crate) fn respond_only_to(
    expected: serde_json::Value,
    reply: serde_json::Value,
) -> FakeReplResponder {
    Box::new(move |req| {
        let mut got = req.clone();
        if let Some(map) = got.as_object_mut() {
            map.remove("id");
        }
        if got == expected {
            reply.clone()
        } else {
            serde_json::json!({
                "status": ["done", "error"],
                "error": format!("unexpected request: {got}")
            })
        }
    })
}

/// Connect a real `ReplClient` to a fake REPL and wrap it in a
/// `BeamtalkMcp`. The `FakeRepl` handle must outlive the returned server
/// — dropping it aborts the listener task, which owns the socket.
pub(crate) async fn fake_mcp(responder: FakeReplResponder) -> (FakeRepl, BeamtalkMcp) {
    let fake = spawn_fake_repl(responder).await;
    let client = ReplClient::connect(fake.port, "test-cookie", None)
        .await
        .expect("fake REPL handshake should succeed");
    (
        fake,
        BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined),
    )
}

/// Like [`fake_mcp`], with a workspace that answers each request on its own (`request_jobs`).
pub(crate) async fn fake_mcp_with_jobs(responder: FakeReplResponder) -> (FakeRepl, BeamtalkMcp) {
    let fake = spawn_ws(
        HandshakeMode::OkWithRequestJobs,
        "fake-session",
        fake_responder(responder),
    )
    .await;
    let client = ReplClient::connect(fake.port, "test-cookie", None)
        .await
        .expect("fake REPL handshake should succeed");
    (
        fake,
        BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined),
    )
}

/// Serve `mcp` in memory and connect an MCP client to it, so that a test can list
/// and call the tools as a client does. Abort the task when done.
pub(crate) async fn serve(
    mcp: BeamtalkMcp,
) -> (
    rmcp::service::RunningService<rmcp::RoleClient, ()>,
    tokio::task::JoinHandle<()>,
) {
    use rmcp::ServiceExt;

    let (server_io, client_io) = tokio::io::duplex(1 << 20);
    let server = tokio::spawn(async move {
        let _ = mcp.serve(server_io).await.unwrap().waiting().await;
    });
    let client = ().serve(client_io).await.expect("MCP handshake");
    (client, server)
}

/// Concatenate a `CallToolResult`'s text content blocks for substring
/// assertions, ignoring non-text blocks (none of these tools emit any).
pub(crate) fn call_text(result: &CallToolResult) -> String {
    result
        .content
        .iter()
        .filter_map(ContentBlock::as_text)
        .map(|t| t.text.as_str())
        .collect::<Vec<_>>()
        .join("\n")
}

mod lint_dependency_fixtures;
mod lint_diagnostics;
mod read_access;
mod repl_editing_tools;
mod repl_offline_tools;
mod repl_query_tools;
mod search;
mod test_runs;
mod tool_registration;
pub(crate) mod unknown_class;
mod validation;
