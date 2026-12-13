// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Read-only queries run concurrently, off the async workers, and the
//! `didChange` debounce does not occupy a request slot (BT-6042).

use super::*;
use crate::server::lock::read_service;
use crate::server::reload::slow_analysis;
use std::time::Duration;

const SRC: &str = "Object subclass: Foo\n  bar => 1\nx bar\n";

fn hover_params(uri: &Url) -> tower_lsp::lsp_types::HoverParams {
    tower_lsp::lsp_types::HoverParams {
        text_document_position_params: tower_lsp::lsp_types::TextDocumentPositionParams {
            text_document: tower_lsp::lsp_types::TextDocumentIdentifier { uri: uri.clone() },
            position: tower_lsp::lsp_types::Position::new(2, 2),
        },
        work_done_progress_params: tower_lsp::lsp_types::WorkDoneProgressParams::default(),
    }
}

fn temp_bt(tag: &str) -> Utf8PathBuf {
    Utf8PathBuf::from_path_buf(unique_temp_dir(tag).with_extension("bt"))
        .expect("temp path is UTF-8")
}

/// A diagnostics pass that is stuck holding the service read lock must not
/// delay a hover on a different file. With the old single `Mutex` held across
/// the analysis, the hover below blocks until the pass is released.
#[tokio::test]
async fn slow_diagnostics_on_one_file_does_not_delay_hover_on_another() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let slow = temp_bt("bt-6042-slow");
    let fast = temp_bt("bt-6042-fast");
    let slow_uri = open_test_file(backend, &slow, SRC);
    let fast_uri = open_test_file(backend, &fast, SRC);

    let (entered, release) = slow_analysis::arm(&slow);
    let publisher = backend.publisher.clone();
    let slow_pass = tokio::spawn(async move { publisher.publish(&slow_uri).await });

    // Wait (off the async worker) until the slow pass holds the read lock.
    tokio::task::spawn_blocking(move || entered.recv_timeout(Duration::from_secs(10)))
        .await
        .expect("join")
        .expect("slow diagnostics pass started");

    let hover = tokio::time::timeout(
        Duration::from_secs(5),
        backend.hover(hover_params(&fast_uri)),
    )
    .await
    .expect("hover on another file must not wait for the slow diagnostics pass")
    .expect("hover ok");
    assert!(hover.is_some(), "hover answers while the slow pass is held");
    assert!(
        !slow_pass.is_finished(),
        "the slow pass was still running when the hover completed"
    );

    release.send(()).expect("release the slow pass");
    tokio::time::timeout(Duration::from_secs(10), slow_pass)
        .await
        .expect("slow pass finishes once released")
        .expect("slow pass did not panic");
}

/// A writer (`update_file`) waits for in-flight readers, but the wait is on
/// the blocking pool, not an async worker: the runtime keeps serving timers.
#[tokio::test]
async fn analysis_runs_off_the_async_worker() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let path = temp_bt("bt-6042-offworker");
    let uri = open_test_file(backend, &path, SRC);

    let (entered, release) = slow_analysis::arm(&path);
    let publisher = backend.publisher.clone();
    let pass = tokio::spawn(async move { publisher.publish(&uri).await });
    tokio::task::spawn_blocking(move || entered.recv_timeout(Duration::from_secs(10)))
        .await
        .expect("join")
        .expect("pass started");

    // On the current-thread test runtime a pass running on the worker would
    // freeze this timer until released.
    tokio::time::timeout(
        Duration::from_secs(5),
        tokio::time::sleep(Duration::from_millis(20)),
    )
    .await
    .expect("the async worker is free while analysis runs");

    release.send(()).expect("release");
    pass.await.expect("pass");
}

/// The 150 ms debounce lives on a detached task: `did_change` returns at once
/// instead of holding one of tower-lsp's four request slots for the window.
/// Paused time makes this exact: an inline sleep would advance the clock by
/// the debounce before the handler returned.
#[tokio::test(start_paused = true)]
async fn did_change_returns_without_waiting_out_the_debounce() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let path = temp_bt("bt-6042-debounce");
    let uri = open_test_file(backend, &path, SRC);

    let started = tokio::time::Instant::now();
    backend
        .did_change(tower_lsp::lsp_types::DidChangeTextDocumentParams {
            text_document: tower_lsp::lsp_types::VersionedTextDocumentIdentifier {
                uri,
                version: 2,
            },
            content_changes: vec![tower_lsp::lsp_types::TextDocumentContentChangeEvent {
                range: None,
                range_length: None,
                text: "Object subclass: Foo\n  bar => 2\n".to_string(),
            }],
        })
        .await;
    assert!(
        started.elapsed() < Duration::from_millis(150),
        "did_change must not sleep out the debounce inline, took {:?}",
        started.elapsed()
    );
}

/// A panic inside a read-locked analysis is re-raised on the request (so
/// `guard_request` reports it) and does not poison the lock: the next query
/// still works.
#[tokio::test]
async fn panic_in_read_analysis_is_contained_and_leaves_the_lock_usable() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let path = temp_bt("bt-6042-read-panic");
    let uri = open_test_file(backend, &path, SRC);

    let result: tower_lsp::jsonrpc::Result<()> = guard_request("test/read-panic", async {
        read_service(&backend.service, |_svc| panic!("injected read panic")).await;
        Ok(())
    })
    .await;
    let err = result.expect_err("panic surfaces as an LSP error");
    assert!(
        err.message.contains("injected read panic"),
        "{}",
        err.message
    );
    assert!(
        !backend.service.is_poisoned(),
        "a panic under a read guard must not poison the lock"
    );
    assert!(backend.hover(hover_params(&uri)).await.is_ok());
}

/// A write-locked panic poisons the lock; the blocking read path recovers it.
#[tokio::test]
async fn read_service_recovers_a_poisoned_lock() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let path = temp_bt("bt-6042-write-panic");
    let uri = open_test_file(backend, &path, SRC);

    let _: tower_lsp::jsonrpc::Result<()> = guard_request("test/write-panic", async {
        let _svc = backend.service.write_recover();
        panic!("injected write panic");
    })
    .await;
    assert!(backend.service.is_poisoned());

    let hover = backend.hover(hover_params(&uri)).await.expect("hover ok");
    assert!(hover.is_some(), "hover works on a poisoned lock");
}
