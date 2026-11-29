// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! callHierarchy helper tests -- `CallTarget` round-tripping through item data and outgoing-calls extraction from a method body.

use super::*;

// --- callHierarchy helpers ---

/// `target_to_lsp_item` round-trips through `SerializedCallTarget::from_item`
/// so the prepare → outgoing flow preserves enough context to walk the
/// method body in the open document.
#[test]
fn call_target_round_trips_through_item_data() {
    use beamtalk_core::source_analysis::Span;
    // AGENTS.md forbids hardcoded `/tmp/`. `unique_temp_dir` keeps
    // the path Windows-safe and platform-portable; `path_to_uri`
    // turns it into a `file://` URI without a hand-written prefix.
    let temp = unique_temp_dir("beamtalk_lsp_callhier_roundtrip");
    let path = Utf8PathBuf::try_from(temp.join("counter.bt")).expect("utf8 path");
    let target = CallHierarchyTarget::new(
        "increment",
        Some("Counter".into()),
        false,
        path.clone(),
        Span::new(10, 50),
        Span::new(10, 19),
    );
    let uri = path_to_uri(&path).expect("uri");
    // The slice covers up to byte 50 — make the synthetic source at
    // least that long so `span_to_range` doesn't clamp inside our
    // expected range.
    let source = " ".repeat(60);
    let item = target_to_lsp_item(&target, &uri, &source).expect("item built");
    assert_eq!(item.name, "increment");
    assert_eq!(item.kind, SymbolKind::METHOD);
    assert_eq!(item.detail.as_deref(), Some("Counter"));
    let decoded = SerializedCallTarget::from_item(&item).expect("decoded");
    assert_eq!(decoded.selector, "increment");
    assert_eq!(decoded.class_name.as_deref(), Some("Counter"));
    assert!(!decoded.class_side);
    assert_eq!(decoded.range_start, 10);
    assert_eq!(decoded.range_end, 50);
    // Round-trip the file field against the temp path rather than a
    // hardcoded string; the specific bytes are irrelevant — only
    // that the path survived the encode/decode round trip.
    assert_eq!(decoded.file, path.as_str());
    let _ = std::fs::remove_dir_all(&temp);
}

/// Class-side targets surface a `Counter class` detail string so the
/// editor distinguishes instance from class methods in the hover.
#[test]
fn call_target_class_side_detail_uses_class_suffix() {
    use beamtalk_core::source_analysis::Span;
    let temp = unique_temp_dir("beamtalk_lsp_callhier_classside");
    let path = Utf8PathBuf::try_from(temp.join("c.bt")).expect("utf8 path");
    let target = CallHierarchyTarget::new(
        "make",
        Some("Counter".into()),
        true,
        path.clone(),
        Span::new(0, 10),
        Span::new(0, 4),
    );
    let uri = path_to_uri(&path).expect("uri");
    let source = "x".repeat(20);
    let item = target_to_lsp_item(&target, &uri, &source).expect("item");
    assert_eq!(item.detail.as_deref(), Some("Counter class"));
    let decoded = SerializedCallTarget::from_item(&item).expect("decoded");
    assert!(decoded.class_side);
    let _ = std::fs::remove_dir_all(&temp);
}

/// `from_item` returns None on a call-site item that has no recorded
/// data — defensive against editors that scrub the `data` field on
/// round-trip.
#[test]
fn serialized_call_target_returns_none_when_data_missing() {
    // The URI value is irrelevant to this test (we only check the
    // `data` field), so use a non-platform-specific synthetic URI
    // rather than a `/tmp/` literal.
    let item = CallHierarchyItem {
        name: "foo".into(),
        kind: SymbolKind::METHOD,
        tags: None,
        detail: None,
        uri: Url::parse("file:///workspace/x.bt").expect("url"),
        range: Range {
            start: Position::new(0, 0),
            end: Position::new(0, 3),
        },
        selection_range: Range {
            start: Position::new(0, 0),
            end: Position::new(0, 3),
        },
        data: None,
    };
    assert!(SerializedCallTarget::from_item(&item).is_none());
}

/// `outgoing_calls_for_body` walks the slice and emits one
/// `CallHierarchyOutgoingCall` per non-FFI send. Lines are offset by
/// the body's starting line so absolute file lines come out right.
#[test]
fn outgoing_calls_for_body_emits_one_per_send_offset_by_body_start() {
    // URI is opaque to the call-hierarchy walker — the test only
    // verifies the returned items, so a generic non-`/tmp/` URI is
    // sufficient (AGENTS.md cross-platform temp-path rule).
    let uri = Url::parse("file:///workspace/counter.bt").expect("url");
    // A simple method body with two sends on the same line, plus one
    // FFI call which must be filtered out.
    let body = "report =>\n  self show: \"hi\"\n  Erlang lists reverse: x";
    // Body starts on line 5 of the synthetic file (0-based).
    let body_start = Position::new(5, 0);
    let calls = outgoing_calls_for_body(body, body_start, &uri);
    // `find_all_sends_in_source` finds `show:` and (likely) one of
    // the Erlang sends; the FFI one must not appear. Verify at least
    // the show: send is present and at the right absolute line, and
    // no Erlang/reverse send leaks through.
    assert!(
        calls.iter().any(|c| c.to.name == "show:"),
        "expected show: in {calls:?}"
    );
    assert!(
        calls.iter().all(|c| c.to.name != "reverse:"),
        "Erlang reverse: leaked: {calls:?}"
    );
    // `show:` is on body-relative line 2 → absolute file line 6.
    let show = calls.iter().find(|c| c.to.name == "show:").unwrap();
    assert_eq!(show.to.range.start.line, 6);
}

/// An empty body produces no outgoing calls (defensive — the editor
/// should get `None` from the handler in this case).
#[test]
fn outgoing_calls_for_body_empty_returns_no_calls() {
    let uri = Url::parse("file:///workspace/counter.bt").expect("url");
    let calls = outgoing_calls_for_body("answer => 42", Position::new(0, 0), &uri);
    assert!(calls.is_empty(), "got {calls:?}");
}

// --- callHierarchy handlers (BT-5367) ---

use tower_lsp::lsp_types::{PartialResultParams, WorkDoneProgressParams};

/// Source shared by the handler tests: `go` calls `bar` and `baz`; `run`
/// in another class also calls `bar`.
const HANDLER_SOURCE: &str = "Object subclass: Foo\n  \
                              bar => 1\n  \
                              go => self bar + self baz\n\
                              Object subclass: User\n  \
                              run => Foo new bar\n";

/// Seeds `HANDLER_SOURCE` into a fresh backend and returns its URI.
fn seed_handler_source(backend: &Backend, tag: &str) -> (Utf8PathBuf, Url) {
    let path = Utf8PathBuf::from_path_buf(unique_temp_dir(tag).with_extension("bt"))
        .expect("temp path is UTF-8");
    {
        let mut svc = backend.service.lock_recover();
        svc.update_file(path.clone(), HANDLER_SOURCE.to_string());
    }
    let uri = Url::from_file_path(path.as_std_path()).expect("file URI");
    (path, uri)
}

fn prepare_params(uri: &Url, line: u32, character: u32) -> CallHierarchyPrepareParams {
    use tower_lsp::lsp_types::{TextDocumentIdentifier, TextDocumentPositionParams};
    CallHierarchyPrepareParams {
        text_document_position_params: TextDocumentPositionParams {
            text_document: TextDocumentIdentifier { uri: uri.clone() },
            position: Position::new(line, character),
        },
        work_done_progress_params: WorkDoneProgressParams::default(),
    }
}

/// Prepares the item for the `go` method header (line 2).
async fn prepare_go_item(backend: &Backend, uri: &Url) -> CallHierarchyItem {
    let items = backend
        .prepare_call_hierarchy(prepare_params(uri, 2, 3))
        .await
        .expect("prepare ok")
        .expect("Some(items) on method header");
    assert_eq!(items.len(), 1, "got {items:?}");
    items.into_iter().next().unwrap()
}

/// Preparing on a method-definition header yields one METHOD item that
/// carries the selector and enclosing class in `data`.
#[tokio::test]
async fn prepare_call_hierarchy_on_method_header_records_class_context() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (path, uri) = seed_handler_source(backend, "bt-5367-prepare");

    let item = prepare_go_item(backend, &uri).await;
    assert_eq!(item.name, "go");
    assert_eq!(item.kind, SymbolKind::METHOD);
    assert_eq!(item.uri, uri);
    let target = SerializedCallTarget::from_item(&item).expect("data decodes");
    assert_eq!(target.selector, "go");
    assert_eq!(target.class_name.as_deref(), Some("Foo"));
    assert!(!target.class_side);
    assert_eq!(target.file, path.as_str());
    assert!(target.range_start < target.range_end);
}

/// A file the service has never seen yields `None`, not an error.
#[tokio::test]
async fn prepare_call_hierarchy_unknown_file_returns_none() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let path = Utf8PathBuf::from_path_buf(unique_temp_dir("bt-5367-unknown").with_extension("bt"))
        .expect("temp path is UTF-8");
    let uri = Url::from_file_path(path.as_std_path()).expect("file URI");

    let result = backend
        .prepare_call_hierarchy(prepare_params(&uri, 0, 0))
        .await
        .expect("prepare ok");
    assert!(result.is_none(), "got {result:?}");
}

/// Whitespace past the end of a line is not a selector, so there is
/// nothing to prepare.
#[tokio::test]
async fn prepare_call_hierarchy_on_non_selector_returns_none() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-nonselector");

    // Line 0 is `Object subclass: Foo`; column 0 is the `Object` class ref.
    let result = backend
        .prepare_call_hierarchy(prepare_params(&uri, 0, 1))
        .await
        .expect("prepare ok");
    assert!(result.is_none(), "got {result:?}");
}

/// `outgoingCalls` on a prepared method header lists the sends in its
/// body and nothing from sibling methods.
#[tokio::test]
async fn outgoing_calls_lists_sends_in_prepared_method_body() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-outgoing");
    let item = prepare_go_item(backend, &uri).await;

    let calls = backend
        .outgoing_calls(CallHierarchyOutgoingCallsParams {
            item,
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("outgoing ok")
        .expect("Some(calls) for body with sends");

    let mut names: Vec<&str> = calls.iter().map(|c| c.to.name.as_str()).collect();
    names.sort_unstable();
    assert_eq!(names, vec!["+", "bar", "baz"], "got {calls:?}");
    // Every send is on the `go` line (line 2) of the file.
    for call in &calls {
        assert_eq!(call.to.range.start.line, 2, "{call:?}");
        assert_eq!(call.to.uri, uri);
    }
}

/// Items without `data` (editor scrubbed it) give `None` for both
/// directions rather than an error.
#[tokio::test]
async fn incoming_and_outgoing_calls_without_data_return_none() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-nodata");
    let mut item = prepare_go_item(backend, &uri).await;
    item.data = None;

    let incoming = backend
        .incoming_calls(CallHierarchyIncomingCallsParams {
            item: item.clone(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("incoming ok");
    assert!(incoming.is_none(), "got {incoming:?}");

    let outgoing = backend
        .outgoing_calls(CallHierarchyOutgoingCallsParams {
            item,
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("outgoing ok");
    assert!(outgoing.is_none(), "got {outgoing:?}");
}

/// A call-site target (no class context), a file that is not open, and a
/// byte range outside the source all yield `None` for outgoing calls.
#[tokio::test]
async fn outgoing_calls_returns_none_for_unwalkable_targets() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-unwalkable");
    let base = prepare_go_item(backend, &uri).await;
    let good = SerializedCallTarget::from_item(&base).expect("data decodes");

    let with = |t: &SerializedCallTarget| {
        let mut item = base.clone();
        item.data = Some(serde_json::to_value(t).expect("serialize"));
        CallHierarchyOutgoingCallsParams {
            item,
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        }
    };

    let mut call_site = good.clone();
    call_site.class_name = None;
    let mut missing_file = good.clone();
    missing_file.file = unique_temp_dir("bt-5367-never-opened")
        .with_extension("bt")
        .to_string_lossy()
        .into_owned();
    let mut bad_range = good.clone();
    bad_range.range_start = 0;
    bad_range.range_end = u32::MAX;

    for (label, target) in [
        ("call site", call_site),
        ("missing file", missing_file),
        ("bad range", bad_range),
    ] {
        let result = backend
            .outgoing_calls(with(&target))
            .await
            .expect("outgoing ok");
        assert!(result.is_none(), "{label}: got {result:?}");
    }
}

/// `incomingCalls` finds send sites for the selector across the open
/// files, and never lists the method-definition header itself.
#[tokio::test]
async fn incoming_calls_lists_send_sites_via_ast_fallback() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-incoming");

    // Prepare on `bar`'s header (line 1) to get an item for that selector.
    let items = backend
        .prepare_call_hierarchy(prepare_params(&uri, 1, 3))
        .await
        .expect("prepare ok")
        .expect("Some(items) on method header");
    let item = items.into_iter().next().unwrap();
    assert_eq!(item.name, "bar");

    let calls = backend
        .incoming_calls(CallHierarchyIncomingCallsParams {
            item,
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("incoming ok")
        .expect("Some(calls) for a sent selector");

    // `bar` is sent from `go` (line 2) and `run` (line 4); the header on
    // line 1 is not a send.
    let mut lines: Vec<u32> = calls.iter().map(|c| c.from.range.start.line).collect();
    lines.sort_unstable();
    assert_eq!(lines, vec![2, 4], "got {calls:?}");
    for call in &calls {
        assert_eq!(call.from.name, "bar");
        assert_eq!(call.from.kind, SymbolKind::METHOD);
        assert_eq!(call.from.uri, uri);
        assert_eq!(call.from_ranges, vec![call.from.range]);
    }
}

/// A selector nobody sends yields `None`.
#[tokio::test]
async fn incoming_calls_returns_none_when_selector_has_no_senders() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let (_path, uri) = seed_handler_source(backend, "bt-5367-nosenders");
    // `run` (line 4) is defined but never sent.
    let items = backend
        .prepare_call_hierarchy(prepare_params(&uri, 4, 3))
        .await
        .expect("prepare ok")
        .expect("Some(items) on method header");
    let item = items.into_iter().next().unwrap();
    assert_eq!(item.name, "run");

    let result = backend
        .incoming_calls(CallHierarchyIncomingCallsParams {
            item,
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        })
        .await
        .expect("incoming ok");
    assert!(result.is_none(), "got {result:?}");
}
