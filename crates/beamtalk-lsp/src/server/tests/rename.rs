// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `textDocument/prepareRename` and `textDocument/rename` (BT-5007): the
//! advertised capability, refusals, and the `WorkspaceEdit` shape for each
//! client capability set (annotations, plain `documentChanges`, `changes`).

use super::*;
use crate::server::handlers::{RenameClientCaps, build_rename_edit};
use tower_lsp::lsp_types::{
    DocumentChangeOperation, DocumentChanges, OneOf, PrepareRenameResponse, RenameParams,
    ResourceOp, TextDocumentPositionParams,
};

const FULL: RenameClientCaps = RenameClientCaps {
    document_changes: true,
    change_annotations: true,
    rename_file: true,
};

/// `/p/X.bt` is absolute on Unix but has no drive on Windows, where
/// `Url::from_file_path` rejects it; give it one there.
fn absolute_test_path(path: &str) -> Utf8PathBuf {
    if cfg!(windows) {
        Utf8PathBuf::from(format!("C:{path}"))
    } else {
        Utf8PathBuf::from(path)
    }
}

fn backend_with(files: &[(&str, &str)]) -> (tower_lsp::LspService<Backend>, Vec<Url>) {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let uris = {
        let backend: &Backend = service.inner();
        files
            .iter()
            .map(|(path, text)| open_test_file(backend, &absolute_test_path(path), text))
            .collect()
    };
    (service, uris)
}

fn rename_params(uri: &Url, line: u32, character: u32, new_name: &str) -> RenameParams {
    RenameParams {
        text_document_position: TextDocumentPositionParams {
            text_document: tower_lsp::lsp_types::TextDocumentIdentifier { uri: uri.clone() },
            position: tower_lsp::lsp_types::Position::new(line, character),
        },
        new_name: new_name.to_string(),
        work_done_progress_params: tower_lsp::lsp_types::WorkDoneProgressParams::default(),
    }
}

const COUNTER: &str = "Object subclass: Counter\n  increment => 1\n  twice => self increment\n";
const USER: &str = "x := Counter new increment\n";

#[tokio::test]
async fn initialize_advertises_rename_with_prepare_provider() {
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let backend: &Backend = service.inner();
    let result = backend
        .initialize(InitializeParams::default())
        .await
        .expect("initialize");
    match result.capabilities.rename_provider {
        Some(OneOf::Right(options)) => assert_eq!(options.prepare_provider, Some(true)),
        other => panic!("expected RenameOptions with prepareProvider, got {other:?}"),
    }
}

#[test]
fn client_caps_are_read_from_initialize_params() {
    let params: InitializeParams = serde_json::from_value(serde_json::json!({
        "capabilities": {"workspace": {"workspaceEdit": {
            "documentChanges": true,
            "resourceOperations": ["rename"],
            "changeAnnotationSupport": {"groupsOnLabel": true}
        }}}
    }))
    .unwrap();
    assert_eq!(RenameClientCaps::from_params(&params), FULL);
    assert_eq!(
        RenameClientCaps::from_params(&InitializeParams::default()),
        RenameClientCaps::default()
    );
}

#[tokio::test]
async fn prepare_rename_returns_range_and_placeholder() {
    let (service, uris) = backend_with(&[("/p/Counter.bt", COUNTER)]);
    let backend: &Backend = service.inner();
    // `increment` on line 1, columns 2..11.
    let response = backend
        .prepare_rename(TextDocumentPositionParams {
            text_document: tower_lsp::lsp_types::TextDocumentIdentifier {
                uri: uris[0].clone(),
            },
            position: tower_lsp::lsp_types::Position::new(1, 4),
        })
        .await
        .expect("ok")
        .expect("some");
    match response {
        PrepareRenameResponse::RangeWithPlaceholder { range, placeholder } => {
            assert_eq!(placeholder, "increment");
            assert_eq!(range.start, tower_lsp::lsp_types::Position::new(1, 2));
            assert_eq!(range.end, tower_lsp::lsp_types::Position::new(1, 11));
        }
        other => panic!("unexpected {other:?}"),
    }
}

#[tokio::test]
async fn prepare_rename_refuses_a_literal_with_a_request_failed_error() {
    let (service, uris) = backend_with(&[("/p/a.bt", "x := 42\n")]);
    let backend: &Backend = service.inner();
    let err = backend
        .prepare_rename(TextDocumentPositionParams {
            text_document: tower_lsp::lsp_types::TextDocumentIdentifier {
                uri: uris[0].clone(),
            },
            position: tower_lsp::lsp_types::Position::new(0, 6),
        })
        .await
        .expect_err("literal is not renameable");
    assert_eq!(err.code, tower_lsp::jsonrpc::ErrorCode::ServerError(-32803));
    assert!(err.message.contains("Only class names"), "{}", err.message);
}

#[tokio::test]
async fn rename_collision_is_refused_with_a_message() {
    let (service, uris) = backend_with(&[
        ("/p/Counter.bt", COUNTER),
        ("/p/Other.bt", "Object subclass: Other\n  go => 1\n"),
    ]);
    let backend: &Backend = service.inner();
    let err = backend
        .rename(rename_params(&uris[0], 0, 20, "Other"))
        .await
        .expect_err("collision");
    assert!(err.message.contains("already exists"), "{}", err.message);
}

#[tokio::test]
async fn class_rename_emits_text_edits_then_the_file_rename() {
    let (service, uris) = backend_with(&[("/p/Counter.bt", COUNTER), ("/p/use.bt", USER)]);
    let backend: &Backend = service.inner();
    *backend.rename_caps.lock().unwrap() = FULL;
    let edit = backend
        .rename(rename_params(&uris[0], 0, 20, "Tally"))
        .await
        .expect("ok")
        .expect("edit");
    let Some(DocumentChanges::Operations(ops)) = edit.document_changes else {
        panic!("expected documentChanges operations");
    };
    assert!(edit.change_annotations.is_none());
    let (edits, moves): (Vec<_>, Vec<_>) = ops
        .iter()
        .partition(|op| matches!(op, DocumentChangeOperation::Edit(_)));
    assert_eq!(edits.len(), 2, "declaration file and use file");
    let [DocumentChangeOperation::Op(ResourceOp::Rename(mv))] = moves.as_slice() else {
        panic!("expected exactly one RenameFile, got {moves:?}");
    };
    assert!(mv.old_uri.path().ends_with("/p/Counter.bt"));
    assert!(mv.new_uri.path().ends_with("/p/Tally.bt"));
    // The move comes after every text edit.
    assert!(matches!(
        ops.last(),
        Some(DocumentChangeOperation::Op(ResourceOp::Rename(_)))
    ));
}

#[tokio::test]
async fn selector_rename_annotates_candidates_when_the_client_supports_it() {
    let (service, uris) = backend_with(&[("/p/Counter.bt", COUNTER), ("/p/use.bt", USER)]);
    let backend: &Backend = service.inner();
    *backend.rename_caps.lock().unwrap() = FULL;
    let edit = backend
        .rename(rename_params(&uris[0], 1, 4, "bump"))
        .await
        .expect("ok")
        .expect("edit");
    let annotations = edit.change_annotations.expect("annotations");
    assert_eq!(annotations.len(), 1);
    let annotation = annotations.values().next().unwrap();
    assert_eq!(annotation.needs_confirmation, Some(true));
    let Some(DocumentChanges::Operations(ops)) = edit.document_changes else {
        panic!("expected documentChanges operations");
    };
    let mut plain = 0;
    let mut annotated = 0;
    for op in &ops {
        let DocumentChangeOperation::Edit(doc) = op else {
            panic!("selector rename has no file operations");
        };
        for e in &doc.edits {
            match e {
                OneOf::Left(t) => {
                    plain += 1;
                    assert_ne!(t.new_text, "");
                }
                OneOf::Right(a) => {
                    annotated += 1;
                    assert!(annotations.contains_key(&a.annotation_id));
                    assert!(doc.text_document.uri.path().ends_with("/p/use.bt"));
                }
            }
        }
    }
    assert_eq!(plain, 2, "definition + `self increment`");
    assert_eq!(annotated, 1, "the external send is a candidate");
}

fn selector_plan() -> (beamtalk_language_service::RenamePlan, SimpleLanguageService) {
    let mut svc = SimpleLanguageService::new();
    svc.update_file(absolute_test_path("/p/Counter.bt"), COUNTER.to_string());
    svc.update_file(absolute_test_path("/p/use.bt"), USER.to_string());
    let plan = svc
        .plan_rename(
            &absolute_test_path("/p/Counter.bt"),
            beamtalk_language_service::Position::new(1, 4),
            "bump",
        )
        .expect("plan");
    (plan, svc)
}

#[test]
fn client_without_change_annotation_support_gets_confirmed_edits_and_a_message() {
    let (plan, svc) = selector_plan();
    let caps = RenameClientCaps {
        document_changes: true,
        change_annotations: false,
        rename_file: true,
    };
    let outcome =
        build_rename_edit(&plan, caps, &|f| svc.file_source(f), &HashMap::new()).expect("edit");
    assert!(outcome.edit.change_annotations.is_none());
    let Some(DocumentChanges::Operations(ops)) = outcome.edit.document_changes else {
        panic!("expected documentChanges");
    };
    let total: usize = ops
        .iter()
        .map(|op| match op {
            DocumentChangeOperation::Edit(doc) => {
                assert!(doc.edits.iter().all(|e| matches!(e, OneOf::Left(_))));
                doc.edits.len()
            }
            DocumentChangeOperation::Op(_) => 0,
        })
        .sum();
    assert_eq!(total, 2, "candidates are left out of the edit");
    let message = outcome.message.expect("candidates listed in a message");
    assert!(message.contains("/p/use.bt:1"), "{message}");
    assert!(message.contains("1 other"), "{message}");
}

#[test]
fn client_without_document_changes_gets_a_plain_changes_map() {
    let (plan, svc) = selector_plan();
    let outcome = build_rename_edit(
        &plan,
        RenameClientCaps::default(),
        &|f| svc.file_source(f),
        &HashMap::new(),
    )
    .expect("edit");
    assert!(outcome.edit.document_changes.is_none());
    let changes = outcome.edit.changes.expect("changes map");
    assert_eq!(changes.len(), 1, "only Counter.bt has confirmed edits");
    assert!(outcome.message.is_some());
}

#[test]
fn class_rename_without_resource_operations_asks_for_a_manual_file_rename() {
    let mut svc = SimpleLanguageService::new();
    svc.update_file(absolute_test_path("/p/Counter.bt"), COUNTER.to_string());
    let plan = svc
        .plan_rename(
            &absolute_test_path("/p/Counter.bt"),
            beamtalk_language_service::Position::new(0, 20),
            "Tally",
        )
        .expect("plan");
    let caps = RenameClientCaps {
        document_changes: true,
        change_annotations: true,
        rename_file: false,
    };
    let outcome =
        build_rename_edit(&plan, caps, &|f| svc.file_source(f), &HashMap::new()).expect("edit");
    let Some(DocumentChanges::Operations(ops)) = outcome.edit.document_changes else {
        panic!("expected documentChanges");
    };
    assert!(
        ops.iter()
            .all(|op| matches!(op, DocumentChangeOperation::Edit(_)))
    );
    assert!(outcome.message.expect("message").contains("Tally.bt"));
}

// ---------------------------------------------------------------------
// BT-5078: a closed file's indexed text must match disk before edits are
// computed from it.
// ---------------------------------------------------------------------

/// Counter.bt open in the editor; use.bt closed, indexed from `indexed_text`
/// and on disk as `disk_text` (`None` = absent).
fn closed_user_fixture(
    name: &str,
    indexed_text: &str,
    disk_text: Option<&str>,
) -> (tower_lsp::LspService<Backend>, Url, Utf8PathBuf) {
    let dir = Utf8PathBuf::from_path_buf(unique_temp_dir(name)).expect("utf8 temp dir");
    fs::create_dir_all(&dir).expect("create dir");
    let counter = dir.join("Counter.bt");
    let user = dir.join("use.bt");
    if let Some(text) = disk_text {
        fs::write(&user, text).expect("write use.bt");
    }
    let (service, _socket) = tower_lsp::LspService::new(Backend::new);
    let uri = {
        let backend: &Backend = service.inner();
        let uri = open_test_file(backend, &counter, COUNTER);
        // Indexed but not open: no `versions` entry, like a preloaded file.
        backend
            .service
            .write_recover()
            .update_file(user.clone(), indexed_text.to_string());
        uri
    };
    (service, uri, user)
}

#[tokio::test]
async fn rename_refuses_when_a_closed_file_changed_on_disk() {
    // `git pull` rewrote use.bt after it was indexed.
    let (service, uri, user) = closed_user_fixture(
        "bt-5078-rename-stale",
        USER,
        Some("-- pulled\n\nx := Counter new increment\n"),
    );
    let backend: &Backend = service.inner();
    let err = backend
        .rename(rename_params(&uri, 0, 20, "Tally"))
        .await
        .expect_err("stale closed file must refuse, not edit at old offsets");
    assert!(err.message.contains("changed on disk"), "{}", err.message);
    assert!(err.message.contains("use.bt"), "{}", err.message);
    // BT-5188: names what was being renamed and says to retry.
    assert!(err.message.contains("Rename of Counter"), "{}", err.message);
    assert!(
        err.message.contains("run the rename again"),
        "{}",
        err.message
    );
    // The index was refreshed from disk, so a retry plans against fresh text.
    assert_eq!(
        backend.service.read_recover().file_source(&user).as_deref(),
        Some("-- pulled\n\nx := Counter new increment\n")
    );
    let retry = backend
        .rename(rename_params(&uri, 0, 20, "Tally"))
        .await
        .expect("retry after refresh succeeds");
    assert!(retry.is_some());
}

#[tokio::test]
async fn rename_refuses_when_a_closed_file_was_deleted() {
    let (service, uri, _user) = closed_user_fixture("bt-5078-rename-deleted", USER, None);
    let backend: &Backend = service.inner();
    let err = backend
        .rename(rename_params(&uri, 0, 20, "Tally"))
        .await
        .expect_err("deleted closed file must refuse");
    assert!(err.message.contains("use.bt"), "{}", err.message);
}

#[tokio::test]
async fn rename_proceeds_when_closed_files_match_disk() {
    let (service, uri, _user) = closed_user_fixture("bt-5078-rename-fresh", USER, Some(USER));
    let backend: &Backend = service.inner();
    let edit = backend
        .rename(rename_params(&uri, 0, 20, "Tally"))
        .await
        .expect("fresh closed file renames")
        .expect("edit");
    assert!(edit.document_changes.is_some() || edit.changes.is_some());
}

#[test]
fn rename_fails_when_a_planned_edit_cannot_be_converted() {
    let (plan, svc) = selector_plan();
    // A file the plan edits has vanished from the snapshot.
    let err = build_rename_edit(&plan, FULL, &|_| None, &HashMap::new()).unwrap_err();
    assert!(err.contains("no longer indexed"), "{err}");
    // And the indexed text is shorter than the planned span.
    let err =
        build_rename_edit(&plan, FULL, &|_| Some(String::new()), &HashMap::new()).unwrap_err();
    assert!(err.contains("outside the file"), "{err}");
    drop(svc);
}

#[tokio::test]
async fn rename_edit_version_matches_the_text_after_a_did_change() {
    let (service, uris) = backend_with(&[("/p/Counter.bt", COUNTER), ("/p/use.bt", USER)]);
    let backend: &Backend = service.inner();
    *backend.rename_caps.lock().unwrap() = FULL;
    let path = absolute_test_path("/p/use.bt");
    // A change lands: text and version move together under `text_sync`.
    {
        let _sync = backend.text_sync.lock().unwrap();
        backend
            .service
            .write()
            .unwrap()
            .update_file(path.clone(), format!("{USER}Counter new\n"));
        backend.versions.lock().unwrap().insert(path, 7);
    }
    let edit = backend
        .rename(rename_params(&uris[0], 0, 20, "Tally"))
        .await
        .expect("ok")
        .expect("edit");
    let Some(DocumentChanges::Operations(ops)) = edit.document_changes else {
        panic!("expected documentChanges");
    };
    let use_edit = ops
        .iter()
        .find_map(|op| match op {
            DocumentChangeOperation::Edit(d) if d.text_document.uri == uris[1] => Some(d),
            _ => None,
        })
        .expect("use.bt edit");
    assert_eq!(use_edit.text_document.version, Some(7));
    assert_eq!(use_edit.edits.len(), 2, "ranges come from the new text");
}
