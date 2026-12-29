// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! MCP tool handlers that query a live REPL: evaluate, complete, `load_project`, `load_file`, inspect, `list_actors`, `supervision_tree`, `list_classes`, `reload_class`, docs, unload, interrupt, `show_codegen`, and test -- all driven through the `fake_mcp` harness in mod.rs.

use super::*;

// --- evaluate ---

#[tokio::test]
async fn evaluate_returns_value_and_output() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"value": "3", "output": "hi\n"}))).await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "1 + 2".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .expect("evaluate should not raise a protocol error");
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(text.contains('3'), "expected value in {text:?}");
    assert!(text.contains("Output: hi"), "expected output in {text:?}");
}

/// BT-5780: code over the workspace's frame limit is refused before it is
/// sent, with an error that names the limit; the connection stays usable.
#[tokio::test]
async fn evaluate_over_the_frame_limit_is_refused_with_the_limit() {
    use beamtalk_repl_protocol::frame_limit::MAX_REQUEST_FRAME_BYTES;
    use std::sync::atomic::{AtomicUsize, Ordering};

    let largest_eval = Arc::new(AtomicUsize::new(0));
    let seen = Arc::clone(&largest_eval);
    let (_fake, mcp) = fake_mcp(Box::new(move |req| {
        let code = req.get("code").and_then(|v| v.as_str()).unwrap_or("");
        seen.fetch_max(code.len(), Ordering::SeqCst);
        serde_json::json!({"value": "2"})
    }))
    .await;
    let err = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "x".repeat(MAX_REQUEST_FRAME_BYTES + 1),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .expect_err("an over-limit request is an error");
    assert!(err.message.contains("too large"), "{err:?}");
    assert!(
        err.message.contains(&MAX_REQUEST_FRAME_BYTES.to_string()),
        "the error names the limit: {err:?}"
    );
    assert!(!err.message.contains("connection closed"), "{err:?}");
    assert!(
        largest_eval.load(Ordering::SeqCst) < MAX_REQUEST_FRAME_BYTES,
        "nothing over the limit reached the workspace"
    );

    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "1 + 1".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .expect("the connection is still usable");
    assert!(call_text(&result).contains('2'));
}

#[tokio::test]
async fn evaluate_renders_warning_with_its_hint() {
    // BT-4449: `warnings` stays message strings; the hint arrives in
    // `warning_details` and is shown on its own `Hint:` line.
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": "Client",
        "warnings": ["Udp class does not conform to Transport class", "plain"],
        "warning_details": [
            {"message": "Udp class does not conform to Transport class",
             "hint": "missing: class defaultPort"},
            {"message": "plain"}
        ]
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "Value subclass: Client".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(
        text.contains(
            "Warning: Udp class does not conform to Transport class\nHint: missing: class defaultPort"
        ),
        "expected the hint under the warning in {text:?}"
    );
    assert!(text.contains("Warning: plain"), "{text:?}");
}

#[tokio::test]
async fn evaluate_error_still_renders_warnings_with_hints() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "error": "boom",
        "status": ["done", "error"],
        "warnings": ["w"],
        "warning_details": [{"message": "w", "hint": "h"}]
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "x".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(text.contains("Error: boom"), "{text:?}");
    assert!(text.contains("Warning: w\nHint: h"), "{text:?}");
}

#[tokio::test]
async fn evaluate_trace_renders_steps() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "steps": [{"src": "1 + 2", "value": "3"}]
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "1 + 2".to_string(),
            trace: Some(true),
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    assert!(!call_text(&result).is_empty());
}

#[tokio::test]
async fn evaluate_error_includes_line_and_hint() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "error"],
        "error": "boom",
        "line": 3,
        "hint": "try again"
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "bogus".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(text.contains("boom"), "expected error message in {text:?}");
}

/// BT-4830 (ADR 0139, decision 4): a REPL eval-error reply's `frames` pass
/// through `evaluate` as `structuredContent.frames`, every frame keeping the
/// key set pinned by `tests/repl-protocol/frame_fields.json`, hidden frames
/// included and flagged. Offline: a canned reply, no live workspace.
#[tokio::test]
async fn evaluate_error_passes_frames_through_as_structured_content() {
    let fixture_path =
        beamtalk_workspace::cargo_workspace_root!().join("tests/repl-protocol/frame_fields.json");
    let fixture: serde_json::Value =
        serde_json::from_str(&std::fs::read_to_string(&fixture_path).expect("read fixture"))
            .expect("parse fixture");
    let mut pinned: Vec<String> = fixture["frame_fields"]
        .as_array()
        .expect("frame_fields array")
        .iter()
        .map(|v| v.as_str().expect("string key").to_owned())
        .collect();
    pinned.sort();

    // The wire shape of `beamtalk_stack_frame:structured_frame/1`: every
    // pinned key present on every frame (null when unknown).
    let frames = serde_json::json!([
        {
            "display": "Counter>>increment (counter.bt:12)",
            "module": "bt@counter", "function": "increment", "arity": 1,
            "file": "counter.bt", "line": 12, "hidden": false
        },
        {
            "display": "gen_server:call/3",
            "module": "gen_server", "function": "call", "arity": 3,
            "file": null, "line": null, "hidden": true
        }
    ]);
    // Guard the canned reply itself against drifting from the fixture.
    for frame in frames.as_array().unwrap() {
        let mut keys: Vec<String> = frame.as_object().unwrap().keys().cloned().collect();
        keys.sort();
        assert_eq!(keys, pinned, "canned frame keys drifted from the fixture");
    }

    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "error": "boom",
        "status": ["done", "error"],
        "frames": frames.clone()
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "Counter new increment".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let structured = result
        .structured_content
        .expect("structuredContent.frames must be present on an eval error with frames");
    assert_eq!(structured["frames"], frames, "{structured}");
    for frame in structured["frames"].as_array().unwrap() {
        let mut keys: Vec<String> = frame.as_object().unwrap().keys().cloned().collect();
        keys.sort();
        assert_eq!(keys, pinned, "passed-through frame keys: {frame}");
    }
}

/// An eval error whose reply carries no `frames` adds no structured content.
#[tokio::test]
async fn evaluate_error_without_frames_has_no_structured_content() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "error": "boom",
        "status": ["done", "error"]
    })))
    .await;
    let result = mcp
        .evaluate(Parameters(EvaluateParams {
            code: "x".to_string(),
            trace: None,
            timeout_secs: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(result.structured_content.is_none());
}

// --- complete ---

#[tokio::test]
async fn complete_returns_joined_completions() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "completions": ["size", "sqrt"]
    })))
    .await;
    let result = mcp
        .complete(Parameters(CompleteParams {
            code: "3 s".to_string(),
            cursor: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(text.contains("size") && text.contains("sqrt"));
}

#[tokio::test]
async fn complete_empty_reports_no_completions() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"completions": []}))).await;
    let result = mcp
        .complete(Parameters(CompleteParams {
            code: "zzz".to_string(),
            cursor: Some(3),
        }))
        .await
        .unwrap();
    assert_eq!(call_text(&result), "No completions available");
}

// --- load_project ---

#[tokio::test]
async fn load_project_success_lists_classes_and_summary() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "classes": ["Counter", "Greeter"],
        "summary": "2 files compiled"
    })))
    .await;
    let result = mcp
        .load_project(Parameters(LoadProjectParams {
            path: ".".to_string(),
            include_tests: Some(true),
            force: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(text.contains("Counter") && text.contains("Greeter"));
    assert!(text.contains("2 files compiled"));
}

#[tokio::test]
async fn load_project_lists_load_warnings() {
    // BT-5776: a protocol recheck that kept a class on the old provisions is
    // a load warning; MCP shows it as CLI `:sync` does.
    let warning = "Loaded, but Counter kept the old provisions of Greeting.";
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "classes": ["Counter"],
        "summary": "1 file compiled",
        "warnings": [warning]
    })))
    .await;
    let result = mcp
        .load_project(Parameters(LoadProjectParams {
            path: ".".to_string(),
            include_tests: None,
            force: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(text.contains(&format!("Warning: {warning}")), "{text}");
}

#[tokio::test]
async fn load_project_partial_errors_reports_failed_files() {
    // `errors` non-empty with an overall `status: done` (no top-level
    // error flag) is the per-file-partial-failure shape `check_response!`
    // does not catch — a distinct branch from a fully-failed response.
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
            "classes": ["Counter"],
            "errors": [{"path": "src/bad.bt", "line": 4, "message": "parse error", "hint": "check syntax"}],
            "summary": "1 of 2 files compiled"
        })))
        .await;
    let result = mcp
        .load_project(Parameters(LoadProjectParams {
            path: ".".to_string(),
            include_tests: None,
            force: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(text.contains("src/bad.bt"));
    assert!(text.contains("parse error"));
    assert!(text.contains("check syntax"));
    assert!(text.contains("Counter"));
}

#[tokio::test]
async fn load_project_full_failure_is_error() {
    let (_fake, mcp) = fake_mcp(respond_error("path does not exist")).await;
    let result = mcp
        .load_project(Parameters(LoadProjectParams {
            path: "/nope".to_string(),
            include_tests: None,
            force: Some(true),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("path does not exist"));
}

// --- load_file ---

#[tokio::test]
async fn load_file_success_with_warnings() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": "Counter",
        "warnings": ["unused variable x"]
    })))
    .await;
    let result = mcp
        .load_file(Parameters(LoadFileParams {
            path: "src/counter.bt".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let text = call_text(&result);
    assert!(text.contains("Counter"));
    assert!(text.contains("unused variable x"));
}

#[tokio::test]
async fn load_file_error() {
    let (_fake, mcp) = fake_mcp(respond_error("file not found")).await;
    let result = mcp
        .load_file(Parameters(LoadFileParams {
            path: "src/missing.bt".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- inspect ---

#[tokio::test]
async fn inspect_string_state_is_used_verbatim() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"state": "a nice actor"}))).await;
    let result = mcp
        .inspect(Parameters(InspectParams {
            actor: "<0.1.0>".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(call_text(&result), "a nice actor");
}

#[tokio::test]
async fn inspect_object_state_is_pretty_printed() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"state": {"count": 3}}))).await;
    let result = mcp
        .inspect(Parameters(InspectParams {
            actor: "<0.1.0>".to_string(),
        }))
        .await
        .unwrap();
    assert!(call_text(&result).contains("count"));
}

#[tokio::test]
async fn inspect_no_state_available() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .inspect(Parameters(InspectParams {
            actor: "<0.1.0>".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(call_text(&result), "No state available");
}

#[tokio::test]
async fn inspect_error() {
    let (_fake, mcp) = fake_mcp(respond_error("no such actor")).await;
    let result = mcp
        .inspect(Parameters(InspectParams {
            actor: "<0.999.0>".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

/// A workspace with two counters and a logger; `<0.9.0>` is gone.
fn three_actors() -> FakeReplResponder {
    Box::new(|req| match (req["op"].as_str(), req["actor"].as_str()) {
        (Some("actors"), _) => serde_json::json!({"actors": [
            {"pid": "<0.1.0>", "class": "Counter", "module": "bt@counter"},
            {"pid": "<0.2.0>", "class": "Logger", "module": "bt@logger"},
            {"pid": "<0.3.0>", "class": "Counter", "module": "bt@counter"},
        ]}),
        (Some("inspect"), Some("<0.9.0>")) => {
            serde_json::json!({"status": ["done", "error"], "error": "no such actor"})
        }
        (Some("inspect"), Some(pid)) => serde_json::json!({"state": format!("state of {pid}")}),
        other => panic!("unexpected request: {other:?}"),
    })
}

async fn inspect(actor: &str) -> CallToolResult {
    let (_fake, mcp) = fake_mcp(three_actors()).await;
    mcp.inspect(Parameters(InspectParams {
        actor: actor.to_string(),
    }))
    .await
    .unwrap()
}

#[tokio::test]
async fn inspect_takes_a_class_and_shows_all_its_actors() {
    let result = inspect("Counter").await;
    assert_eq!(result.is_error, Some(false));
    assert_eq!(
        call_text(&result),
        "Counter (<0.1.0>)\nstate of <0.1.0>\n\nCounter (<0.3.0>)\nstate of <0.3.0>"
    );
}

#[tokio::test]
async fn inspect_takes_several_and_shows_each_once() {
    assert_eq!(
        call_text(&inspect("<0.3.0>, Logger, <0.3.0>").await),
        "Counter (<0.3.0>)\nstate of <0.3.0>\n\nLogger (<0.2.0>)\nstate of <0.2.0>"
    );
}

#[tokio::test]
async fn inspect_of_one_ignores_a_comma_after_it() {
    assert_eq!(call_text(&inspect("<0.1.0>,").await), "state of <0.1.0>");
}

#[tokio::test]
async fn inspect_of_several_keeps_the_others_when_one_is_gone() {
    let result = inspect("<0.9.0>,<0.1.0>").await;
    assert_eq!(result.is_error, Some(false));
    assert_eq!(
        call_text(&result),
        "Actor (<0.9.0>)\nError: no such actor\n\nCounter (<0.1.0>)\nstate of <0.1.0>"
    );
    assert_eq!(inspect("<0.9.0>,<0.9.0>").await.is_error, Some(true));
}

#[tokio::test]
async fn inspect_says_when_a_class_has_no_actor() {
    let text = call_text(&inspect("Printer").await);
    assert!(
        text.starts_with("No actor of class Printer is running."),
        "{text}"
    );
}

#[tokio::test]
async fn inspect_of_a_class_has_a_limit_and_names_the_rest() {
    let (_fake, mcp) = fake_mcp(Box::new(|req| {
        if req["op"] == "actors" {
            let actors: Vec<_> = (0..30)
                .map(|n| serde_json::json!({"pid": format!("<0.{n}.0>"), "class": "Counter", "module": "m"}))
                .collect();
            serde_json::json!({"actors": actors})
        } else {
            serde_json::json!({"state": "x".repeat(3_000)})
        }
    }))
    .await;
    let result = mcp
        .inspect(Parameters(InspectParams {
            actor: "Counter".to_string(),
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(text.len() < 22_000, "{}", text.len());
    let end = text.lines().last().unwrap();
    assert!(end.contains("short: <0.6.0>, <0.7.0>"), "{end}");
    let rest = "<0.25.0> and 4 more; 'list_actors' shows them";
    assert!(end.ends_with(rest), "{end}");
}

// --- list_actors ---

#[tokio::test]
async fn list_actors_success() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "actors": [{"pid": "<0.1.0>", "class": "Counter", "module": "bt@counter", "spawned_at": 0}]
    })))
    .await;
    let result = mcp.list_actors().await.unwrap();
    assert_eq!(result.is_error, Some(false));
    assert!(call_text(&result).contains("Counter"));
}

#[tokio::test]
async fn list_actors_marks_system_actor_not_user_actor() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "actors": [
            {"pid": "<0.9.0>", "class": "TranscriptStream", "module": "bt@ts", "spawned_at": 0, "system": true},
            {"pid": "<0.1.0>", "class": "Counter", "module": "bt@counter", "spawned_at": 0}
        ]
    })))
    .await;
    let result = mcp.list_actors().await.unwrap();
    assert_eq!(result.is_error, Some(false));
    assert_eq!(
        call_text(&result),
        "TranscriptStream (<0.9.0>) [system]\nCounter (<0.1.0>)"
    );
}

#[tokio::test]
async fn list_actors_error() {
    let (_fake, mcp) = fake_mcp(respond_error("workspace unavailable")).await;
    let result = mcp.list_actors().await.unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- supervision_tree ---

/// BT-5728: the snapshot is the `process-tree` operation, answered as JSON
/// rows with `truncated` (BT-5821); nothing is evaluated.
#[tokio::test]
async fn supervision_tree_default_scope() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({"op": "process-tree"}),
        serde_json::json!({"value": {
            "nodes": [{"pid": "<0.1.0>", "kind": "beamtalkSupervisor"}],
            "truncated": false
        }}),
    ))
    .await;
    let result = mcp
        .supervision_tree(Parameters(SupervisionTreeParams { scope: None }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
    assert!(call_text(&result).contains("\"pid\": \"<0.1.0>\""));
    assert!(call_text(&result).contains("\"truncated\": false"));
}

#[tokio::test]
async fn supervision_tree_system_scope() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({"op": "process-tree-system"}),
        serde_json::json!({"value": {"nodes": [], "truncated": false}}),
    ))
    .await;
    let result = mcp
        .supervision_tree(Parameters(SupervisionTreeParams {
            scope: Some("system".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
}

/// BT-5728: the node list is the `nodes` operation; nothing is evaluated.
#[tokio::test]
async fn nodes_dispatches_the_nodes_op() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({"op": "nodes"}),
        serde_json::json!({"value": [{"name": "peer@host", "skewCount": 2}]}),
    ))
    .await;
    let result = mcp.nodes().await.unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
    assert!(call_text(&result).contains("peer@host"));
}

#[tokio::test]
async fn supervision_tree_error() {
    let (_fake, mcp) = fake_mcp(respond_error("nope")).await;
    let result = mcp
        .supervision_tree(Parameters(SupervisionTreeParams { scope: None }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- list_classes ---

#[tokio::test]
async fn list_classes_success() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
            "class_list": [{"name": "Counter", "superclass": "Object", "doc": "a counter", "sealed": false, "abstract": false}]
        })))
        .await;
    let result = mcp
        .list_classes(Parameters(ListClassesParams { filter: None }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    assert!(call_text(&result).contains("Counter"));
}

#[tokio::test]
async fn list_classes_error() {
    let (_fake, mcp) = fake_mcp(respond_error("nope")).await;
    let result = mcp
        .list_classes(Parameters(ListClassesParams {
            filter: Some("stdlib".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- reload_class ---

#[tokio::test]
async fn reload_class_success_default_message() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .reload_class(Parameters(ReloadClassParams {
            class: "Counter".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(call_text(&result), "Class reloaded successfully");
}

#[tokio::test]
async fn reload_class_rejects_invalid_class_name() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .reload_class(Parameters(ReloadClassParams {
            class: "not_a_class".to_string(),
        }))
        .await
        .expect_err("lowercase class name should be rejected before touching the client");
    assert!(err.message.contains("Invalid class name"));
}

#[tokio::test]
async fn reload_class_error() {
    let (_fake, mcp) = fake_mcp(respond_error("migration failed")).await;
    let result = mcp
        .reload_class(Parameters(ReloadClassParams {
            class: "Counter".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- docs ---

#[tokio::test]
async fn docs_class_lookup() {
    let (_fake, mcp) = fake_mcp(respond_value(serde_json::json!("Counter docs"))).await;
    let result = mcp
        .docs(Parameters(DocsParams {
            class: Some("Counter".to_string()),
            erlang_module: None,
            selector: None,
        }))
        .await
        .unwrap();
    // `docs`' success path builds `CallToolResult` via `::default()` (to
    // also carry `structured_content`), so `is_error` is `None` on
    // success rather than `Some(false)` — unlike the `success()`
    // constructor most other tools use.
    assert_ne!(result.is_error, Some(true));
    assert!(call_text(&result).contains("Counter docs"));
}

#[tokio::test]
async fn docs_erlang_module_with_selector() {
    let (_fake, mcp) = fake_mcp(respond_value(serde_json::json!("lists:map/2 docs"))).await;
    let result = mcp
        .docs(Parameters(DocsParams {
            class: None,
            erlang_module: Some("lists".to_string()),
            selector: Some("map".to_string()),
        }))
        .await
        .unwrap();
    assert_ne!(result.is_error, Some(true));
}

#[tokio::test]
async fn docs_rejects_both_class_and_erlang_module() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .docs(Parameters(DocsParams {
            class: Some("Counter".to_string()),
            erlang_module: Some("lists".to_string()),
            selector: None,
        }))
        .await
        .expect_err("both class and erlang_module should be rejected");
    assert!(err.message.contains("either"));
}

#[tokio::test]
async fn docs_rejects_neither_class_nor_erlang_module() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .docs(Parameters(DocsParams {
            class: None,
            erlang_module: None,
            selector: None,
        }))
        .await
        .expect_err("neither class nor erlang_module should be rejected");
    assert!(err.message.contains("Provide"));
}

#[tokio::test]
async fn docs_error() {
    let (_fake, mcp) = fake_mcp(respond_error("no docs")).await;
    let result = mcp
        .docs(Parameters(DocsParams {
            class: Some("Counter".to_string()),
            erlang_module: None,
            selector: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- unload ---

#[tokio::test]
async fn unload_success() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .unload(Parameters(UnloadParams {
            class: "Counter".to_string(),
        }))
        .await
        .unwrap();
    assert!(call_text(&result).contains("Counter"));
}

#[tokio::test]
async fn unload_rejects_invalid_class_name() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .unload(Parameters(UnloadParams {
            class: "bad".to_string(),
        }))
        .await
        .expect_err("lowercase class name should be rejected");
    assert!(err.message.contains("Invalid class name"));
}

#[tokio::test]
async fn unload_error() {
    let (_fake, mcp) = fake_mcp(respond_error("class in use")).await;
    let result = mcp
        .unload(Parameters(UnloadParams {
            class: "Counter".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- interrupt ---

#[tokio::test]
async fn interrupt_success() {
    let (_fake, mcp) = fake_mcp_with_interrupt_connection(|| respond(serde_json::json!({}))).await;
    let result = mcp.interrupt().await.unwrap();
    assert_eq!(call_text(&result), "Interrupt sent");
}

#[tokio::test]
async fn interrupt_error() {
    let (_fake, mcp) =
        fake_mcp_with_interrupt_connection(|| respond_error("nothing running")).await;
    let result = mcp.interrupt().await.unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- show_codegen ---

#[tokio::test]
async fn show_codegen_from_code_snippet() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"core_erlang": "'add'/2 = ..."}))).await;
    let result = mcp
        .show_codegen(Parameters(ShowCodegenParams {
            code: Some("1 + 2".to_string()),
            class: None,
            selector: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    assert!(call_text(&result).contains("add"));
}

#[tokio::test]
async fn show_codegen_from_class_with_warnings() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "core_erlang": "module 'counter'",
        "warnings": ["deprecated selector"]
    })))
    .await;
    let result = mcp
        .show_codegen(Parameters(ShowCodegenParams {
            code: None,
            class: Some("Counter".to_string()),
            selector: Some("increment".to_string()),
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(text.contains("module 'counter'"));
    assert!(text.contains("deprecated selector"));
}

#[tokio::test]
async fn show_codegen_rejects_selector_without_class() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .show_codegen(Parameters(ShowCodegenParams {
            code: None,
            class: None,
            selector: Some("increment".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("requires"));
}

#[tokio::test]
async fn show_codegen_rejects_neither_code_nor_class() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .show_codegen(Parameters(ShowCodegenParams {
            code: None,
            class: None,
            selector: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("Provide"));
}

#[tokio::test]
async fn show_codegen_error() {
    let (_fake, mcp) = fake_mcp(respond_error("compile failed")).await;
    let result = mcp
        .show_codegen(Parameters(ShowCodegenParams {
            code: Some("bogus".to_string()),
            class: None,
            selector: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- test ---

/// A `results` document of the shape `beamtalk_repl_protocol:encode_test_results/2`
/// sends: `passed` passing tests of `CounterTest`, then `failed` failing ones.
fn test_results(passed: u64, failed: u64) -> serde_json::Value {
    let mut tests: Vec<serde_json::Value> = (0..passed)
        .map(|i| serde_json::json!({"class": "CounterTest", "name": format!("testPass{i}"), "status": "pass"}))
        .collect();
    tests.extend((0..failed).map(|i| {
        serde_json::json!({"class": "CounterTest", "name": format!("testFail{i}"), "status": "fail", "error": "boom"})
    }));
    serde_json::json!({
        "duration": 0.017, "total": passed + failed, "passed": passed,
        "failed": failed, "skipped": 0, "tests": tests
    })
}

#[tokio::test]
async fn test_by_class_success() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "results": test_results(3, 0)
    })))
    .await;
    let result = mcp
        .test(Parameters(TestParams {
            class: Some("CounterTest".to_string()),
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    assert!(call_text(&result).contains("passed"));
}

#[tokio::test]
async fn test_by_file_and_all_default() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "results": test_results(1, 0)
    })))
    .await;
    let by_file = mcp
        .test(Parameters(TestParams {
            class: None,
            file: Some("test/counter_test.bt".to_string()),
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(by_file.is_error, Some(false));

    let (_fake2, mcp2) = fake_mcp(respond(serde_json::json!({
        "results": test_results(1, 0)
    })))
    .await;
    let all = mcp2
        .test(Parameters(TestParams {
            class: None,
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(all.is_error, Some(false));
}

#[tokio::test]
async fn test_rejects_class_and_file_together() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .test(Parameters(TestParams {
            class: Some("CounterTest".to_string()),
            file: Some("test/counter_test.bt".to_string()),
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("mutually exclusive"));
}

#[tokio::test]
async fn test_failures_are_reported_as_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "test-error"],
        "results": test_results(1, 1)
    })))
    .await;
    let result = mcp
        .test(Parameters(TestParams {
            class: None,
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("TEST FAILURES"));
    // The failing run is structured too, with the failure on its test.
    let run = result.structured_content.expect("structuredContent");
    assert_eq!(run["failed"], 1);
    assert_eq!(run["tests"][1]["status"], "fail");
    assert_eq!(run["tests"][1]["error"], "boom");
}

/// BT-6061: `profile: true` is sent on to the workspace, and the profile it
/// answers with is part of the structured run.
#[tokio::test]
async fn test_with_profile_asks_for_and_returns_the_profile() {
    let (_fake, mcp) = fake_mcp(Box::new(|req| {
        let mut results = test_results(1, 0);
        if req["profile"] == true {
            results["profile"] = serde_json::json!({
                "wall_ms": 12.5,
                "methods": [{
                    "class": "Counter", "selector": "increment", "calls": 3,
                    "total_us": 30, "mean_us": 10.0, "errors": 0
                }]
            });
        }
        serde_json::json!({ "results": results })
    }))
    .await;
    let profiled = mcp
        .test(Parameters(TestParams {
            class: None,
            file: None,
            profile: true,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(profiled.is_error, Some(false));
    let run = profiled
        .structured_content
        .clone()
        .expect("structuredContent");
    assert_eq!(run["profile"]["wall_ms"], 12.5);
    assert_eq!(run["profile"]["methods"][0]["selector"], "increment");
    assert_eq!(run["profile"]["methods"][0]["calls"], 3);
    assert!(call_text(&profiled).contains("\"total_us\": 30"));

    // Without the flag the request does not ask, and the run has no profile.
    let plain = mcp
        .test(Parameters(TestParams {
            class: Some("CounterTest".to_string()),
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    let run = plain.structured_content.expect("structuredContent");
    assert!(run.get("profile").is_none(), "{run}");
}

/// BT-5410: `test` returns its run as `structuredContent` (the uat J6
/// contract: `{duration, total, passed, failed, skipped, tests: [{class,
/// name, status}]}`), the same document as its text, and declares the
/// matching `outputSchema`.
#[tokio::test]
async fn test_returns_the_run_as_structured_content() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "results": {
            "duration": 0.017, "total": 1, "passed": 1, "failed": 0, "skipped": 0,
            "tests": [{"class": "CounterTest", "name": "testIncrement", "status": "pass"}]
        }
    })))
    .await;
    let result = mcp
        .test(Parameters(TestParams {
            class: Some("CounterTest".to_string()),
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
    let expected = serde_json::json!({
        "duration": 0.017, "total": 1, "passed": 1, "failed": 0, "skipped": 0,
        "tests": [{"class": "CounterTest", "name": "testIncrement", "status": "pass"}]
    });
    assert_eq!(
        result.structured_content.as_ref(),
        Some(&expected),
        "no or wrong structuredContent; text was {}",
        call_text(&result)
    );
    let text: serde_json::Value =
        serde_json::from_str(&call_text(&result)).expect("the text is the JSON document");
    assert_eq!(text, expected, "text and structuredContent agree");

    let tool = BeamtalkMcp::tool_router()
        .list_all()
        .into_iter()
        .find(|t| t.name == "test")
        .expect("test tool");
    let schema = serde_json::Value::Object(
        tool.output_schema
            .expect("test declares an outputSchema")
            .as_ref()
            .clone(),
    );
    let required = schema["required"].as_array().expect("required");
    for field in ["duration", "total", "passed", "failed", "skipped", "tests"] {
        assert!(
            required.contains(&serde_json::json!(field)),
            "{field} required: {schema}"
        );
    }
}

/// A `results` document of another shape is a tool error, never
/// `structuredContent` that fails the client's schema validation.
#[tokio::test]
async fn test_results_of_another_shape_are_an_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "results": {"passed": 3, "failed": 0}
    })))
    .await;
    let result = mcp
        .test(Parameters(TestParams {
            class: Some("CounterTest".to_string()),
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(result.structured_content.is_none());
    assert!(
        call_text(&result).contains("unexpected test results"),
        "{}",
        call_text(&result)
    );
}

#[tokio::test]
async fn test_execution_error() {
    let (_fake, mcp) = fake_mcp(respond_error("no such class")).await;
    let result = mcp
        .test(Parameters(TestParams {
            class: Some("NoSuch".to_string()),
            file: None,
            profile: false,
            property_seed: None,
            property_cases: None,
            property_replay: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}
