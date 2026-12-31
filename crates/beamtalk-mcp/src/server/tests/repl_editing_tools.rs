// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! MCP tool handlers that mutate the live image: `save_method` / `try_method` / `save_class`, `remove_method` / `remove_class` / `rename_class` / `rename_method`, flush / `list_changes` / `dirty_methods` / `precheck_method` / `recheck_image`, plus the `tool_router` and `ServerHandler::get_info` dispatch-surface tests.

use super::*;

// --- save_method / try_method / save_class ---

#[tokio::test]
async fn save_method_success_default_message() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "#increment".to_string(),
            body: "self value: self value + 1".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    assert!(call_text(&result).contains("Counter"));
    assert!(call_text(&result).contains("increment"));
}

/// BT-7491: what lint finds in the saved code is in the answer, and the save has worked.
#[tokio::test]
async fn saves_answer_with_what_lint_finds() {
    let finding = "Lint, line 2 of the method: unnecessary parentheses\nHint: Remove them";
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": {"class": "Counter", "path": "src/counter.bt", "lints": [finding]}
    })))
    .await;
    let method = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "one".to_string(),
            body: "one =>\n  (1)".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    let class = mcp
        .save_class(Parameters(SaveClassParams {
            source: "Object subclass: Counter\n  one => (1)".to_string(),
            path: "src/counter.bt".to_string(),
        }))
        .await
        .unwrap();
    for result in [method, class] {
        assert_ne!(result.is_error, Some(true));
        assert!(
            call_text(&result).contains(finding),
            "{}",
            call_text(&result)
        );
    }
}

#[tokio::test]
async fn save_method_rejects_invalid_selector() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "bad selector".to_string(),
            body: "1".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .expect_err("selector with a space should be rejected");
    assert!(err.message.contains("selector"));
}

#[tokio::test]
async fn save_method_error() {
    let (_fake, mcp) = fake_mcp(respond_error("compile error")).await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "bogus".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

/// BT-5928 (ADR 0157): an edit whose install committed before the interrupt
/// arrived is reported as landed, in the tool result the agent reads.
#[tokio::test]
async fn save_method_interrupted_after_commit_says_the_edit_landed() {
    let notice = "Interrupted, but the edit had already been installed and stays in place";
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "error"],
        "error": notice,
        "error_kind": "interrupted",
        "edit_landed": true,
    })))
    .await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "1".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(
        call_text(&result).contains("already been installed"),
        "the tool result carries the notice: {}",
        call_text(&result)
    );
}

#[tokio::test]
async fn save_method_dispatches_the_save_method_op_with_structured_params() {
    // The body carries a quote, a brace and a backslash: it must reach the
    // workspace byte for byte, as a value, with no escaping and no `eval`.
    let body = "\"he said {x}\" \\ ^1";
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "save-method",
            "class": "Counter",
            "selector": "at:put:",
            "source": body,
            // ADR 0082: an MCP save is the agent's, never the connection's own
            // `repl`/human author. `respond_only_to` matches every field, so
            // this fails if the attribution is dropped.
            "author": "mcp:save_method",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"class": "Counter", "selector": "at:put:"}}),
    ))
    .await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "#at:put:".to_string(),
            body: body.to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    assert_ne!(result.is_error, Some(true), "{}", call_text(&result));
    assert_eq!(call_text(&result), "Counter");
}

#[tokio::test]
async fn save_method_with_class_side_sends_side_class() {
    // BT-5165: `side: "class"` reaches the workspace as `side` in the request.
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "save-method",
            "class": "Counter",
            "selector": "ofSize:",
            "source": "ofSize: n => n",
            "side": "class",
            "author": "mcp:save_method",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"class": "Counter", "selector": "ofSize:"}}),
    ))
    .await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "ofSize:".to_string(),
            body: "ofSize: n => n".to_string(),
            side: Some(MethodSide::Class),
            base_version: None,
        }))
        .await
        .unwrap();
    assert_ne!(result.is_error, Some(true), "{}", call_text(&result));
}

fn save_increment(base_version: Option<&str>) -> Parameters<SaveMethodParams> {
    Parameters(SaveMethodParams {
        class: "Counter".to_string(),
        selector: "increment".to_string(),
        body: "increment => 1".to_string(),
        side: None,
        base_version: base_version.map(str::to_string),
    })
}

#[tokio::test]
async fn read_method_answers_the_source_and_its_version() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "browse-method-source",
            "class": "Counter",
            "side": "class",
            "selector": "at:put:",
        }),
        serde_json::json!({"value": {"source": "class at: k put: v => v", "version": "abc"}}),
    ))
    .await;
    let result = mcp
        .read_method(Parameters(ReadMethodParams {
            class: "Counter".to_string(),
            selector: "#at:put:".to_string(),
            side: Some(MethodSide::Class),
        }))
        .await
        .unwrap();
    assert_eq!(
        call_text(&result),
        "class at: k put: v => v\n\nVersion: abc"
    );
}

#[tokio::test]
async fn read_method_without_source_says_why_and_answers_the_version_of_a_new_method() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": {"source": null, "version": "none"}
    })))
    .await;
    let result = mcp
        .read_method(Parameters(ReadMethodParams {
            class: "Counter".to_string(),
            selector: "fresh".to_string(),
            side: None,
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(text.contains("no source for fresh of its own"), "{text}");
    assert!(text.ends_with("Version: none"), "{text}");
}

#[tokio::test]
async fn save_method_sends_the_base_version_and_answers_the_new_one() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "save-method",
            "class": "Counter",
            "selector": "increment",
            "source": "increment => 1",
            "author": "mcp:save_method",
            "author_kind": "agent",
            "base_version": "abc"
        }),
        serde_json::json!({"value": {"class": "Counter", "version": "def", "replaced": "abc"}}),
    ))
    .await;
    let result = mcp.save_method(save_increment(Some("abc"))).await.unwrap();
    assert_eq!(call_text(&result), "Counter\nVersion: def");
}

#[tokio::test]
async fn save_method_without_a_base_version_says_when_it_replaced_a_method() {
    for (replaced, noted) in [("abc", true), ("none", false)] {
        let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
            "value": {"class": "Counter", "version": "def", "replaced": replaced}
        })))
        .await;
        let result = mcp.save_method(save_increment(None)).await.unwrap();
        let text = call_text(&result);
        assert_eq!(text.contains("without checking"), noted, "{text}");
    }
}

#[tokio::test]
async fn save_method_refused_as_stale_says_what_to_do() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "error"],
        "error": "Counter>>increment has changed since this edit was started",
        "error_kind": "stale_edit"
    })))
    .await;
    let result = mcp.save_method(save_increment(Some("old"))).await.unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(
        text.contains("has changed") && text.contains("read_method"),
        "{text}"
    );
}

fn change_counter_comment(base_version: &str) -> Parameters<ChangeClassCommentParams> {
    Parameters(ChangeClassCommentParams {
        class: "Counter".to_string(),
        comment: "Counts.\n\nFrom 0.".to_string(),
        base_version: base_version.to_string(),
    })
}

#[tokio::test]
async fn read_class_answers_the_definition_and_the_comment_with_its_version() {
    for (comment, version, shown) in [
        (serde_json::json!("Counts."), "abc", "Comment:\nCounts."),
        (serde_json::Value::Null, "none", "No comment."),
    ] {
        let (_fake, mcp) = fake_mcp(respond_only_to(
            serde_json::json!({"op": "browse-class-definition", "class": "Counter"}),
            serde_json::json!({"value": {
                "definition": "Actor subclass: Counter\n  state: n = 0",
                "comment": comment,
                "comment_version": version
            }}),
        ))
        .await;
        let result = mcp
            .read_class(Parameters(ReadClassParams {
                class: "Counter".to_string(),
            }))
            .await
            .unwrap();
        assert_eq!(
            call_text(&result),
            format!(
                "Actor subclass: Counter\n  state: n = 0\n\n{shown}\n\nComment version: {version}"
            )
        );
    }
}

#[tokio::test]
async fn change_class_comment_sends_the_text_and_answers_the_new_version() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "save-class-comment",
            "class": "Counter",
            "comment": "Counts.\n\nFrom 0.",
            "author": "mcp:change_class_comment",
            "author_kind": "agent",
            "base_version": "abc"
        }),
        serde_json::json!({"value": {
            "class": "Counter", "version": "def", "replaced": "abc", "warnings": ["not written"]
        }}),
    ))
    .await;
    let result = mcp
        .change_class_comment(change_counter_comment("abc"))
        .await
        .unwrap();
    assert_eq!(
        call_text(&result),
        "Comment of Counter changed\nVersion: def\nWarning: not written"
    );
}

#[test]
fn change_class_comment_needs_the_version_that_the_edit_started_from() {
    let error = serde_json::from_value::<ChangeClassCommentParams>(serde_json::json!({
        "class": "Counter", "comment": "Counts."
    }))
    .unwrap_err();
    assert!(error.to_string().contains("base_version"), "{error}");
}

#[tokio::test]
async fn change_class_comment_refused_as_stale_says_what_to_do() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "error"],
        "error": "The comment of Counter has changed since this edit was started",
        "error_kind": "stale_edit"
    })))
    .await;
    let result = mcp
        .change_class_comment(change_counter_comment("old"))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(
        text.contains("has changed") && text.contains("read_class"),
        "{text}"
    );
}

#[test]
fn method_side_deserializes_lowercase_and_defaults_to_instance() {
    let p: SaveMethodParams = serde_json::from_value(serde_json::json!({
        "class": "C", "selector": "s", "body": "1", "side": "class"
    }))
    .unwrap();
    assert_eq!(p.side, Some(MethodSide::Class));
    let p: TryMethodParams = serde_json::from_value(serde_json::json!({
        "class": "C", "selector": "s", "body": "1"
    }))
    .unwrap();
    assert_eq!(p.side.unwrap_or_default(), MethodSide::Instance);
}

/// BT-7274: the tools that used to evaluate a message send their own operation,
/// with the names and the body as params.
#[tokio::test]
async fn try_method_on_the_class_side_sends_try_method() {
    let body = "\"he said {x}\" \\ ^1";
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "try-method",
            "class": "Counter",
            "selector": "answer",
            "source": body,
            "side": "class",
            "author": "mcp:try_method",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": "Counter class"}),
    ))
    .await;
    let result = mcp
        .try_method(Parameters(TryMethodParams {
            class: "Counter".to_string(),
            selector: "#answer".to_string(),
            body: body.to_string(),
            side: Some(MethodSide::Class),
        }))
        .await
        .unwrap();
    assert_eq!(
        call_text(&result),
        "Counter class\nThe method has a new version now: before 'save_method' with 'base_version', call 'read_method' again."
    );
}

#[tokio::test]
async fn save_class_dispatches_the_save_class_op_with_structured_params() {
    let source = "Object subclass: Greeter\n  greet => \"hi {name}\"";
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "save-class",
            "source": source,
            "path": "src/greeter.bt",
            "author": "mcp:save_class",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"path": "src/greeter.bt"}}),
    ))
    .await;
    let result = mcp
        .save_class(Parameters(SaveClassParams {
            source: source.to_string(),
            path: "src/greeter.bt".to_string(),
        }))
        .await
        .unwrap();
    assert_ne!(result.is_error, Some(true), "{}", call_text(&result));
    assert_eq!(call_text(&result), "New class queued for src/greeter.bt");
}

#[tokio::test]
async fn save_method_reports_changelog_warnings() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": {
            "class": "Counter",
            "selector": "inc",
            "warnings": ["The change is live but ChangeLog append failed"]
        }
    })))
    .await;
    let result = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "inc".to_string(),
            body: "1".to_string(),
            side: None,
            base_version: None,
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(text.starts_with("Counter"), "{text}");
    assert!(
        text.contains("Warning: The change is live but ChangeLog append failed"),
        "{text}"
    );
}

/// BT-7486: the agent goes on with the text that was recorded.
#[tokio::test]
async fn a_save_answers_the_recorded_text_when_it_is_another() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": {"class": "Counter", "path": "src/x.bt", "version": "v2", "source": "inc => 1\n"}
    })))
    .await;
    let saved = mcp
        .save_method(Parameters(SaveMethodParams {
            class: "Counter".to_string(),
            selector: "inc".to_string(),
            body: "inc=>1".to_string(),
            side: None,
            base_version: Some("v1".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(
        call_text(&saved),
        "Counter\nVersion: v2\nThe recorded text is laid out differently:\ninc => 1"
    );
    let created = mcp
        .save_class(Parameters(SaveClassParams {
            source: "x".to_string(),
            path: "src/x.bt".to_string(),
        }))
        .await
        .unwrap();
    assert!(call_text(&created).ends_with("laid out differently:\ninc => 1"));
}

#[tokio::test]
async fn save_class_reports_changelog_warnings() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "value": {"path": "src/greeter.bt", "warnings": ["ChangeLog append failed: disk full"]}
    })))
    .await;
    let result = mcp
        .save_class(Parameters(SaveClassParams {
            source: "Object subclass: Greeter".to_string(),
            path: "src/greeter.bt".to_string(),
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(
        text.contains("New class queued for src/greeter.bt"),
        "{text}"
    );
    assert!(
        text.contains("Warning: ChangeLog append failed: disk full"),
        "{text}"
    );
}

#[tokio::test]
async fn try_method_success_and_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let ok = mcp
        .try_method(Parameters(TryMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "1".to_string(),
            side: None,
        }))
        .await
        .unwrap();
    assert!(call_text(&ok).contains("ephemeral"));

    let (_fake2, mcp2) = fake_mcp(respond_error("compile error")).await;
    let error = mcp2
        .try_method(Parameters(TryMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "bogus".to_string(),
            side: None,
        }))
        .await
        .unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn save_class_success() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .save_class(Parameters(SaveClassParams {
            source: "Object subclass: Greeter\n  greet => \"hi\"".to_string(),
            path: "src/greeter.bt".to_string(),
        }))
        .await
        .unwrap();
    assert!(call_text(&result).contains("src/greeter.bt"));
}

#[tokio::test]
async fn save_class_rejects_empty_path_and_source() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let empty_path = mcp
        .save_class(Parameters(SaveClassParams {
            source: "Object subclass: Greeter".to_string(),
            path: String::new(),
        }))
        .await
        .expect_err("empty path should be rejected");
    assert!(empty_path.message.contains("path"));

    let (_fake2, mcp2) = fake_mcp(respond(serde_json::json!({}))).await;
    let empty_source = mcp2
        .save_class(Parameters(SaveClassParams {
            source: String::new(),
            path: "src/greeter.bt".to_string(),
        }))
        .await
        .expect_err("empty source should be rejected");
    assert!(empty_source.message.contains("source"));
}

#[tokio::test]
async fn save_class_error() {
    let (_fake, mcp) = fake_mcp(respond_error("already exists")).await;
    let result = mcp
        .save_class(Parameters(SaveClassParams {
            source: "Object subclass: Greeter".to_string(),
            path: "src/greeter.bt".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

// --- remove_method / remove_class / rename_class / rename_method ---

/// BT-5728: the plain removal is the `remove-method` operation with the names
/// as params, recorded as the agent's; nothing is evaluated.
#[tokio::test]
async fn remove_method_dispatches_the_remove_method_op() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "remove-method",
            "class": "Counter",
            "selector": "increment",
            "author": "mcp:remove_method",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"class": "Counter", "selector": "increment", "side": "instance"}}),
    ))
    .await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Counter".to_string(),
            selector: "#increment".to_string(),
            if_absent: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
    assert!(call_text(&result).contains("Method Counter>>#increment removed"));
}

/// BT-5802: with `if_absent` the removal is still the `remove-method`
/// operation; a `selector_not_found` reply evaluates the fallback code on its
/// own and answers its value. Nothing builds `removeSelector:ifAbsent:`.
#[tokio::test]
async fn remove_method_with_if_absent_sends_the_op_then_evaluates_the_fallback() {
    let (_fake, mcp) = fake_mcp(Box::new(|req: &serde_json::Value| {
        match (req["op"].as_str(), req.get("code").and_then(|v| v.as_str())) {
            (Some("remove-method"), _)
                if req["class"] == "Counter" && req["selector"] == "bogus" =>
            {
                serde_json::json!({
                    "status": ["done", "error"],
                    "error": "Counter does not define #bogus locally",
                    "error_kind": "selector_not_found"
                })
            }
            (Some("eval"), Some("[\"not found\"\n] value")) => serde_json::json!({"value": "\"not found\""}),
            _ => serde_json::json!({"status": ["done", "error"], "error": format!("unexpected: {req}")}),
        }
    }))
    .await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Counter".to_string(),
            selector: "bogus".to_string(),
            if_absent: Some("\"not found\"".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
    assert!(
        call_text(&result).contains("not found"),
        "{}",
        call_text(&result)
    );
}

/// A blank `if_absent` is an empty block (answering nil), as `ifAbsent: []`
/// was, instead of an empty expression.
#[tokio::test]
async fn remove_method_with_blank_if_absent_answers_nil() {
    let (_fake, mcp) = fake_mcp(Box::new(|req: &serde_json::Value| {
        match (req["op"].as_str(), req.get("code").and_then(|v| v.as_str())) {
            (Some("remove-method"), _) => serde_json::json!({
                "status": ["done", "error"],
                "error": "Counter does not define #bogus locally",
                "error_kind": "selector_not_found"
            }),
            (Some("eval"), Some("[\n] value")) => serde_json::json!({"value": "nil"}),
            _ => serde_json::json!({"status": ["done", "error"], "error": format!("unexpected: {req}")}),
        }
    }))
    .await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Counter".to_string(),
            selector: "bogus".to_string(),
            if_absent: Some(String::new()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
}

/// A removal that succeeds never evaluates `if_absent`.
#[tokio::test]
async fn remove_method_with_if_absent_skips_the_fallback_when_removed() {
    let (_fake, mcp) = fake_mcp(Box::new(|req: &serde_json::Value| {
        if req["op"] == "remove-method" {
            serde_json::json!({"value": {"class": "Counter", "selector": "increment", "side": "instance"}})
        } else {
            serde_json::json!({"status": ["done", "error"], "error": format!("unexpected: {req}")})
        }
    }))
    .await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            if_absent: Some("nil".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false), "{}", call_text(&result));
    assert!(call_text(&result).contains("Method Counter>>#increment removed"));
}

/// Any refusal other than an absent selector is the tool's error, fallback or
/// not: `if_absent` answers `selector_not_found` only.
#[tokio::test]
async fn remove_method_with_if_absent_reports_other_refusals() {
    let (_fake, mcp) = fake_mcp(Box::new(|req: &serde_json::Value| {
        if req["op"] == "remove-method" {
            serde_json::json!({
                "status": ["done", "error"],
                "error": "Class not found: Nope",
                "error_kind": "class_not_found"
            })
        } else {
            serde_json::json!({"value": "fallback ran"})
        }
    }))
    .await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Nope".to_string(),
            selector: "bogus".to_string(),
            if_absent: Some("nil".to_string()),
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(!call_text(&result).contains("fallback ran"));
}

#[tokio::test]
async fn remove_method_error() {
    let (_fake, mcp) = fake_mcp(respond_error("selector_not_found")).await;
    let result = mcp
        .remove_method(Parameters(RemoveMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            if_absent: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

#[tokio::test]
async fn remove_class_dispatches_the_remove_class_op() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "remove-class",
            "class": "Counter",
            "author": "mcp:remove_class",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"class": "Counter", "flushable": true}}),
    ))
    .await;
    let ok = mcp
        .remove_class(Parameters(RemoveClassParams {
            class: "Counter".to_string(),
        }))
        .await
        .unwrap();
    let text = call_text(&ok);
    assert!(
        text.contains("Counter (remove-class) (flushable)"),
        "{text}"
    );
    assert!(text.contains("not yet flushed"));
    assert!(text.contains("Workspace: "), "names the workspace");

    let (_fake2, mcp2) = fake_mcp(respond_error("sealed class")).await;
    let error = mcp2
        .remove_class(Parameters(RemoveClassParams {
            class: "Object".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn rename_class_dispatches_the_rename_class_op() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "rename-class",
            "class": "Counter",
            "new_name": "Accumulator",
            "author": "mcp:rename_class",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {"class": "Accumulator", "old_class": "Counter"}}),
    ))
    .await;
    let ok = mcp
        .rename_class(Parameters(RenameClassParams {
            class: "Counter".to_string(),
            new_name: "Accumulator".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(ok.is_error, Some(false), "{}", call_text(&ok));
    assert!(call_text(&ok).contains("Counter renamed to Accumulator"));

    let (_fake2, mcp2) = fake_mcp(respond_error("name collision")).await;
    let error = mcp2
        .rename_class(Parameters(RenameClassParams {
            class: "Counter".to_string(),
            new_name: "Object".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn rename_method_dispatches_the_rename_method_op() {
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({
            "op": "rename-method",
            "class": "Counter",
            "selector": "increment",
            "new_selector": "incrementBy:",
            "author": "mcp:rename_method",
            "author_kind": "agent"
        }),
        serde_json::json!({"value": {
            "class": "Counter", "selector": "incrementBy:", "old_selector": "increment", "side": "instance"
        }}),
    ))
    .await;
    let ok = mcp
        .rename_method(Parameters(RenameMethodParams {
            class: "Counter".to_string(),
            selector: "#increment".to_string(),
            new_selector: "incrementBy:".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(ok.is_error, Some(false), "{}", call_text(&ok));
    assert!(call_text(&ok).contains("Counter>>#increment renamed to #incrementBy:"));

    let (_fake2, mcp2) = fake_mcp(respond_error("selector collision")).await;
    let error = mcp2
        .rename_method(Parameters(RenameMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            new_selector: "value".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(error.is_error, Some(true));
}

// --- flush / list_changes / dirty_methods / precheck_method / recheck_image ---

#[tokio::test]
async fn flush_success_no_filter() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: None,
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .unwrap();
    // BT-5080: the output names the attached workspace.
    assert_eq!(call_text(&result), "Flushed\nWorkspace: (explicit --port)");
}

#[tokio::test]
async fn flush_scoped_by_class_with_confirm_destructive() {
    let (_fake, mcp) = fake_mcp(respond_value(serde_json::json!("1 file written"))).await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: Some("Counter".to_string()),
            file: None,
            kind: None,
            selector: None,
            confirm_destructive: Some(true),
        }))
        .await
        .unwrap();
    assert!(call_text(&result).contains("1 file written"));
}

/// The agent of an IDE may not save: its tool has carried out what was permitted. Without the
/// key of an IDE, or with `save`, it is an ordinary flush.
#[tokio::test]
async fn flush_of_an_ides_agent_uses_the_permit() {
    let held = |access: &str| Some(access.split(',').map(str::to_string).collect::<Vec<_>>());
    for (access, turns, op) in [
        (held("read,change"), Some("k1"), "use-permit"),
        (held("read,change"), None, "flush"),
        (held("read,change,save"), Some("k1"), "flush"),
        (None, Some("k1"), "flush"),
    ] {
        let fake = spawn_fake_repl(Box::new(move |req| {
            assert_eq!(req["op"], op, "{req}");
            if op == "use-permit" {
                assert_eq!(req["kind"], "save");
                assert!(req.get("file").is_none(), "{req}");
            }
            serde_json::json!({"value": {
                "flushed": 1, "files": ["README.md"], "skipped": [], "conflicts": []
            }})
        }))
        .await;
        let terms = crate::client::ConnectionTerms {
            access,
            turns: turns.map(str::to_string),
            ..crate::client::ConnectionTerms::default()
        };
        let client = ReplClient::connect_with_resume(fake.port, "test-cookie", None, None, terms)
            .await
            .unwrap();
        let mcp = BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined);
        let result = mcp
            .flush(Parameters(FlushParams {
                class: None,
                file: Some("README.md".to_string()),
                kind: None,
                selector: None,
                confirm_destructive: None,
            }))
            .await
            .unwrap();
        assert_ne!(result.is_error, Some(true), "{}", call_text(&result));
        assert!(call_text(&result).contains("README.md"));
    }
}

/// A `flush` request carries the scope and the confirmation as structured
/// params and nothing is evaluated: only the exact request gets a good reply.
#[tokio::test]
async fn flush_dispatches_the_flush_op_with_structured_params() {
    let summary = serde_json::json!({
        "flushed": 0,
        "files": [],
        "skipped": [{"seq": 2, "class": "Gone", "reason": "destructive"}],
        "conflicts": []
    });
    let (_fake, mcp) = fake_mcp(respond_only_to(
        serde_json::json!({"op": "flush"}),
        serde_json::json!({"value": summary.clone()}),
    ))
    .await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: None,
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .unwrap();
    assert_ne!(result.is_error, Some(true), "{}", call_text(&result));
    // A withheld destructive entry is visible in the answer.
    assert!(call_text(&result).contains("\"reason\":\"destructive\""));

    for (params, expected) in [
        (
            FlushParams {
                class: Some("Counter".to_string()),
                file: None,
                kind: None,
                selector: None,
                confirm_destructive: Some(true),
            },
            serde_json::json!({
                "op": "flush", "class": "Counter", "confirm_destructive": true
            }),
        ),
        (
            FlushParams {
                class: None,
                file: Some("src/counter.bt".to_string()),
                kind: None,
                selector: None,
                confirm_destructive: Some(false),
            },
            serde_json::json!({"op": "flush", "file": "src/counter.bt"}),
        ),
        (
            FlushParams {
                class: None,
                file: None,
                kind: Some("#'new-class'".to_string()),
                selector: None,
                confirm_destructive: None,
            },
            serde_json::json!({"op": "flush", "kind": "new-class"}),
        ),
        (
            FlushParams {
                class: None,
                file: None,
                kind: None,
                selector: None,
                confirm_destructive: Some(true),
            },
            serde_json::json!({"op": "flush", "confirm_destructive": true}),
        ),
    ] {
        let (_fake, mcp) = fake_mcp(respond_only_to(
            expected.clone(),
            serde_json::json!({"value": summary.clone()}),
        ))
        .await;
        let result = mcp.flush(Parameters(params)).await.unwrap();
        assert_ne!(
            result.is_error,
            Some(true),
            "{expected}: {}",
            call_text(&result)
        );
    }
}

#[tokio::test]
async fn a_partial_flush_says_so_first() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"value": {
        "flushed": 1, "files": ["src/a.bt"], "skipped": [],
        "conflicts": [{"file": "src/b.bt", "reason": "source_file_unreadable", "seqs": [2]}]
    }})))
    .await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: None,
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .unwrap();
    let text = call_text(&result);
    assert!(
        text.starts_with(
            "Partial flush: 1 conflict(s); the files below were not written:\n  \
             conflict: src/b.bt (source_file_unreadable)\n"
        ),
        "{text}"
    );
    assert!(text.contains("  written: src/a.bt\n"), "{text}");
}

#[tokio::test]
async fn flush_scoped_by_kind() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: Some("new-class".to_string()),
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(false));
}

/// BT-5297: a selector scope is sent as the op's `selector` param, alone or
/// with its class; `#` and quotes are stripped like the `kind` spelling.
#[tokio::test]
async fn flush_selector_scope_dispatches_the_selector_param() {
    let summary = serde_json::json!({"flushed": 1, "files": [], "skipped": [], "conflicts": []});
    for (class, selector, expected) in [
        (
            None,
            "increment",
            serde_json::json!({"op": "flush", "selector": "increment"}),
        ),
        (
            Some("Counter"),
            "#'at:put:'",
            serde_json::json!({"op": "flush", "class": "Counter", "selector": "at:put:"}),
        ),
    ] {
        let (_fake, mcp) = fake_mcp(respond_only_to(
            expected.clone(),
            serde_json::json!({"value": summary.clone()}),
        ))
        .await;
        let result = mcp
            .flush(Parameters(FlushParams {
                class: class.map(str::to_string),
                file: None,
                kind: None,
                selector: Some(selector.to_string()),
                confirm_destructive: None,
            }))
            .await
            .unwrap();
        assert_ne!(
            result.is_error,
            Some(true),
            "{expected}: {}",
            call_text(&result)
        );
    }
}

#[tokio::test]
async fn flush_selector_combines_only_with_class() {
    for (file, kind, selector) in [
        (Some("a.bt"), None, "increment"),
        (None, Some("new-class"), "increment"),
        (None, None, ""),
        (None, None, "#"),
    ] {
        let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"flushed": 1}))).await;
        mcp.flush(Parameters(FlushParams {
            class: None,
            file: file.map(str::to_string),
            kind: kind.map(str::to_string),
            selector: Some(selector.to_string()),
            confirm_destructive: Some(true),
        }))
        .await
        .expect_err("an unreadable or conflicting selector scope should be rejected");
    }
}

#[tokio::test]
async fn flush_rejects_multiple_filters() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .flush(Parameters(FlushParams {
            class: Some("Counter".to_string()),
            file: Some("src/counter.bt".to_string()),
            kind: None,
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .expect_err("class + file together should be rejected");
    assert!(err.message.contains("mutually exclusive"));
}

/// An empty scope used to read as "no scope" and flush every pending change.
#[tokio::test]
async fn flush_rejects_an_empty_scope() {
    // The fake answers anything, so a request that reached it would succeed.
    for (class, file, kind, name) in [
        (Some(""), None, None, "class"),
        (None, Some(""), None, "file"),
        (None, None, Some(""), "kind"),
    ] {
        let (_fake, mcp) = fake_mcp(respond(serde_json::json!({"flushed": 1}))).await;
        let err = mcp
            .flush(Parameters(FlushParams {
                class: class.map(str::to_string),
                file: file.map(str::to_string),
                kind: kind.map(str::to_string),
                selector: None,
                confirm_destructive: Some(true),
            }))
            .await
            .expect_err("an empty scope should be rejected");
        assert!(
            err.message.contains(name) && err.message.contains("empty"),
            "{}",
            err.message
        );
    }
}

#[tokio::test]
async fn flush_rejects_invalid_kind() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let err = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: Some("bad kind!".to_string()),
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .expect_err("kind with punctuation should be rejected");
    assert!(err.message.contains("identifier"));
}

#[tokio::test]
async fn flush_error() {
    let (_fake, mcp) = fake_mcp(respond_error("conflict")).await;
    let result = mcp
        .flush(Parameters(FlushParams {
            class: None,
            file: None,
            kind: None,
            selector: None,
            confirm_destructive: None,
        }))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
}

fn changelog_entry(seq: u64, selector: &str, over: &serde_json::Value) -> serde_json::Value {
    let mut entry = serde_json::json!({
        "seq": seq, "className": "Counter", "selector": selector, "kind": "instance",
        "side": "instance", "intent": "durable", "flushable": true, "authorKind": "agent",
        "sourceFile": null, "active": true, "shadowed": false, "clean": false,
        "diff": "+  value => 1\n",
    });
    for (key, value) in over.as_object().into_iter().flatten() {
        entry[key.as_str()] = value.clone();
    }
    entry
}

#[tokio::test]
async fn list_changes_and_dirty_methods_read_the_changes_op() {
    let reply = serde_json::json!({
        "entries": [
            changelog_entry(1, "saved", &serde_json::json!({"active": false})),
            changelog_entry(2, "value", &serde_json::json!({"shadowed": true})),
            changelog_entry(3, "reset", &serde_json::json!({"clean": true})),
            changelog_entry(4, "value", &serde_json::json!({"turn": "5f2c"})),
        ],
        "truncated": false,
        "dirty": {"Counter": ["value"]},
    });
    // Any other operation, `eval` above all, answers an error.
    let (_fake, mcp) = fake_mcp(Box::new(move |req| {
        if req["op"] == "changes" {
            serde_json::json!({"status": ["done"], "value": reply})
        } else {
            serde_json::json!({"status": ["done", "error"], "error": "not a read"})
        }
    }))
    .await;

    let listed = call_text(&mcp.list_changes().await.unwrap());
    let listed: serde_json::Value = serde_json::from_str(&listed).unwrap();
    assert_eq!(
        listed,
        serde_json::json!([{
            "seq": 4, "className": "Counter", "selector": "value", "side": "instance",
            "kind": "instance", "intent": "durable", "authorKind": "agent",
            "turn": "5f2c", "flushable": true, "diff": "+  value => 1\n",
        }])
    );
    let dirty = call_text(&mcp.dirty_methods().await.unwrap());
    assert_eq!(dirty, r#"{"Counter":["value"]}"#);
}

#[tokio::test]
async fn list_changes_says_when_entries_were_left_out() {
    let (_fake, mcp) = fake_mcp(respond_value(
        serde_json::json!({"entries": [], "truncated": true, "pending_truncated": true, "dirty": {}}),
    ))
    .await;
    let text = call_text(&mcp.list_changes().await.unwrap());
    assert!(text.contains("may be missing"), "{text}");

    // Only saved entries are missing.
    let (_fake, mcp) = fake_mcp(respond_value(
        serde_json::json!({"entries": [], "truncated": true, "pending_truncated": false, "dirty": {}}),
    ))
    .await;
    assert_eq!(call_text(&mcp.list_changes().await.unwrap()), "No changes");
}

#[tokio::test]
async fn list_changes_leaves_out_the_oldest_diffs_of_a_long_list() {
    let entries: Vec<_> = (1..=3)
        .map(|seq| {
            changelog_entry(
                seq,
                "value",
                &serde_json::json!({"diff": "x".repeat(25_000)}),
            )
        })
        .collect();
    let (_fake, mcp) = fake_mcp(respond_value(
        serde_json::json!({"entries": entries, "truncated": false, "pending_truncated": false, "dirty": {}}),
    ))
    .await;
    let text = call_text(&mcp.list_changes().await.unwrap());
    let (list, note) = text.split_once('\n').unwrap();
    let list: serde_json::Value = serde_json::from_str(list).unwrap();
    assert_eq!(list[0]["diffOmitted"], true);
    assert!(list[0]["diff"].is_null());
    assert!(list[1]["diff"].is_string() && list[2]["diff"].is_string());
    assert!(note.contains("1 of the older entries"), "{note}");
}

/// The IDE's front checks the path of `read_file`, and never sees the answer to
/// `list_changes`: text of a file in it could be of one that the person closed.
#[tokio::test]
async fn list_changes_names_a_file_without_its_text() {
    let entry = serde_json::json!({
        "seq": 1, "kind": "file", "file": "secrets/prod.yaml", "active": true,
        "shadowed": false, "clean": false, "diff": "-key: old\n+key: hunter2",
        "textBefore": "key: old", "textAfter": "key: hunter2",
    });
    let (_fake, mcp) = fake_mcp(respond_value(
        serde_json::json!({"entries": [entry], "truncated": false, "pending_truncated": false, "dirty": {}}),
    ))
    .await;
    let text = call_text(&mcp.list_changes().await.unwrap());
    assert!(text.contains("secrets/prod.yaml"), "{text}");
    assert!(!text.contains("hunter2") && !text.contains("old"), "{text}");
}

#[tokio::test]
async fn list_changes_keeps_the_newest_diff_whatever_its_size() {
    let entries: Vec<_> = [100, 70_000]
        .iter()
        .zip(1..)
        .map(|(size, seq)| {
            changelog_entry(
                seq,
                "value",
                &serde_json::json!({"diff": "x".repeat(*size)}),
            )
        })
        .collect();
    let (_fake, mcp) = fake_mcp(respond_value(
        serde_json::json!({"entries": entries, "truncated": false, "pending_truncated": false, "dirty": {}}),
    ))
    .await;
    let text = call_text(&mcp.list_changes().await.unwrap());
    let (list, _note) = text.split_once('\n').unwrap();
    let list: serde_json::Value = serde_json::from_str(list).unwrap();
    assert_eq!(list[0]["diffOmitted"], true);
    assert!(list[1]["diff"].is_string());
}

#[tokio::test]
async fn list_changes_success_and_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let ok = mcp.list_changes().await.unwrap();
    assert_eq!(call_text(&ok), "No changes");

    let (_fake2, mcp2) = fake_mcp(respond_error("nope")).await;
    let error = mcp2.list_changes().await.unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn dirty_methods_success_and_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let ok = mcp.dirty_methods().await.unwrap();
    assert_eq!(call_text(&ok), "No dirty methods");

    let (_fake2, mcp2) = fake_mcp(respond_error("nope")).await;
    let error = mcp2.dirty_methods().await.unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn precheck_method_success_and_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let ok = mcp
        .precheck_method(Parameters(PrecheckMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "1".to_string(),
        }))
        .await
        .unwrap();
    assert!(call_text(&ok).contains("no findings"));

    let (_fake2, mcp2) = fake_mcp(respond_error("nope")).await;
    let error = mcp2
        .precheck_method(Parameters(PrecheckMethodParams {
            class: "Counter".to_string(),
            selector: "increment".to_string(),
            body: "1".to_string(),
        }))
        .await
        .unwrap();
    assert_eq!(error.is_error, Some(true));
}

#[tokio::test]
async fn recheck_image_success_and_error() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let ok = mcp.recheck_image().await.unwrap();
    assert!(call_text(&ok).contains("no findings"));

    let (_fake2, mcp2) = fake_mcp(respond_error("nope")).await;
    let error = mcp2.recheck_image().await.unwrap();
    assert_eq!(error.is_error, Some(true));
}

// --- tool_router (the "tool listing" dispatch surface) ---
//
// `#[tool_router]` generates `call_tool`/`list_tools` on `ServerHandler`
// itself, but those need a live `RequestContext<RoleServer>` (a `Peer`
// wired to a real transport) to invoke — plumbing that belongs to rmcp's
// own test suite, not ours. `ToolRouter::list_all`/`get`/`has_route` give
// the same registry data without that transport dependency, so the tool
// list every `#[tool]` method above populates is covered directly.

#[test]
fn tool_router_registers_every_tool_exactly_once() {
    let router = BeamtalkMcp::tool_router();
    let names: Vec<String> = router
        .list_all()
        .iter()
        .map(|t| t.name.to_string())
        .collect();

    let expected = [
        "evaluate",
        "complete",
        "load_project",
        "load_file",
        "inspect",
        "list_actors",
        "supervision_tree",
        "nodes",
        "list_classes",
        "reload_class",
        "docs",
        "unload",
        "interrupt",
        "show_codegen",
        "test",
        "test_result",
        "lint",
        "diagnostic_summary",
        "search_examples",
        "search_classes",
        "enable_tracing",
        "disable_tracing",
        "enable_stats",
        "disable_stats",
        "get_traces",
        "export_traces",
        "actor_stats",
        "describe",
        "list_packages",
        "package_classes",
        "read_method",
        "save_method",
        "try_method",
        "save_class",
        "read_class",
        "read_file",
        "change_class_comment",
        "change_file",
        "remove_method",
        "remove_class",
        "rename_class",
        "rename_method",
        "flush",
        "commit",
        "push",
        "list_changes",
        "dirty_methods",
        "precheck_method",
        "profile",
        "recheck_image",
    ];
    for name in expected {
        assert!(
            names.iter().any(|n| n == name),
            "tool_router should register {name:?}, got {names:?}"
        );
        assert!(router.has_route(name), "has_route({name:?}) should be true");
        assert!(
            router.get(name).is_some(),
            "get({name:?}) should find a Tool"
        );
    }
    assert_eq!(
        names.len(),
        expected.len(),
        "tool_router registered an unexpected tool — update this test's `expected` list \
             alongside any new #[tool] handler, got {names:?}"
    );
}

#[test]
fn tool_router_rejects_unknown_tool_name() {
    let router = BeamtalkMcp::tool_router();
    assert!(!router.has_route("no_such_tool"));
    assert!(router.get("no_such_tool").is_none());
}

// --- ServerHandler::get_info ---

#[test]
fn get_info_advertises_tool_capabilities_and_instructions() {
    // get_info is synchronous and never touches the client, but
    // BeamtalkMcp::new needs one to construct — a disconnected client
    // would work equally well here; reuse fake_mcp's async constructor
    // via a tiny blocking runtime for symmetry with the rest of this
    // module. `fake` is kept alive (unused otherwise) for the same
    // reason every other test holds onto it: dropping it early would
    // abort the listener task that owns the socket.
    let rt = tokio::runtime::Runtime::new().unwrap();
    let (fake, mcp) = rt.block_on(fake_mcp(respond(serde_json::json!({}))));
    let info = mcp.get_info();
    assert!(info.capabilities.tools.is_some());
    assert!(info.instructions.unwrap().contains("evaluate"));
    // BT-4812: server info carries the build identity, not Cargo's bare version.
    let server = info.server_info;
    assert_eq!(server.name, "beamtalk-mcp");
    assert_eq!(
        server.version,
        beamtalk_repl_protocol::handshake::build_id()
    );
    drop(fake);
}

/// With `side` ignored, the instance method of that name would be changed instead.
#[test]
fn the_instance_side_tools_refuse_a_side() {
    let mut args = serde_json::json!({"class": "Foo", "selector": "reset", "side": "class"});
    let error = serde_json::from_value::<RemoveMethodParams>(args.clone()).unwrap_err();
    assert!(
        error.to_string().contains("unknown field `side`"),
        "{error}"
    );
    args["new_selector"] = serde_json::json!("clear");
    let error = serde_json::from_value::<RenameMethodParams>(args.clone()).unwrap_err();
    assert!(
        error.to_string().contains("unknown field `side`"),
        "{error}"
    );
    args.as_object_mut().unwrap().remove("new_selector");
    args["body"] = serde_json::json!("0");
    let error = serde_json::from_value::<PrecheckMethodParams>(args).unwrap_err();
    assert!(
        error.to_string().contains("unknown field `side`"),
        "{error}"
    );
}

/// BT-7372: a request says when its tool call began, but only of a server that was given a key.
#[tokio::test]
async fn a_request_says_when_its_tool_call_began() {
    for turns in [Some("k1"), None] {
        let (sent, mut requests) = tokio::sync::mpsc::unbounded_channel();
        let fake = spawn_fake_repl(Box::new(move |request| {
            let _ = sent.send(request.clone());
            serde_json::json!({"value": 1})
        }))
        .await;
        let repl = ReplClient::connect_with_resume(
            fake.port,
            "test-cookie",
            None,
            None,
            crate::client::ConnectionTerms {
                turns: turns.map(str::to_string),
                ..Default::default()
            },
        )
        .await
        .unwrap();
        let mcp = BeamtalkMcp::new(Arc::new(repl), PathPolicy::Unconfined);
        let (client, server) = serve(mcp).await;
        let now = || {
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_millis()
        };
        let before = now();
        let mut call = rmcp::model::CallToolRequestParams::new("evaluate");
        call.arguments = serde_json::json!({"code": "1"}).as_object().cloned();
        client.call_tool(call).await.unwrap();
        let request = requests.recv().await.unwrap();
        assert_eq!(request["op"], "eval");
        let began = request
            .get("call_began_ms")
            .and_then(serde_json::Value::as_u64);
        if turns.is_some() {
            let began = u128::from(began.unwrap());
            assert!((before..=now()).contains(&began), "{began}");
        } else {
            assert_eq!(began, None);
        }
        client.cancel().await.unwrap();
        server.abort();
    }
}

#[tokio::test]
async fn read_file_answers_the_version_and_the_text() {
    for (unsaved, note) in [(false, ""), (true, "\nIts change isn't saved yet.")] {
        let (_fake, mcp) = fake_mcp(respond_only_to(
            serde_json::json!({"op": "read-file", "path": "docs/guide.md"}),
            serde_json::json!({"value": {
                "path": "docs/guide.md", "text": "# Guide\n", "version": "abc", "unsaved": unsaved
            }}),
        ))
        .await;
        let result = mcp.read_file(read_guide(None)).await.unwrap();
        assert_eq!(
            call_text(&result),
            format!("Version: abc{note}\n\n# Guide\n")
        );
    }
}

/// Each part goes on where the one before it ended, and together they are the file.
#[tokio::test]
async fn read_file_answers_a_long_text_in_parts() {
    let whole = "a line with an é\n".repeat(9_000);
    let value = serde_json::json!({"text": whole, "version": "abc", "unsaved": false});
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({ "value": value }))).await;
    let mut from_line = None;
    let mut read = String::new();
    loop {
        let result = mcp.read_file(read_guide(from_line)).await.unwrap();
        let text = call_text(&result);
        let (notes, part) = text.split_once("\n\n").unwrap();
        assert!(part.len() <= 60_000);
        read.push_str(part);
        let Some((_, next)) = notes.split_once("from_line ") else {
            break;
        };
        from_line = Some(next.trim_end_matches('.').parse().unwrap());
    }
    assert!(from_line.is_some());
    assert_eq!(read, whole);
    let result = mcp.read_file(read_guide(Some(9_999))).await.unwrap();
    assert_eq!(call_text(&result), "Version: abc\n\n");
}

fn read_guide(from_line: Option<usize>) -> Parameters<ReadFileParams> {
    Parameters(ReadFileParams {
        path: "docs/guide.md".to_string(),
        from_line,
    })
}

#[tokio::test]
async fn change_file_sends_a_passage_or_the_whole_text() {
    for (old_text, base_version, sent) in [
        (
            Some("old"),
            Some("abc"),
            serde_json::json!({"old_text": "old", "new_text": "new", "base_version": "abc"}),
        ),
        (None, None, serde_json::json!({"text": "new"})),
    ] {
        let mut request = serde_json::json!({
            "op": "save-file",
            "path": "docs/guide.md",
            "author": "mcp:change_file",
            "author_kind": "agent"
        });
        request
            .as_object_mut()
            .unwrap()
            .extend(sent.as_object().unwrap().clone());
        let (_fake, mcp) = fake_mcp(respond_only_to(
            request,
            serde_json::json!({"value": {
                "path": "docs/guide.md", "version": "def", "unsaved": true
            }}),
        ))
        .await;
        let result = mcp
            .change_file(change_guide(old_text, base_version))
            .await
            .unwrap();
        assert_eq!(
            call_text(&result),
            "docs/guide.md changed, not saved yet: programs and tests read the old text until \
             then.\nVersion: def"
        );
    }
}

#[tokio::test]
async fn change_file_refused_as_stale_says_what_to_do() {
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({
        "status": ["done", "error"],
        "error": "docs/guide.md has changed since this edit was started",
        "error_kind": "stale_edit"
    })))
    .await;
    let result = mcp
        .change_file(change_guide(None, Some("old")))
        .await
        .unwrap();
    assert_eq!(result.is_error, Some(true));
    let text = call_text(&result);
    assert!(
        text.contains("has changed") && text.contains("read_file"),
        "{text}"
    );
}

fn change_guide(
    old_text: Option<&str>,
    base_version: Option<&str>,
) -> Parameters<ChangeFileParams> {
    Parameters(ChangeFileParams {
        path: "docs/guide.md".to_string(),
        old_text: old_text.map(str::to_string),
        new_text: "new".to_string(),
        base_version: base_version.map(str::to_string),
    })
}

/// `commit` is for the agent of an IDE, and only what was permitted is carried out. The answer
/// says what a hook made of it.
#[tokio::test]
async fn commit_uses_the_permit_and_says_what_a_hook_changed() {
    let params = || {
        Parameters(CommitParams {
            message: "Fix it".to_string(),
            files: vec!["src/a.bt".to_string()],
            new_branch: None,
        })
    };
    let answer = |differs: serde_json::Value| {
        serde_json::json!({"value": {
            "branch": "fix/it", "commit": "0123456789abcdef", "files": ["src/a.bt"],
            "hook": null, "differs": differs
        }})
    };
    let agent = crate::client::ConnectionTerms {
        access: Some(vec!["read".to_string(), "change".to_string()]),
        turns: Some("k1".to_string()),
        ..crate::client::ConnectionTerms::default()
    };
    for (differs, words) in [
        (
            serde_json::Value::Null,
            vec!["Committed 0123456789ab on fix/it: src/a.bt"],
        ),
        (
            serde_json::json!({"files": ["src/b.bt"], "message": true}),
            vec![
                "isn't what was allowed",
                "differ: src/b.bt.",
                "message is another",
            ],
        ),
    ] {
        let reply = answer(differs);
        let fake = spawn_fake_repl(Box::new(move |req| {
            assert_eq!(req["op"], "use-permit", "{req}");
            assert_eq!(req["kind"], "commit");
            assert!(req.get("files").is_none(), "{req}");
            reply.clone()
        }))
        .await;
        let client =
            ReplClient::connect_with_resume(fake.port, "test-cookie", None, None, agent.clone())
                .await
                .unwrap();
        let mcp = BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined);
        let result = mcp.commit(params()).await.unwrap();
        for word in words {
            assert!(call_text(&result).contains(word), "{}", call_text(&result));
        }
    }

    let (_fake, mcp) = fake_mcp(Box::new(|req| panic!("nothing is sent: {req}"))).await;
    let result = mcp.commit(params()).await.unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("Use git"));
}

/// So is `push`. The answer has the page on which the person opens the pull request.
#[tokio::test]
async fn push_uses_the_permit_and_answers_the_page() {
    let params = || {
        Parameters(PushParams {
            title: Some("Fix it".to_string()),
            text: None,
        })
    };
    let agent = crate::client::ConnectionTerms {
        access: Some(vec!["read".to_string(), "change".to_string()]),
        turns: Some("k1".to_string()),
        ..crate::client::ConnectionTerms::default()
    };
    let page = "https://github.com/ada/bank/compare/main...fix/it?expand=1";
    for (page, left_out, words) in [
        (
            serde_json::json!(page),
            false,
            vec![
                "Pushed fix/it to origin at https://github.com/ada/bank.git",
                "New commits there: 2",
                page,
            ],
        ),
        (serde_json::json!(page), true, vec![page, "too long"]),
        (serde_json::Value::Null, false, vec!["No page"]),
    ] {
        let reply = serde_json::json!({"value": {
            "branch": "fix/it", "remote": "origin", "commits": 2,
            "address": "https://github.com/ada/bank.git",
            "page": page, "text_left_out": left_out
        }});
        let fake = spawn_fake_repl(Box::new(move |req| {
            assert_eq!(req["op"], "use-permit", "{req}");
            assert_eq!(req["kind"], "push");
            assert!(req.get("title").is_none(), "{req}");
            reply.clone()
        }))
        .await;
        let client =
            ReplClient::connect_with_resume(fake.port, "test-cookie", None, None, agent.clone())
                .await
                .unwrap();
        let mcp = BeamtalkMcp::new(Arc::new(client), PathPolicy::Unconfined);
        let result = mcp.push(params()).await.unwrap();
        for word in words {
            assert!(call_text(&result).contains(word), "{}", call_text(&result));
        }
        assert_eq!(call_text(&result).contains("too long"), left_out);
    }

    let (_fake, mcp) = fake_mcp(Box::new(|req| panic!("nothing is sent: {req}"))).await;
    let result = mcp.push(params()).await.unwrap();
    assert_eq!(result.is_error, Some(true));
    assert!(call_text(&result).contains("Use git"));
}
