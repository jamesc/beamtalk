// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0082 Phase 3: executeCommand call-builder tests for flush, `save_class`, `precheck_method`, `recheck_image`, `remove_method` (the `remove-method` op and its `ifAbsent` fallback, BT-5802), plus class-name/selector validation and the beamtalk.* command-list constant check.

use super::*;

// ----------------------------------------------------------------------
// ADR 0082 Phase 3: executeCommand expression builder + helpers
// ----------------------------------------------------------------------

#[test]
fn build_flush_with_no_arguments_flushes_everything() {
    assert_eq!(
        flush_request(CMD_FLUSH, &[]),
        serde_json::json!({"op": "flush"})
    );
}

/// The request of a `beamtalk.flush*` command, without its id.
fn flush_request(command: &str, arguments: &[serde_json::Value]) -> serde_json::Value {
    let call = build_command_call(command, arguments).expect("ok");
    assert_eq!(call.op(), "flush");
    let mut request = call.request();
    request.as_object_mut().expect("an object").remove("id");
    request
}

#[test]
fn build_flush_rejects_extra_arguments() {
    let err = build_command_call(CMD_FLUSH, &[serde_json::json!("extra")]).expect_err("err");
    assert!(err.contains("expected no arguments"));
}

#[test]
fn build_flush_class_names_the_class_as_text() {
    // Not as a class reference in an expression: one to a class that was removed
    // raises, and its pending changes could not be written.
    assert_eq!(
        flush_request(CMD_FLUSH_CLASS, &[serde_json::json!("Counter")]),
        serde_json::json!({"op": "flush", "class": "Counter"})
    );
}

#[test]
fn build_flush_class_rejects_lowercase_first_letter() {
    let err =
        build_command_call(CMD_FLUSH_CLASS, &[serde_json::json!("counter")]).expect_err("err");
    assert!(err.contains("must start with an uppercase letter"));
}

#[test]
fn build_flush_class_rejects_special_chars() {
    let err = build_command_call(CMD_FLUSH_CLASS, &[serde_json::json!("Counter; rm -rf /")])
        .expect_err("err");
    assert!(err.contains("invalid character"));
}

#[test]
fn build_flush_class_rejects_empty() {
    let err = build_command_call(CMD_FLUSH_CLASS, &[serde_json::json!("")]).expect_err("err");
    assert!(err.contains("must not be empty"));
}

#[test]
fn build_flush_file_passes_the_path_as_it_is() {
    for path in ["src/counter.bt", "a\\b\"c{d"] {
        assert_eq!(
            flush_request(CMD_FLUSH_FILE, &[serde_json::json!(path)]),
            serde_json::json!({"op": "flush", "file": path})
        );
    }
}

#[test]
fn build_flush_kind_accepts_a_bare_kind_and_a_quoted_symbol() {
    for kind in ["new-class", "#'new-class'"] {
        assert_eq!(
            flush_request(CMD_FLUSH_KIND, &[serde_json::json!(kind)]),
            serde_json::json!({"op": "flush", "kind": "new-class"})
        );
    }
}

#[test]
fn build_flush_kind_rejects_invalid_chars() {
    let err =
        build_command_call(CMD_FLUSH_KIND, &[serde_json::json!("new class")]).expect_err("err");
    assert!(err.contains("must be an identifier"));
}

#[test]
fn save_class_call_sends_the_save_class_op_with_structured_params() {
    // The source travels as a value in the `save-class` request, never as
    // text escaped into a `Workspace newClass:at:` expression (BT-5276).
    let source = "Object subclass: Greeter\n  greet => \"hi {name}\"";
    let path = "src/greeter.bt";
    let call = build_command_call(
        CMD_SAVE_CLASS,
        &[serde_json::json!(source), serde_json::json!(path)],
    )
    .expect("ok");
    assert_eq!(
        call,
        CommandCall::SaveClass {
            source: source.to_string(),
            path: path.to_string()
        }
    );
    let request = call.request();
    assert_eq!(request["op"], "save-class");
    assert_eq!(request["source"], source);
    assert_eq!(request["path"], path);
    assert!(request.get("code").is_none(), "must not be an eval request");
    // BT-5774: the ChangeLog entry names the LSP as its author.
    assert_eq!(request["author"], "lsp");
    assert_eq!(request["author_kind"], "human");
}

#[test]
fn save_class_is_not_an_expression_command() {
    let err = build_command_expression(
        CMD_SAVE_CLASS,
        &[
            serde_json::json!("Object subclass: X"),
            serde_json::json!("src/x.bt"),
        ],
    )
    .expect_err("save-class has no eval expression");
    assert!(err.contains("unknown LSP command"));
}

#[test]
fn other_commands_still_send_eval() {
    let call = build_command_call(CMD_RECHECK_IMAGE, &[]).expect("ok");
    let request = call.request();
    assert_eq!(request["op"], "eval");
    assert_eq!(request["code"], "Workspace recheckImage");
}

#[test]
fn build_save_class_rejects_empty_source() {
    let err = build_command_call(
        CMD_SAVE_CLASS,
        &[serde_json::json!(""), serde_json::json!("src/x.bt")],
    )
    .expect_err("err");
    assert!(err.contains("source"));
}

#[test]
fn build_save_class_rejects_empty_path() {
    let err = build_command_call(
        CMD_SAVE_CLASS,
        &[
            serde_json::json!("Object subclass: X"),
            serde_json::json!(""),
        ],
    )
    .expect_err("err");
    assert!(err.contains("path"));
}

#[test]
fn build_save_class_accepts_object_wrapped_arguments() {
    // LSP clients sometimes pack arguments as `{"source": "...", "path":
    // "..."}` instead of a positional `[source, path]`. The handler
    // accepts either shape.
    let call = build_command_call(
        CMD_SAVE_CLASS,
        &[
            serde_json::json!({"source": "Object subclass: X"}),
            serde_json::json!({"path": "src/x.bt"}),
        ],
    )
    .expect("ok");
    assert_eq!(
        call,
        CommandCall::SaveClass {
            source: "Object subclass: X".to_string(),
            path: "src/x.bt".to_string()
        }
    );
}

#[test]
fn command_warnings_lists_an_eval_replys_warnings() {
    // BT-5776: a compile warning of the command's expression.
    let response: beamtalk_repl_protocol::ReplResponse = serde_json::from_value(
        serde_json::json!({"value": "ok", "warnings": ["unused variable"], "status": ["done"]}),
    )
    .expect("response");
    let call = CommandCall::Eval("Workspace recheckImage".to_string());
    assert_eq!(
        command_warnings(&call, &response),
        vec!["Warning: unused variable".to_string()]
    );
    let save = CommandCall::SaveClass {
        source: "Object subclass: X".to_string(),
        path: "src/x.bt".to_string(),
    };
    let saved: beamtalk_repl_protocol::ReplResponse = serde_json::from_value(
        serde_json::json!({"value": {"path": "src/x.bt", "warnings": ["w1"]}, "status": ["done"]}),
    )
    .expect("response");
    assert_eq!(command_warnings(&save, &saved), vec!["w1".to_string()]);
    // A flush that reloads a moved class reports a protocol recheck's warning so.
    let flush = build_command_call(CMD_FLUSH, &[]).expect("ok");
    assert_eq!(command_warnings(&flush, &saved), vec!["w1".to_string()]);
    // BT-5802: a `remove-method` reply's value warnings too.
    let remove = CommandCall::RemoveMethod {
        class: "Counter".to_string(),
        selector: "inc".to_string(),
        if_absent: None,
    };
    assert_eq!(command_warnings(&remove, &saved), vec!["w1".to_string()]);
}

#[test]
fn flush_conflicts_reports_what_was_not_written() {
    let reply = |conflicts: serde_json::Value| -> beamtalk_repl_protocol::ReplResponse {
        serde_json::from_value(serde_json::json!({
            "value": {"flushed": 1, "files": ["src/a.bt"], "skipped": [], "conflicts": conflicts},
            "status": ["done"]
        }))
        .expect("response")
    };
    let partial = reply(serde_json::json!([
        {"file": "src/b.bt", "reason": "source_file_unreadable", "seqs": [2]}
    ]));
    let text = flush_conflicts(CMD_FLUSH, &partial).expect("a report");
    assert!(text.starts_with("Partial flush: 1 conflict(s)"), "{text}");
    assert!(text.contains("src/b.bt (source_file_unreadable)"), "{text}");
    assert_eq!(
        flush_conflicts(CMD_FLUSH, &reply(serde_json::json!([]))),
        None
    );
    assert_eq!(flush_conflicts("beamtalk.removeMethod", &partial), None);
}

#[test]
fn build_precheck_method_emits_precheck_compile_source_expression() {
    let expr = build_command_expression(
        CMD_PRECHECK_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("getCount"),
            serde_json::json!("getCount => \"nope\""),
        ],
    )
    .expect("ok");
    assert_eq!(
        expr,
        "Counter precheckCompile: #getCount source: \"getCount => \"\"nope\"\"\""
    );
}

#[test]
fn build_precheck_method_accepts_leading_hash_selector() {
    // Mirrors MCP's `precheck_method`: selectors are accepted with or
    // without a leading '#'.
    let expr = build_command_expression(
        CMD_PRECHECK_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("#getCount"),
            serde_json::json!("getCount => \"nope\""),
        ],
    )
    .expect("ok");
    assert_eq!(
        expr,
        "Counter precheckCompile: #getCount source: \"getCount => \"\"nope\"\"\""
    );
}

#[test]
fn build_precheck_method_rejects_bad_class_name() {
    let err = build_command_expression(
        CMD_PRECHECK_METHOD,
        &[
            serde_json::json!("not a class"),
            serde_json::json!("getCount"),
            serde_json::json!("getCount => 1"),
        ],
    )
    .expect_err("err");
    assert!(err.contains("class name"));
}

#[test]
fn build_precheck_method_rejects_bad_selector() {
    let err = build_command_expression(
        CMD_PRECHECK_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("bad selector!"),
            serde_json::json!("getCount => 1"),
        ],
    )
    .expect_err("err");
    assert!(err.contains("selector"));
}

#[test]
fn build_precheck_method_rejects_empty_source() {
    let err = build_command_expression(
        CMD_PRECHECK_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("getCount"),
            serde_json::json!(""),
        ],
    )
    .expect_err("err");
    assert!(err.contains("source"));
}

#[test]
fn build_recheck_image_emits_workspace_recheckimage_expression() {
    let expr = build_command_expression(CMD_RECHECK_IMAGE, &[]).expect("ok");
    assert_eq!(expr, "Workspace recheckImage");
}

#[test]
fn build_recheck_image_rejects_arguments() {
    let err =
        build_command_expression(CMD_RECHECK_IMAGE, &[serde_json::json!("x")]).expect_err("err");
    assert!(err.contains("expected no arguments"));
}

// --- ADR 0112 Phase 4: beamtalk.removeMethod command wiring ---

fn remove_method(class: &str, selector: &str, if_absent: Option<&str>) -> CommandCall {
    CommandCall::RemoveMethod {
        class: class.to_string(),
        selector: selector.to_string(),
        if_absent: if_absent.map(str::to_string),
    }
}

/// BT-5802: the command is the `remove-method` op with the names as params,
/// recorded as the LSP's; nothing is evaluated.
#[test]
fn build_remove_method_sends_the_remove_method_op() {
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[serde_json::json!("Counter"), serde_json::json!("increment")],
    )
    .expect("ok");
    assert_eq!(call, remove_method("Counter", "increment", None));
    let mut request = call.request();
    request.as_object_mut().unwrap().remove("id");
    assert_eq!(
        request,
        serde_json::json!({
            "op": "remove-method",
            "class": "Counter",
            "selector": "increment",
            "author": "lsp",
            "author_kind": "human"
        })
    );
    assert_eq!(call.op(), "remove-method");
}

#[test]
fn build_remove_method_accepts_leading_hash_selector() {
    // Mirrors MCP's `remove_method`: selectors are accepted with or
    // without a leading '#'.
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("#increment"),
        ],
    )
    .expect("ok");
    assert_eq!(call, remove_method("Counter", "increment", None));
}

#[test]
fn build_remove_method_preserves_keyword_selectors() {
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[serde_json::json!("Dict"), serde_json::json!("at:put:")],
    )
    .expect("ok");
    assert_eq!(call, remove_method("Dict", "at:put:", None));
}

/// The third argument is Beamtalk code, kept for the fallback: the request
/// itself is still the op, never a `removeSelector:ifAbsent:` expression.
#[test]
fn build_remove_method_with_if_absent_keeps_the_fallback_code() {
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("bogus"),
            serde_json::json!("\"not found\""),
        ],
    )
    .expect("ok");
    assert_eq!(
        call,
        remove_method("Counter", "bogus", Some("\"not found\""))
    );
    assert_eq!(call.request()["op"], "remove-method");
}

fn reply(json: serde_json::Value) -> beamtalk_repl_protocol::ReplResponse {
    serde_json::from_value(json).unwrap()
}

/// The fallback runs on `selector_not_found` only: not on a success, not on
/// another refusal, and never without `ifAbsent`.
#[test]
fn remove_method_fallback_runs_only_on_selector_not_found() {
    let absent = reply(serde_json::json!({
        "status": ["done", "error"],
        "error": "Counter does not define #bogus locally",
        "error_kind": "selector_not_found"
    }));
    let other = reply(serde_json::json!({
        "status": ["done", "error"],
        "error": "Class not found: Nope",
        "error_kind": "class_not_found"
    }));
    let removed = reply(serde_json::json!({"status": ["done"], "value": {"class": "Counter"}}));

    let with = remove_method("Counter", "bogus", Some("nil"));
    assert_eq!(
        with.fallback(&absent),
        Some(CommandCall::Eval("[nil\n] value".to_string()))
    );
    assert_eq!(with.fallback(&other), None);
    assert_eq!(with.fallback(&removed), None);
    assert_eq!(
        remove_method("Counter", "bogus", None).fallback(&absent),
        None
    );
    assert_eq!(CommandCall::Eval("1".to_string()).fallback(&absent), None);
    // The fallback is a block's body, as in `ifAbsent: [...]`, so a blank one
    // is an empty block (answering nil), never an empty expression.
    assert_eq!(
        remove_method("Counter", "bogus", Some("  ")).fallback(&absent),
        Some(CommandCall::Eval("[  \n] value".to_string()))
    );
}

#[test]
fn build_remove_method_treats_explicit_null_third_argument_as_no_fallback() {
    // Some JSON-RPC clients pad positional arguments with `null` rather
    // than omitting the trailing slot entirely.
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("increment"),
            serde_json::Value::Null,
        ],
    )
    .expect("ok");
    assert_eq!(call, remove_method("Counter", "increment", None));
}

#[test]
fn build_remove_method_rejects_bad_class_name() {
    let err = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!("not a class"),
            serde_json::json!("increment"),
        ],
    )
    .expect_err("err");
    assert!(err.contains("class name"));
}

#[test]
fn build_remove_method_rejects_bad_selector() {
    let err = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!("Counter"),
            serde_json::json!("bad selector!"),
        ],
    )
    .expect_err("err");
    assert!(err.contains("selector"));
}

#[test]
fn build_remove_method_accepts_object_wrapped_arguments() {
    let call = build_command_call(
        CMD_REMOVE_METHOD,
        &[
            serde_json::json!({"class": "Counter"}),
            serde_json::json!({"selector": "increment"}),
        ],
    )
    .expect("ok");
    assert_eq!(call, remove_method("Counter", "increment", None));
}

#[test]
fn build_unknown_command_returns_error() {
    let err = build_command_expression("not.a.real.command", &[]).expect_err("err");
    assert!(err.contains("unknown LSP command"));
}

#[test]
fn validate_class_name_accepts_pascal_case() {
    assert!(validate_class_name("Counter").is_ok());
    assert!(validate_class_name("FooBarBaz").is_ok());
    assert!(validate_class_name("X123").is_ok());
    assert!(validate_class_name("X_y").is_ok());
    assert!(validate_class_name("json@Parser").is_ok());
}

#[test]
fn validate_class_name_rejects_bad_shapes() {
    assert!(validate_class_name("").is_err());
    assert!(validate_class_name("lowercase").is_err());
    assert!(validate_class_name("With Space").is_err());
    assert!(validate_class_name("Bad!").is_err());
    assert!(validate_class_name("123Foo").is_err());
    assert!(validate_class_name("json@parser").is_err());
}

#[test]
fn beamtalk_lsp_commands_list_matches_constants() {
    // Surface-parity drift check fodder: the constants drive the
    // capability list. Verify there are no accidental omissions.
    let listed: HashSet<&str> = BEAMTALK_LSP_COMMANDS.iter().copied().collect();
    assert!(listed.contains(CMD_FLUSH));
    assert!(listed.contains(CMD_FLUSH_CLASS));
    assert!(listed.contains(CMD_FLUSH_FILE));
    assert!(listed.contains(CMD_FLUSH_KIND));
    assert!(listed.contains(CMD_SAVE_CLASS));
    assert!(listed.contains(CMD_PRECHECK_METHOD));
    assert!(listed.contains(CMD_RECHECK_IMAGE));
    assert!(listed.contains(CMD_REMOVE_METHOD));
    assert_eq!(listed.len(), 8);
}
