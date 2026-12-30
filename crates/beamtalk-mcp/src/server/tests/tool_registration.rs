// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tool-router registration checks and the small offline handlers (`diagnostic_summary`, `compute_doc_method_categories`).

use super::*;

// --- tool registration: reload_class replaces reload_module ---

#[test]
fn reload_class_tool_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        tool_names.contains(&"reload_class"),
        "reload_class should be in tool list, found: {tool_names:?}"
    );
    assert!(
        !tool_names.contains(&"reload_module"),
        "reload_module should not be in tool list (replaced by reload_class)"
    );
}

#[test]
fn precheck_method_and_recheck_image_tools_registered() {
    // ADR 0105 Phase 3: surface-parity entries for MCP.
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        tool_names.contains(&"precheck_method"),
        "precheck_method should be in tool list, found: {tool_names:?}"
    );
    assert!(
        tool_names.contains(&"recheck_image"),
        "recheck_image should be in tool list, found: {tool_names:?}"
    );
}

#[test]
fn list_modules_tool_not_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        !tool_names.contains(&"list_modules"),
        "list_modules should not be in tool list (removed in this PR)"
    );
}

// ADR 0081 Phase 6: the get_bindings / clear tools were removed —
// session state is read and reset via `evaluate` (`Session current bindings
// keys`, `Session current clear`).
#[test]
fn session_state_tools_not_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        !tool_names.contains(&"get_bindings"),
        "get_bindings should not be in tool list (removed; use evaluate)"
    );
    assert!(
        !tool_names.contains(&"clear"),
        "clear should not be in tool list (removed; use evaluate)"
    );
}

// --- tool registration: package tools (ADR 0070 Phase 5) ---

#[test]
fn list_packages_tool_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        tool_names.contains(&"list_packages"),
        "list_packages should be in tool list, found: {tool_names:?}"
    );
}

#[test]
fn package_classes_tool_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        tool_names.contains(&"package_classes"),
        "package_classes should be in tool list, found: {tool_names:?}"
    );
}

// --- diagnostic_summary ---

#[test]
fn diagnostic_summary_tool_registered() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    let tool_names: Vec<&str> = tools.iter().map(|t| t.name.as_ref()).collect();
    assert!(
        tool_names.contains(&"diagnostic_summary"),
        "diagnostic_summary should be in tool list, found: {tool_names:?}"
    );
}

#[test]
fn compute_diagnostic_summary_nonexistent_path() {
    let result = compute_diagnostic_summary("/nonexistent/path/that/does/not/exist");
    assert_eq!(result["files_checked"], 0);
    assert_eq!(result["total"], 0);
    assert!(result["error"].is_string());
}

#[test]
fn compute_diagnostic_summary_clean_file() {
    // A well-formed source file should produce a summary with files_checked=1.
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("clean.bt");
    std::fs::write(&file, "Object subclass: Clean\n  class hello => 42\n").unwrap();
    let result = compute_diagnostic_summary(file.to_str().unwrap());
    assert_eq!(result["files_checked"], 1);
    // Total may include some diagnostics from semantic analysis depending
    // on the class environment, but files_checked must be correct.
    assert!(result["total"].is_number());
    assert!(result["type_coverage"]["typed"].is_number());
    assert!(result["type_coverage"]["total"].is_number());
    assert!(result["type_coverage"]["dynamic_percent"].is_number());
}

// --- compute_doc_method_categories ---

#[test]
fn compute_doc_method_categories_groups_by_divider() {
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("counter.bt");
    std::fs::write(
        &file,
        "Object subclass: Counter\n\
             \n\
             \x20\x20// === Construction ===\n\
             \x20\x20class new => self basicNew\n\
             \n\
             \x20\x20// === Arithmetic ===\n\
             \x20\x20increment => self.value := self.value + 1\n",
    )
    .unwrap();

    let result = compute_doc_method_categories(file.to_str().unwrap(), "Counter")
        .expect("categorization should succeed");
    assert_eq!(result["class"], "Counter");
    let categories = result["categories"].as_array().unwrap();
    assert_eq!(categories.len(), 2);
    assert_eq!(categories[0]["name"], "Construction");
    assert_eq!(categories[0]["methods"][0]["selector"], "new");
    assert_eq!(categories[0]["methods"][0]["side"], "class");
    assert_eq!(categories[1]["name"], "Arithmetic");
    assert_eq!(categories[1]["methods"][0]["selector"], "increment");
    assert_eq!(categories[1]["methods"][0]["side"], "instance");
}

#[test]
fn compute_doc_method_categories_no_dividers_is_single_unnamed_category() {
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("plain.bt");
    std::fs::write(&file, "Object subclass: Plain\n  foo => 1\n").unwrap();

    let result = compute_doc_method_categories(file.to_str().unwrap(), "Plain")
        .expect("categorization should succeed");
    let categories = result["categories"].as_array().unwrap();
    assert_eq!(categories.len(), 1);
    assert!(categories[0]["name"].is_null());
}

#[test]
fn compute_doc_method_categories_missing_file_is_none() {
    assert!(compute_doc_method_categories("/nonexistent/path/nope.bt", "Counter").is_none());
}

#[test]
fn compute_doc_method_categories_class_not_found_is_none() {
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("counter.bt");
    std::fs::write(&file, "Object subclass: Counter\n  foo => 1\n").unwrap();

    assert!(compute_doc_method_categories(file.to_str().unwrap(), "NoSuchClass").is_none());
}

// --- BT-5070: every tool declares read-only / destructive annotations ---

#[test]
fn every_tool_declares_read_only_and_destructive_hints() {
    let tools = BeamtalkMcp::tool_router().list_all();
    for t in &tools {
        let a = t
            .annotations
            .as_ref()
            .unwrap_or_else(|| panic!("tool {} has no annotations", t.name));
        let ro = a
            .read_only_hint
            .unwrap_or_else(|| panic!("tool {} has no readOnlyHint", t.name));
        if !ro {
            assert!(
                a.destructive_hint.is_some(),
                "non-read-only tool {} has no destructiveHint",
                t.name
            );
        }
    }
    let hints = |name: &str| {
        let t = tools.iter().find(|t| t.name == name).unwrap();
        let a = t.annotations.as_ref().unwrap();
        (a.read_only_hint, a.destructive_hint)
    };
    assert_eq!(hints("lint").0, Some(true));
    assert_eq!(hints("flush"), (Some(false), Some(true)));
    assert_eq!(hints("remove_class"), (Some(false), Some(true)));
    assert_eq!(hints("export_traces"), (Some(false), Some(true)));
}

#[test]
fn method_tools_say_when_the_body_needs_the_header() {
    let router = BeamtalkMcp::tool_router();
    let tools = router.list_all();
    for name in ["save_method", "try_method", "precheck_method"] {
        let tool = tools
            .iter()
            .find(|t| t.name == name)
            .unwrap_or_else(|| panic!("{name} is not registered"));
        let body = tool.input_schema["properties"]["body"]["description"]
            .as_str()
            .unwrap_or_else(|| panic!("{name} has no body description"));
        for text in [tool.description.as_deref().unwrap_or_default(), body] {
            assert!(
                text.contains("header included") && text.contains("withdraw: amount =>"),
                "{name}: {text}"
            );
        }
    }
}

/// Every agent pays for this text at the start of every session, before it asks
/// anything (BT-7408: it was 40,700 bytes, about 17,000 tokens). Say in a description
/// what one needs in order to choose the tool. The rest belongs in its answer, in an
/// error or in `docs/beamtalk-tooling.md`. Shorten another text before you raise a limit.
#[tokio::test]
async fn the_tool_list_stays_small() {
    const TOTAL: usize = 14_000;
    const ONE_TOOL: usize = 1_100;
    let (_fake, mcp) = fake_mcp(respond(serde_json::json!({}))).await;
    let mut total = mcp.get_info().instructions.unwrap().len();
    for tool in BeamtalkMcp::tool_router().list_all() {
        let size = tool.name.len()
            + tool.description.as_deref().unwrap_or_default().len()
            + serde_json::to_string(&tool.input_schema).unwrap().len();
        assert!(
            size <= ONE_TOOL,
            "{}: {size} bytes, limit {ONE_TOOL}",
            tool.name
        );
        total += size;
    }
    assert!(total <= TOTAL, "all tools: {total} bytes, limit {TOTAL}");
}

/// An optional input is left out, so its schema says nothing of `null` (BT-7490). A client
/// that sends one is still understood.
#[test]
fn an_optional_input_is_described_without_null_but_takes_it() {
    for tool in BeamtalkMcp::tool_router().list_all() {
        let schema = serde_json::to_string(&tool.input_schema).unwrap();
        assert!(!schema.contains("null"), "{}: {schema}", tool.name);
    }
    let params: ReadMethodParams = serde_json::from_value(serde_json::json!({
        "class": "C", "selector": "s", "side": null
    }))
    .unwrap();
    assert!(params.side.is_none());
}

/// The marks for reading and changing don't reach every model, so the words must say it.
#[test]
fn descriptions_say_what_runs_code_or_changes_files() {
    let tools = BeamtalkMcp::tool_router().list_all();
    let text = |name: &str| {
        let tool = tools.iter().find(|t| t.name == name).unwrap();
        format!(
            "{} {}",
            tool.description.as_deref().unwrap_or_default(),
            serde_json::to_string(&tool.input_schema).unwrap()
        )
    };
    for (tool, words) in [
        ("evaluate", "Run Beamtalk code"),
        ("profile", "Run code"),
        ("test", "runs the project's code"),
        ("remove_method", "Beamtalk code to run"),
        ("read_method", "Runs no code"),
        ("read_class", "Runs no code"),
        (
            "change_class_comment",
            "Refused if the comment is no longer",
        ),
        ("precheck_method", "Runs no code"),
        ("flush", "DESTRUCTIVE with confirm_destructive"),
        ("flush", "deletes the .bt file"),
        ("remove_class", "stop its actors"),
        ("remove_class", "confirm_destructive"),
        ("rename_class", "confirm_destructive"),
        ("rename_method", "confirm_destructive"),
        ("unload", "stop its running actors"),
        ("unload", "flush with confirm_destructive deletes its file"),
        ("supervision_tree", "privileged"),
        ("save_method", "overwrite somebody's edit"),
        ("try_method", "replaces whatever runs"),
    ] {
        assert!(text(tool).contains(words), "{tool}: {words}");
    }
}

/// The kinds are named only in the parameter, so an agent must find all of them there.
#[test]
fn the_flush_tool_names_every_kind() {
    let router = BeamtalkMcp::tool_router();
    let schema = &router.get("flush").unwrap().input_schema;
    let kind = schema["properties"]["kind"]["description"]
        .as_str()
        .unwrap();
    for name in beamtalk_repl_protocol::FLUSH_KINDS {
        assert!(kind.contains(&format!("\"{name}\"")), "{name}: {kind}");
    }
}
