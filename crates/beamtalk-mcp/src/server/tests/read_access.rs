// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Every read-only tool works on a connection that holds `read` and nothing else
//! (ADR 0169 Decision 3, BT-7274).
//!
//! The tools come from the router and the access classes from the op table, so a
//! new tool is checked without being listed here. One with required parameters
//! fails until [`arguments`] has a call for it.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

use rmcp::ServiceExt;
use rmcp::model::CallToolRequestParams;

use super::*;

/// The access class of each op, from the fixture the server's own table is
/// checked against.
fn access_classes() -> BTreeMap<String, String> {
    let path = beamtalk_workspace::cargo_workspace_root!()
        .join("runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json");
    let raw = std::fs::read_to_string(&path).expect("read op table fixture");
    let table: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("op table is JSON");
    let field = |entry: &serde_json::Value, key: &str| entry[key].as_str().unwrap().to_string();
    table
        .iter()
        .map(|entry| (field(entry, "op"), field(entry, "access")))
        .collect()
}

/// A call of `tool` that reaches the workspace, if it asks the workspace at all.
fn arguments(tool: &str) -> serde_json::Value {
    match tool {
        "complete" | "show_codegen" => serde_json::json!({"code": "1"}),
        "docs" => serde_json::json!({"class": "Counter"}),
        "inspect" => serde_json::json!({"actor": "<0.1.0>"}),
        "list_packages" => serde_json::json!({"detail": true}),
        "package_classes" => serde_json::json!({"package": "stdlib"}),
        "precheck_method" => {
            serde_json::json!({"class": "Counter", "selector": "increment", "body": "1"})
        }
        "read_method" => serde_json::json!({"class": "Counter", "selector": "increment"}),
        "search_classes" | "search_examples" => serde_json::json!({"query": "counter"}),
        _ => serde_json::json!({}),
    }
}

/// Tools that read files, not the workspace. Running them would lint this crate.
const OFFLINE: [&str; 2] = ["lint", "diagnostic_summary"];

#[tokio::test]
async fn every_read_only_tool_needs_only_read_access() {
    let access = access_classes();
    let sent = Arc::new(Mutex::new(Vec::<String>::new()));
    let seen = Arc::clone(&sent);
    let (_fake, mcp) = fake_mcp(Box::new(move |request| {
        seen.lock()
            .unwrap()
            .push(request["op"].as_str().unwrap_or_default().to_string());
        serde_json::json!({})
    }))
    .await;

    let (server_io, client_io) = tokio::io::duplex(1 << 20);
    let server = tokio::spawn(async move { mcp.serve(server_io).await.unwrap().waiting().await });
    let client = ().serve(client_io).await.expect("MCP handshake");

    let mut problems = Vec::new();
    let mut asked_the_workspace = 0;
    let tools = client.list_all_tools().await.expect("tools/list");
    for tool in tools.iter().filter(|t| is_read_only(t)) {
        let name = tool.name.to_string();
        if OFFLINE.contains(&name.as_str()) {
            continue;
        }
        sent.lock().unwrap().clear();
        let call = CallToolRequestParams::new(name.clone())
            .with_arguments(arguments(&name).as_object().unwrap().clone());
        if let Err(e) = client.call_tool(call).await {
            problems.push(format!("{name}: {e} (give it a call in `arguments`)"));
        }
        let ops = std::mem::take(&mut *sent.lock().unwrap());
        asked_the_workspace += usize::from(!ops.is_empty());
        for op in ops {
            let class = access.get(&op).map_or("no", String::as_str);
            if class != "read" {
                problems.push(format!("{name}: sends `{op}`, which has {class} access"));
            }
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n"));
    assert!(
        asked_the_workspace > 10,
        "only {asked_the_workspace} tools reached the workspace"
    );
    client.cancel().await.unwrap();
    server.abort();
}

#[test]
fn the_printed_list_leaves_out_a_tool_that_changes_something() {
    let names = read_only_tools();
    assert!(names.contains(&"read_method".to_string()));
    for name in [
        "evaluate",
        "save_method",
        "test",
        "flush",
        "supervision_tree",
    ] {
        assert!(!names.contains(&name.to_string()), "{name}");
    }
}

/// The IDE's agent panel shows a person every input of a call that does more than read,
/// and refuses one that the tool doesn't have (`BtAttach.Agent.Tools`). Its lists are
/// compared with the same file by `editors/liveview/test/bt_attach/agent/tools_test.exs`.
#[test]
fn the_ide_knows_every_input_of_every_tool() {
    type Tools =
        std::collections::BTreeMap<String, std::collections::BTreeMap<String, Vec<String>>>;
    let reading = read_only_tools();
    let mut declared = Tools::new();
    for tool in BeamtalkMcp::tool_router().list_all() {
        let mut inputs: Vec<String> = tool
            .input_schema
            .get("properties")
            .and_then(serde_json::Value::as_object)
            .map(|properties| properties.keys().cloned().collect())
            .unwrap_or_default();
        inputs.sort();
        let name = tool.name.to_string();
        let access = if reading.contains(&name) {
            "read"
        } else {
            "more"
        };
        declared
            .entry(access.to_string())
            .or_default()
            .insert(name, inputs);
    }
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../editors/liveview/test/fixtures/agent_tools.json");
    let known: Tools = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
    assert_eq!(
        known,
        declared,
        "put this into {} and the inputs into BtAttach.Agent.Tools:\n{}",
        path.display(),
        serde_json::to_string_pretty(&declared).unwrap()
    );
}
