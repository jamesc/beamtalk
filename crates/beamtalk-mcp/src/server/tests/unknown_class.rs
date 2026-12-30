// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Every tool that takes a class answers an unknown one in the same words (BT-7298).
//!
//! The tools and their parameters come from the router, so a new tool with a `class`
//! is checked without being listed here. One with a required parameter that [`value`]
//! doesn't know fails until it is given one.

use rmcp::model::CallToolRequestParams;

use super::*;

const UNKNOWN: &str = "Bt7298NoSuchClass";

/// A class that is there, named with a package that it isn't from (BT-7398).
const OTHER_PACKAGE: &str = "bt7398_other@Integer";

/// A value for a tool parameter other than `class`.
fn value(parameter: &str) -> Option<serde_json::Value> {
    let value = match parameter {
        "selector" => "bt7298Selector",
        "new_selector" => "bt7298NewSelector",
        "new_name" => "Bt7298NewName",
        "body" | "if_absent" => "1",
        "base_version" => "none",
        "comment" => "A comment.",
        _ => return None,
    };
    Some(value.into())
}

/// The hint that goes with `tool`'s answer. The tracing tools take an actor class.
fn hint(tool: &str) -> &'static str {
    match tool {
        "get_traces" | "export_traces" => "The class must match an existing actor class name.",
        _ => "Use Workspace classes to see loaded classes.",
    }
}

/// Whether `tool` can be asked about an unknown class together with `parameter`. The
/// tracing tools refuse the unknown selector first.
fn combines(tool: &str, parameter: &str) -> bool {
    !(parameter == "selector" && matches!(tool, "get_traces" | "export_traces"))
}

/// The calls of `tool` that name `class`, which there isn't: one with only what it requires, and
/// one more for each optional parameter that [`value`] knows. None if it takes no class.
fn calls(tool: &rmcp::model::Tool, class: &str) -> Vec<serde_json::Map<String, serde_json::Value>> {
    let Some(properties) = tool.input_schema.get("properties") else {
        return Vec::new();
    };
    let properties = properties.as_object().expect("properties is an object");
    if !properties.contains_key("class") {
        return Vec::new();
    }
    let required: Vec<&str> = tool
        .input_schema
        .get("required")
        .and_then(serde_json::Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(serde_json::Value::as_str)
        .collect();
    let mut least = serde_json::Map::new();
    least.insert("class".to_string(), class.into());
    for parameter in required.iter().filter(|p| **p != "class") {
        let value = value(parameter)
            .unwrap_or_else(|| panic!("{}: give `{parameter}` a value in `value`", tool.name));
        least.insert((*parameter).to_string(), value);
    }
    let mut calls = vec![least.clone()];
    let optional = properties
        .keys()
        .filter(|p| !least.contains_key(*p) && combines(&tool.name, p));
    for parameter in optional {
        if let Some(value) = value(parameter) {
            let mut call = least.clone();
            call.insert(parameter.clone(), value);
            calls.push(call);
        }
    }
    calls
}

/// The body of `client::tests::test_every_tool_answers_an_unknown_class_in_the_same_words`,
/// which runs it with the other tests of the shared workspace, before the one that stops it.
pub(crate) async fn check_every_tool(repl: ReplClient) -> Result<(), Box<dyn std::error::Error>> {
    let mcp = BeamtalkMcp::new(Arc::new(repl), PathPolicy::Unconfined);
    let (client, server) = serve(mcp).await;

    let mut asked = Vec::new();
    let mut problems = Vec::new();
    for tool in client.list_all_tools().await? {
        let name = tool.name.to_string();
        let unknown = format!(
            "Error: No class is called `{UNKNOWN}`.\nHint: {}",
            hint(&name)
        );
        let other = format!(
            "Error: No class is called `{OTHER_PACKAGE}`.\n\
             Hint: The loaded class Integer is not from package 'bt7398_other'"
        );
        let asked_for = |class, expected| {
            let calls = calls(&tool, class);
            calls.into_iter().map(move |call| (call, expected))
        };
        for (arguments, expected) in
            asked_for(UNKNOWN, &unknown).chain(asked_for(OTHER_PACKAGE, &other))
        {
            asked.push(name.clone());
            let shown = serde_json::to_string(&arguments)?;
            let call = CallToolRequestParams::new(name.clone()).with_arguments(arguments);
            let result = client.call_tool(call).await?;
            let text = call_text(&result);
            if result.is_error != Some(true) || text != *expected {
                problems.push(format!("{name} {shown}:\n{text}"));
            }
        }
    }
    assert!(problems.is_empty(), "{}", problems.join("\n\n"));
    for name in [
        "docs",
        "read_method",
        "save_method",
        "try_method",
        "read_class",
        "change_class_comment",
    ] {
        assert!(asked.iter().any(|a| a == name), "{name} was not asked");
    }
    client.cancel().await?;
    server.abort();
    Ok(())
}
