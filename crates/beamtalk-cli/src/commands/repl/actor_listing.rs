// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The "Available actors" listing a shell prints when it joins a running
//! workspace (`beamtalk repl`, `beamtalk workspace attach`).
//!
//! **DDD Context:** REPL

use std::collections::HashSet;

use beamtalk_process::outln;
use beamtalk_repl_protocol::actor_tree::{
    actor_tree_lines, merge_rows, parse_children, parse_process_tree, unlisted_supervisors,
};
use beamtalk_repl_protocol::format::{OutputMode, format_actor_summary};
use beamtalk_repl_protocol::{ActorInfo, RequestBuilder};
use miette::Result;

use super::ReplResponse;
use super::client::ReplClient;
use super::display::output_mode;

/// Most lines the tree takes before it says how much it leaves out.
const MAX_LINES: usize = 30;

/// Most `children` requests made for supervisors the snapshot does not list.
const MAX_CHILDREN_REQUESTS: usize = 10;

/// Print the workspace's actors. The listing is nice to have: a failure is
/// logged and nothing is printed.
pub(crate) fn print_available_actors(client: &mut ReplClient) {
    let lines = available_actor_lines(&mut |r| client.send_request(r), output_mode());
    if !lines.is_empty() {
        outln!("\nAvailable actors:");
        for line in &lines {
            outln!("{line}");
        }
    }
}

/// The lines under the heading: the supervision tree, or one line for each
/// actor when the workspace cannot give the tree (an older version without
/// `process-tree`, or an error).
fn available_actor_lines(
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    mode: OutputMode,
) -> Vec<String> {
    let actors = match send(&RequestBuilder::actors()) {
        Ok(response) => response.actors.unwrap_or_default(),
        Err(e) => {
            tracing::debug!("Could not list actors: {}", e);
            return Vec::new();
        }
    };
    if actors.is_empty() {
        return Vec::new();
    }
    tree_lines(send, &actors, mode).unwrap_or_else(|| {
        actors
            .iter()
            .map(|actor| format!("  - {}", format_actor_summary(actor, mode)))
            .collect()
    })
}

/// The `value` of a reply that succeeded.
fn value_of(
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    request: &serde_json::Value,
) -> Option<serde_json::Value> {
    match send(request) {
        Ok(response) if !response.is_error() => response.value,
        Ok(response) => {
            tracing::debug!("Supervision tree: {:?}", response.error_message());
            None
        }
        Err(e) => {
            tracing::debug!("Supervision tree: {}", e);
            None
        }
    }
}

fn tree_lines(
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    actors: &[ActorInfo],
    mode: OutputMode,
) -> Option<Vec<String>> {
    let tree = value_of(send, &RequestBuilder::process_tree(false))?;
    let (mut rows, truncated) = parse_process_tree(&tree)?;
    // A large supervisor's children are not in the snapshot: ask for them.
    let mut asked = HashSet::new();
    while asked.len() < MAX_CHILDREN_REQUESTS {
        let Some(supervisor) = unlisted_supervisors(&rows)
            .into_iter()
            .find(|pid| !asked.contains(pid))
        else {
            break;
        };
        let reply = value_of(send, &RequestBuilder::children(&supervisor));
        if let Some(children) = reply.and_then(|v| parse_children(&v, &supervisor)) {
            merge_rows(&mut rows, children);
        }
        asked.insert(supervisor);
    }
    let cut = truncated || !unlisted_supervisors(&rows).is_empty();
    Some(actor_tree_lines(actors, &rows, cut, MAX_LINES, mode))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{Value, json};

    fn reply(value: Value) -> ReplResponse {
        serde_json::from_value(value).expect("a reply")
    }

    fn actors() -> Value {
        json!({"status": ["done"], "actors": [
            {"pid": "<0.2.0>", "class": "Worker", "module": "m"}
        ]})
    }

    fn lines_with(mut answer: impl FnMut(&str) -> Value) -> (Vec<String>, Vec<String>) {
        let mut ops = Vec::new();
        let lines = available_actor_lines(
            &mut |request| {
                let op = request["op"].as_str().unwrap_or_default().to_string();
                let value = answer(&op);
                ops.push(op);
                Ok(reply(value))
            },
            OutputMode::Plain,
        );
        (lines, ops)
    }

    #[test]
    fn a_workspace_without_the_op_gets_the_flat_list() {
        let (lines, _) = lines_with(|op| match op {
            "actors" => actors(),
            _ => json!({"status": ["done", "error"], "error": "Unknown operation: process-tree"}),
        });
        assert_eq!(lines, ["  - Worker (<0.2.0>)"]);
    }

    #[test]
    fn a_large_supervisor_is_listed_through_the_children_op() {
        let (lines, ops) = lines_with(|op| match op {
            "actors" => actors(),
            "process-tree" => json!({"status": ["done"], "value": {"truncated": false, "nodes": [
                {"pid": "<0.1.0>", "class": "Pool", "kind": "beamtalkSupervisor",
                 "childCount": 1, "isSupervisor": true, "parentPid": null,
                 "registeredName": null}
            ]}}),
            _ => json!({"status": ["done"], "value": {"truncated": false, "children": [
                {"pid": "<0.2.0>", "className": "Worker", "kind": "beamtalkActor",
                 "childCount": 0, "isSupervisor": false, "registeredName": null}
            ]}}),
        });
        assert_eq!(lines, ["  Pool (<0.1.0>)", "    Worker (<0.2.0>)"]);
        assert_eq!(ops, ["actors", "process-tree", "children"]);
    }

    #[test]
    fn no_actors_means_no_tree_request() {
        let (lines, ops) = lines_with(|_| json!({"status": ["done"], "actors": []}));
        assert!(lines.is_empty());
        assert_eq!(ops, ["actors"]);
    }
}
