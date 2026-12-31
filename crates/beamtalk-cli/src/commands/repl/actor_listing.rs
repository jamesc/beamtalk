// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The "Available actors" listing a shell prints when it joins a running
//! workspace (`beamtalk repl`, `beamtalk workspace attach`).
//!
//! **DDD Context:** REPL

use std::collections::HashSet;
use std::time::{Duration, Instant};

use beamtalk_process::{outln, styled::Styled};
use beamtalk_repl_protocol::actor_tree::{
    actor_tree_lines, merge_rows, parse_children, parse_process_tree, unlisted_supervisors,
};
use beamtalk_repl_protocol::format::{OutputMode, format_actor_summary};
use beamtalk_repl_protocol::{ActorInfo, RequestBuilder};
use miette::{Result, miette};

use super::ReplResponse;
use super::client::ReplClient;
use super::display::output_mode;

/// Most lines the tree takes before it says how much it leaves out.
const MAX_LINES: usize = 30;

/// Most `children` requests made for supervisors the snapshot does not list.
const MAX_CHILDREN_REQUESTS: usize = 10;

/// Longest the shell's start waits for the supervision tree, all requests
/// together. A supervisor that does not answer holds the snapshot for longer.
/// Connecting draws on the same time, but each step of the handshake is bounded
/// on its own, so a workspace that is slow to accept can overrun it.
const TREE_TIME_LIMIT: Duration = Duration::from_secs(1);

/// Print the workspace's actors. The listing is nice to have: a failure is
/// logged and nothing is printed.
pub(crate) fn print_available_actors(client: &mut ReplClient) {
    let lines = client_listing(client, TREE_TIME_LIMIT, output_mode());
    if !lines.is_empty() {
        outln!("\nAvailable actors:");
        for line in &lines {
            outln!("{line}");
        }
    }
}

/// The lines under the heading for `client`'s workspace. The tree is asked for
/// on a connection of its own, and given up on `limit` after the first request.
fn client_listing(client: &mut ReplClient, limit: Duration, mode: OutputMode) -> Vec<Styled> {
    let actors = match client.send_request(&RequestBuilder::actors()) {
        Ok(response) => response.actors.unwrap_or_default(),
        Err(e) => {
            tracing::debug!("Could not list actors: {}", e);
            return Vec::new();
        }
    };
    if actors.is_empty() {
        return Vec::new();
    }
    let deadline = Instant::now() + limit;
    let mut side = None;
    let lines = actor_lines(
        &actors,
        &mut |request| {
            if side.is_none() {
                side = Some(client.side_connection(limit)?);
            }
            let link = side.as_mut().ok_or_else(|| miette!("not connected"))?;
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Err(miette!("out of time"));
            }
            link.set_read_timeout(Some(left))?;
            let reply = link.send_raw(request)?;
            serde_json::from_value(reply).map_err(|e| miette!("{e}"))
        },
        mode,
    );
    // Closed from the shell's own connection: a reply given up on has already
    // closed the other one, and a disconnected session stays resumable for
    // hours.
    if let Some(session) = side.as_ref().and_then(|link| link.session_id())
        && let Err(e) = client.send_request(&RequestBuilder::close_of(session))
    {
        tracing::debug!("Could not close the tree's session: {}", e);
    }
    lines
}

/// The supervision tree; or one line for each actor when the workspace cannot
/// give the tree (an older version without `process-tree`, or an error); or,
/// when it does not answer in time, the actors counted by class under a line
/// that says the tree is missing.
fn actor_lines(
    actors: &[ActorInfo],
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    mode: OutputMode,
) -> Vec<Styled> {
    match tree_lines(send, actors, mode) {
        Ok(Some(lines)) => lines,
        Ok(None) => actors
            .iter()
            .map(|actor| Styled::from("  - ").then(format_actor_summary(actor, mode)))
            .collect(),
        Err(e) => {
            tracing::debug!("Supervision tree: {}", e);
            let mut lines = vec![
                "  (No supervision tree: the workspace did not give it. Actors are counted by class; `ProcessNavigation default tree` asks again.)"
                    .into(),
            ];
            lines.extend(actor_tree_lines(actors, &[], false, MAX_LINES, mode));
            lines
        }
    }
}

/// The `value` of a reply that succeeded, `None` for an error reply. `Err`
/// when there is no reply.
fn value_of(
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    request: &serde_json::Value,
) -> Result<Option<serde_json::Value>> {
    let response = send(request)?;
    if response.is_error() {
        tracing::debug!("Supervision tree: {:?}", response.error_message());
        return Ok(None);
    }
    Ok(response.value)
}

fn tree_lines(
    send: &mut dyn FnMut(&serde_json::Value) -> Result<ReplResponse>,
    actors: &[ActorInfo],
    mode: OutputMode,
) -> Result<Option<Vec<Styled>>> {
    let tree = value_of(send, &RequestBuilder::process_tree(false))?;
    let Some((mut rows, truncated)) = tree.as_ref().and_then(parse_process_tree) else {
        return Ok(None);
    };
    // A large supervisor's children are not in the snapshot: ask for them.
    let mut asked = HashSet::new();
    while asked.len() < MAX_CHILDREN_REQUESTS {
        let Some(supervisor) = unlisted_supervisors(&rows)
            .into_iter()
            .find(|pid| !asked.contains(pid))
        else {
            break;
        };
        // Without a reply the supervisor stays unlisted, and the tree says it
        // was cut short.
        let reply = value_of(send, &RequestBuilder::children(&supervisor)).unwrap_or_default();
        if let Some(children) = reply.and_then(|v| parse_children(&v, &supervisor)) {
            merge_rows(&mut rows, children);
        }
        asked.insert(supervisor);
    }
    let cut = truncated || !unlisted_supervisors(&rows).is_empty();
    Ok(Some(actor_tree_lines(actors, &rows, cut, MAX_LINES, mode)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{empty_workspaces_root, spawn_auth_ok_server};
    use serde_json::{Value, json};
    use std::sync::{Arc, Mutex};
    use tungstenite::Message;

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
        let actors = reply(actors()).actors.expect("actors");
        let lines = actor_lines(
            &actors,
            &mut |request| {
                let op = request["op"].as_str().unwrap_or_default().to_string();
                let value = answer(&op);
                ops.push(op);
                Ok(reply(value))
            },
            OutputMode::Plain,
        );
        (lines.into_iter().map(String::from).collect(), ops)
    }

    #[test]
    fn a_workspace_without_the_op_gets_the_flat_list() {
        let (lines, _) = lines_with(
            |_| json!({"status": ["done", "error"], "error": "Unknown operation: process-tree"}),
        );
        assert_eq!(lines, ["  - Worker (<0.2.0>)"]);
    }

    #[test]
    fn a_large_supervisor_is_listed_through_the_children_op() {
        let (lines, ops) = lines_with(|op| match op {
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
        assert_eq!(ops, ["process-tree", "children"]);
    }

    /// A supervisor that does not answer holds `process-tree` up: the listing
    /// gives up on it, says so, and leaves the shell's own connection free.
    #[test]
    fn a_tree_that_does_not_arrive_in_time_is_said_to_be_missing() {
        let closed = Arc::new(Mutex::new(Vec::<Value>::new()));
        let log = Arc::clone(&closed);
        let port = spawn_auth_ok_server(move |request, ws| {
            let reply = match request["op"].as_str() {
                Some("actors") => json!({"status": ["done"], "actors": [
                    {"pid": "<0.2.0>", "class": "Worker", "module": "m"},
                    {"pid": "<0.3.0>", "class": "Worker", "module": "m"}
                ]}),
                Some("close") => {
                    log.lock().expect("log").push(request["session"].clone());
                    json!({"status": ["done"], "value": "ok"})
                }
                // The stuck snapshot: no reply.
                _ => return,
            };
            let _ = ws.send(Message::Text(reply.to_string().into()));
        });
        let mut client = ReplClient::connect(&empty_workspaces_root(), "127.0.0.1", port, "cookie")
            .expect("connect");
        let limit = Duration::from_millis(300);
        let started = Instant::now();
        let lines = client_listing(&mut client, limit, OutputMode::Plain);
        assert!(
            started.elapsed() < Duration::from_secs(5),
            "waited {:?}",
            started.elapsed()
        );
        assert_eq!(lines.len(), 2, "{lines:?}");
        assert!(
            lines[0].to_string().contains("did not give it"),
            "{lines:?}"
        );
        assert_eq!(lines[1], "  Worker ×2");
        // The session opened for the tree is closed, not the shell's own.
        assert_eq!(client.session_id(), Some("sess-test"));
        let closed = closed.lock().expect("log").clone();
        assert_eq!(closed, [json!("sess-test-2")]);
        let again = client
            .send_request(&RequestBuilder::actors())
            .expect("actors");
        assert_eq!(again.actors.map(|a| a.len()), Some(2));
    }
}
