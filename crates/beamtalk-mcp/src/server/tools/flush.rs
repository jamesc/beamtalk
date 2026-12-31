// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Flush tool family: `flush`, `list_changes`, `dirty_methods`, and
//! `recheck_image` — writing pending `ChangeLog` entries to disk (ADR 0082
//! Phase 3; the destructive tier is ADR 0113 Phase 2/4) and inspecting or
//! re-validating the workspace's pending-change state.

use std::fmt::Write as _;

use beamtalk_repl_protocol::FlushScope;
use rmcp::{handler::server::wrapper::Parameters, model::CallToolResult, tool, tool_router};

use crate::server::params::{CommitParams, FlushParams, PushParams};
use crate::server::{
    BeamtalkMcp, InternalErr, ToolTimer, check_response, error_result, validate_class_reference,
};

#[tool_router(router = flush_tool_router, vis = "pub(crate)")]
impl BeamtalkMcp {
    /// Flush pending `ChangeLog` entries to disk (ADR 0082 Phase 3;
    /// destructive tier added ADR 0113 Phase 2/4).
    ///
    /// Compiles to `Workspace flush` / `Workspace flush: <selector>` (Tier 1
    /// only), or — when `confirm_destructive: true` — `Workspace
    /// flushIncludingDestructive` / `Workspace flush: <selector>
    /// confirmDestructive: true` (Tier 1 + Tier 2). The optional `class`,
    /// `file`, and `kind` filters are mutually exclusive; at most one may be
    /// supplied. A `selector` scopes to one method, alone or with a `class`.
    #[tool(
        description = "Write the pending edits to the files: all, or those of one class, file, kind or method. An edit of a file that changed on disk is reported, not written. DESTRUCTIVE with confirm_destructive: deletes and moves files.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn flush(
        &self,
        Parameters(params): Parameters<FlushParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("flush");
        // An empty filter is refused, not read as "no filter": flushing every
        // pending change because a scope came through blank would widen it.
        for (name, value) in [
            ("class", params.class.as_deref()),
            ("file", params.file.as_deref()),
            ("kind", params.kind.as_deref()),
            ("selector", params.selector.as_deref()),
        ] {
            if value.is_some_and(str::is_empty) {
                return Err(rmcp::ErrorData::invalid_params(
                    format!("flush: '{name}' must not be empty — omit it to flush everything."),
                    None,
                ));
            }
        }
        // Mutual exclusivity: at most one of class/file/kind, and a selector
        // combines only with a class.
        let provided = [
            params.class.as_deref(),
            params.file.as_deref(),
            params.kind.as_deref(),
        ]
        .into_iter()
        .flatten()
        .count();
        if params.selector.is_some() {
            if params.file.is_some() || params.kind.is_some() {
                return Err(rmcp::ErrorData::invalid_params(
                    "flush: 'selector' combines only with 'class' — not with 'file' or 'kind'.",
                    None,
                ));
            }
        } else if provided > 1 {
            return Err(rmcp::ErrorData::invalid_params(
                "flush: 'class', 'file', and 'kind' are mutually exclusive — pass at most one.",
                None,
            ));
        }
        let confirm_destructive = params.confirm_destructive.unwrap_or(false);
        tracing::debug!(
            tool = "flush",
            class = ?params.class,
            file = ?params.file,
            kind = ?params.kind,
            selector = ?params.selector,
            confirm_destructive,
            "tool invoked"
        );

        let selector = params.selector.as_deref().map(|s| {
            let s = s.trim();
            s.strip_prefix('#').unwrap_or(s).trim_matches('\'')
        });
        if selector.is_some_and(str::is_empty) {
            return Err(rmcp::ErrorData::invalid_params(
                "flush: 'selector' must not be empty — omit it to flush everything.",
                None,
            ));
        }

        let scope = match (
            params.class.as_deref(),
            params.file.as_deref(),
            params.kind.as_deref(),
        ) {
            (Some(class), None, None) if selector.is_some() => {
                validate_class_reference(class)?;
                FlushScope::ClassSelector(class, selector.unwrap_or_default())
            }
            (None, None, None) if selector.is_some() => {
                FlushScope::Selector(selector.unwrap_or_default())
            }
            (Some(class), None, None) => {
                validate_class_reference(class)?;
                FlushScope::Class(class)
            }
            (None, Some(file), None) => FlushScope::File(file),
            (None, None, Some(kind)) => {
                // Allow either bare `new-class` or `#'new-class'`; the operation
                // takes the bare kind name.
                let bare = kind.strip_prefix('#').unwrap_or(kind);
                let bare = bare.trim_matches('\'');
                if bare.is_empty()
                    || !bare
                        .chars()
                        .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_')
                {
                    return Err(rmcp::ErrorData::invalid_params(
                        format!(
                            "flush: 'kind' must be an identifier (letters, digits, '-' or '_'); got '{kind}'."
                        ),
                        None,
                    ));
                }
                FlushScope::Kind(bare)
            }
            _ => FlushScope::All,
        };

        // The `flush` operation: the one implementation LiveView and wire
        // clients share, including the destructive-tier confirmation rule.
        let response = self
            .client
            .flush(scope, confirm_destructive)
            .await
            .internal_err()?;

        check_response!(response, "Flush failed");

        // The `FlushResult` summary (`flushed`, `files`, `skipped`,
        // `conflicts`, ...) as JSON, so a withheld destructive entry shows as
        // `"reason":"destructive"` and a conflict is visible. With conflicts the
        // report comes first, so a partial flush never reads as a success.
        let report = response
            .value
            .as_ref()
            .map(beamtalk_repl_protocol::format::format_flush_result)
            .filter(|report| report.has_conflicts)
            .map_or_else(String::new, |report| format!("{}\n", report.text));
        let text = response
            .value
            .as_ref()
            .and_then(|v| serde_json::to_string(v).ok())
            .unwrap_or_else(|| "Flushed".to_string());

        timer.ok_text(format!("{report}{text}\n{}", self.workspace_note()))
    }

    /// Commit saved files, for the agent of an IDE (ADR 0169 Amendment 6).
    ///
    /// The IDE has asked the person about this very call, and `use-permit` carries out what
    /// they allowed, whatever the parameters say. Anyone else has Git itself.
    #[tool(
        description = "In the IDE only: commit these saved files and no others.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn commit(
        &self,
        Parameters(params): Parameters<CommitParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("commit");
        tracing::debug!(tool = "commit", files = params.files.len(), "tool invoked");
        if !self.client.needs_a_permit() {
            return Ok(error_result(
                "Nothing was committed: this tool is for the agent in the IDE. Use git.",
            ));
        }
        let response = self.client.commit().await.internal_err()?;

        check_response!(response, "Not committed");

        let text = response
            .value
            .as_ref()
            .map_or_else(|| "Committed".to_string(), committed);
        timer.ok_text(text)
    }

    /// Push the branch and prepare a pull request, for the agent of an IDE (ADR 0169 Amendment 6),
    /// as `commit` commits.
    #[tool(
        description = "In the IDE only: push the branch, and answer the link where the person opens a pull request.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn push(
        &self,
        Parameters(_params): Parameters<PushParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("push");
        if !self.client.needs_a_permit() {
            return Ok(error_result(
                "Nothing was pushed: this tool is for the agent in the IDE. Use git.",
            ));
        }
        let response = self.client.push().await.internal_err()?;

        check_response!(response, "Not pushed");

        let text = response
            .value
            .as_ref()
            .map_or_else(|| "Pushed".to_string(), pushed);
        timer.ok_text(text)
    }

    /// List pending `ChangeLog` entries (ADR 0082 Phase 3).
    ///
    /// Sends the `changes` operation, a read, and shows its pending view: what
    /// `Workspace changes` holds. Pair with `dirty_methods` for the per-class
    /// breakdown.
    #[tool(
        description = "List the edits that are not on disk yet, each with its author and, for code, its diff.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn list_changes(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("list_changes");

        let response = self.client.changes().await.internal_err()?;

        check_response!(response, "Failed to list changes");

        let value = response.value.unwrap_or_default();
        let mut pending: Vec<_> = value["entries"]
            .as_array()
            .into_iter()
            .flatten()
            .filter(|entry| is_pending(entry))
            .map(pending_change)
            .collect();
        let diffs_left_out = keep_newest_diffs(&mut pending);
        let mut text = if pending.is_empty() {
            "No changes".to_string()
        } else {
            serde_json::Value::Array(pending).to_string()
        };
        if diffs_left_out > 0 {
            let _ = write!(
                text,
                "\nThe reply would be too long: {diffs_left_out} of the older entries came without their diff (\"diffOmitted\")."
            );
        }
        if value["pending_truncated"] == true {
            text.push_str("\nThe ChangeLog has more entries than the workspace lists at once; some older pending changes may be missing here.");
        }

        timer.ok_text(text)
    }

    /// Per-class dirty selectors (ADR 0082 Phase 3).
    ///
    /// The `dirty` field of the `changes` operation's reply, which is
    /// `Workspace changes dirtyMethods`: the structured "what specifically has
    /// changed?" view.
    #[tool(
        description = "List the methods with unsaved edits, by class.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn dirty_methods(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("dirty_methods");

        let response = self.client.changes().await.internal_err()?;

        check_response!(response, "Failed to list dirty methods");

        let value = response.value.unwrap_or_default();
        let text = match value["dirty"].as_object() {
            Some(dirty) if !dirty.is_empty() => value["dirty"].to_string(),
            _ => "No dirty methods".to_string(),
        };

        timer.ok_text(text)
    }

    /// Whole-image re-check (ADR 0105 Phase 3).
    ///
    /// Sends `recheck-image` (`Workspace recheckImage`) — the "complete but unbounded"
    /// path kept out of the automatic per-reload check: re-checks every live
    /// class the workspace has a recorded source for, not just the
    /// xref-filtered dependents of one changed selector.
    #[tool(
        description = "Check all loaded classes for calls that no longer fit. Runs no code.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn recheck_image(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("recheck_image");

        let response = self.client.recheck_image().await.internal_err()?;

        check_response!(response, "Failed to recheck image");

        let text = {
            let v = response.value_json_string();
            if v.is_empty() {
                "Whole-image re-check: no findings".to_string()
            } else {
                v
            }
        };

        timer.ok_text(text)
    }
}

/// What the answer of a commit says, with what a hook made of it.
fn committed(value: &serde_json::Value) -> String {
    let texts = |list: &serde_json::Value| {
        let names: Vec<_> = list
            .as_array()
            .into_iter()
            .flatten()
            .filter_map(serde_json::Value::as_str)
            .collect();
        names.join(", ")
    };
    let word = |name: &str| value[name].as_str().unwrap_or_default();
    let commit: String = word("commit").chars().take(12).collect();
    let mut text = format!(
        "Committed {commit} on {}: {}",
        word("branch"),
        texts(&value["files"])
    );
    let differs = &value["differs"];
    if differs.is_object() {
        text.push_str("\nThe commit isn't what was allowed, or couldn't be compared with it: a hook changed it, or somebody else committed at the same time. It stays, and counts as somebody else's.");
        let files = texts(&differs["files"]);
        if !files.is_empty() {
            let _ = write!(text, " Files that differ: {files}.");
        }
        if differs["message"] == true {
            text.push_str(" Its message is another one.");
        }
    }
    if let Some(hook) = value["hook"].as_str() {
        let _ = write!(text, "\nThe post-checkout hook failed: {hook}");
    }
    text
}

/// What the answer of a push says.
fn pushed(value: &serde_json::Value) -> String {
    let word = |name: &str| value[name].as_str().unwrap_or_default();
    let mut text = format!(
        "Pushed {} to {} at {}. New commits there: {}.",
        word("branch"),
        word("remote"),
        word("address"),
        value["commits"]
    );
    match value["page"].as_str() {
        Some(page) => {
            let _ = write!(text, "\nThe person opens the pull request at {page}");
            if value["text_left_out"] == true {
                text.push_str("\nThe text was too long for the link and isn't in it.");
            }
        }
        None => text.push_str("\nNo page for a pull request is known for this server."),
    }
    text
}

/// The entries that `Workspace changes` counts: not saved, not replaced by a later
/// edit, and different from the file.
fn is_pending(entry: &serde_json::Value) -> bool {
    entry["active"] == true && entry["shadowed"] != true && entry["clean"] != true
}

/// The most text of diffs that `list_changes` answers, so that one call does not
/// fill an agent's context after a long session.
const DIFFS_MAX: usize = 60_000;

/// Take the diffs out of the oldest entries once the newer ones have used up
/// `DIFFS_MAX`, and answer how many were taken out.
fn keep_newest_diffs(pending: &mut [serde_json::Value]) -> usize {
    let mut used = 0;
    let mut left_out = 0;
    for entry in pending.iter_mut().rev() {
        let Some(diff) = entry["diff"].as_str() else {
            continue;
        };
        used += diff.len();
        // The newest diff stays whatever its size: there is no other way to ask for it.
        if used > DIFFS_MAX && used > diff.len() {
            if let Some(entry) = entry.as_object_mut() {
                entry.remove("diff");
                entry.insert("diffOmitted".to_string(), true.into());
            }
            left_out += 1;
        }
    }
    left_out
}

/// What a reader needs of a pending entry; absent values are left out. A file that isn't
/// code comes without its text: a client can have closed it to its agent, and only with
/// `read_file` does that client see which file is asked for.
fn pending_change(entry: &serde_json::Value) -> serde_json::Value {
    const KEYS: [&str; 14] = [
        "seq",
        "className",
        "file",
        "selector",
        "side",
        "kind",
        "intent",
        "authorKind",
        "turn",
        "flushable",
        "sourceFile",
        "oldClass",
        "oldSelector",
        "diff",
    ];
    let is_file = entry["kind"] == "file";
    KEYS.iter()
        .filter(|key| !(is_file && **key == "diff"))
        .filter(|key| !entry[**key].is_null())
        .map(|key| ((*key).to_string(), entry[*key].clone()))
        .collect::<serde_json::Map<_, _>>()
        .into()
}
