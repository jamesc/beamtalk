// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Flush tool family: `flush`, `list_changes`, `dirty_methods`, and
//! `recheck_image` — writing pending `ChangeLog` entries to disk (ADR 0082
//! Phase 3; the destructive tier is ADR 0113 Phase 2/4) and inspecting or
//! re-validating the workspace's pending-change state.

use std::fmt::Write as _;

use beamtalk_repl_protocol::FlushScope;
use rmcp::{handler::server::wrapper::Parameters, model::CallToolResult, tool, tool_router};

use crate::server::params::FlushParams;
use crate::server::{
    BeamtalkMcp, InternalErr, ToolTimer, check_response, validate_class_reference,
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
        description = "Write pending durable ChangeLog entries to disk via byte-span splice + atomic rename, with external-edit conflict detection. With no arguments, flushes every pending durable Tier-1 change ('Workspace flush'). At most one of 'class', 'file', or 'kind' may be supplied, except that 'selector' (a method selector such as \"increment\" or \"at:put:\") scopes the flush to that method and may be combined with 'class' to flush one method of one class (not with 'file' or 'kind'): 'class' scopes to one class ('Workspace flush: ClassName'), 'file' scopes to one source file ('Workspace flush: #{ #file => \"path\" }'), and 'kind' scopes to one ChangeEntry kind: \"new-class\", \"remove-method\", \"remove-class\", \"rename-class\" or \"rename-method\" ('Workspace flush: #'new-class'). An empty string for any of these is refused, not read as unscoped. DESTRUCTIVE when 'confirm_destructive' is true: pending 'remove-class' entries (from 'remove_class') delete their .bt file from disk — see 'confirm_destructive's own description for the required-argument gate. Returns a FlushResult summary listing files written and any conflicts; a skipped destructive entry is reported distinctly as 'skipped: destructive', not applied, and a durable edit with no file to go to as 'skipped: not flushable (reason)'. (ADR 0082 Phase 3 / ADR 0113 Phase 2, BT-2288/BT-3207.)",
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

    /// List pending `ChangeLog` entries (ADR 0082 Phase 3).
    ///
    /// Sends the `changes` operation, a read, and shows its pending view: what
    /// `Workspace changes` holds. Pair with `dirty_methods` for the per-class
    /// breakdown.
    #[tool(
        description = "List the workspace's pending changes: what runs in memory but is not on disk yet. Returns a JSON array, oldest first, each with seq, className, selector, side, kind, authorKind ('human' or 'agent'), turn (the question to the IDE's agent it was made for, if known), flushable, sourceFile and the diff against the file. The same view as 'Workspace changes'. Pair with 'dirty_methods' for the per-class breakdown or 'flush' to write durable entries to disk. (ADR 0082 Phase 3, BT-2288.)",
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
        description = "Return the per-class set of dirty selectors in the workspace — the structured 'what specifically has changed?' view, the same as 'Workspace changes dirtyMethods'. Pair with 'list_changes' for the diffs or 'flush' to write durable entries to disk. (ADR 0082 Phase 3, BT-2288.)",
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
        description = "Re-check every live class in the workspace against the current image, not just the dependents of the last reload. Runs 'Workspace recheckImage' (the recheck-image operation) — the explicit, on-demand, unbounded sweep (ADR 0105 Phase 3), as opposed to the automatic post-reload check which only re-checks xref-filtered dependents of one changed selector, capped per reload. Returns a report Dictionary (checked/stale/findings). (ADR 0105 Phase 3, BT-2782.)",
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

/// What a reader needs of a pending entry; absent values are left out.
fn pending_change(entry: &serde_json::Value) -> serde_json::Value {
    const KEYS: [&str; 13] = [
        "seq",
        "className",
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
    KEYS.iter()
        .filter(|key| !entry[**key].is_null())
        .map(|key| ((*key).to_string(), entry[*key].clone()))
        .collect::<serde_json::Map<_, _>>()
        .into()
}
