// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Traces/stats tool family: `list_actors`, `supervision_tree`, `nodes`,
//! `enable_tracing`, `disable_tracing`, `get_traces`, `export_traces`, and
//! `actor_stats` (ADR 0069/0092/0126) — process-tree, cluster, and per-actor
//! call tracing introspection.

use beamtalk_repl_protocol::format::{self as fmt, Diagnostic as FmtDiagnostic};
use rmcp::{handler::server::wrapper::Parameters, model::CallToolResult, tool, tool_router};

use crate::server::outputs::ProfileRun;
use crate::server::params::{
    ActorStatsParams, ExportTracesParams, GetTracesParams, ProfileParams, SupervisionTreeParams,
};
use crate::server::{
    BeamtalkMcp, InternalErr, MCP_OUTPUT_MODE, ToolTimer, check_response, error_result, pretty_json,
};

/// How the `actor-stats` reply's warning starts while the runtime's per-class
/// aggregates are off (BT-5984). The text is `beamtalk_repl_ops_perf`'s
/// `?STATS_OFF_HINT`; both sides are pinned to
/// `runtime/apps/beamtalk_workspace/test/fixtures/actor_stats_off.json`.
pub(crate) const STATS_OFF_PREFIX: &str = "stats are off";

#[tool_router(router = traces_tool_router, vis = "pub(crate)")]
impl BeamtalkMcp {
    /// List all running actors in the workspace.
    #[tool(
        description = "List all running actors in the workspace. Returns each actor's PID and class.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn list_actors(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("list_actors");
        let response = self.client.actors().await.internal_err()?;

        check_response!(response, "Failed to list actors");

        let actors = response.actors.unwrap_or_default();
        let text = fmt::format_actor_list(&actors, MCP_OUTPUT_MODE);

        timer.ok_text(text)
    }

    /// Snapshot the live supervision tree (ADR 0092).
    #[tool(
        description = "Snapshot the live OTP supervision tree as {nodes, truncated}: a flat list of node records, capped by the server (pid, registeredName, kind, class, childCount, isSupervisor, parentPid for adjacency), and whether the tree had more. scope=\"default\" (the safe view: workspace tree, runtime plumbing filtered) or scope=\"system\" (everything, incl. runtime internals — privileged). Defaults to \"default\".",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn supervision_tree(
        &self,
        Parameters(params): Parameters<SupervisionTreeParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("supervision_tree");
        let scope = params.scope.as_deref().unwrap_or("default");
        tracing::debug!(tool = "supervision_tree", scope, "tool invoked");
        // The `process-tree` / `process-tree-system` operations (BT-5728), the
        // ones LiveView sends, so the structured node data is identical across
        // surfaces. `system` is the privileged whole-node view (an `execute`
        // op); `default` is the runtime-plumbing-filtered Read view (ADR 0091).
        let response = self
            .client
            .process_tree(scope == "system")
            .await
            .internal_err()?;

        if response.is_error() {
            let msg = response.error_message().unwrap_or("Unknown error");
            return Ok(error_result(fmt::format_diagnostic(
                &FmtDiagnostic::new(msg),
                MCP_OUTPUT_MODE,
            )));
        }

        // The serialised tree (`asDictionariesUpTo:`): the node records up
        // to the server's cap and whether it cut (BT-5821), e.g.
        // `{"nodes": [{"pid": "<0.200.0>", "kind": ...}], "truncated": false}`.
        let value = response.value.unwrap_or(serde_json::Value::Null);

        timer.ok_text(pretty_json(&value))
    }

    /// List connected cluster nodes with shape-skew counts (ADR 0126 §8/§10).
    #[tool(
        description = "List every visible connected BEAM node, each with its name and current shape-skew count (classes whose version differs from this node's, ADR 0126 Phase 4). Cluster-scoped — unlike list_actors, which is local-node-only by design.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn nodes(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("nodes");
        // The `nodes` operation (BT-5728), the one LiveView sends: `Node
        // connected` with each peer's `Node>>shapeSkew`, backed by
        // `beamtalk_node_monitor:skew_count/1` (ADR 0129 amendment, BT-3633).
        // A peer that drops between the two reads counts as 0 skew.
        let response = self.client.nodes().await.internal_err()?;

        if response.is_error() {
            let msg = response.error_message().unwrap_or("Unknown error");
            return Ok(error_result(fmt::format_diagnostic(
                &FmtDiagnostic::new(msg),
                MCP_OUTPUT_MODE,
            )));
        }

        // A JSON list of rows, e.g. `[{"name": "worker@host", "skewCount": 0}]`,
        // or `[]` for a node with no connected peers.
        let value = response.value.unwrap_or(serde_json::Value::Null);

        timer.ok_text(pretty_json(&value))
    }

    /// Enable actor trace event capture (ADR 0069).
    #[tool(
        description = "Enable actor trace event capture. Also turns on the class-level aggregate stats (call counts, durations), which are off by default; this adds detailed per-event traces and per-actor stats. Call get_traces and actor_stats after running actor code to inspect results. Disable with disable_tracing. For the aggregates alone, at lower cost, use enable_stats.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn enable_tracing(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("enable_tracing");
        let response = self.client.enable_tracing().await.internal_err()?;

        check_response!(response, "Failed to enable tracing");

        timer.ok_text("Tracing enabled. Run actor code, then use get_traces or actor_stats to inspect results.",)
    }

    /// Disable actor trace event capture (ADR 0069).
    #[tool(
        description = "Disable actor trace event capture. Per-actor detail is dropped. Class-level aggregate stats keep recording if they are on (they stay on until disable_stats). Use enable_tracing to resume capture.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn disable_tracing(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("disable_tracing");
        let response = self.client.disable_tracing().await.internal_err()?;

        check_response!(response, "Failed to disable tracing");

        timer.ok_text("Tracing disabled. Aggregate stats keep recording until disable_stats.")
    }

    /// Record the per-class aggregates only (BT-5984).
    #[tool(
        description = "Start recording the class-level aggregate stats only: exact call counts and durations per class and selector, with no per-actor rows and no trace events. Off by default; an actor send does no tracing work while they are off. Read them with actor_stats. enable_tracing implies this. Stop with disable_stats.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn enable_stats(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("enable_stats");
        let response = self.client.enable_stats().await.internal_err()?;

        check_response!(response, "Failed to enable stats");

        timer.ok_text("Stats enabled. Run actor code, then use actor_stats to inspect results.")
    }

    /// Stop recording the per-class aggregates (BT-5984).
    #[tool(
        description = "Stop recording the class-level aggregate stats. While they are off, actor_stats says so and returns nothing. Does not stop trace capture (use disable_tracing).",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn disable_stats(&self) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("disable_stats");
        let response = self.client.disable_stats().await.internal_err()?;

        check_response!(response, "Failed to disable stats");

        timer.ok_text(
            "Stats disabled. actor_stats answers nothing until enable_stats or enable_tracing.",
        )
    }

    /// Profile one expression and report its slow and hot methods (BT-6061).
    #[tool(
        description = "Profile an expression: run it once and report what it cost. Use this to find what is slow, instead of enable_tracing or enable_stats + evaluate + actor_stats: it turns the class-level stats on for the run only, restores them after, and counts only what the expression did (earlier activity is left out). Takes 'code' (a Beamtalk expression; it runs as the body of a block, so it can read session variables but not assign them, and its brackets must pair: a stray bracket can end the block early and run the rest outside the profile) and an optional 'top' (how many methods, default 10). Returns {value, wall_ms, methods: [{class, selector, calls, total_us, mean_us, errors}]}, the methods ordered by total time then call count. Only actor sends are counted. To profile a test run, use the test tool with profile=true.",
        annotations(read_only_hint = false, destructive_hint = false),
        output_schema = rmcp::handler::server::common::schema_for_output::<ProfileRun>()
    )]
    pub(crate) async fn profile(
        &self,
        Parameters(params): Parameters<ProfileParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("profile");
        tracing::debug!(tool = "profile", top = ?params.top, "tool invoked");

        let response = self
            .client
            .profile(&params.code, params.top)
            .await
            .internal_err()?;

        check_response!(response, "Profile failed");

        // The report is the value of `(Tracing profile: [code]) asDictionary`,
        // so it is exactly what `Tracing profile:` built.
        let Some(report) = response.value else {
            return Ok(error_result(
                "ERROR: the workspace returned no profile".to_string(),
            ));
        };
        let run: ProfileRun = match serde_json::from_value(report.clone()) {
            Ok(run) => run,
            Err(e) => {
                return Ok(error_result(format!(
                    "ERROR: unexpected profile from the workspace ({e}): {report}"
                )));
            }
        };
        let structured = serde_json::to_value(&run).internal_err()?;
        let mut result = timer.ok_text(pretty_json(&structured))?;
        result.structured_content = Some(structured);
        Ok(result)
    }

    /// Get captured trace events with optional filtering (ADR 0069).
    #[tool(
        description = "Get captured trace events, newest first. Filter by actor PID, method selector, class name, outcome (ok/error/timeout), minimum duration, or limit the number of results. Returns structured JSON with actor, class, selector, duration, outcome, and timestamp for each event.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn get_traces(
        &self,
        Parameters(params): Parameters<GetTracesParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("get_traces");
        tracing::debug!(
            tool = "get_traces",
            actor = ?params.actor,
            selector = ?params.selector,
            class = ?params.class,
            outcome = ?params.outcome,
            min_duration_ns = ?params.min_duration_ns,
            limit = ?params.limit,
            "tool invoked"
        );

        let response = self
            .client
            .get_traces(
                params.actor.as_deref(),
                params.selector.as_deref(),
                params.class.as_deref(),
                params.outcome.as_deref(),
                params.min_duration_ns,
                params.limit,
            )
            .await
            .internal_err()?;

        check_response!(response, "Failed to get traces");

        let text = match response.value {
            Some(ref v) => pretty_json(v),
            None => {
                "No traces captured. Enable tracing first with enable_tracing, then run actor code."
                    .to_string()
            }
        };

        timer.ok_text(text)
    }

    /// Export trace events to a JSON file with optional filtering (ADR 0069).
    #[tool(
        description = "Export captured trace events to a JSON file. Filter by actor PID, method selector, class name, outcome (ok/error/timeout), minimum duration, or limit the number of events. Returns the file path and event count.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn export_traces(
        &self,
        Parameters(params): Parameters<ExportTracesParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("export_traces");
        tracing::debug!(
            tool = "export_traces",
            path = ?params.path,
            actor = ?params.actor,
            selector = ?params.selector,
            class = ?params.class,
            outcome = ?params.outcome,
            min_duration_ns = ?params.min_duration_ns,
            limit = ?params.limit,
            "tool invoked"
        );

        let export_path = match params.path.as_deref().map(|p| self.confine_path(p)) {
            Some(Err(e)) => return Ok(e),
            Some(Ok(p)) => Some(p),
            None => None,
        };
        let response = self
            .client
            .export_traces(
                export_path.as_deref(),
                params.actor.as_deref(),
                params.selector.as_deref(),
                params.class.as_deref(),
                params.outcome.as_deref(),
                params.min_duration_ns,
                params.limit,
            )
            .await
            .internal_err()?;

        check_response!(response, "Failed to export traces");

        let text = match response.value {
            Some(ref v) => pretty_json(v),
            None => "No traces to export. Enable tracing first with enable_tracing, then run actor code.".to_string(),
        };

        timer.ok_text(text)
    }

    /// Get aggregate actor statistics (ADR 0069).
    #[tool(
        description = "Get aggregate call statistics: call count, total/average/min/max duration, error and timeout counts. Per-class, per-method stats are recorded only while stats are on (enable_stats, or enable_tracing which implies it): with stats off this says so instead of returning an empty result. Per-actor detail requires tracing (enable_tracing first) and is dropped when tracing is disabled. Optionally filter by actor PID.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn actor_stats(
        &self,
        Parameters(params): Parameters<ActorStatsParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("actor_stats");
        tracing::debug!(tool = "actor_stats", actor = ?params.actor, "tool invoked");

        let response = self
            .client
            .actor_stats(params.actor.as_deref())
            .await
            .internal_err()?;

        check_response!(response, "Failed to get actor stats");

        // BT-5984: while stats are off the reply carries a warning and an empty
        // map; say so rather than let it read as "nothing was called".
        let stats_off = response
            .warnings
            .as_ref()
            .and_then(|w| w.iter().find(|m| m.starts_with(STATS_OFF_PREFIX)));
        let text = match (stats_off, response.value) {
            (Some(hint), _) => format!("No stats were recorded: {hint}."),
            (None, Some(ref v)) => pretty_json(v),
            (None, None) => "No stats available.".to_string(),
        };

        timer.ok_text(text)
    }
}
