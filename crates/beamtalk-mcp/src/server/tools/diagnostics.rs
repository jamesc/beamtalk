// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lint/diagnostics tool family: `lint` and `diagnostic_summary`. Both are
//! thin MCP wrappers around the offline analysis pipeline in
//! `server::lint` — no REPL connection needed, since everything runs
//! directly against source files via `spawn_blocking`.

use rmcp::{
    handler::server::wrapper::Parameters,
    model::{CallToolResult, ContentBlock},
    tool, tool_router,
};

use crate::server::lint::{compute_diagnostic_summary, run_lint_structured};
use crate::server::params::{DiagnosticSummaryParams, LintParams};
use crate::server::{InternalErr, OfflineTools, ToolTimer};

#[tool_router(router = diagnostics_tool_router, vis = "pub(crate)")]
impl OfflineTools {
    /// Run lint checks on a `.bt` source file or directory.
    #[tool(
        description = "Check .bt files for style, redundancy and type problems. Reads files, not the workspace.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn lint(
        &self,
        Parameters(params): Parameters<LintParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("lint");
        let path = params.path.unwrap_or_else(|| ".".to_string());
        let path = match self.confine_path(&path) {
            Ok(p) => p,
            Err(e) => return Ok(e),
        };
        let warnings_as_errors = params.warnings_as_errors.unwrap_or(false);
        tracing::debug!(tool = "lint", path = %path, warnings_as_errors, "tool invoked");
        // Run blocking I/O and CPU-bound parsing off the Tokio worker thread.
        let result = tokio::task::spawn_blocking(move || run_lint_structured(&path))
            .await
            .internal_err()?;
        let has_errors = result.fails(warnings_as_errors);
        let text = serde_json::to_string_pretty(&result).unwrap_or_else(|_| format!("{result:?}"));
        let structured = serde_json::to_value(&result).ok();
        let mut call_result = CallToolResult::default();
        call_result.content = vec![ContentBlock::text(text)];
        call_result.structured_content = structured;
        if has_errors {
            call_result.is_error = Some(true);
        } else {
            timer.mark_ok();
        }
        Ok(call_result)
    }

    /// Return aggregated diagnostic counts for a Beamtalk package without per-diagnostic detail.
    #[tool(
        description = "Count the diagnostics of .bt files by category and severity, and how much is typed. Reads files, not the workspace.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn diagnostic_summary(
        &self,
        Parameters(params): Parameters<DiagnosticSummaryParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("diagnostic_summary");
        let path = params.path.unwrap_or_else(|| ".".to_string());
        let path = match self.confine_path(&path) {
            Ok(p) => p,
            Err(e) => return Ok(e),
        };
        tracing::debug!(tool = "diagnostic_summary", path = %path, "tool invoked");

        let result = tokio::task::spawn_blocking(move || compute_diagnostic_summary(&path))
            .await
            .internal_err()?;

        let text = serde_json::to_string_pretty(&result).unwrap_or_else(|_| format!("{result:?}"));
        let structured = serde_json::to_value(&result).ok();
        let mut call_result = CallToolResult::default();
        call_result.content = vec![ContentBlock::text(text)];
        call_result.structured_content = structured;
        timer.mark_ok();
        Ok(call_result)
    }
}
