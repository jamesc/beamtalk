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
use crate::server::{InternalErr, OfflineTools, ToolTimer, error_result};
use beamtalk_package::unsaved_sources::UnsavedSources;

impl OfflineTools {
    /// The files of the workspace as `flush` would write them. `Err` says why there is no
    /// answer: a check that leaves an edit out without a word would look like a clean one.
    async fn unsaved_sources(&self) -> Result<UnsavedSources, String> {
        let Some(client) = &self.client else {
            return Err("There is no workspace, so its unsaved edits are not known.".to_string());
        };
        let response = client.unsaved_files().await?;
        if let Some(message) = response.error_message() {
            return Err(format!("The unsaved edits could not be read: {message}"));
        }
        let mut unsaved = UnsavedSources::default();
        let files = response.value.as_ref().and_then(|v| v["files"].as_array());
        for file in files.into_iter().flatten() {
            let path = file["path"].as_str().unwrap_or_default();
            if let Some(why) = file["error"].as_str() {
                return Err(format!(
                    "The edits in '{path}' can't be put into the file: {why} 'flush' says more. Without 'unsaved', 'lint' checks the files as they are."
                ));
            }
            let text = file["source"].as_str().map(str::to_string);
            unsaved.insert(std::path::Path::new(path), text);
        }
        Ok(unsaved)
    }
}

#[tool_router(router = diagnostics_tool_router, vis = "pub(crate)")]
impl OfflineTools {
    /// Run lint checks on a `.bt` source file or directory.
    #[tool(
        description = "Check .bt files, and .erl in native/, for style, redundancy and type problems. Edits answer with their findings, except in protocols and native/.",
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
        let unsaved = if params.unsaved == Some(true) {
            match self.unsaved_sources().await {
                Ok(unsaved) => unsaved,
                Err(message) => return Ok(error_result(message)),
            }
        } else {
            UnsavedSources::default()
        };
        let result = tokio::task::spawn_blocking(move || run_lint_structured(&path, &unsaved))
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
