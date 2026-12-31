// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Class-editing tool family: `reload_class`, `read_method`, `save_method`, `try_method`,
//! `save_class`, `read_class`, `change_class_comment`, `read_file`, `change_file`, `remove_method`, `remove_class`, `rename_class`,
//! `rename_method`, and `precheck_method`.
//!
//! `save_method` and `save_class` send the `save-method` / `save-class`
//! operations with structured params (BT-5203), and `remove_method`,
//! `remove_class`, `rename_class` and `rename_method` send the
//! `remove-method` / `remove-class` / `rename-class` / `rename-method`
//! operations (BT-5728): the same operations the LiveView editor dispatches,
//! with the names as params, never spliced into Beamtalk source. `try_method`,
//! `reload_class` and `precheck_method` send the `try-method`, `reload-class` and
//! `precheck-method` operations (BT-7274). `remove_method`'s `if_absent` fallback is Beamtalk code by design, evaluated
//! as a block body only when the `remove-method` reply is `selector_not_found`.
//! Most of these tools mutate memory only
//! and log a `ChangeLog` entry; writing to disk is a separate, explicit
//! `server::tools::flush` call.

use std::fmt::Write as _;

use beamtalk_repl_protocol::FileChange;
use rmcp::{
    handler::server::wrapper::Parameters,
    model::{CallToolResult, ContentBlock},
    tool, tool_router,
};

use super::evaluate::warning_blocks;

use crate::server::params::{
    ChangeClassCommentParams, ChangeFileParams, MethodSide, PrecheckMethodParams, ReadClassParams,
    ReadFileParams, ReadMethodParams, ReloadClassParams, RemoveClassParams, RemoveMethodParams,
    RenameClassParams, RenameMethodParams, SaveClassParams, SaveMethodParams, TryMethodParams,
};
use crate::server::{
    BeamtalkMcp, InternalErr, ToolTimer, check_response, error_result, validate_class_name,
    validate_class_reference, validate_selector,
};

/// Add the warnings an operation reply carries to `text`: the compiler's of the
/// saved code, and a change whose entry could not be recorded, which is live but
/// `flush` will not write it. Say so rather than reporting a clean save.
fn append_changelog_warnings(text: &mut String, value: Option<&serde_json::Value>) {
    for warning in beamtalk_repl_protocol::changelog_warnings(value) {
        text.push_str("\nWarning: ");
        text.push_str(warning);
    }
}

/// What `beamtalk lint` finds in the saved code and did not find before (BT-7491).
fn append_lint_findings(text: &mut String, value: Option<&serde_json::Value>) {
    for finding in beamtalk_repl_protocol::lint_findings(value) {
        text.push('\n');
        text.push_str(finding);
    }
}

/// The text as it was recorded, when that is not the text that was sent (BT-7486): the
/// agent's next edit starts from it.
fn append_recorded_source(text: &mut String, value: Option<&serde_json::Value>) {
    if let Some(source) = value.and_then(|v| v["source"].as_str()) {
        text.push_str("\nThe recorded text is laid out differently:\n");
        text.push_str(source.trim_end());
    }
}

#[tool_router(router = editing_tool_router, vis = "pub(crate)")]
impl BeamtalkMcp {
    /// Hot-reload a class, migrating running actors to the new code.
    #[tool(
        description = "Recompile a class from its file and load it. Running actors move to the new code.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn reload_class(
        &self,
        Parameters(params): Parameters<ReloadClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("reload_class");
        tracing::debug!(tool = "reload_class", class = %params.class, "tool invoked");
        validate_class_reference(&params.class)?;
        let response = self
            .client
            .reload_class(&params.class)
            .await
            .internal_err()?;

        check_response!(response, "Failed to reload class");

        let text = {
            let v = response.value_json_string();
            if v.is_empty() {
                "Class reloaded successfully".to_string()
            } else {
                v
            }
        };

        timer.ok_text(text)
    }

    /// Read one method's source and the version `save_method` takes (ADR 0169).
    ///
    /// Sends `browse-method-source`, which runs no code.
    #[tool(
        description = "Read a method as it runs now, unsaved edits included, with its version for save_method. Runs no code.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn read_method(
        &self,
        Parameters(params): Parameters<ReadMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("read_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        tracing::debug!(tool = "read_method", class = %params.class, selector = %selector, "tool invoked");

        let response = self
            .client
            .method_source(
                &params.class,
                selector,
                params.side == Some(MethodSide::Class),
            )
            .await
            .internal_err()?;

        check_response!(response, "Failed to read method");

        let value = response.value.unwrap_or_default();
        let version = value["version"].as_str();
        let mut text = match (value["source"].as_str(), version) {
            (Some(source), _) => source.to_string(),
            (None, Some("none")) => format!(
                "{} has no source for {selector} of its own: the method is inherited or generated, was added without source, or does not exist.",
                params.class
            ),
            (None, _) => format!(
                "The source of {}>>{selector} could not be read.",
                params.class
            ),
        };
        if let Some(version) = version {
            text.push_str("\n\nVersion: ");
            text.push_str(version);
        }
        timer.ok_text(text)
    }

    /// Durably install a method on a Beamtalk class (ADR 0082 Phase 3).
    ///
    /// Sends the `save-method` operation. The patch installs
    /// in memory and appends a durable `ChangeLog` entry that can be written to
    /// disk by a subsequent `flush`.
    #[tool(
        description = "Install a method in the running class. The file changes only with a later flush. Read the method first and pass its version as base_version, or you may overwrite somebody's edit. Body: the whole method, header included: \"withdraw: amount => ...\".",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn save_method(
        &self,
        Parameters(params): Parameters<SaveMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("save_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        tracing::debug!(
            tool = "save_method",
            class = %params.class,
            selector = %selector,
            body_len = params.body.len(),
            "tool invoked"
        );

        // The `save-method` operation: class, selector and body travel as
        // structured params (never spliced into a Beamtalk expression), and it
        // is the same implementation the LiveView method editor dispatches.
        let response = self
            .client
            .save_method(
                &params.class,
                selector,
                &params.body,
                params.side == Some(MethodSide::Class),
                params.base_version.as_deref(),
            )
            .await
            .internal_err()?;

        if response.error_kind() == Some("stale_edit") {
            let message = response.error_message().unwrap_or("The method has changed");
            return Ok(error_result(format!(
                "ERROR: {message}\nCall 'read_method' for the text that runs now, make your edit on it, and save with the version it answers. Do not save without 'base_version' to get past this: that would throw the other change away."
            )));
        }
        check_response!(response, "Failed to save method");

        let mut text = response
            .value
            .as_ref()
            .and_then(|v| v.get("class"))
            .and_then(serde_json::Value::as_str)
            .filter(|class| !class.is_empty())
            .map_or_else(
                || format!("Method {}>>#{} saved", params.class, selector),
                str::to_string,
            );
        if let Some(value) = response.value.as_ref() {
            if let Some(version) = value["version"].as_str() {
                text.push_str("\nVersion: ");
                text.push_str(version);
            }
            if params.base_version.is_none()
                && value["replaced"].as_str().is_some_and(|v| v != "none")
            {
                text.push_str("\nNote: saved without 'base_version', so this replaced the method without checking whether somebody had changed it. 'read_method' answers the version to pass.");
            }
        }
        append_changelog_warnings(&mut text, response.value.as_ref());
        append_lint_findings(&mut text, response.value.as_ref());
        append_recorded_source(&mut text, response.value.as_ref());

        timer.ok_text(text)
    }

    /// Ephemerally install a method on a Beamtalk class (ADR 0082 Phase 3).
    ///
    /// Sends `try-method` (`aClass tryCompile: #selector source: body`). Installs in
    /// memory and logs an ephemeral `ChangeLog` entry that does not flush and
    /// auto-prunes on workspace restart. Promote a successful spike by calling
    /// `save_method` with the same source.
    #[tool(
        description = "Install a method for a trial: flush never writes it, and a restart drops it. To keep it, use save_method. It replaces whatever runs: read the method first. Body: the whole method, header included: \"withdraw: amount => ...\".",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn try_method(
        &self,
        Parameters(params): Parameters<TryMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("try_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        tracing::debug!(
            tool = "try_method",
            class = %params.class,
            selector = %selector,
            body_len = params.body.len(),
            "tool invoked"
        );

        let class_side = params.side.unwrap_or_default() == MethodSide::Class;
        let response = self
            .client
            .try_method(&params.class, selector, &params.body, class_side)
            .await
            .internal_err()?;

        check_response!(response, "Failed to try method");

        let text = {
            let v = response.value_json_string();
            if v.is_empty() {
                format!(
                    "Method {}>>#{} installed (ephemeral)",
                    params.class, selector
                )
            } else {
                v
            }
        };

        let text = format!(
            "{text}\nThe method has a new version now: before 'save_method' with 'base_version', call 'read_method' again."
        );
        let mut parts = vec![ContentBlock::text(text)];
        parts.extend(warning_blocks(&response));
        timer.ok_parts(parts)
    }

    /// Create a new Beamtalk class at a path (ADR 0082 Phase 3).
    ///
    /// Compiles to `Workspace newClass: source at: path`. Installs the class in
    /// memory and logs a durable `kind: #'new-class'` `ChangeLog` entry. The
    /// file is written to disk by a later `flush`.
    #[tool(
        description = "Create a class. A later flush writes its file. For a class that exists, use save_method.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn save_class(
        &self,
        Parameters(params): Parameters<SaveClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("save_class");
        if params.path.is_empty() {
            return Err(rmcp::ErrorData::invalid_params(
                "save_class: 'path' must not be empty.",
                None,
            ));
        }
        if params.source.is_empty() {
            return Err(rmcp::ErrorData::invalid_params(
                "save_class: 'source' must not be empty.",
                None,
            ));
        }
        tracing::debug!(
            tool = "save_class",
            path = %params.path,
            source_len = params.source.len(),
            "tool invoked"
        );

        // The `save-class` operation: source and path travel as structured
        // params, the same implementation the LiveView New Class action uses.
        let response = self
            .client
            .save_class(&params.source, &params.path)
            .await
            .internal_err()?;

        check_response!(response, "Failed to save class");

        let value = response.value.as_ref();
        let path = value
            .and_then(|v| v.get("path"))
            .and_then(serde_json::Value::as_str)
            .unwrap_or(&params.path);
        let mut text = format!("New class queued for {path}");
        append_changelog_warnings(&mut text, value);
        append_lint_findings(&mut text, value);
        append_recorded_source(&mut text, value);

        timer.ok_text(text)
    }

    /// Read a class's definition and comment, and the version `change_class_comment` takes.
    ///
    /// Sends `browse-class-definition`, which runs no code.
    #[tool(
        description = "Read a class's header, fields and comment, with the comment's version for change_class_comment. Runs no code.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn read_class(
        &self,
        Parameters(params): Parameters<ReadClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("read_class");
        validate_class_reference(&params.class)?;
        tracing::debug!(tool = "read_class", class = %params.class, "tool invoked");

        let response = self
            .client
            .class_definition(&params.class)
            .await
            .internal_err()?;

        check_response!(response, "Failed to read class");

        let value = response.value.unwrap_or_default();
        let mut text = value["definition"].as_str().unwrap_or_default().to_string();
        match value["comment"].as_str() {
            Some(comment) => {
                text.push_str("\n\nComment:\n");
                text.push_str(comment);
            }
            None => text.push_str("\n\nNo comment."),
        }
        if let Some(version) = value["comment_version"].as_str() {
            text.push_str("\n\nComment version: ");
            text.push_str(version);
        }
        timer.ok_text(text)
    }

    /// Give a class a new comment (BT-7490).
    ///
    /// Sends the `save-class-comment` operation, which keeps the header, the fields and the
    /// methods, and appends a `ChangeLog` entry that a later `flush` writes.
    #[tool(
        description = "Replace a class's comment. Refused if the comment is no longer the one of base_version.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn change_class_comment(
        &self,
        Parameters(params): Parameters<ChangeClassCommentParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("change_class_comment");
        validate_class_reference(&params.class)?;
        tracing::debug!(
            tool = "change_class_comment",
            class = %params.class,
            comment_len = params.comment.len(),
            "tool invoked"
        );

        let response = self
            .client
            .save_class_comment(&params.class, &params.comment, &params.base_version)
            .await
            .internal_err()?;

        if response.error_kind() == Some("stale_edit") {
            let message = response
                .error_message()
                .unwrap_or("The comment has changed");
            return Ok(error_result(format!(
                "ERROR: {message}\nCall 'read_class' for the comment as it is now, make your edit on it, and pass the version it answers."
            )));
        }
        check_response!(response, "Failed to change the comment");

        let value = response.value.unwrap_or_default();
        let mut text = format!("Comment of {} changed", params.class);
        if let Some(version) = value["version"].as_str() {
            text.push_str("\nVersion: ");
            text.push_str(version);
        }
        append_changelog_warnings(&mut text, Some(&value));
        append_lint_findings(&mut text, Some(&value));

        timer.ok_text(text)
    }

    /// Read a project file that isn't code, with its unsaved change (BT-7490).
    ///
    /// Sends the `read-file` operation. A long text comes in parts of at most
    /// [`FILE_PART_MAX`] bytes, by whole lines.
    #[tool(
        description = "Read a text file of the project, not code, unsaved edits included, with its version for change_file.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn read_file(
        &self,
        Parameters(params): Parameters<ReadFileParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("read_file");
        tracing::debug!(tool = "read_file", path = %params.path, "tool invoked");

        let response = self.client.read_file(&params.path).await.internal_err()?;

        check_response!(response, "Failed to read file");

        let value = response.value.unwrap_or_default();
        let whole = value["text"].as_str().unwrap_or_default();
        let (part, next_line) = file_part(whole, params.from_line.unwrap_or(1));
        // The notes come first: at the end they could pass for text of the file.
        let mut text = format!("Version: {}", value["version"].as_str().unwrap_or_default());
        if value["unsaved"] == true {
            text.push_str("\nIts change isn't saved yet.");
        }
        if let Some(line) = next_line {
            let _ = write!(text, "\nThis is a part. The rest is from_line {line}.");
        }
        text.push_str("\n\n");
        text.push_str(part);
        timer.ok_text(text)
    }

    /// Change or add a project file that isn't code (BT-7490).
    ///
    /// Sends the `save-file` operation, which appends a `ChangeLog` entry of kind `file`
    /// that a later `flush` writes.
    #[tool(
        description = "Change or add a text file of the project, not code. Only a later flush writes it; until then programs and tests read the old text. Refused if the file is no longer the one of base_version.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn change_file(
        &self,
        Parameters(params): Parameters<ChangeFileParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("change_file");
        tracing::debug!(
            tool = "change_file",
            path = %params.path,
            text_len = params.new_text.len(),
            "tool invoked"
        );

        let change = match &params.old_text {
            Some(old) => FileChange::Replace {
                old,
                new: &params.new_text,
            },
            None => FileChange::Text(&params.new_text),
        };
        let response = self
            .client
            .save_file(&params.path, change, params.base_version.as_deref())
            .await
            .internal_err()?;

        if response.error_kind() == Some("stale_edit") {
            let message = response.error_message().unwrap_or("The file has changed");
            return Ok(error_result(format!(
                "ERROR: {message}\nCall 'read_file' for the text as it is now, make your edit on it, and pass the version it answers."
            )));
        }
        check_response!(response, "Failed to change the file");

        let value = response.value.unwrap_or_default();
        let mut text = if value["unsaved"] == true {
            format!(
                "{} changed, not saved yet: programs and tests read the old text until then.",
                params.path
            )
        } else {
            format!("{} already has this text.", params.path)
        };
        if let Some(version) = value["version"].as_str() {
            text.push_str("\nVersion: ");
            text.push_str(version);
        }
        append_changelog_warnings(&mut text, Some(&value));

        timer.ok_text(text)
    }

    /// Remove a method from a Beamtalk class (ADR 0112 Phase 4).
    ///
    /// Sends the `remove-method` operation (BT-5728). With `if_absent`, which
    /// is Beamtalk code, a `selector_not_found` reply evaluates that code and
    /// answers its value, as `removeSelector:ifAbsent:` would (BT-5802).
    /// Removal re-exposes any inherited implementation
    /// immediately, no restart needed. Refused on stdlib classes.
    #[tool(
        description = "Remove a method; an inherited one takes its place. Instance side only.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn remove_method(
        &self,
        Parameters(params): Parameters<RemoveMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("remove_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        tracing::debug!(
            tool = "remove_method",
            class = %params.class,
            selector = %selector,
            has_if_absent = params.if_absent.is_some(),
            "tool invoked"
        );

        // The removal is always the `remove-method` operation, names as
        // params (BT-5802). `if_absent` is Beamtalk code, evaluated only when
        // the reply says the selector was absent, as `removeSelector:ifAbsent:`
        // runs its block; any other refusal is the error.
        let response = self
            .client
            .remove_method(&params.class, selector)
            .await
            .internal_err()?;

        if let Some(if_absent) = params.if_absent.as_deref()
            && response.is_selector_not_found()
        {
            let fallback = self
                .client
                .evaluate_with_options(
                    &beamtalk_repl_protocol::if_absent_expression(if_absent),
                    false,
                )
                .await
                .internal_err()?;
            check_response!(fallback, "Failed to evaluate if_absent");
            return timer.ok_text(fallback.value_json_string());
        }

        check_response!(response, "Failed to remove method");

        let mut text = format!("Method {}>>#{} removed", params.class, selector);
        append_changelog_warnings(&mut text, response.value.as_ref());
        timer.ok_text(text)
    }

    /// Remove a class from the running Beamtalk system (ADR 0113 Phase 4).
    ///
    /// Sends the `remove-class` operation (BT-5728), which runs
    /// `aClass removeFromSystem` and reports whether the resulting
    /// `remove-class` `ChangeEntry` is flushable. Memory-mutating only: this tool never implicitly
    /// flushes. Reaching disk requires a distinct, explicit `flush` call with
    /// `confirm_destructive: true` (or `Workspace flushIncludingDestructive`)
    /// — the same two-step promotion idiom `try_method` → `save_method`
    /// already establishes, applied here to memory-removal vs. disk-deletion
    /// instead of ephemeral-vs-durable intent.
    #[tool(
        description = "Remove a class and stop its actors. Its file is deleted only by a later flush with confirm_destructive.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn remove_class(
        &self,
        Parameters(params): Parameters<RemoveClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("remove_class");
        validate_class_reference(&params.class)?;
        tracing::debug!(tool = "remove_class", class = %params.class, "tool invoked");

        let response = self
            .client
            .remove_class(&params.class)
            .await
            .internal_err()?;

        check_response!(response, "Failed to remove class");

        let value = response.value.as_ref();
        let flushable = match value
            .and_then(|v| v.get("flushable"))
            .and_then(serde_json::Value::as_bool)
        {
            Some(true) => " (flushable)",
            Some(false) => " (not flushable)",
            None => "",
        };
        let mut text = format!(
            "{} (remove-class){flushable} — removed from memory, not yet flushed to disk. Call 'flush' with confirm_destructive: true (or evaluate 'Workspace flushIncludingDestructive') to delete its source file.",
            params.class
        );
        append_changelog_warnings(&mut text, value);

        timer.ok_text(format!("{text}\n{}", self.workspace_note()))
    }

    /// Rename a class in the running Beamtalk system (ADR 0114 Phase 5).
    ///
    /// Sends the `rename-class` operation (BT-5728), which runs
    /// `aClass renameTo: #NewName` (`Behaviour>>renameTo:`, ADR 0114 Phase 2).
    /// Auto-rewrites every in-project cross-file reference the xref index
    /// (`referencesTo:`/`direct_subclasses:`) can find and re-registers the
    /// class under the new name immediately; refuses a stdlib/dependency
    /// class or a collision with an already-loaded class name. Like
    /// `remove_class`, memory-mutating only: this tool never implicitly
    /// flushes — reaching disk (the file move + rewritten cross-file
    /// references) requires a distinct, explicit `flush` call with
    /// `confirm_destructive: true` (or `Workspace flushIncludingDestructive`)
    /// — `rename-class` joins `remove-class` in the same Tier 2 gate (ADR
    /// 0114 "Flush" reuses ADR 0113's tier verbatim, extended to genuinely
    /// multi-file staging).
    #[tool(
        description = "Rename a class and the references to it in loaded code (load tests first). Files change only with a flush with confirm_destructive.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn rename_class(
        &self,
        Parameters(params): Parameters<RenameClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("rename_class");
        validate_class_reference(&params.class)?;
        validate_class_name(&params.new_name)?;
        tracing::debug!(
            tool = "rename_class",
            class = %params.class,
            new_name = %params.new_name,
            "tool invoked"
        );

        let response = self
            .client
            .rename_class(&params.class, &params.new_name)
            .await
            .internal_err()?;

        check_response!(response, "Failed to rename class");

        let mut text = format!(
            "{} renamed to {} in memory, not yet flushed to disk. Call 'flush' with confirm_destructive: true (or evaluate 'Workspace flushIncludingDestructive') to move its source file and rewrite cross-file references.",
            params.class, params.new_name
        );
        append_changelog_warnings(&mut text, response.value.as_ref());

        timer.ok_text(format!("{text}\n{}", self.workspace_note()))
    }

    /// Rename a method on a class in the running Beamtalk system (ADR 0114
    /// Phase 5).
    ///
    /// Sends the `rename-method` operation (BT-5728), which runs
    /// `aClass renameSelector: #old to: #new` (`Behaviour>>renameSelector:to:`,
    /// ADR 0114 Phase 3). Instance-side only — this always touches the
    /// instance-side method table;
    /// a class-side rename needs a direct `Counter class renameSelector:
    /// ... to: ...` eval, the same chokepoint limitation `remove_method`
    /// documents (`docs/development/surface-parity.md`'s `remove-method`
    /// row). Auto-rewrites only the self/super sends the cross-reference
    /// index can prove are structurally safe; everything else is recorded on
    /// the resulting `ChangeLog` entry's `candidate_sites` for human/agent
    /// review, never auto-rewritten. Memory-mutating only, joining
    /// `rename-class`/`remove-class` in the same Tier 2 flush gate.
    #[tool(
        description = "Rename a method in the running system. Of its callers, only certain self and super sends change; change the rest yourself. Files change only with a flush with confirm_destructive. Instance side only.",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn rename_method(
        &self,
        Parameters(params): Parameters<RenameMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("rename_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        let new_selector = params
            .new_selector
            .strip_prefix('#')
            .unwrap_or(&params.new_selector);
        validate_selector(new_selector)?;
        tracing::debug!(
            tool = "rename_method",
            class = %params.class,
            selector = %selector,
            new_selector = %new_selector,
            "tool invoked"
        );

        let response = self
            .client
            .rename_method(&params.class, selector, new_selector)
            .await
            .internal_err()?;

        check_response!(response, "Failed to rename method");

        let mut text = format!(
            "{}>>#{selector} renamed to #{new_selector} in memory, not yet flushed to disk. Call 'flush' with confirm_destructive: true (or evaluate 'Workspace flushIncludingDestructive') to write confirmed sites to disk. Only calls through self and super that surely mean this method were changed: look for other callers of #{selector} and change them yourself.",
            params.class
        );
        append_changelog_warnings(&mut text, response.value.as_ref());

        timer.ok_text(text)
    }

    /// Pre-save advisory precheck (ADR 0105 Phase 3).
    ///
    /// Sends `precheck-method` (`aClass precheckCompile: #selector source: body`). Nothing
    /// installs and nothing is recorded to the `ChangeLog` — this is a
    /// read-only "check before save" report of would-be-stale callers.
    #[tool(
        description = "Compile an edited method without installing it, and report which other code it would break. Instance side only. Runs no code. Body: the whole method, header included: \"withdraw: amount => ...\".",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn precheck_method(
        &self,
        Parameters(params): Parameters<PrecheckMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("precheck_method");
        validate_class_reference(&params.class)?;
        let selector = params
            .selector
            .strip_prefix('#')
            .unwrap_or(&params.selector);
        validate_selector(selector)?;
        tracing::debug!(
            tool = "precheck_method",
            class = %params.class,
            selector = %selector,
            body_len = params.body.len(),
            "tool invoked"
        );

        let response = self
            .client
            .precheck_method(&params.class, selector, &params.body)
            .await
            .internal_err()?;

        check_response!(response, "Failed to precheck method");

        let text = {
            let v = response.value_json_string();
            if v.is_empty() {
                format!("Precheck for {}>>#{}: no findings", params.class, selector)
            } else {
                v
            }
        };

        timer.ok_text(text)
    }
}

/// The most text of a file that `read_file` answers at once.
const FILE_PART_MAX: usize = 60_000;

/// The lines of `text` from `from_line` on, as many as fit in [`FILE_PART_MAX`] bytes, and
/// the line to go on from if some are left. A line that is longer comes whole.
fn file_part(text: &str, from_line: usize) -> (&str, Option<usize>) {
    let skipped = from_line.max(1) - 1;
    let start: usize = text.split_inclusive('\n').take(skipped).map(str::len).sum();
    let rest = &text[start..];
    let mut end = 0;
    for (taken, line) in rest.split_inclusive('\n').enumerate() {
        if taken > 0 && end + line.len() > FILE_PART_MAX {
            return (&rest[..end], Some(skipped + taken + 1));
        }
        end += line.len();
    }
    (rest, None)
}
