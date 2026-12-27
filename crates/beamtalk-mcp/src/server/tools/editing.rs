// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Class-editing tool family: `reload_class`, `read_method`, `save_method`, `try_method`,
//! `save_class`, `remove_method`, `remove_class`, `rename_class`,
//! `rename_method`, and `precheck_method`.
//!
//! `save_method` and `save_class` send the `save-method` / `save-class`
//! operations with structured params (BT-5203), and `remove_method`,
//! `remove_class`, `rename_class` and `rename_method` send the
//! `remove-method` / `remove-class` / `rename-class` / `rename-method`
//! operations (BT-5728): the same operations the LiveView editor dispatches,
//! with the names as params, never spliced into Beamtalk source. `precheck_method`
//! compiles to a plain Beamtalk expression run through the `evaluate` pathway;
//! `remove_method`'s `if_absent` fallback is Beamtalk code by design, evaluated
//! as a block body only when the `remove-method` reply is `selector_not_found`.
//! Most of these tools mutate memory only
//! and log a `ChangeLog` entry; writing to disk is a separate, explicit
//! `server::tools::flush` call.

use beamtalk_core::tool_expr::precheck_method_expr;
use beamtalk_core::unparse::escape_string_literal;
use rmcp::{handler::server::wrapper::Parameters, model::CallToolResult, tool, tool_router};

use crate::server::params::{
    MethodSide, PrecheckMethodParams, ReadMethodParams, ReloadClassParams, RemoveClassParams,
    RemoveMethodParams, RenameClassParams, RenameMethodParams, SaveClassParams, SaveMethodParams,
    TryMethodParams, method_body_rule,
};
use crate::server::{
    BeamtalkMcp, InternalErr, ToolTimer, check_response, error_result, validate_class_name,
    validate_selector,
};

/// Build the Beamtalk expression for the `try_method` MCP tool — ephemeral
/// patch path (ADR 0082 Phase 3). Selector is the bare form (no leading `#`).
/// A class-side patch is sent to the metaclass
/// (`Counter class tryCompile: ...`, BT-5165).
pub(crate) fn try_method_expr(class: &str, selector: &str, body: &str, side: MethodSide) -> String {
    let receiver = match side {
        MethodSide::Instance => class.to_string(),
        MethodSide::Class => format!("{class} class"),
    };
    format!(
        "{} tryCompile: #{} source: \"{}\"",
        receiver,
        selector,
        escape_string_literal(body),
    )
}

/// Add the warnings an operation reply carries to `text`: the compiler's of the
/// saved code, and a change whose entry could not be recorded, which is live but
/// `flush` will not write it. Say so rather than reporting a clean save.
fn append_changelog_warnings(text: &mut String, value: Option<&serde_json::Value>) {
    for warning in beamtalk_repl_protocol::changelog_warnings(value) {
        text.push_str("\nWarning: ");
        text.push_str(warning);
    }
}

#[tool_router(router = editing_tool_router, vis = "pub(crate)")]
impl BeamtalkMcp {
    /// Hot-reload a class, migrating running actors to the new code.
    #[tool(
        description = "Hot-reload a class. Recompiles and reloads the class, migrating any running actors to the new code.",
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn reload_class(
        &self,
        Parameters(params): Parameters<ReloadClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("reload_class");
        tracing::debug!(tool = "reload_class", class = %params.class, "tool invoked");
        validate_class_name(&params.class)?;
        // Use native Beamtalk API: ClassName reload
        let expr = format!("{} reload", params.class);
        let response = self
            .client
            .evaluate_with_options(&expr, false)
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
        description = "Read the source of one method as it runs now, live edits included, with its version. Pass that version to 'save_method' as 'base_version', so that the save is refused instead of replacing a change somebody made meanwhile. Runs no code.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn read_method(
        &self,
        Parameters(params): Parameters<ReadMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("read_method");
        validate_class_name(&params.class)?;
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
        description = concat!(
            "Durably install a method on a Beamtalk class. The method patch installs in memory and appends a durable ChangeLog entry that 'flush' will later write to disk (when the class is backed by an in-project .bt file). ",
            method_body_rule!(),
            " 'body' is passed as a String value — no escaping or quoting required from the caller. Pass side \"class\" to install a class-side method (default \"instance\"). Read the method with 'read_method' first and pass the version it answers as 'base_version': the save is then refused, and nothing lost, if somebody changed the method meanwhile. With 'base_version' a whole method is taken as it is, so a `///` comment or `@expect` you leave out of it is deleted. Answers the class and the version saved, which is the 'base_version' of your next edit. Use 'try_method' for ephemeral spikes you may discard. (ADR 0082 Phase 3, BT-2288.)"
        ),
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn save_method(
        &self,
        Parameters(params): Parameters<SaveMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("save_method");
        validate_class_name(&params.class)?;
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

        timer.ok_text(text)
    }

    /// Ephemerally install a method on a Beamtalk class (ADR 0082 Phase 3).
    ///
    /// Compiles to `aClass tryCompile: #selector source: body`. Installs in
    /// memory and logs an ephemeral `ChangeLog` entry that does not flush and
    /// auto-prunes on workspace restart. Promote a successful spike by calling
    /// `save_method` with the same source.
    #[tool(
        description = concat!(
            "Ephemerally install a method on a Beamtalk class for exploration. Installs in memory and logs an ephemeral ChangeLog entry that 'flush' skips and auto-prunes on workspace restart. Use this for spike fixes you may discard; promote a successful spike by calling 'save_method' with the same body to upgrade the intent to durable. The try gives the method a new version, so for 'base_version' call 'read_method' again after it. ",
            method_body_rule!(),
            " 'body' is passed as a String value — no escaping or quoting required from the caller. Pass side \"class\" to install a class-side method (default \"instance\"). (ADR 0082 Phase 3, BT-2288.)"
        ),
        annotations(read_only_hint = false, destructive_hint = false)
    )]
    pub(crate) async fn try_method(
        &self,
        Parameters(params): Parameters<TryMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("try_method");
        validate_class_name(&params.class)?;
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

        // `aClass tryCompile: #selector source: "body"`.
        let expr = try_method_expr(
            &params.class,
            selector,
            &params.body,
            params.side.unwrap_or_default(),
        );
        let response = self
            .client
            .evaluate_with_options(&expr, false)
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

        timer.ok_text(text)
    }

    /// Create a new Beamtalk class at a path (ADR 0082 Phase 3).
    ///
    /// Compiles to `Workspace newClass: source at: path`. Installs the class in
    /// memory and logs a durable `kind: #'new-class'` `ChangeLog` entry. The
    /// file is written to disk by a later `flush`.
    #[tool(
        description = "Create a new Beamtalk class. Compiles 'source' and installs the class in memory, then appends a durable 'kind: new-class' ChangeLog entry; a subsequent 'flush' writes the file to disk at 'path'. The path is typically relative to the project root (e.g. \"src/greeter.bt\") and must lie inside the project source tree; the basename must match the declared class name. Raises a structured error if the target already exists, lies outside the project tree, the class name does not match the basename, or a class with that name is already loaded — use 'save_method' against the existing class in that last case. (ADR 0082 Phase 3, BT-2288.)",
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

        timer.ok_text(text)
    }

    /// Remove a method from a Beamtalk class (ADR 0112 Phase 4).
    ///
    /// Sends the `remove-method` operation (BT-5728). With `if_absent`, which
    /// is Beamtalk code, a `selector_not_found` reply evaluates that code and
    /// answers its value, as `removeSelector:ifAbsent:` would (BT-5802).
    /// Removal re-exposes any inherited implementation
    /// immediately, no restart needed, and installs unconditionally including
    /// on stdlib classes — flushability, not refusal, same as `save_method`.
    #[tool(
        description = "Remove a method from a Beamtalk class. Runs 'aClass removeSelector: #selector' (the remove-method operation), which raises a selector_not_found error if the selector is not defined locally (check first with includesSelector:, or supply 'if_absent'). Removing a locally-defined override re-exposes the inherited implementation immediately, no restart needed. Installs unconditionally, including on stdlib classes — whether the resulting change is flushable to disk (not whether it takes effect in memory) depends on whether the class is backed by an in-project .bt file. 'if_absent', if supplied, is a Beamtalk expression (not a string value) evaluated as a fallback instead of raising. (ADR 0112 Phase 4, BT-3188.)",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn remove_method(
        &self,
        Parameters(params): Parameters<RemoveMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("remove_method");
        validate_class_name(&params.class)?;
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
        description = "Remove a class from the running Beamtalk system. DESTRUCTIVE (eventually): runs 'aClass removeFromSystem' (the remove-class operation), which stops any live actors of the class, terminates its gen_server, purges the BEAM module, and appends a durable 'remove-class' ChangeLog entry — but does NOT touch disk. Refuses to remove stdlib/sealed classes or a class with live subclasses (remove those first), raising a structured error. Nothing is written to disk until a separate, later 'flush' tool call with 'confirm_destructive: true' (or 'Workspace flushIncludingDestructive'); until then the pending removal shows as 'skipped: destructive' from 'flush'/'list_changes'. Reports whether the resulting ChangeEntry is flushable. (ADR 0113 Phase 4, BT-3210.)",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn remove_class(
        &self,
        Parameters(params): Parameters<RemoveClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("remove_class");
        validate_class_name(&params.class)?;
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
        description = "Rename a class in the running Beamtalk system. Runs 'aClass renameTo: #NewName' (the rename-class operation), which rewrites every in-project cross-file reference the cross-reference index can find (constructor/message sends, type annotations, superclass declarations) and re-registers the class under the new name immediately — but does NOT touch disk. Refuses a stdlib/dependency class (the xref index only covers in-project source) or a collision with an already-loaded class name, raising a structured error. Appends a durable 'rename-class' ChangeLog entry. Nothing is written to disk until a separate, later 'flush' tool call with 'confirm_destructive: true' (or 'Workspace flushIncludingDestructive'); until then the pending rename shows as 'skipped: destructive' from 'flush'/'list_changes'. Replies with a one-line summary, followed by any warning that the ChangeLog entry could not be recorded. (ADR 0114 Phase 5, BT-3276.)",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn rename_class(
        &self,
        Parameters(params): Parameters<RenameClassParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("rename_class");
        validate_class_name(&params.class)?;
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
        description = "Rename a method on a class in the running Beamtalk system. Runs 'aClass renameSelector: #old to: #new' (the rename-method operation), which auto-rewrites only the self/super sends the cross-reference index can prove are structurally safe, and raises a selector_not_found error if the selector is not defined locally. Instance-side only (send 'Counter class renameSelector: #old to: #new' directly via 'evaluate' for a class-side rename). Refuses a collision with an already-defined local selector, raising a structured error. Appends a durable 'rename-method' ChangeLog entry recording confirmed 'sites' (auto-rewritten) separately from 'candidate_sites' (reported for review, never auto-rewritten) — does NOT touch disk. Nothing is written to disk until a separate, later 'flush' tool call with 'confirm_destructive: true' (or 'Workspace flushIncludingDestructive'); until then the pending rename shows as 'skipped: destructive' from 'flush'/'list_changes'. Replies with a one-line summary, followed by any warning that the ChangeLog entry could not be recorded. (ADR 0114 Phase 5, BT-3276.)",
        annotations(read_only_hint = false, destructive_hint = true)
    )]
    pub(crate) async fn rename_method(
        &self,
        Parameters(params): Parameters<RenameMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("rename_method");
        validate_class_name(&params.class)?;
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
            "{}>>#{selector} renamed to #{new_selector} in memory, not yet flushed to disk. Call 'flush' with confirm_destructive: true (or evaluate 'Workspace flushIncludingDestructive') to write confirmed sites to disk.",
            params.class
        );
        append_changelog_warnings(&mut text, response.value.as_ref());

        timer.ok_text(text)
    }

    /// Pre-save advisory precheck (ADR 0105 Phase 3).
    ///
    /// Compiles to `aClass precheckCompile: #selector source: body`. Nothing
    /// installs and nothing is recorded to the `ChangeLog` — this is a
    /// read-only "check before save" report of would-be-stale callers.
    #[tool(
        description = concat!(
            "Compile a pending method edit and report would-be-stale dependents, without installing it. Compiles to 'aClass precheckCompile: #selector source: body' — the editor/LSP pre-save advisory (ADR 0105 Phase 3): non-blocking, the post-reload image check that runs automatically on 'save_method' remains the authority. ",
            method_body_rule!(),
            " 'body' is passed as a String value — no escaping required by the caller. Returns a report Dictionary (findings/checked/totalCandidates/notChecked/capNote/checkedOwners); an edit with no type-relevant signature change reports empty. (ADR 0105 Phase 3, BT-2782.)"
        ),
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn precheck_method(
        &self,
        Parameters(params): Parameters<PrecheckMethodParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start_quiet("precheck_method");
        validate_class_name(&params.class)?;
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

        let expr = precheck_method_expr(&params.class, selector, &params.body);
        let response = self
            .client
            .evaluate_with_options(&expr, false)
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
