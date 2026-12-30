// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Workspace lifecycle operations: create, start, stop, list, status.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::errln;
use beamtalk_workspace::unsaved_edits::unsaved_edits_of_every_run_in;
use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

use beamtalk_cli::repl_startup::{ApplicationStart, BeamPaths};
use beamtalk_workspace::application::{Application, ApplicationState};
use beamtalk_workspace::starts::{self, StartRecord};

use super::other_build::{OtherBuild, claim_project, lock_project};
use crate::commands::dir_lock::DirLock;
use miette::{IntoDiagnostic, Result, miette};
use serde::Serialize;

use crate::commands::runtime_version::require_matching_runtime;

use super::epmd::{
    EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS, EPMD_CONFLICT_MAX_RETRIES,
    EPMD_CONFLICT_RETRY_INTERVAL_MS, is_epmd_name_conflict, wait_for_epmd_deregistration,
};
use super::node_state::{
    answers_on_port, is_node_running, recorded_process_alive, unresponsive_node_error,
    workspace_node_may_be_live,
};
use super::process::{is_starting, node_to_use, settle_cut_off_start, start_detached_node};
use super::storage::{
    NodeInfo, WorkspaceMetadata, acquire_workspace_lock, cleanup_stale_node_info, generate_cookie,
    get_node_info, get_workspace_metadata, is_unused, mark_unused, mark_used, read_port_file,
    save_workspace_cookie, save_workspace_metadata, validate_workspace_name, workspace_dir,
    workspace_exists, workspace_id_for, workspaces_base_dir,
};

/// Best-effort project-identity fingerprint for `project_path`:
/// the package `name` from its `beamtalk.toml`, when the path is valid UTF-8
/// and a manifest exists and parses there. `None` on any failure — this
/// gates an *optional* confirmation for the self-heal below, not workspace
/// creation itself, so a missing/malformed manifest (or non-UTF-8 path) must
/// never turn into a hard error here.
fn project_fingerprint(project_path: &Path) -> Option<String> {
    let utf8_path = camino::Utf8Path::from_path(project_path)?;
    beamtalk_package::manifest::find_manifest(utf8_path)
        .ok()
        .flatten()
        .map(|manifest| manifest.name)
}

/// Inner logic for workspace creation, called under an already-held lock.
///
/// Does NOT acquire the lock itself — callers are responsible for holding
/// `acquire_workspace_lock` before calling this function.
fn create_workspace_impl(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    project_path: &Path,
) -> Result<WorkspaceMetadata> {
    // Re-check under lock — another process may have created the workspace
    // while we were waiting for the lock.
    if workspace_exists(paths, workspace_id)? {
        // If metadata is valid, return it. If it is corrupted/empty (e.g. from a
        // crashed write), fall through to recreate the workspace metadata.
        if let Ok(metadata) = get_workspace_metadata(paths, workspace_id) {
            // Self-heal a legacy non-absolute `project_path`: a
            // named workspace created before its project directory existed falls
            // back to storing the raw, relative path (`canonicalize()` fails at
            // creation time, see below) and metadata is never otherwise rewritten.
            // Once the directory exists, this — the next successful lookup by
            // name — can canonicalize it for free using the caller's own
            // `project_path`.
            //
            // Naively this trusts the current call's `project_path` as
            // authoritative for an existing named workspace, which a later
            // `--workspace <name>` invoked from an unrelated directory (typo,
            // wrong cwd, moved project) could abuse to silently repoint the
            // stored path — not just the informational path shown by `workspace
            // list`/`status`, but the value the *next* detached node start for
            // this workspace reads back (see `process.rs`'s
            // `prepare_workspace_paths`) to set the runtime's project root,
            // scoping live-reload file loading and `git` operations. It doesn't
            // affect message routing (that's keyed by `workspace_id`, not this
            // field).
            //
            // The heal only fires when `metadata`'s
            // recorded `project_fingerprint` (the `beamtalk.toml` package name
            // at the last successful record) is either absent (legacy metadata
            // predating this field — falls back to unconditional
            // trust, still logged) or matches the CURRENT caller's own directory
            // — an unrelated project reports a different name (or none) and is
            // rejected rather than silently repointing the stored path.
            //
            // Gated on no node currently running for this workspace: healing
            // only ever fires for legacy, not-yet-corrected metadata, so a
            // live, correctly-configured workspace can never have its on-disk
            // `project_path` corrupted invisibly out from under it.
            //
            // BT-5055 (single writer): "running" here is
            // `workspace_node_may_be_live` (PID identity as well as the port
            // probe), so a hung or still-booting node also defers the heal.
            // `write_metadata_if_no_workspace` re-checks right before the
            // write; a heal that loses that race is simply skipped.
            if !metadata.project_path.is_absolute()
                && !workspace_node_may_be_live(paths, workspace_id)
            {
                let current_fingerprint = project_fingerprint(project_path);
                // `None` (legacy metadata, or no manifest at the last successful
                // record) stays fully ungated: a heal that
                // fires from the wrong directory here adopts that wrong
                // project's fingerprint below, entrenching the mistake for
                // future heal checks rather than self-correcting. Accepted as
                // this fix's scope boundary (mirrors the pre-existing
                // creation-time fallback's same caller-supplied-path trust) —
                // narrowing it further would need the "no fingerprint yet"
                // case to independently verify identity too, which is exactly
                // the confirmation this field doesn't have yet to check against.
                let identity_confirmed = match &metadata.project_fingerprint {
                    None => true,
                    Some(recorded) => current_fingerprint.as_ref() == Some(recorded),
                };
                if !identity_confirmed {
                    errln!(
                        "Not updating workspace '{workspace_id}' project_path: the current \
                         directory's project identity ({current:?}) doesn't match the one \
                         recorded for it ({recorded:?}) — re-run from the workspace's actual \
                         project directory, or pass an unambiguous path, to avoid repointing \
                         the wrong workspace.",
                        current = current_fingerprint,
                        recorded = metadata.project_fingerprint
                    );
                    return Ok(metadata);
                }
                if let Ok(canonical_project_path) = beamtalk_core::paths::canonicalize(project_path)
                {
                    let healed = WorkspaceMetadata {
                        project_path: canonical_project_path,
                        project_fingerprint: current_fingerprint
                            .or_else(|| metadata.project_fingerprint.clone()),
                        ..metadata.clone()
                    };
                    // Best-effort: a failed heal write (disk full, permissions)
                    // must not fail workspace creation over a `project_path` that
                    // was already valid and usable — matches this function's
                    // no-error-on-`project_path` contract above.
                    if matches!(write_metadata_if_no_workspace(paths, &healed), Ok(true)) {
                        errln!(
                            "Updated workspace '{workspace_id}' project_path: '{}' -> '{}' \
                             (run from the wrong directory? re-run from the workspace's \
                             actual project directory to correct it)",
                            metadata.project_path.display(),
                            healed.project_path.display()
                        );
                        return Ok(healed);
                    }
                }
            }
            return Ok(metadata);
        }
    }

    // Create workspace directory
    let dir = workspace_dir(paths, workspace_id)?;
    super::storage::create_private_dir_all(&dir)?;

    // Only generate a new cookie when one doesn't already exist. Preserving the
    // existing cookie is important when recovering from corrupt metadata: a live
    // node still holds the old cookie in memory, so overwriting it would break
    // reconnection / authentication.
    if !dir.join("cookie").exists() {
        let cookie = generate_cookie();
        save_workspace_cookie(paths, workspace_id, &cookie)?;
    }

    // Create metadata
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .into_diagnostic()?
        .as_secs();

    // Canonicalize before storing: `metadata.json`'s `project_path` must always
    // be an absolute, canonical path, never a bare relative string like ".".
    // A relative stored path later resolves against whichever
    // process happens to read it back, not wherever the workspace was
    // actually created, letting an unrelated caller collide with it. Every
    // caller of `create_workspace_impl` derives `workspace_id` from
    // `workspace_id_for`, which already canonicalizes `project_path` when
    // generating the ID from the path (the `workspace_name` branch skips
    // that, so canonicalize here too rather than assume it happened upstream).
    //
    // Falls back to the raw path rather than erroring when canonicalization
    // fails (e.g. a named workspace created against a not-yet-existing
    // directory) — this function never rejects workspace creation on
    // account of `project_path`.
    // `find_workspace_by_project_path`'s defense-in-depth check already
    // treats a non-absolute stored path as unmatchable, so a raw fallback
    // here can't reintroduce the wildcard-match bug.
    let canonical_project_path = beamtalk_core::paths::canonicalize(project_path)
        .unwrap_or_else(|_| project_path.to_path_buf());

    let metadata = WorkspaceMetadata {
        workspace_id: workspace_id.to_string(),
        project_path: canonical_project_path,
        created_at: now,
        // Recorded now so a later self-heal (above) can confirm an
        // out-of-directory `--workspace <name>` invocation is still the same
        // project before trusting its `project_path`. `None` when the project
        // has no readable `beamtalk.toml` (or a non-UTF-8 path) — that's not
        // an error here, it just leaves this heal ungated, same as legacy
        // metadata predating this field.
        project_fingerprint: project_fingerprint(project_path),
    };

    if !write_metadata_if_no_workspace(paths, &metadata)? {
        return Err(miette!(
            "workspace '{workspace_id}' is running but its metadata.json is missing or \
             unreadable. The running workspace owns that file and rewrites it itself on \
             its next change, so the CLI will not write it. Retry in a moment, or run \
             `beamtalk workspace stop {workspace_id}` and try again."
        ));
    }

    Ok(metadata)
}

/// The CLI's only path to `metadata.json` (BT-5055, single writer): write
/// `metadata` directly **only when no workspace node could be alive**.
///
/// While a node is alive it is the sole writer of the file; the CLI never
/// writes beside it, so there is no read-merge-write overlap and no lock.
/// Returns `Ok(true)` when written, `Ok(false)` when a node may be alive and
/// nothing was written (the caller decides: skip a best-effort heal, or
/// report). Never waits on the node, so a hung node cannot block the CLI.
///
/// Callers hold the per-workspace lock, and `get_or_start_workspace`/stop
/// are the only starters/stoppers and take the same lock, so a CLI-managed
/// node cannot start or stop between this check and the write. The check is
/// done as late as possible anyway, and a node that appears regardless
/// merges the CLI's keys (BT-5014) on its next persist.
fn write_metadata_if_no_workspace(
    paths: &BeamtalkPaths,
    metadata: &WorkspaceMetadata,
) -> Result<bool> {
    if workspace_node_may_be_live(paths, &metadata.workspace_id) {
        return Ok(false);
    }
    save_workspace_metadata(paths, metadata)?;
    Ok(true)
}

/// Create a new workspace.
pub fn create_workspace(
    env: &Env,
    paths: &BeamtalkPaths,
    project_path: &Path,
    workspace_name: Option<&str>,
) -> Result<WorkspaceMetadata> {
    let workspace_id = workspace_id_for(project_path, workspace_name)?;

    // Acquire exclusive lock to prevent TOCTOU race on concurrent creation.
    // The lock is released when `_lock` is dropped at end of scope.
    let _lock = acquire_workspace_lock(env, paths, &workspace_id)?;

    let metadata = create_workspace_impl(paths, &workspace_id, project_path)?;
    mark_used(paths, &workspace_id)?;
    Ok(metadata)
}

/// A start of a project's workspace by this process. From [`begin`](Self::begin) on,
/// `workspace list` shows the workspace as starting, and `workspace stop` ends the
/// start (BT-7373). Over when dropped.
pub struct ProjectStart<'a> {
    env: &'a Env,
    paths: &'a BeamtalkPaths,
    project_path: &'a Path,
    workspace_id: String,
    record: Option<StartRecord>,
    /// Of the project ([`lock_project`]), once it is taken.
    project_lock: Option<DirLock>,
}

impl<'a> ProjectStart<'a> {
    /// Record the start, and create the workspace if there is none. Call it before
    /// anything that takes long, such as compiling the project.
    pub fn begin(
        env: &'a Env,
        paths: &'a BeamtalkPaths,
        project_path: &'a Path,
        workspace_name: Option<&str>,
        beam_paths: &BeamPaths,
    ) -> Result<Self> {
        let workspace_id = workspace_id_for(project_path, workspace_name)?;
        // Without the lock if there is one: another start may hold it for minutes.
        if get_workspace_metadata(paths, &workspace_id).is_err() {
            let _lock = acquire_workspace_lock(env, paths, &workspace_id)?;
            let is_new = !workspace_exists(paths, &workspace_id)?;
            if is_new {
                // A start that is refused (BT-7352) leaves no new workspace behind:
                // `workspace stop` in this project would find it instead of the
                // running one.
                require_matching_runtime(env, beam_paths)?;
                // Before the workspace is there for others, in case this process is killed.
                mark_unused(paths, &workspace_id)?;
            }
            if let Err(e) = create_workspace_impl(paths, &workspace_id, project_path) {
                // It may belong to a node that runs without its metadata.
                if let Err(mark) = mark_used(paths, &workspace_id) {
                    errln!("warning: workspace '{workspace_id}' stays marked as unused: {mark}");
                }
                return Err(e);
            }
        }
        let record = StartRecord::write(&workspace_dir(paths, &workspace_id)?)
            .inspect_err(|e| errln!("warning: could not record the start of the workspace: {e}"))
            .ok();
        Ok(Self {
            env,
            paths,
            project_path,
            workspace_id,
            record,
            project_lock: None,
        })
    }

    /// Call it before compiling the project: `Some` if its workspace runs and is of
    /// another build. Use that one then, and don't compile. Otherwise no other command
    /// starts a workspace of the project until this start is over (BT-7416).
    ///
    /// Waits for a start in progress.
    ///
    /// # Errors
    /// Another workspace of the project runs and is of another build, or a running one
    /// doesn't say what it is.
    pub(crate) fn claim_project(&mut self) -> Result<Option<OtherBuild>> {
        let (lock, other) =
            claim_project(self.env, self.paths, self.project_path, &self.workspace_id)?;
        self.project_lock = lock;
        Ok(other)
    }

    /// Go on to start the node, with the workspace's lock held.
    fn claim(&mut self) -> Result<()> {
        // `prune` may have removed the workspace just before the record was written.
        if let Some(record) = &mut self.record
            && !record.claim().into_diagnostic()?
            && workspace_exists(self.paths, &self.workspace_id)?
        {
            return Err(miette!(
                "The start of workspace '{}' was ended by `beamtalk workspace stop`",
                self.workspace_id
            ));
        }
        mark_used(self.paths, &self.workspace_id)
    }

    /// Remove the workspace if a start created it and none used it.
    fn discard(&self) -> Result<()> {
        // Another start uses it, and may hold the lock for minutes.
        if start_under_way(self.paths, &self.workspace_id) {
            return Ok(());
        }
        let _lock = acquire_workspace_lock(self.env, self.paths, &self.workspace_id)?;
        if is_unused(self.paths, &self.workspace_id)
            && probe_node_status(self.paths, &self.workspace_id).0 == WorkspaceStatus::Stopped
        {
            remove_stopped(self.paths, &self.workspace_id, false, false)?;
        }
        Ok(())
    }
}

impl Drop for ProjectStart<'_> {
    fn drop(&mut self) {
        self.record = None;
        if is_unused(self.paths, &self.workspace_id)
            && let Err(e) = self.discard()
        {
            tracing::warn!(error = %e, "could not remove the workspace of a start that failed");
        }
    }
}

/// Get or start the workspace node of `start`.
/// Returns (`NodeInfo`, bool) where bool indicates if a new node was started.
///
/// `config.otp_app_name` is forwarded to [`start_detached_node`]: when `Some`, the named
/// OTP application is started inside the workspace after class bootstrap completes,
/// ensuring all project classes are registered before the supervisor's `init/1` runs.
pub fn get_or_start_workspace(
    mut start: ProjectStart<'_>,
    beam_paths: &BeamPaths,
    extra_code_paths: &[PathBuf],
    config: &super::WorkspaceConfig<'_>,
) -> Result<(NodeInfo, bool, String)> {
    let (env, paths, project_path) = (start.env, start.paths, start.project_path);
    let workspace_id = start.workspace_id.clone();

    // Acquire exclusive lock covering the full check-is-running + start sequence.
    //
    // Without this lock, two concurrent callers (e.g. IDE extension + terminal both
    // starting `beamtalk repl`) can both observe "not running" and both attempt
    // `start_detached_node`, causing the second call to fail when EPMD rejects the
    // duplicate node name.
    //
    // With the lock:
    // - The first caller acquires it, creates the workspace, starts the node, releases the lock.
    // - The second caller blocks until the lock is released, then acquires it, finds the
    //   node already running (written by the first caller), and returns it directly.
    //
    // The lock is released when `_lock` is dropped at end of scope (including error paths).
    //
    // First comes the lock of the project, so a workspace of any name waits for a command
    // that compiles the project (BT-7416).
    if start.project_lock.is_none() {
        start.project_lock = lock_project(env, paths, project_path)?;
    }
    let _lock = acquire_workspace_lock(env, paths, &workspace_id)?;

    start.claim()?;

    // Create the workspace if it is gone again (under lock)
    create_workspace_impl(paths, &workspace_id, project_path)?;

    settle_cut_off_start(paths, &workspace_id)?;

    // Check if node is already running (under lock)
    if let Some(node_info) = node_to_use(paths, &workspace_id)? {
        if is_node_running(paths, &node_info, Some(&workspace_id)) {
            return Ok((node_info, false, workspace_id)); // Existing node
        }
        // A node of this workspace whose process is still alive but does
        // not answer: keep its node.info (prune relies on it to spare the
        // directory) and say so, rather than starting a second node that
        // epmd would reject.
        if let Some(err) = unresponsive_node_error(paths, &workspace_id, &node_info) {
            return Err(err);
        }
        // Stale node.info file - orphaned workspace detected
        errln!("Cleaning up orphaned workspace: {workspace_id}");
        cleanup_stale_node_info(paths, &workspace_id)?;
    }

    // BT-7352: what this command starts is of its own build.
    require_matching_runtime(env, beam_paths)?;

    // BT-5396 / BT-5398: a node of this name may still hold its epmd
    // registration — one still exiting (a `stop` that just returned, a node
    // killed a moment ago), or a live node from another HOME/BEAMTALK_HOME
    // sharing this epmd. Give a dying node time to go; if the name is still
    // taken, say so instead of timing out waiting for a PID file.
    let node_name = beamtalk_workspace::workspace_node_name(&workspace_id);
    if beamtalk_workspace::epmd::is_registered(&node_name).unwrap_or(false)
        && wait_for_epmd_deregistration(&node_name, EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS).is_err()
        // Only a positive answer blames another node: a wait that ended on
        // epmd query errors proves nothing, so try the start instead.
        && beamtalk_workspace::epmd::is_registered(&node_name).unwrap_or(false)
    {
        // It may be this workspace's own, from a start that was killed: such a node can
        // have written its PID only now.
        let own = get_node_info(paths, &workspace_id)?
            .and_then(|info| unresponsive_node_error(paths, &workspace_id, &info));
        return Err(own.unwrap_or_else(|| node_name_in_use_error(&workspace_id, &node_name)));
    }

    // Start new detached node, retrying if epmd still holds a stale registration
    // from a recently-killed node with the same name.
    //
    // When a BEAM node is force-killed, epmd may retain its name registration
    // for a short period. Erlang rejects the new node startup in that case and
    // exits immediately (the PID file is never written). We detect this via the
    // startup.log, wait for epmd to clear the stale entry using TCP NAMES_REQ,
    // and retry — avoiding a spurious 15-second timeout failure.
    let mut last_err = None;
    for attempt in 0..=EPMD_CONFLICT_MAX_RETRIES {
        if attempt > 0 {
            // Wait for epmd to release the old registration before retrying.
            // Best-effort: proceed even if the wait times out.
            let _ = wait_for_epmd_deregistration(&node_name, EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS);
            std::thread::sleep(Duration::from_millis(EPMD_CONFLICT_RETRY_INTERVAL_MS));
        }

        match start_detached_node(
            env,
            paths,
            &workspace_id,
            beam_paths,
            extra_code_paths,
            config,
        ) {
            Ok(node_info) => return Ok((node_info, true, workspace_id)),
            Err(e) => {
                if config.application == ApplicationStart::Optional
                    && application_ended_node(paths, &workspace_id, &e)
                {
                    let _ = wait_for_epmd_deregistration(
                        &node_name,
                        EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS,
                    );
                    let without = super::WorkspaceConfig {
                        application: ApplicationStart::EndedNode,
                        ..config.clone()
                    };
                    return start_detached_node(
                        env,
                        paths,
                        &workspace_id,
                        beam_paths,
                        extra_code_paths,
                        &without,
                    )
                    .map(|node_info| (node_info, true, workspace_id));
                }
                if attempt < EPMD_CONFLICT_MAX_RETRIES
                    && is_epmd_name_conflict(paths, &workspace_id)
                {
                    errln!(
                        "epmd name conflict for workspace '{workspace_id}' \
                         (attempt {}/{EPMD_CONFLICT_MAX_RETRIES}), retrying...",
                        attempt + 1
                    );
                    last_err = Some(e);
                    continue;
                }
                return Err(e);
            }
        }
    }

    Err(last_err.unwrap_or_else(|| {
        miette!("Failed to start workspace node after {EPMD_CONFLICT_MAX_RETRIES} attempts")
    }))
}

/// Whether the node of the start that failed with `error` ended while it started
/// the project's application (`Erlang erlang halt: 1`, BT-7373).
fn application_ended_node(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    error: &miette::Report,
) -> bool {
    error.is::<super::StartupEnded>()
        && super::storage::workspace_dir(paths, workspace_id)
            .ok()
            .and_then(|dir| Application::read(&dir))
            .is_some_and(|application| application.state == ApplicationState::Starting)
}

/// The error for a workspace whose node name another node already holds in
/// epmd (BT-5396): typically a same-named workspace started under another
/// `HOME`/`BEAMTALK_HOME` by another user or CI job on the same epmd.
///
/// A node this workspace has on record never gets here
/// ([`unresponsive_node_error`] names its PID first), so the holder's PID is
/// unknown: the message says how to look it up instead (BT-6894).
fn node_name_in_use_error(workspace_id: &str, node_name: &str) -> miette::Report {
    let port = beamtalk_workspace::epmd::epmd_port();
    // The node name is on the node's command line (`-sname`).
    let find = if cfg!(unix) {
        let short_name = node_name.split('@').next().unwrap_or(node_name);
        format!("\nTo find the process that holds the name: `pgrep -fl {short_name}`")
    } else {
        String::new()
    };
    miette!(
        "Node name '{node_name}' is already in use: another node registered it with epmd \
         (port {port}) and it did not go away within {EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS}s.\n\
         A workspace named '{workspace_id}' is probably running under another HOME or \
         BEAMTALK_HOME. Stop it, pick a different workspace name, or give each user or CI \
         job its own epmd with ERL_EPMD_PORT.{find}"
    )
}

/// Summary of a workspace for listing purposes.
#[derive(Debug, Clone, Serialize)]
pub struct WorkspaceSummary {
    /// Unique workspace identifier — a hash of the project path for
    /// [`WorkspaceKind::Workspace`], or the release's own name for
    /// [`WorkspaceKind::Release`] (ADR 0125 §1.2's `[release] name`,
    /// `generate_sys_config`'s `workspace_id`).
    pub workspace_id: String,
    /// Absolute path to the project directory. `None` for
    /// [`WorkspaceKind::Release`]: a release node has no
    /// `metadata.json` (ADR 0125 §1.4 — only workspace mode writes disk
    /// artifacts), so its original build-time project path is unknown
    /// to this listing.
    pub project_path: Option<PathBuf>,
    /// Whether this is a persistent dev workspace or an OTP release's
    /// console (ADR 0125 §1.4/§1.6).
    pub kind: WorkspaceKind,
    /// Whether the workspace BEAM node is currently running.
    pub status: WorkspaceStatus,
    /// TCP port of the running node, if any.
    pub port: Option<u16>,
    /// OS process ID of the running node, if any. Always `None` for
    /// [`WorkspaceKind::Release`] — release nodes write no `pid` file.
    pub pid: Option<u32>,
    /// Unix timestamp (seconds) when the workspace was created. `None` for
    /// [`WorkspaceKind::Release`] (no `metadata.json` to read it from).
    pub created_at: Option<u64>,
}

/// Whether a listed workspace is a persistent dev workspace (`beamtalk
/// repl`/`beamtalk workspace create`) or a running OTP release's console
/// (`[release] console = true`, ADR 0125 §1.6). A release node is
/// discovered purely from its REPL port file
/// (`~/.beamtalk/workspaces/<name>/port`) — it writes no
/// `metadata.json`/`node.info`, so it supports `list` but not yet the
/// name-based `attach`/`stop`/`status` flows those files back (those still
/// need `--port`/`--cookie`, since a release's cookie is deliberately never
/// persisted to disk — ADR 0125 §1.6).
/// Named `Workspace`, not `Dev`, so `#[serde(rename_all = "lowercase")]`'s
/// `--json` output ("workspace") agrees with [`Display`](std::fmt::Display)'s
/// human-table rendering ("workspace") — a mismatched pair here previously
/// showed `"kind":"dev"` in JSON next to `workspace` in the table for the
/// identical row.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum WorkspaceKind {
    Workspace,
    Release,
}

impl std::fmt::Display for WorkspaceKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Workspace => write!(f, "workspace"),
            Self::Release => write!(f, "release"),
        }
    }
}

/// Running status of a workspace.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, clap::ValueEnum)]
#[serde(rename_all = "lowercase")]
pub enum WorkspaceStatus {
    /// The workspace BEAM node is alive and reachable.
    Running,
    /// The node is starting: its application is not up yet
    Starting,
    /// The workspace has no running BEAM node.
    Stopped,
    // BT-5401: a stale workspace still has its `node.info` but nothing
    // answers on the recorded port and its process is gone. `workspace stop`
    // removes `node.info`, so a cleanly stopped workspace is never stale.
    /// The node exited without `workspace stop` (killed or crashed); `prune` removes it
    Stale,
    // The recorded process is alive (same PID and start time) but its port
    // is silent: hung, or wedged mid-shutdown. Not pruned (its directory is
    // in use) and not restartable until it exits.
    /// The node's process is alive but not answering; `stop --force` kills it
    Unresponsive,
}

impl std::fmt::Display for WorkspaceStatus {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Running => write!(f, "running"),
            Self::Starting => write!(f, "starting"),
            Self::Stopped => write!(f, "stopped"),
            Self::Stale => write!(f, "stale"),
            Self::Unresponsive => write!(f, "unresponsive"),
        }
    }
}

/// Extract a workspace ID string from a workspace directory path.
///
/// Returns `None` for paths that lack a valid UTF-8 filename, have an empty
/// name, or whose name doesn't pass `validate_workspace_name` (e.g. paths
/// ending in `..`, non-UTF-8 characters, or unexpected directory entries).
/// Callers can safely skip `None` entries.
fn workspace_id_from_path(path: &Path) -> Option<String> {
    let id = path
        .file_name()
        .and_then(|n| n.to_str())
        .filter(|s| !s.is_empty())
        .map(str::to_owned)?;
    validate_workspace_name(&id).ok()?;
    Some(id)
}

/// Probe a workspace node's liveness.
///
/// Returns `(Running, Some(NodeInfo))` if the node answers on its port;
/// `(Unresponsive, Some(NodeInfo))` if it does not but its recorded process
/// is still alive ([`recorded_process_alive`]), or `Starting` as long as its
/// start may take ([`is_starting`]); `(Starting, None)` if it has no node yet but
/// a process starts it ([`start_under_way`]); `(Stale, None)` if a
/// `node.info` is left and its process is gone (it died without
/// `workspace stop`, which removes the file); or `(Stopped, None)` when there
/// is no readable `node.info`.
///
/// The stale `node.info` is deliberately kept (BT-5401): it is the only
/// record that the node died rather than being stopped, so deleting it here
/// turned a crash into an ordinary `stopped` on the next listing. `prune`
/// and the next start of the workspace remove it.
fn probe_node_status(
    paths: &BeamtalkPaths,
    workspace_id: &str,
) -> (WorkspaceStatus, Option<NodeInfo>) {
    match get_node_info(paths, workspace_id) {
        Ok(Some(info)) if is_node_running(paths, &info, Some(workspace_id)) => {
            (WorkspaceStatus::Running, Some(info))
        }
        Ok(Some(info)) if recorded_process_alive(&info) => {
            let status = if is_starting(paths, workspace_id) {
                WorkspaceStatus::Starting
            } else {
                WorkspaceStatus::Unresponsive
            };
            (status, Some(info))
        }
        _ if start_under_way(paths, workspace_id) => (WorkspaceStatus::Starting, None),
        Ok(Some(_)) => (WorkspaceStatus::Stale, None),
        _ => (WorkspaceStatus::Stopped, None),
    }
}

/// Whether some process starts the workspace, which may have no node yet (BT-7373).
fn start_under_way(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    workspace_dir(paths, workspace_id).is_ok_and(|dir| !starts::under_way(&dir).is_empty())
}

/// Probe a release node's liveness from its bare port file — the only
/// artifact it writes (see [`WorkspaceKind::Release`]). Unlike
/// [`probe_node_status`], there is no `node.info` to go stale, so nothing
/// here is cleaned up; a dead release simply stops reporting as running the
/// next time its port stops accepting connections.
fn probe_release_node_status(
    paths: &BeamtalkPaths,
    workspace_id: &str,
) -> (WorkspaceStatus, Option<u16>) {
    let Ok(Some((port, nonce))) = read_port_file(paths, workspace_id) else {
        return (WorkspaceStatus::Stopped, None);
    };
    // `node_name`/`pid` are unused by `is_node_running` (it only checks
    // `port`/`nonce`/`bind_addr`) and are never read back from this
    // throwaway `NodeInfo` — a release node has no `node.info` to source
    // real values from.
    //
    // `bind_addr: None` (→ `connect_host()`'s 127.0.0.1 default) is a known
    // gap, not an oversight: the port file
    // (`beamtalk_repl_server:write_port_file/3`) only ever contains
    // `PORT\nNONCE`, never the configured `[release] bind` address, so a
    // release explicitly bound to a specific non-loopback interface would
    // be probed on the wrong host here and `list` would report it stopped
    // while it's actually running. Not correctness-critical today —
    // `attach`/`stop` for release nodes already require an explicit
    // `--port`/`--host`, so only this `list` status column is affected —
    // but a real fix would need `bind_addr` threaded into the port file the
    // way `node.info` carries it for dev workspaces.
    let info = NodeInfo {
        node_name: format!("{workspace_id}@localhost"),
        port,
        pid: 0,
        start_time: None,
        nonce,
        bind_addr: None,
    };
    if is_node_running(paths, &info, Some(workspace_id)) {
        (WorkspaceStatus::Running, Some(port))
    } else {
        (WorkspaceStatus::Stopped, None)
    }
}

/// A dev workspace whose `metadata.json` exists but cannot be read or
/// parsed (a torn write, a permissions slip). [`list_workspaces`] reports it
/// here instead of dropping it, so `workspace list` can warn about it and
/// never claim there are no workspaces while one exists (BT-5787).
#[derive(Debug, Clone, Serialize)]
pub struct UnreadableWorkspace {
    /// The workspace's directory name.
    pub workspace_id: String,
    /// The `metadata.json` that could not be read.
    pub metadata_path: PathBuf,
    /// The rendered read/parse error; it names `metadata_path`.
    pub error: String,
    /// What to do about it, when the error carries a hint (the corrupt-file
    /// hint `workspace status` also gives, BT-5416).
    pub help: Option<String>,
}

impl UnreadableWorkspace {
    /// The stderr warning `workspace list` and `prune` give for it: the
    /// error, then its `help:` line.
    pub fn warning(&self) -> String {
        let mut text = format!("warning: {}", self.error);
        if let Some(help) = &self.help {
            text.push_str("\n  help: ");
            text.push_str(help);
        }
        text
    }
}

/// Everything [`list_workspaces`] found.
#[derive(Debug, Clone, Default)]
pub struct WorkspaceListing {
    /// Readable workspaces and releases, sorted by ID.
    pub workspaces: Vec<WorkspaceSummary>,
    /// Workspaces whose `metadata.json` exists but could not be read, sorted
    /// by ID. Not in `workspaces`: their project and creation time are unknown.
    pub unreadable: Vec<UnreadableWorkspace>,
}

/// List all workspaces found in `~/.beamtalk/workspaces/`.
///
/// Recognizes two kinds of directory (see [`WorkspaceKind`]): a dev
/// workspace's own `metadata.json`, or — absent that — an OTP release's
/// bare REPL port file. A directory with neither is some other, unrelated
/// thing (or leftover lock-file cruft `workspace_dir`/`acquire_workspace_lock`
/// itself may create) and is silently skipped, exactly as before this
/// function knew about releases at all. A workspace whose `metadata.json`
/// cannot be read is never skipped silently: it goes in
/// [`WorkspaceListing::unreadable`] (BT-5787).
pub fn list_workspaces(paths: &BeamtalkPaths) -> Result<WorkspaceListing> {
    let workspaces_dir = workspaces_base_dir(paths)?;

    if !workspaces_dir.exists() {
        return Ok(WorkspaceListing::default());
    }

    let mut summaries = Vec::new();
    let mut unreadable = Vec::new();

    let entries = fs::read_dir(&workspaces_dir).into_diagnostic()?;
    for entry in entries {
        let entry = entry.into_diagnostic()?;
        let path = entry.path();

        if !path.is_dir() {
            continue;
        }

        let Some(workspace_id) = workspace_id_from_path(&path) else {
            continue;
        };

        let metadata_path = path.join("metadata.json");
        if metadata_path.exists() {
            let metadata = match get_workspace_metadata(paths, &workspace_id) {
                Ok(metadata) => metadata,
                Err(err) => {
                    unreadable.push(UnreadableWorkspace {
                        workspace_id,
                        metadata_path,
                        error: err.to_string(),
                        help: err.help().map(|help| help.to_string()),
                    });
                    continue;
                }
            };

            let (status, node) = probe_node_status(paths, &workspace_id);
            let port = node.as_ref().and_then(NodeInfo::reported_port);
            let pid = node.as_ref().map(|i| i.pid);

            summaries.push(WorkspaceSummary {
                workspace_id,
                project_path: Some(metadata.project_path),
                kind: WorkspaceKind::Workspace,
                status,
                port,
                pid,
                created_at: Some(metadata.created_at),
            });
        } else if path.join("port").is_file() {
            let (status, port) = probe_release_node_status(paths, &workspace_id);

            summaries.push(WorkspaceSummary {
                workspace_id,
                project_path: None,
                kind: WorkspaceKind::Release,
                status,
                port,
                pid: None,
                created_at: None,
            });
        }
    }

    // Sort by workspace_id for stable output
    summaries.sort_unstable_by(|a, b| a.workspace_id.cmp(&b.workspace_id));
    unreadable.sort_unstable_by(|a, b| a.workspace_id.cmp(&b.workspace_id));

    Ok(WorkspaceListing {
        workspaces: summaries,
        unreadable,
    })
}

/// Outcome of [`prune_workspaces`].
#[derive(Debug, Clone, Default, Serialize)]
pub struct PruneReport {
    /// Workspace IDs whose on-disk state was removed — or, with
    /// `dry_run`, would be removed.
    pub removed: Vec<String>,
    /// Running workspaces left untouched. Never pruned, even with `--project`.
    pub skipped_running: usize,
    /// Release rows within the `--project` filter, left untouched. A
    /// stopped release's `port` file is its only artifact; deleting it races
    /// a release that is starting up (port file written, not yet accepting),
    /// so prune leaves releases alone — use `workspace stop` for those.
    pub skipped_releases: usize,
    /// Workspaces prune tried and failed to remove, with the error. One
    /// failure (e.g. `remove_dir_all` blocked by an open handle on Windows)
    /// never stops the rest of the run, so `removed` stays an accurate
    /// account of what was deleted.
    pub failed: Vec<PruneFailure>,
    /// Workspaces in `removed` whose `metadata.json` was unreadable
    /// (BT-5787): stopped, so prune removed them like any other.
    pub removed_unreadable: Vec<String>,
    /// Unreadable workspaces prune left in place: not corrupt but unreadable
    /// (a read error), running, of unknown liveness, or outside the
    /// `--project` filter (see [`UnreadableWorkspace::matches_project_filter`]).
    pub kept_unreadable: Vec<UnreadableWorkspace>,
    /// Stopped workspaces left in place because deleting them would delete the
    /// text of unsaved edits (BT-7095), each with what to say about it.
    pub kept_edits: Vec<KeptEdits>,
    /// Workspaces outside a single-project `--project` directory filter that
    /// `--nested` would have included (BT-5731), so a caller that matched
    /// nothing can say why.
    pub only_with_nested: usize,
}

/// One workspace [`prune_workspaces`] kept for the unsaved edits in it.
#[derive(Debug, Clone, Serialize)]
pub struct KeptEdits {
    /// The workspace that was kept.
    pub workspace_id: String,
    /// How many edits are in no file, and where their text is.
    pub reason: String,
}

/// One workspace [`prune_workspaces`] could not remove.
#[derive(Debug, Clone, Serialize)]
pub struct PruneFailure {
    /// The workspace that was not (fully) removed.
    pub workspace_id: String,
    /// The rendered error.
    pub error: String,
}

/// A parsed `--project` filter for `workspace list` and `prune`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ProjectFilter {
    /// Case-insensitive substring of the project path or workspace ID (the
    /// lowercased needle).
    Substring(String),
    /// One project (BT-5731): matches workspaces whose project path is
    /// exactly `root`, the canonical project root enclosing the canonical
    /// directory `dir` the user named.
    Project { root: PathBuf, dir: PathBuf },
    /// `--nested`: the enclosing project `root` plus every project at or
    /// below `dir`, compared by path components, so `/u/app` never matches
    /// `/u/app2`.
    Under { root: PathBuf, dir: PathBuf },
}

impl ProjectFilter {
    /// Parse a `--project` value (BT-5423, BT-5731).
    ///
    /// Stored project paths are canonical and absolute, so a relative path
    /// (`.`, `..`, `./app`, `sub/dir`) never matched as a substring. A value
    /// written as a path (`.`/`..`, absolute, or containing a separator)
    /// that names an existing directory is resolved the way a workspace
    /// records its project: [`beamtalk_project::discover_project_root`] walks
    /// up from it (as typed, made absolute) to the nearest directory holding
    /// `beamtalk.toml` or `.beamtalk` (else the directory itself), and that
    /// root is canonicalized. It matches that project only, so `--project .`
    /// from a subdirectory means "this project". With `nested`, it also
    /// matches every project at or below the directory (a parent of several
    /// projects). Anything else (a bare word such as `myapp`) stays the plain
    /// substring it always was.
    ///
    /// A path-like value that is not an existing directory is a substring
    /// too, except with `nested` (which needs a directory) or `strict_paths`
    /// (`prune`, where a typo must not delete other projects' workspaces):
    /// both are errors.
    pub(crate) fn parse(raw: &str, nested: bool, strict_paths: bool) -> Result<Self> {
        let path = Path::new(raw);
        let looks_like_path = raw == "."
            || raw == ".."
            || path.is_absolute()
            || raw.contains('/')
            || raw.contains(std::path::MAIN_SEPARATOR);
        let resolved = looks_like_path.then(|| Self::resolve_dir(path)).flatten();
        match resolved {
            Some((dir, root)) if nested => Ok(Self::Under { root, dir }),
            Some((dir, root)) => Ok(Self::Project { root, dir }),
            None if nested => Err(miette!(
                "--nested needs --project to name an existing directory, got '{raw}'"
            )),
            None if looks_like_path && strict_paths => {
                Err(miette!("--project '{raw}' is not an existing directory"))
            }
            None => Ok(Self::Substring(raw.to_lowercase())),
        }
    }

    /// `(canonical dir, canonical enclosing project root)` for an existing
    /// directory, or `None`. Walks up before canonicalizing, the order
    /// workspace creation uses, so a symlinked or junctioned component
    /// resolves to the same project. A path with `..` is canonicalized first,
    /// since walking up from `a/..` lexically would go the wrong way.
    fn resolve_dir(path: &Path) -> Option<(PathBuf, PathBuf)> {
        let absolute = if path.is_absolute() {
            path.to_path_buf()
        } else {
            std::env::current_dir().ok()?.join(path)
        };
        let dir = beamtalk_core::paths::canonicalize(&absolute)
            .ok()
            .filter(|p| p.is_dir())?;
        let start: PathBuf = if path
            .components()
            .any(|c| matches!(c, std::path::Component::ParentDir))
        {
            dir.clone()
        } else {
            // Drops `.` components, so `cwd/.` walks up from `cwd`.
            absolute.components().collect()
        };
        let root = beamtalk_project::discover_project_root(&start);
        let root = beamtalk_core::paths::canonicalize(&root).unwrap_or(root);
        Some((dir, root))
    }

    /// The `--nested` form of a single-project filter, to tell a user whose
    /// directory filter matched nothing that `--nested` would match more.
    pub(crate) fn widened(&self) -> Option<Self> {
        match self {
            Self::Project { root, dir } => Some(Self::Under {
                root: root.clone(),
                dir: dir.clone(),
            }),
            Self::Substring(_) | Self::Under { .. } => None,
        }
    }
}

impl WorkspaceSummary {
    /// Whether this row matches a `--project` filter.
    pub(crate) fn matches_project_filter(&self, filter: &ProjectFilter) -> bool {
        match filter {
            ProjectFilter::Project { root, .. } => self.project_path.as_ref() == Some(root),
            ProjectFilter::Under { root, dir } => self
                .project_path
                .as_ref()
                .is_some_and(|p| p == root || p.starts_with(dir)),
            ProjectFilter::Substring(needle) => {
                let path_hit = self
                    .project_path
                    .as_ref()
                    .is_some_and(|p| p.to_string_lossy().to_lowercase().contains(needle));
                path_hit || self.workspace_id.to_lowercase().contains(needle)
            }
        }
    }
}

impl UnreadableWorkspace {
    /// Whether this workspace matches a `--project` filter. Its project path
    /// is unreadable, so a substring matches its ID only, and a directory
    /// filter matches only the workspace whose ID its resolved project root
    /// hashes to (a dev workspace's ID is a hash of its project path) — so
    /// `prune --project .` still cleans up the current project's corrupt
    /// workspace. `--nested` cannot reach the projects below that root: their
    /// paths are what is unreadable.
    pub(crate) fn matches_project_filter(&self, filter: &ProjectFilter) -> bool {
        match filter {
            ProjectFilter::Project { root, .. } | ProjectFilter::Under { root, .. } => {
                beamtalk_workspace::generate_workspace_id(root)
                    .is_ok_and(|id| id == self.workspace_id)
            }
            ProjectFilter::Substring(needle) => self.workspace_id.to_lowercase().contains(needle),
        }
    }
}

/// Delete on-disk state for stopped and stale dev workspaces.
///
/// `stop` leaves the workspace directory behind, so stopped entries
/// accumulate in `workspace list` forever, as do stale ones whose node died
/// (BT-5401). Prune removes the directory (metadata, cookie, logs, stale
/// `node.info`) for every such [`WorkspaceKind::Workspace`].
///
/// The workspace's zero-byte `.lock` file is deliberately left in place.
/// Prune holds that lock while deleting, and unlinking a held `flock` file
/// is the classic flock race: a `start` blocked on the old inode acquires
/// it once prune lets go, while a later caller creates a fresh file at the
/// same path and "exclusively" locks that too — two nodes for one
/// workspace, the EPMD conflict the lock exists to prevent. Keeping the
/// file keeps every contender on one inode.
///
/// Safety: each candidate is re-probed under its workspace lock, so a node
/// that started after listing is still never deleted. Running workspaces
/// and releases are only counted, never touched. With `dry_run`, nothing
/// is deleted and `removed` names what would be. A per-workspace failure
/// is recorded in [`PruneReport::failed`] and the loop carries on.
///
/// A workspace whose `metadata.json` is corrupt (BT-5787) is pruned too
/// when it is within the filter and certainly stopped: deleting its
/// directory is exactly what its corrupt-metadata hint asks for. See
/// [`prune_unreadable_one`] for the stricter checks it gets. Any other
/// unreadable workspace lands in [`PruneReport::kept_unreadable`], never
/// dropped silently.
/// `nested` widens a directory `project_filter` from its enclosing project
/// to every project at or below it (see [`ProjectFilter::parse`]).
///
/// A workspace with unsaved edits is kept and lands in
/// [`PruneReport::kept_edits`]: its directory has the only copy of their text
/// (BT-7095). `discard_edits` removes it like any other.
pub fn prune_workspaces(
    env: &Env,
    paths: &BeamtalkPaths,
    dry_run: bool,
    project_filter: Option<&str>,
    nested: bool,
    discard_edits: bool,
) -> Result<PruneReport> {
    let filter = project_filter
        .map(|raw| ProjectFilter::parse(raw, nested, true))
        .transpose()?;
    let widened = filter.as_ref().and_then(ProjectFilter::widened);
    let mut report = PruneReport::default();
    let listing = list_workspaces(paths)?;

    for ws in listing.unreadable {
        // Only a corrupt file (the error `corrupt_metadata` built, the one
        // with the delete-the-directory hint) is grounds to delete. A plain
        // read failure (EACCES, a Windows sharing violation) may be
        // transient, and nothing told the user to delete anything.
        let corrupt = ws.help.is_some();
        if !corrupt
            || filter
                .as_ref()
                .is_some_and(|filter| !ws.matches_project_filter(filter))
        {
            report.kept_unreadable.push(ws);
            continue;
        }
        match prune_unreadable_one(env, paths, &ws.workspace_id, dry_run, discard_edits) {
            Ok(PruneOutcome::Removed) => {
                report.removed_unreadable.push(ws.workspace_id.clone());
                report.removed.push(ws.workspace_id);
            }
            Ok(PruneOutcome::Running) => {
                report.skipped_running += 1;
                report.kept_unreadable.push(ws);
            }
            Ok(PruneOutcome::NodeUnknown) => report.kept_unreadable.push(ws),
            Ok(PruneOutcome::HasEdits(reason)) => report.kept_edits.push(KeptEdits {
                workspace_id: ws.workspace_id,
                reason,
            }),
            // Rewritten since it was listed: a readable workspace now, for
            // the next prune to judge by the ordinary rules.
            Ok(PruneOutcome::Readable) => {}
            Err(err) => report.failed.push(PruneFailure {
                workspace_id: ws.workspace_id,
                error: err.to_string(),
            }),
        }
    }

    for ws in listing.workspaces {
        if filter
            .as_ref()
            .is_some_and(|filter| !ws.matches_project_filter(filter))
        {
            if widened
                .as_ref()
                .is_some_and(|w| ws.matches_project_filter(w))
            {
                report.only_with_nested += 1;
            }
            continue;
        }
        if ws.kind != WorkspaceKind::Workspace {
            report.skipped_releases += 1;
            continue;
        }

        match prune_one(env, paths, &ws.workspace_id, dry_run, discard_edits) {
            Ok(PruneOutcome::Removed) => report.removed.push(ws.workspace_id),
            Ok(PruneOutcome::HasEdits(reason)) => report.kept_edits.push(KeptEdits {
                workspace_id: ws.workspace_id,
                reason,
            }),
            // The last two are about a corrupt `metadata.json` only.
            Ok(PruneOutcome::Running | PruneOutcome::NodeUnknown | PruneOutcome::Readable) => {
                report.skipped_running += 1;
            }
            Err(err) => report.failed.push(PruneFailure {
                workspace_id: ws.workspace_id,
                error: err.to_string(),
            }),
        }
    }

    report.removed.sort();
    Ok(report)
}

/// Prune one listed workspace under its lock, unless it re-probes as running.
fn prune_one(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_id: &str,
    dry_run: bool,
    discard_edits: bool,
) -> Result<PruneOutcome> {
    // Serialize with a concurrent start: a node that comes up between
    // listing and deletion re-probes as running here and is spared.
    let _lock = acquire_workspace_lock(env, paths, workspace_id)?;
    let (status, _) = probe_node_status(paths, workspace_id);
    // The directory of a hung or starting node is in use: spared like a running one.
    if matches!(
        status,
        WorkspaceStatus::Running | WorkspaceStatus::Starting | WorkspaceStatus::Unresponsive
    ) {
        return Ok(PruneOutcome::Running);
    }
    remove_stopped(paths, workspace_id, dry_run, discard_edits)
}

/// Remove the directory of a workspace that is certainly stopped, with its lock
/// held, unless it has unsaved edits. A change log that cannot be read may have
/// some.
fn remove_stopped(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    dry_run: bool,
    discard_edits: bool,
) -> Result<PruneOutcome> {
    let dir = workspace_dir(paths, workspace_id)?;
    if !discard_edits {
        match unsaved_edits_of_every_run_in(&dir) {
            Ok(unsaved) if unsaved.edits.is_empty() => {}
            Ok(unsaved) => {
                return Ok(PruneOutcome::HasEdits(format!(
                    "{} unsaved edit(s), text in {}",
                    unsaved.edits.len(),
                    unsaved.sources.display()
                )));
            }
            Err(e) => {
                return Ok(PruneOutcome::HasEdits(format!(
                    "it may have unsaved edits, its change log cannot be read ({e})"
                )));
            }
        }
    }
    if !dry_run {
        // The directory only: the `.lock` file beside it must survive (see
        // `prune_workspaces`).
        remove_workspace_dir_metadata_last(&dir)?;
    }
    Ok(PruneOutcome::Removed)
}

/// Outcome of [`prune_one`] and [`prune_unreadable_one`].
enum PruneOutcome {
    /// Removed (or, with `dry_run`, removable).
    Removed,
    /// Its node is running or unresponsive: spared.
    Running,
    /// Its directory has the text of unsaved edits: spared, for this reason.
    HasEdits(String),
    /// Its `node.info` could not be read either, so whether its node is alive
    /// is unknown: spared.
    NodeUnknown,
    /// Its `metadata.json` reads fine now (a concurrent start rewrote it).
    Readable,
}

/// Prune one workspace listed with a corrupt `metadata.json`, under its lock.
///
/// Stricter than [`prune_one`], whose probe reads an unreadable `node.info`
/// as stopped: whatever corrupted `metadata.json` (a torn disk, wrong
/// ownership) may have made `node.info` unreadable too, and a live node's
/// directory must never be deleted. So this removes the directory only when
/// `node.info` is absent or names a dead node, and only while
/// `metadata.json` is still unreadable under the lock.
fn prune_unreadable_one(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_id: &str,
    dry_run: bool,
    discard_edits: bool,
) -> Result<PruneOutcome> {
    let _lock = acquire_workspace_lock(env, paths, workspace_id)?;
    if get_workspace_metadata(paths, workspace_id).is_ok() {
        return Ok(PruneOutcome::Readable);
    }
    match get_node_info(paths, workspace_id) {
        Err(_) => return Ok(PruneOutcome::NodeUnknown),
        Ok(Some(info))
            if answers_on_port(paths, &info, Some(workspace_id))
                || recorded_process_alive(&info) =>
        {
            return Ok(PruneOutcome::Running);
        }
        Ok(_) => {}
    }
    remove_stopped(paths, workspace_id, dry_run, discard_edits)
}

/// Remove a workspace directory, deleting `metadata.json` only after
/// everything else in it is gone.
///
/// `metadata.json` is what makes a directory a listed workspace. A plain
/// `remove_dir_all` deletes entries in arbitrary order, so a failure part
/// way through (an open log handle on Windows, a permission error) could
/// leave a half-removed directory with no metadata: invisible to
/// `workspace list`, so `prune` could never retry it. Removing the metadata
/// last keeps a failed prune listed and retryable.
fn remove_workspace_dir_metadata_last(dir: &Path) -> Result<()> {
    let metadata = dir.join("metadata.json");
    for entry in fs::read_dir(dir).into_diagnostic()? {
        let path = entry.into_diagnostic()?.path();
        if path == metadata {
            continue;
        }
        if path.is_dir() {
            fs::remove_dir_all(&path).into_diagnostic()?;
        } else {
            fs::remove_file(&path).into_diagnostic()?;
        }
    }
    fs::remove_dir_all(dir).into_diagnostic()
}

/// Detailed status information for a workspace.
#[derive(Debug, Clone, Serialize)]
pub struct WorkspaceDetail {
    /// Unique workspace identifier.
    pub workspace_id: String,
    /// Absolute path to the project directory.
    pub project_path: PathBuf,
    /// Whether the workspace BEAM node is currently running.
    pub status: WorkspaceStatus,
    /// Unix timestamp (seconds) when the workspace was created.
    pub created_at: u64,
    /// Erlang node name, if the workspace is running.
    pub node_name: Option<String>,
    /// TCP port of the running node, if any.
    pub port: Option<u16>,
    /// OS process ID of the running node, if any.
    pub pid: Option<u32>,
}

/// Get detailed status for a workspace.
///
/// If `name_or_id` is `None`, attempts to find the workspace for the current directory.
pub fn workspace_status(
    paths: &BeamtalkPaths,
    name_or_id: Option<&str>,
) -> Result<WorkspaceDetail> {
    let workspace_id = resolve_workspace_id_or_cwd(paths, name_or_id)?;

    if !workspace_exists(paths, &workspace_id)? {
        return Err(miette!(
            "Workspace '{}' does not exist. Use 'beamtalk workspace list' to see available workspaces.",
            workspace_id
        ));
    }

    let metadata = get_workspace_metadata(paths, &workspace_id)?;

    let (status, node) = probe_node_status(paths, &workspace_id);
    let node_name = node.as_ref().map(|i| i.node_name.clone());
    let port = node.as_ref().and_then(NodeInfo::reported_port);
    let pid = node.as_ref().map(|i| i.pid);

    Ok(WorkspaceDetail {
        workspace_id,
        project_path: metadata.project_path,
        status,
        created_at: metadata.created_at,
        node_name,
        port,
        pid,
    })
}

/// Find a workspace by matching its stored `project_path` to the given path.
/// Returns the first of [`workspaces_of_project`].
pub(super) fn find_workspace_by_project_path(
    paths: &BeamtalkPaths,
    project_path: &Path,
) -> Result<Option<String>> {
    Ok(workspaces_of_project(paths, project_path)?
        .into_iter()
        .next())
}

/// The IDs of the workspaces whose stored `project_path` is the given path.
///
/// Scans all workspaces and compares canonicalized paths.
pub(super) fn workspaces_of_project(
    paths: &BeamtalkPaths,
    project_path: &Path,
) -> Result<Vec<String>> {
    let target_canon = beamtalk_core::paths::canonicalize(project_path).ok();
    workspaces_where(paths, |project| {
        // Compare canonicalized paths to handle symlinks/relative paths
        match (
            &target_canon,
            beamtalk_core::paths::canonicalize(project).ok(),
        ) {
            (Some(a), Some(b)) => a == &b,
            _ => project_path == project,
        }
    })
}

/// The IDs of the workspaces whose stored `project_path` is one that `wanted` takes.
pub(super) fn workspaces_where(
    paths: &BeamtalkPaths,
    wanted: impl Fn(&Path) -> bool,
) -> Result<Vec<String>> {
    let workspaces_dir = workspaces_base_dir(paths)?;

    let mut found = Vec::new();
    if !workspaces_dir.exists() {
        return Ok(found);
    }

    let entries = fs::read_dir(&workspaces_dir).into_diagnostic()?;
    for entry in entries {
        let entry = entry.into_diagnostic()?;
        let path = entry.path();
        if !path.is_dir() || !path.join("metadata.json").exists() {
            continue;
        }

        let Some(ws_id) = workspace_id_from_path(&path) else {
            continue;
        };

        // Left by a first start that was killed: the project may have another one.
        if is_unused(paths, &ws_id) && !start_under_way(paths, &ws_id) {
            continue;
        }

        let Ok(metadata) = get_workspace_metadata(paths, &ws_id) else {
            continue;
        };

        // Defense in depth: a stored `project_path` that isn't already
        // absolute can only come from metadata written before workspace creation
        // started canonicalizing it. Canonicalizing it *here* would resolve it
        // against this process's own cwd rather than wherever the workspace was
        // actually created — turning a relative entry like "." into a wildcard
        // that matches every caller. Skip such entries instead of risking a
        // false match.
        if !metadata.project_path.is_absolute() {
            continue;
        }

        if wanted(&metadata.project_path) {
            found.push(ws_id);
        }
    }

    Ok(found)
}

/// Resolve a user-provided name or auto-generated ID to a workspace ID.
///
/// Validates the input using the same rules as workspace creation to ensure
/// consistency and prevent path traversal attacks.
pub fn resolve_workspace_id(name_or_id: &str) -> Result<String> {
    let candidate = name_or_id.trim();
    validate_workspace_name(candidate)?;
    Ok(candidate.to_string())
}

/// Resolve a workspace ID from an optional name/ID, falling back to the current directory.
///
/// If `name_or_id` is `Some`, delegates to [`resolve_workspace_id`].
/// If `None`, discovers the project root from `cwd` and looks up (or generates)
/// the workspace ID for that path.
pub(crate) fn resolve_workspace_id_or_cwd(
    paths: &BeamtalkPaths,
    name_or_id: Option<&str>,
) -> Result<String> {
    if let Some(name) = name_or_id {
        resolve_workspace_id(name)
    } else {
        let cwd = std::env::current_dir().into_diagnostic()?;
        let project_root = beamtalk_project::discover_project_root(&cwd);
        Ok(find_workspace_by_project_path(paths, &project_root)?
            .unwrap_or(beamtalk_workspace::generate_workspace_id(&project_root)?))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5787: an unreadable workspace's project is unknown, so a
    /// `--project` directory matches it only through the ID that directory
    /// hashes to — `prune --project .` still reaches the current project's
    /// corrupt workspace, and no other directory does.
    #[test]
    fn unreadable_workspace_matches_a_project_dir_by_its_hashed_id() {
        let project = tempfile::TempDir::new().unwrap();
        let other = tempfile::TempDir::new().unwrap();
        let ws = UnreadableWorkspace {
            workspace_id: beamtalk_workspace::generate_workspace_id(project.path()).unwrap(),
            metadata_path: PathBuf::from("metadata.json"),
            error: "corrupt".into(),
            help: None,
        };
        let parse = |raw: &str, nested| ProjectFilter::parse(raw, nested, false).unwrap();
        let dir = |p: &Path, nested| parse(p.to_str().unwrap(), nested);

        assert!(ws.matches_project_filter(&dir(project.path(), false)));
        assert!(ws.matches_project_filter(&dir(project.path(), true)));
        assert!(!ws.matches_project_filter(&dir(other.path(), false)));
        let id_prefix = ws.workspace_id[..6].to_uppercase();
        assert!(ws.matches_project_filter(&parse(&id_prefix, false)));
        assert!(!ws.matches_project_filter(&parse("no-such-id", false)));
    }

    /// Regression test: without care, `beamtalk run .` could write workspace
    /// metadata with a bare relative `project_path` of `"."` (see
    /// `create_workspace_impl`, which canonicalizes before writing). If
    /// `find_workspace_by_project_path` also canonicalized a stored `"."`,
    /// `Path::canonicalize` would resolve it against *the calling process's
    /// own cwd* — and `resolve_workspace_id_or_cwd` always queries with a
    /// path derived from that same cwd. So a stored `"."` would act as a
    /// wildcard: it would match whichever directory the querying process
    /// happened to be running from, regardless of where the workspace was
    /// actually created.
    ///
    /// This test reproduces that buggy metadata shape directly via
    /// `save_workspace_metadata` (bypassing `create_workspace_impl`, which no
    /// longer produces it) for two separate workspaces, then confirms
    /// `find_workspace_by_project_path` — queried with this process's own cwd,
    /// exactly as `resolve_workspace_id_or_cwd` does — matches neither.
    /// Removes a workspace's on-disk directory on drop, including when the
    /// test panics (e.g. the very assertion this test guards against) — a
    /// bare cleanup call after the assertion would otherwise never run and
    /// leak `~/.beamtalk/workspaces/*` fixture directories. Also holds the
    /// shared (real-directory) side of `test_support`'s `BEAMTALK_HOME` guard
    /// for its whole lifetime, since every test in this module
    /// constructs one of these as its first step.
    struct CleanupWorkspaceDirs<'a> {
        ids: &'a [String],
        paths: BeamtalkPaths,
    }

    impl<'a> CleanupWorkspaceDirs<'a> {
        fn new(paths: &BeamtalkPaths, ids: &'a [String]) -> Self {
            Self {
                ids,
                paths: paths.clone(),
            }
        }
    }

    impl Drop for CleanupWorkspaceDirs<'_> {
        fn drop(&mut self) {
            for ws_id in self.ids {
                if let Ok(dir) = workspace_dir(&self.paths, ws_id) {
                    let _ = fs::remove_dir_all(dir);
                }
            }
        }
    }

    // Reads the process cwd (the query `resolve_workspace_id_or_cwd(None)`
    // makes), so it is ordered against the `#[serial(cwd)]` tests that change it.
    #[test]
    #[serial_test::serial(cwd)]
    fn test_find_workspace_by_project_path_rejects_relative_stored_path() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let pid = std::process::id();
        let ws_id_a = format!("test_bt3332_relpath_a_{pid}");
        let ws_id_b = format!("test_bt3332_relpath_b_{pid}");
        let ws_ids = [ws_id_a.clone(), ws_id_b.clone()];
        let _cleanup = CleanupWorkspaceDirs::new(paths, &ws_ids);

        let now = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_secs();

        for (ws_id, relative_path) in [(&ws_id_a, "."), (&ws_id_b, "./.")] {
            save_workspace_metadata(
                paths,
                &WorkspaceMetadata {
                    workspace_id: ws_id.clone(),
                    project_path: PathBuf::from(relative_path),
                    created_at: now,
                    project_fingerprint: None, // legacy metadata (predates this field)
                },
            )
            .unwrap();
        }

        // The exact query `resolve_workspace_id_or_cwd(None)` performs: this
        // process's own cwd. Under the pre-fix code, both stored "." entries
        // would canonicalize to this same directory and "match" it.
        let cwd = std::env::current_dir().unwrap();

        let result = find_workspace_by_project_path(paths, &cwd).unwrap();
        assert!(
            result.is_none(),
            "a relative stored project_path must never wildcard-match the \
             querying process's own cwd, got {result:?}"
        );
    }

    /// Regression test: `create_workspace_impl`'s
    /// fallback to the raw `project_path` when `canonicalize()` fails (e.g. a
    /// named workspace created against a directory that doesn't exist yet)
    /// must not reintroduce the wildcard-match bug guarded against above.
    #[test]
    fn test_create_workspace_impl_falls_back_to_raw_path_when_canonicalize_fails() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let pid = std::process::id();
        let ws_id = format!("test_bt3332_fallback_{pid}");
        let _cleanup = CleanupWorkspaceDirs::new(paths, std::slice::from_ref(&ws_id));

        // Relative and guaranteed not to exist anywhere on disk, so
        // `canonicalize()` fails inside `create_workspace_impl` and it falls
        // back to storing this raw path.
        let nonexistent_relative = PathBuf::from("bt3332-nonexistent-dir-should-never-exist");

        let metadata = create_workspace_impl(paths, &ws_id, &nonexistent_relative).unwrap();
        assert_eq!(
            metadata.project_path, nonexistent_relative,
            "canonicalize() failure should fall back to storing the raw path unchanged"
        );
        assert!(
            !metadata.project_path.is_absolute(),
            "this case's fallback path is relative — exactly what \
             find_workspace_by_project_path's is_absolute() guard must reject"
        );

        // Query with the identical relative value: even a byte-for-byte match
        // must be rejected, because find_workspace_by_project_path skips any
        // non-absolute stored project_path before it ever reaches path
        // comparison (a defense-in-depth check).
        let result = find_workspace_by_project_path(paths, &nonexistent_relative).unwrap();
        assert_ne!(
            result,
            Some(ws_id.clone()),
            "a non-absolute stored project_path must never match, even a \
             byte-identical query"
        );
    }

    /// Removes a directory on drop, including when the test panics — used by
    /// the self-heal test below to clean up the real directory it creates on
    /// disk (separate from `CleanupWorkspaceDirs`, which only removes
    /// `~/.beamtalk/workspaces/*` entries).
    struct CleanupDir(PathBuf);

    impl Drop for CleanupDir {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.0);
        }
    }

    /// Regression test: a named workspace created before its
    /// project directory exists stores a relative `project_path` (see
    /// `test_create_workspace_impl_falls_back_to_raw_path_when_canonicalize_fails`
    /// above). Without healing, that relative path would never be corrected
    /// once the directory later appeared. `create_workspace_impl`'s
    /// early-return path (the one every subsequent by-name lookup takes)
    /// re-attempts `canonicalize()` and heals the stored metadata in place
    /// when it succeeds.
    #[test]
    fn test_create_workspace_impl_self_heals_relative_project_path_once_directory_exists() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let pid = std::process::id();
        let ws_id = format!("test_bt3354_selfheal_{pid}");
        let _cleanup = CleanupWorkspaceDirs::new(paths, std::slice::from_ref(&ws_id));

        let relative_dir = PathBuf::from(format!("bt3354-selfheal-dir-{pid}"));
        let _dir_cleanup = CleanupDir(relative_dir.clone());

        // First lookup: the directory doesn't exist yet, so
        // `create_workspace_impl`'s own `canonicalize()` fails and it falls back
        // to storing the raw relative path — reproducing a named workspace
        // created ahead of its project directory.
        let metadata = create_workspace_impl(paths, &ws_id, &relative_dir).unwrap();
        assert_eq!(metadata.project_path, relative_dir);
        assert!(!metadata.project_path.is_absolute());

        // The directory now appears (e.g. the project is scaffolded afterwards).
        fs::create_dir_all(&relative_dir).unwrap();

        // The next successful by-name lookup should self-heal the stored path
        // rather than carrying the stale relative path forever.
        let healed = create_workspace_impl(paths, &ws_id, &relative_dir).unwrap();
        assert!(
            healed.project_path.is_absolute(),
            "project_path should be canonicalized once the directory exists, got {:?}",
            healed.project_path
        );
        assert_eq!(
            healed.project_path,
            beamtalk_core::paths::canonicalize(&relative_dir).unwrap()
        );

        // And the healed path is persisted on disk, not just returned in memory.
        let reloaded = get_workspace_metadata(paths, &ws_id).unwrap();
        assert_eq!(reloaded.project_path, healed.project_path);
    }

    /// Regression test: the self-heal above must not trust a
    /// `--workspace <name>` invocation from an unrelated directory just
    /// because the stored `project_path` happens to be relative — a
    /// mismatched `project_fingerprint` (the `beamtalk.toml` package
    /// name) must reject the heal rather than silently repointing it.
    #[test]
    fn test_create_workspace_impl_rejects_heal_from_wrong_project_directory() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let pid = std::process::id();
        let ws_id = format!("test_bt3355_wrong_dir_{pid}");
        let _cleanup = CleanupWorkspaceDirs::new(paths, std::slice::from_ref(&ws_id));

        // The workspace's real project, with its own beamtalk.toml.
        let real_dir = PathBuf::from(format!("bt3355-real-project-{pid}"));
        let _real_cleanup = CleanupDir(real_dir.clone());
        fs::create_dir_all(&real_dir).unwrap();
        fs::write(
            real_dir.join("beamtalk.toml"),
            "[package]\nname = \"bt3355_real_project\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        // An unrelated directory — a different project that also happens to
        // exist (e.g. a typo'd path, or the wrong cwd) — with its own,
        // different, package name.
        let wrong_dir = PathBuf::from(format!("bt3355-wrong-project-{pid}"));
        let _wrong_cleanup = CleanupDir(wrong_dir.clone());
        fs::create_dir_all(&wrong_dir).unwrap();
        fs::write(
            wrong_dir.join("beamtalk.toml"),
            "[package]\nname = \"bt3355_wrong_project\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        // Seed metadata as it would look right after the self-heal above
        // already recorded the real project's fingerprint, but with a
        // (still legacy-shaped) relative `project_path` — e.g. the directory
        // was moved after the fingerprint was recorded.
        let now = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_secs();
        save_workspace_metadata(
            paths,
            &WorkspaceMetadata {
                workspace_id: ws_id.clone(),
                project_path: real_dir.clone(),
                created_at: now,
                project_fingerprint: Some("bt3355_real_project".to_string()),
            },
        )
        .unwrap();

        // A later `--workspace <name>` invocation from the WRONG directory
        // must not repoint project_path to it, even though `wrong_dir`
        // exists and canonicalizes fine — its fingerprint doesn't match.
        let rejected = create_workspace_impl(paths, &ws_id, &wrong_dir).unwrap();
        assert_eq!(
            rejected.project_path, real_dir,
            "a project_fingerprint mismatch must reject the heal, leaving \
             project_path unchanged"
        );
        assert!(!rejected.project_path.is_absolute());

        // Not persisted either.
        let reloaded = get_workspace_metadata(paths, &ws_id).unwrap();
        assert_eq!(reloaded.project_path, real_dir);

        // Sanity: a lookup from the SAME (real) directory — matching
        // fingerprint — still heals normally.
        let healed = create_workspace_impl(paths, &ws_id, &real_dir).unwrap();
        assert!(healed.project_path.is_absolute());
        assert_eq!(
            healed.project_path,
            beamtalk_core::paths::canonicalize(&real_dir).unwrap()
        );
    }

    /// Analysis of a hypothesized "orphaned node on upgrade" failure mode:
    /// not reproducible in the current code, and this test is the evidence
    /// backing that finding rather than a remediation.
    ///
    /// An unnamed workspace's id is always `generate_workspace_id` — a SHA256
    /// hash of the *canonicalized project directory* — computed fresh by every
    /// caller (every direct `create_workspace_impl` caller such as `run .`,
    /// and `resolve_workspace_id_or_cwd`'s fallback) directly from the
    /// directory in question. It is never read back from the possibly-stale
    /// `metadata.project_path` field this module validates, and that has
    /// always been true. So a legacy workspace whose metadata
    /// still carries a bare relative `project_path` keeps the *same*
    /// `workspace_id` it always had, and a later caller re-derives that
    /// identical id straight from the directory — reusing the existing
    /// workspace (and any running node it has) rather than minting a new,
    /// orphaned one.
    #[test]
    fn test_legacy_relative_metadata_does_not_orphan_workspace_id() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // The id a (pre- or post-fix) `generate_workspace_id` call has always
        // produced for this test's own crate directory — standing in for
        // "the project directory", since it's real, absolute, and stable.
        let project_dir = crate::commands::test_support::stable_project_dir();
        let ws_id = beamtalk_workspace::generate_workspace_id(&project_dir).unwrap();
        let _cleanup = CleanupWorkspaceDirs::new(paths, std::slice::from_ref(&ws_id));

        // Seed metadata exactly as a legacy binary would have: correct id,
        // but a bare relative `project_path`.
        let now = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_secs();
        save_workspace_metadata(
            paths,
            &WorkspaceMetadata {
                workspace_id: ws_id.clone(),
                project_path: PathBuf::from("."),
                created_at: now,
                project_fingerprint: None, // legacy metadata (predates this field)
            },
        )
        .unwrap();

        // find_workspace_by_project_path correctly refuses to match via the
        // legacy relative metadata (a defense-in-depth check)...
        assert_eq!(
            find_workspace_by_project_path(paths, &project_dir).unwrap(),
            None
        );

        // ...but replaying exactly what `resolve_workspace_id_or_cwd`'s
        // fallback does — recompute the id straight from the directory — lands
        // on the very same id as the legacy workspace already on disk, not a
        // new one, so no orphan is created.
        let resolved = find_workspace_by_project_path(paths, &project_dir)
            .unwrap()
            .unwrap_or(beamtalk_workspace::generate_workspace_id(&project_dir).unwrap());
        assert_eq!(
            resolved, ws_id,
            "the resolved id must match the legacy workspace's own id for the \
             same directory, or a real running node under that id would be \
             orphaned"
        );
    }

    /// BT-4374: prune running concurrently with a lock holder must wait for
    /// the lock, then leave the `.lock` file on its original inode. A
    /// contender that opened the lockfile before prune (a `start` blocked in
    /// `acquire_workspace_lock`) and a contender that opens it after must
    /// still exclude each other. When prune unlinked the held file, the
    /// early contender locked an orphaned inode while the late one created
    /// a fresh file and locked that too: a double start.
    #[test]
    fn prune_waits_for_lock_holder_and_keeps_lockfile_inode() {
        use fs2::FileExt;
        use std::sync::mpsc;

        let env = &beamtalk_cli::env::Env::from_process();

        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        let ws_id = "prune-lock-race".to_string();
        create_workspace_impl(paths, &ws_id, tmp.path()).expect("seed stopped workspace");
        let lock_path = super::super::storage::workspace_lockfile_path(paths, &ws_id).unwrap();

        // The holder (e.g. a concurrent `start` or `stop`) owns the lock.
        let holder = acquire_workspace_lock(env, paths, &ws_id).expect("holder lock");
        // An early contender's handle, opened before prune runs.
        let early = fs::OpenOptions::new()
            .write(true)
            .open(&lock_path)
            .expect("early contender opens lockfile");

        let (tx, rx) = mpsc::channel();
        let thread_paths = home_paths.clone();
        let env = env.clone();
        let pruner = std::thread::spawn(move || {
            let report = prune_workspaces(
                &env,
                &thread_paths,
                false,
                Some("prune-lock-race"),
                false,
                false,
            );
            let _ = tx.send(());
            report
        });

        // Prune must block on the held lock and delete nothing meanwhile.
        assert!(
            rx.recv_timeout(Duration::from_millis(300)).is_err(),
            "prune must wait for the workspace lock holder"
        );
        assert!(
            workspace_exists(paths, &ws_id).unwrap(),
            "prune must not delete while another process holds the lock"
        );

        drop(holder);
        let report = pruner
            .join()
            .expect("prune thread")
            .expect("prune succeeds");
        assert_eq!(report.removed, vec![ws_id.clone()]);
        assert!(report.failed.is_empty(), "{:?}", report.failed);
        assert!(
            !workspace_exists(paths, &ws_id).unwrap(),
            "workspace pruned"
        );
        assert!(lock_path.exists(), "prune must not unlink the lockfile");

        // The early contender now takes the lock; a late contender opening
        // the path afresh must be excluded — same inode, one lock.
        early
            .try_lock_exclusive()
            .expect("early contender acquires the lock");
        let late = fs::OpenOptions::new()
            .create(true)
            .write(true)
            .truncate(false)
            .open(&lock_path)
            .expect("late contender opens lockfile");
        assert!(
            late.try_lock_exclusive().is_err(),
            "a late contender must not get a second exclusive lock"
        );
    }

    /// BT-4382: a prune whose directory removal fails part way keeps
    /// `metadata.json`, so the workspace stays listed and a later prune
    /// retries it. A read-only subdirectory blocks the removal; root ignores
    /// directory permissions, so the test skips itself there.
    #[cfg(unix)]
    #[test]
    fn failed_prune_keeps_metadata_so_prune_can_retry() {
        use std::os::unix::fs::PermissionsExt;

        let env = &beamtalk_cli::env::Env::from_process();

        // SAFETY: `geteuid` has no preconditions and cannot fail.
        if unsafe { libc::geteuid() } == 0 {
            eprintln!("skipping: directory permissions do not bind root");
            return;
        }
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        let ws_id = "prune-partial-failure".to_string();
        create_workspace_impl(paths, &ws_id, tmp.path()).expect("seed stopped workspace");
        let stuck = workspace_dir(paths, &ws_id).unwrap().join("stuck");
        fs::create_dir_all(&stuck).unwrap();
        fs::write(stuck.join("held"), b"x").unwrap();
        fs::set_permissions(&stuck, fs::Permissions::from_mode(0o500)).unwrap();

        let report = prune_workspaces(
            env,
            paths,
            false,
            Some("prune-partial-failure"),
            false,
            false,
        )
        .unwrap();
        assert_eq!(report.failed.len(), 1, "{report:?}");
        assert!(
            workspace_exists(paths, &ws_id).unwrap(),
            "metadata.json must survive a failed prune"
        );
        assert!(
            list_workspaces(paths)
                .unwrap()
                .workspaces
                .iter()
                .any(|ws| ws.workspace_id == ws_id),
            "the half-pruned workspace must stay listed"
        );

        fs::set_permissions(&stuck, fs::Permissions::from_mode(0o700)).unwrap();
        let report = prune_workspaces(
            env,
            paths,
            false,
            Some("prune-partial-failure"),
            false,
            false,
        )
        .unwrap();
        assert_eq!(report.removed, vec![ws_id.clone()], "{report:?}");
        assert!(
            !workspace_dir(paths, &ws_id).unwrap().exists(),
            "retry removes it"
        );
    }

    /// BT-5731: `prune --project <dir>` prunes the project containing `dir`
    /// only — from its root or a subdirectory. A parent of several projects
    /// prunes none of them (and says `--nested` would) unless `--nested`.
    #[test]
    fn prune_project_dir_prunes_the_enclosing_project_only() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        let parent = tmp.path().join("code");
        let project = |name: &str| {
            let root = parent.join(name);
            fs::create_dir_all(root.join("src")).unwrap();
            fs::write(
                root.join("beamtalk.toml"),
                format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
            )
            .unwrap();
            let root = beamtalk_core::paths::canonicalize(&root).unwrap();
            create_workspace_impl(paths, &format!("prune-dir-{name}"), &root).expect("seed");
            root
        };
        let app = project("app");
        project("other");
        let dry_run = |dir: &Path, nested: bool| {
            prune_workspaces(env, paths, true, Some(dir.to_str().unwrap()), nested, false).unwrap()
        };

        assert_eq!(dry_run(&app, false).removed, ["prune-dir-app"]);
        assert_eq!(dry_run(&app.join("src"), false).removed, ["prune-dir-app"]);
        let from_parent = dry_run(&parent, false);
        assert!(from_parent.removed.is_empty(), "{from_parent:?}");
        assert_eq!(from_parent.only_with_nested, 2);
        assert_eq!(
            dry_run(&parent, true).removed,
            ["prune-dir-app", "prune-dir-other"]
        );
        assert!(
            prune_workspaces(env, paths, true, Some("./no-such-dir-xyz"), false, false).is_err(),
            "a path that does not exist is an error, never a substring match"
        );
    }

    /// BT-4374: `skipped_releases` counts only release rows inside the
    /// `--project` filter.
    #[test]
    fn prune_counts_skipped_releases_after_project_filter() {
        let env = &beamtalk_cli::env::Env::from_process();
        let tmp = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;
        // A release row: a directory holding only a `port` file.
        let release_dir = workspaces_base_dir(paths)
            .unwrap()
            .join("prune-release-row");
        fs::create_dir_all(&release_dir).unwrap();
        fs::write(
            release_dir.join("port"),
            crate::commands::test_support::closed_port().to_string(),
        )
        .unwrap();

        let report =
            prune_workspaces(env, paths, true, Some("no-such-project"), false, false).unwrap();
        assert_eq!(report.skipped_releases, 0, "release is outside the filter");

        let report =
            prune_workspaces(env, paths, true, Some("prune-release"), false, false).unwrap();
        assert_eq!(report.skipped_releases, 1, "release is inside the filter");
        assert!(report.removed.is_empty());
    }
    // ---- BT-5055: single writer for metadata.json -------------------------

    /// A fixture workspace whose `node.info` names a node that is alive (this
    /// test process, with its real start time) but not listening: the
    /// "hung or still booting" node `is_node_running` alone calls stopped.
    struct HungNodeWorkspace {
        id: String,
        paths: BeamtalkPaths,
    }

    impl HungNodeWorkspace {
        fn new(paths: &BeamtalkPaths, label: &str, relative_project_path: bool) -> Self {
            let id = crate::commands::test_support::unique_ws_id(label);
            let pid = std::process::id();
            save_workspace_metadata(
                paths,
                &WorkspaceMetadata {
                    workspace_id: id.clone(),
                    project_path: if relative_project_path {
                        PathBuf::from("legacy-relative")
                    } else {
                        std::env::temp_dir()
                    },
                    created_at: 1,
                    project_fingerprint: None,
                },
            )
            .unwrap();
            super::super::storage::save_node_info(
                paths,
                &id,
                &NodeInfo {
                    node_name: format!("{id}@localhost"),
                    port: crate::commands::test_support::closed_port(),
                    pid,
                    start_time: beamtalk_workspace::pid_liveness::proc_start_time(pid),
                    nonce: None,
                    bind_addr: None,
                },
            )
            .unwrap();
            Self {
                id,
                paths: paths.clone(),
            }
        }

        fn metadata_path(&self) -> PathBuf {
            workspace_dir(&self.paths, &self.id)
                .unwrap()
                .join("metadata.json")
        }
    }

    impl Drop for HungNodeWorkspace {
        fn drop(&mut self) {
            if let Ok(dir) = workspace_dir(&self.paths, &self.id) {
                let _ = fs::remove_dir_all(dir);
            }
        }
    }

    /// The heal must not write beside a node that is alive but not answering
    /// the port probe. Fails before BT-5055 (the heal rewrote the file).
    #[test]
    fn heal_defers_to_a_live_but_unresponsive_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = HungNodeWorkspace::new(paths, "bt5055-hung-heal", true);
        let before = fs::read(ws.metadata_path()).unwrap();

        let metadata = create_workspace_impl(paths, &ws.id, &std::env::temp_dir()).unwrap();

        assert!(!metadata.project_path.is_absolute(), "heal was deferred");
        assert_eq!(fs::read(ws.metadata_path()).unwrap(), before);
    }

    /// A node judged live with unreadable metadata: a clear error, no write,
    /// and no waiting on the node.
    #[test]
    fn create_refuses_to_write_beside_a_live_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = HungNodeWorkspace::new(paths, "bt5055-hung-create", false);
        fs::write(ws.metadata_path(), b"{ truncated").unwrap();

        let started = std::time::Instant::now();
        let err = create_workspace_impl(paths, &ws.id, &std::env::temp_dir()).unwrap_err();

        assert!(err.to_string().contains("is running"), "{err}");
        assert_eq!(fs::read(ws.metadata_path()).unwrap(), b"{ truncated");
        assert!(
            started.elapsed() < Duration::from_secs(5),
            "a hung workspace must not block the CLI"
        );
    }

    /// With no live node the CLI still writes directly (heal and create).
    #[test]
    fn cli_writes_directly_when_no_workspace_is_alive() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = HungNodeWorkspace::new(paths, "bt5055-stopped", true);
        let dir = workspace_dir(paths, &ws.id).unwrap();
        fs::remove_file(dir.join("node.info")).unwrap();

        let healed = create_workspace_impl(paths, &ws.id, &std::env::temp_dir()).unwrap();
        assert!(healed.project_path.is_absolute());
        assert!(
            get_workspace_metadata(paths, &ws.id)
                .unwrap()
                .project_path
                .is_absolute()
        );

        fs::write(ws.metadata_path(), b"").unwrap();
        create_workspace_impl(paths, &ws.id, &std::env::temp_dir()).unwrap();
        assert!(get_workspace_metadata(paths, &ws.id).is_ok());
    }

    /// A `node.info` left by a node that has since died (PID gone, or reused
    /// by a different process) does not count as a live writer.
    #[cfg(unix)]
    #[test]
    fn stale_node_info_does_not_block_the_cli() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = HungNodeWorkspace::new(paths, "bt5055-stale", true);
        let mut child = std::process::Command::new("true").spawn().unwrap();
        let dead_pid = child.id();
        child.wait().unwrap();
        super::super::storage::save_node_info(
            paths,
            &ws.id,
            &NodeInfo {
                node_name: format!("{}@localhost", ws.id),
                port: crate::commands::test_support::closed_port(),
                pid: dead_pid,
                start_time: Some(1),
                nonce: None,
                bind_addr: None,
            },
        )
        .unwrap();
        assert!(!workspace_node_may_be_live(paths, &ws.id));

        // PID reuse: our own (alive) PID but a start time that is not ours.
        let own = std::process::id();
        let real = beamtalk_workspace::pid_liveness::proc_start_time(own);
        if let Some(real) = real {
            super::super::storage::save_node_info(
                paths,
                &ws.id,
                &NodeInfo {
                    node_name: format!("{}@localhost", ws.id),
                    port: crate::commands::test_support::closed_port(),
                    pid: own,
                    start_time: Some(real + 1),
                    nonce: None,
                    bind_addr: None,
                },
            )
            .unwrap();
            assert!(!workspace_node_may_be_live(paths, &ws.id));
        }
    }

    /// Both writers at once: a stand-in for the Erlang workspace read-merge-
    /// writes a counter into `metadata.json` (keeping the legacy relative
    /// `project_path`, so a heal stays eligible) while the CLI calls
    /// `create_workspace_impl` in a loop. Each writer round must read back
    /// exactly what it last wrote; a CLI rewrite from a stale read shows up
    /// as a lost update. Fails before BT-5055 (checked by reverting the gate).
    #[test]
    fn concurrent_cli_and_workspace_writers_lose_no_update() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = HungNodeWorkspace::new(paths, "bt5055-concurrent", true);
        let path = ws.metadata_path();
        let stop = std::sync::atomic::AtomicBool::new(false);
        let mut lost = 0u32;

        std::thread::scope(|scope| {
            let writer = scope.spawn(|| {
                let mut expected = 0u64;
                let mut lost = 0u32;
                for _ in 0..1500 {
                    let mut map: serde_json::Map<String, serde_json::Value> =
                        serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
                    let seen = map.get("counter").and_then(serde_json::Value::as_u64);
                    if seen.unwrap_or(0) != expected {
                        lost += 1;
                    }
                    expected += 1;
                    map.insert("counter".into(), expected.into());
                    map.insert("project_path".into(), "legacy-relative".into());
                    let bytes = serde_json::to_vec(&map).unwrap();
                    crate::commands::util::write_atomic_file(&path, &bytes, ".bt5055.", true)
                        .unwrap();
                }
                stop.store(true, std::sync::atomic::Ordering::SeqCst);
                lost
            });
            while !stop.load(std::sync::atomic::Ordering::SeqCst) {
                let _ = create_workspace_impl(paths, &ws.id, &std::env::temp_dir());
            }
            lost = writer.join().unwrap();
        });

        assert_eq!(lost, 0, "the CLI overwrote the workspace's update");
    }
}
