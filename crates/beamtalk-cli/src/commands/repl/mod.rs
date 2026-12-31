// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! REPL CLI client for interactive Beamtalk evaluation.
//!
//! This module implements the `beamtalk repl` command, which provides an
//! interactive read-eval-print loop for Beamtalk expressions.
//!
//! # Architecture
//!
//! ```text
//! ┌─────────────────┐     ┌──────────────────────────────────┐
//! │  REPL CLI       │     │   BEAM Node                      │
//! │  (this module)  │────▶│  beamtalk_workspace_sup          │
//! │                 │ TCP │    ├─ beamtalk_repl_server        │
//! │  rustyline      │     │    ├─ beamtalk_session_sup        │
//! └─────────────────┘     │    │   └─ beamtalk_repl_shell     │
//!                         │    └─ beamtalk_compiler_sup        │
//!                         │         └─ beamtalk_compiler_server│
//!                         │              └─ OTP Port (Rust)    │
//!                         └──────────────────────────────────┘
//! ```
//!
//! # Usage
//!
//! ```bash
//! beamtalk repl           # Start interactive REPL
//! ```
//!
//! # Protocol
//!
//! The REPL CLI communicates with the Erlang backend using JSON over TCP.
//! Both legacy and new protocol formats are supported:
//!
//! ```json
//! // New protocol (preferred)
//! // Request
//! {"op": "eval", "id": "msg-001", "code": "x := 42"}
//!
//! // Response (success)
//! {"id": "msg-001", "value": "42", "status": ["done"]}
//!
//! // Response (error)
//! {"id": "msg-001", "error": "Undefined variable: foo", "status": ["done", "error"]}
//! ```

use beamtalk_cli::env::BeamtalkPaths;
use beamtalk_cli::env::Env;
use beamtalk_process::{errln, out, outln, styled::AsIs};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use miette::{IntoDiagnostic, Result, miette};
use rustyline::error::ReadlineError;
use tracing::warn;

pub(crate) use beamtalk_repl_protocol::ReplResponse;

// Re-export response payload types used in tests.
#[cfg(test)]
use beamtalk_repl_protocol::ActorInfo;

use crate::commands::workspace;
use crate::commands::{OutputFormat, human_line};

use beamtalk_core::source_analysis::{entry_line, finished_input, leaves_string_open};

/// Maximum retries when connecting to REPL backend.
pub(crate) const MAX_CONNECT_RETRIES: u32 = 10;

/// Delay between connection retries in milliseconds.
pub(crate) const RETRY_DELAY_MS: u64 = 500;

pub(crate) mod actor_listing;
pub(crate) mod client;
pub(crate) mod color;
pub(crate) mod commands;
pub(crate) mod display;
mod handlers;
pub(crate) use handlers::confirm;
use handlers::{CommandResult, handle_repl_command};
pub(crate) mod helper;
mod input;
use input::LineSource;
pub(crate) mod process;

pub mod bind;

use bind::{resolve_bind_addr, validate_network_binding};
use client::ReplClient;
#[cfg(test)]
use display::format_value;
use display::{format_error, history_path, output_mode};
use helper::ReplHelper;
use process::{
    BeamChildGuard, ForegroundNode, connect_with_retries, read_port_from_child, resolve_node_name,
    resolve_port, start_beam_node,
};

// Response types re-exported from beamtalk-repl-protocol above.

/// The project root a workspace is started for: the nearest enclosing project
/// of the current directory, canonicalized.
///
/// The workspace records its project path canonicalized, and every source
/// file the REPL loads is compared with it (is this class's file inside the
/// project, so that `:flush-destructive` may delete it?). A working
/// directory spelled with a Windows 8.3 short name (`C:\Users\RUNNER~1\...`,
/// what `%TEMP%` is on a GitHub runner) must be spelled the same way
/// (BT-5968). Shared by `beamtalk repl` and `beamtalk workspace start`.
pub(crate) fn startup_project_root() -> Result<PathBuf> {
    let current_dir = std::env::current_dir().into_diagnostic()?;
    let project_root = beamtalk_project::discover_project_root(&current_dir);
    Ok(beamtalk_core::paths::canonicalize(&project_root).unwrap_or(project_root))
}

/// The OTP application name from the `[application]` config of the project's
/// `beamtalk.toml`, so the supervisor is started after workspace bootstrap.
/// The OTP app atom is the Erlang application name derived from the package name.
pub(crate) fn otp_app_name_for(project_root: &Path) -> Option<String> {
    camino::Utf8Path::from_path(project_root).and_then(|root| {
        let manifest = match beamtalk_package::manifest::find_manifest(root) {
            Ok(Some(m)) => m,
            Ok(None) => return None,
            Err(e) => {
                warn!("Failed to read beamtalk.toml: {e}");
                return None;
            }
        };
        match beamtalk_package::manifest::find_application_config(root) {
            Ok(Some(_app)) => Some(manifest.name),
            Ok(None) => None,
            Err(e) => {
                warn!("Failed to read [application] config: {e}");
                None
            }
        }
    })
}

/// The program's root package, from the Rust-parsed manifest (BT-3651).
/// Recorded as the `root_package` runtime fact in the workspace node; a bare
/// `beamtalk repl` outside a project records none.
pub(crate) fn root_package_for(project_root: &Path) -> Option<String> {
    camino::Utf8Path::from_path(project_root)
        .and_then(|root| {
            beamtalk_package::manifest::find_manifest(root)
                .ok()
                .flatten()
        })
        .map(|m| m.name)
}

/// Auto-compile a package if `beamtalk.toml` is present in the project root.
///
/// Returns a list of extra code paths to add to the workspace node.
/// On compile failure, prints errors but returns an empty list so the REPL
/// can still start without the package classes.
///
/// The "Compiled …" summary goes through [`human_line`] with `format`, so a
/// caller that owns stdout for JSON (`workspace start --format json`) keeps it
/// clean; `beamtalk repl` passes [`OutputFormat::Text`] and is unchanged.
pub(crate) fn auto_compile_package(
    env: &Env,
    project_root: &Path,
    format: OutputFormat,
) -> Vec<PathBuf> {
    // Parse manifest to get package name for summary message
    let Some(project_root_utf8) = camino::Utf8Path::from_path(project_root) else {
        errln!(
            "Warning: {}",
            beamtalk_process::utf8_path::not_utf8(project_root)
        );
        errln!("Starting REPL without package classes.");
        return Vec::new();
    };

    let pkg_manifest = match beamtalk_package::manifest::find_manifest(project_root_utf8) {
        Ok(Some(pkg)) => pkg,
        Ok(None) => return Vec::new(),
        Err(e) => {
            errln!("Warning: failed to parse beamtalk.toml: {e}");
            errln!("Starting REPL without package classes.");
            return Vec::new();
        }
    };

    let options = beamtalk_core::CompilerOptions::default();
    match crate::commands::build::build(env, project_root_utf8.as_str(), &options, false) {
        Ok(()) => {
            let repl_layout = beamtalk_core::build_layout::BuildLayout::new(project_root_utf8);
            let ebin_path = repl_layout.ebin_dir();
            // Count .beam files for summary
            let beam_count = std::fs::read_dir(&ebin_path).map_or(0, |entries| {
                entries
                    .filter_map(std::result::Result::ok)
                    .filter(|e| e.path().extension().is_some_and(|ext| ext == "beam"))
                    .count()
            });
            human_line(
                format,
                format!(
                    "Compiled {} v{} ({} {})",
                    pkg_manifest.name,
                    pkg_manifest.version,
                    beam_count,
                    if beam_count == 1 { "class" } else { "classes" }
                ),
            );

            // Use BeamEnvironment for unified code path collection.
            // from_layout may fail if the lockfile is corrupt; treat as compile failure.
            match crate::commands::beam_environment::BeamEnvironment::from_layout(
                &repl_layout,
                project_root_utf8,
            ) {
                Ok(env) => env.code_paths_std(),
                Err(e) => {
                    errln!("Warning: failed to collect BEAM environment: {e}");
                    // Fall back to just the package ebin
                    vec![ebin_path.into_std_path_buf()]
                }
            }
        }
        Err(e) => {
            errln!(
                "Warning: package compilation failed: {}",
                error_with_causes(&e)
            );
            errln!("Starting REPL without package classes.");
            Vec::new()
        }
    }
}

/// `e` and its causes on one line each, outermost first (BT-6617): a wrapped
/// error otherwise hides why (`erl` not found) behind "Failed to compile".
fn error_with_causes(e: &miette::Report) -> String {
    e.chain()
        .map(ToString::to_string)
        .collect::<Vec<_>>()
        .join("\n  caused by: ")
}

/// Collect hex dep names from the lockfile for a project directory.
///
/// Returns an empty vec if the path is not valid UTF-8 or the lockfile
/// doesn't exist. Propagates lockfile parse errors so REPL startup
/// doesn't silently miss required OTP apps.
pub(crate) fn collect_hex_dep_names_for_project(
    project_root: &std::path::Path,
) -> Result<Vec<String>> {
    let Some(root) = camino::Utf8Path::from_path(project_root) else {
        return Ok(Vec::new());
    };
    crate::commands::deps::lockfile::Lockfile::collect_hex_dep_names(root)
}

/// Decide whether ephemeral cleanup should stop a workspace node.
///
/// Returns true only when the ephemeral flag is set, there is no local BEAM
/// child guard (i.e. the workspace is detached rather than `--foreground`),
/// AND this invocation is the one that spawned the workspace
/// (`is_new_workspace`). An ephemeral REPL that merely *attached* to an
/// already-running, persistent workspace must never tear it down on exit —
/// only the invocation that started the node owns its lifecycle.
pub(crate) fn should_stop_workspace(
    ephemeral: bool,
    beam_guard_present: bool,
    is_new_workspace: bool,
) -> bool {
    ephemeral && !beam_guard_present && is_new_workspace
}

/// Start the interactive REPL session.
///
/// Connects to (or spawns) a workspace BEAM node, then enters the
/// read-eval-print loop using rustyline for line editing and history.
#[expect(
    clippy::too_many_lines,
    reason = "REPL main loop handles many commands"
)]
#[expect(
    clippy::too_many_arguments,
    reason = "CLI flags are passed individually from clap"
)]
#[expect(
    clippy::fn_params_excessive_bools,
    reason = "bools map directly to CLI flags (foreground, persistent, no_color, confirm_network)"
)]
pub fn run(
    paths: &BeamtalkPaths,
    env: &Env,
    port_arg: Option<u16>,
    node_arg: Option<String>,
    foreground: bool,
    workspace_name: Option<&str>,
    persistent: bool,
    ephemeral: bool,
    idle_timeout: Option<u64>,
    no_color: bool,
    bind: Option<&str>,
    confirm_network: bool,
    log_level: &str,
    application: &workspace::application::ApplicationArgs,
) -> Result<()> {
    application.check(env)?;

    // Initialize color support
    color::init(env, no_color);

    // Validate log level against OTP logger levels (also prevents eval injection)
    {
        const VALID: &[&str] = &[
            "emergency",
            "alert",
            "critical",
            "error",
            "warning",
            "notice",
            "info",
            "debug",
        ];
        if !VALID.contains(&log_level) {
            return Err(miette!("--log-level must be one of: {}", VALID.join(", ")));
        }
    }

    // Resolve bind address: --bind flag → IP address (ADR 0020)
    let bind_addr = resolve_bind_addr(bind)?;
    validate_network_binding(bind_addr, confirm_network)?;
    if let Some(warning) = bind::cleartext_warning(bind_addr) {
        errln!("{warning}");
    }

    // Resolve port and node name using priority logic
    let port = resolve_port(env, port_arg)?;

    // Node name: CLI --node > BEAMTALK_NODE_NAME > None
    let node_name = resolve_node_name(env, node_arg);

    outln!(
        "Beamtalk v{}",
        beamtalk_repl_protocol::handshake::build_id()
    );
    outln!("Type :help for available commands, :exit to quit.");
    outln!();

    // Discover project root for BEAM working directory
    let project_root = startup_project_root()?;
    let otp_app_name = otp_app_name_for(&project_root);
    let root_package = root_package_for(&project_root);

    // Choose startup mode: workspace (default) or foreground (debug)
    let (beam_guard_opt, is_new_workspace, workspace_id_opt, connect_host, connect_port, cookie): (
        Option<BeamChildGuard>,
        bool,
        Option<String>,
        String,
        u16,
        String,
    ) = if foreground {
        // Foreground mode: start node directly (original behavior)
        outln!("Starting BEAM node in foreground mode (--foreground)...");

        // BT-5045: auto-compile the package like the workspace path, so
        // foreground starts with the package's classes loadable too.
        let claim = workspace::claim_project_to_compile(env, paths, &project_root)?;
        let extra_code_paths = auto_compile_package(env, &project_root, OutputFormat::Text);
        drop(claim);

        // ADR 0072: Collect hex dep names from lockfile (includes transitive
        // deps), after auto-compile which may update beamtalk.lock.
        let hex_dep_names = collect_hex_dep_names_for_project(&project_root)?;

        let fg_config = workspace::WorkspaceConfig {
            port,
            bind_addr: Some(bind_addr),
            // Foreground has no detached workspace to clean up or time out;
            // clap rejects `--persistent`/`--ephemeral`/`--idle-timeout`
            // with `--foreground`, so nothing is silently ignored.
            auto_cleanup: false,
            max_idle_seconds: None,
            log_level,
            otp_app_name: otp_app_name.as_deref(),
            root_package: root_package.as_deref(),
            hex_dep_names: &hex_dep_names,
            application: application.start(),
            caller_env: false,
            pass_env: &application.pass_env,
        };

        // `_cookie_home` holds the node's private cookie directory until this
        // scope ends; the node has removed it by then (BT-5185).
        let ForegroundNode {
            mut guard,
            cookie: fg_cookie,
            cookie_home: _cookie_home,
        } = start_beam_node(
            paths,
            env,
            node_name.as_ref(),
            &project_root,
            &extra_code_paths,
            &fg_config,
        )?;

        // The node prints "BEAMTALK_PORT:<port>" once it has started, also for a
        // port that was asked for.
        let actual_port = read_port_from_child(&mut guard.child, &fg_cookie)?;

        // Foreground: compute connect host from bind_addr
        let fg_host = if bind_addr == std::net::Ipv4Addr::UNSPECIFIED {
            "127.0.0.1".to_string()
        } else {
            bind_addr.to_string()
        };

        (Some(guard), true, None, fg_host, actual_port, fg_cookie)
    } else {
        // Workspace mode: start or connect to detached node

        // Use the same runtime paths as foreground mode
        let beamtalk_cli::repl_startup::DiscoveredRuntime {
            paths: beam_paths, ..
        } = beamtalk_cli::repl_startup::discover_beam_paths()?;

        // Warn if stdlib is not compiled (directory may exist without .beam files)
        if !beamtalk_cli::repl_startup::has_beam_files(&beam_paths.stdlib_ebin) {
            warn!(
                "Stdlib not compiled — run `beamtalk build-stdlib` to enable stdlib classes in REPL"
            );
        }

        let mut start =
            workspace::ProjectStart::begin(env, paths, &project_root, workspace_name, &beam_paths)?;
        let (node_info, is_new, workspace_id) = if let Some(other) = start.claim_project()? {
            drop(start);
            (other.node_info, false, other.workspace_id)
        } else {
            // Auto-compile package if beamtalk.toml is present
            let extra_code_paths = auto_compile_package(env, &project_root, OutputFormat::Text);

            // ADR 0072: Collect hex dep names AFTER auto-compile, which may
            // create/update beamtalk.lock with resolved native packages.
            let hex_dep_names = collect_hex_dep_names_for_project(&project_root)?;

            let ws_config = workspace::WorkspaceConfig {
                port,
                bind_addr: Some(bind_addr),
                auto_cleanup: !persistent, // auto_cleanup is opposite of persistent flag
                max_idle_seconds: idle_timeout,
                log_level,
                otp_app_name: otp_app_name.as_deref(),
                root_package: root_package.as_deref(),
                hex_dep_names: &hex_dep_names,
                application: application.start(),
                caller_env: false,
                pass_env: &application.pass_env,
            };

            workspace::get_or_start_workspace(start, &beam_paths, &extra_code_paths, &ws_config)?
        };

        let actual_port = node_info.port;

        if is_new {
            tracing::debug!("Started new workspace node: {}", node_info.node_name);
            if workspace_name.is_some() {
                outln!("  Workspace: {workspace_id}");
            } else {
                outln!(
                    "  Workspace: {workspace_id} (auto-discovered from {})",
                    project_root.display()
                );
            }
            // Give the node time to initialize
            std::thread::sleep(Duration::from_secs(2));
        } else {
            outln!("✓ Connected to existing workspace: {}", node_info.node_name);
            if idle_timeout.is_some() {
                errln!(
                    "  ⚠️  Workspace already running (idle timeout unchanged). \
                     Use `beamtalk workspace stop` to restart with a new idle timeout."
                );
            }
            if workspace_name.is_some() {
                outln!("  Workspace: {workspace_id}");
            } else {
                outln!(
                    "  Workspace: {workspace_id} (auto-discovered from {})",
                    project_root.display()
                );
            }
        }

        // Display workspace info
        if let Ok(metadata) = workspace::get_workspace_metadata(paths, &workspace_id) {
            outln!("  Project:   {}", metadata.project_path.display());
        }

        let opened = workspace::application::Opened {
            env,
            paths,
            beam_paths: &beam_paths,
            project_root: &project_root,
            workspace_id: &workspace_id,
            node_name: &node_info.node_name,
            name: workspace_name,
            app: otp_app_name.as_deref(),
        };
        for line in opened.lines(application, is_new)? {
            outln!("{line}");
        }

        // Read workspace cookie for WebSocket authentication (ADR 0020)
        let ws_cookie = workspace::read_workspace_cookie(paths, &workspace_id)?;

        outln!();

        (
            None,
            is_new,
            Some(workspace_id),
            node_info.connect_host().to_string(),
            actual_port,
            ws_cookie,
        ) // No guard needed - node is detached
    };

    // Connect to REPL backend
    let mut client = connect_with_retries(
        &paths.workspaces_base_dir()?,
        &connect_host,
        connect_port,
        &cookie,
    )?;

    if beam_guard_opt.is_some()
        && let Some(mismatch) = client.started_other_build()
    {
        return Err(miette!(
            "{mismatch} Reinstall Beamtalk, or rebuild it from one checkout (`just build`)."
        ));
    }
    outln!("Connected to REPL backend on port {connect_port}.");
    if let Some(note) = client.other_build_note(client::THIS_REPL) {
        outln!("{note}");
    }
    if let Some(session_id) = client.session_id() {
        outln!("[beamtalk] session: {session_id}");
    } else {
        errln!(
            "[beamtalk] warning: REPL backend did not provide a session id; \
             editor integrations (e.g., VS Code) may not function correctly."
        );
        warn!("REPL backend connected without session id; stdout session contract not satisfied");
    }

    // If reconnecting to existing workspace, show available actors
    if beam_guard_opt.is_none() && !is_new_workspace {
        actor_listing::print_available_actors(&mut client);
    }

    outln!();

    // Enter the shared REPL loop (also used by `beamtalk workspace attach`).
    // A terminal gets rustyline; any other stdin a plain line reader, so piped
    // input is evaluated and the loop ends at end of input on every platform
    // (BT-5562). A null stdin (`beamtalk-mcp --start` runs `beamtalk repl
    // --port 0` with one) is at end of input at once: the detached workspace
    // is already up and its port printed, so the command returns promptly.
    let repl_res = repl_loop(
        paths,
        env,
        &mut client,
        &connect_host,
        connect_port,
        &cookie,
    );

    // BEAM child is cleaned up automatically by BeamChildGuard::drop()

    // Ephemeral mode: stop workspace node on REPL exit (only in workspace mode)
    if should_stop_workspace(ephemeral, beam_guard_opt.is_some(), is_new_workspace)
        && let Some(workspace_id) = workspace_id_opt
        && let Err(e) =
            crate::commands::workspace::stop_workspace(env, paths, Some(&workspace_id), false, None)
    {
        errln!("Warning: failed to stop workspace {workspace_id}: {e}");
    }

    repl_res?;

    Ok(())
}

#[cfg(test)]
mod ephemeral_tests {
    use super::should_stop_workspace;

    #[test]
    fn stops_when_ephemeral_new_workspace_and_no_guard() {
        assert!(should_stop_workspace(true, false, true));
    }

    #[test]
    fn not_stop_when_not_ephemeral() {
        assert!(!should_stop_workspace(false, false, true));
    }

    #[test]
    fn not_stop_when_guard_present() {
        assert!(!should_stop_workspace(true, true, true));
    }

    /// `beamtalk repl -e` against a pre-existing/persistent
    /// workspace (this invocation only attached, it didn't spawn the node)
    /// must never send a shutdown request on exit.
    #[test]
    fn not_stop_when_ephemeral_but_attached_to_existing_workspace() {
        assert!(!should_stop_workspace(true, false, false));
    }
}

#[cfg(test)]
mod timeout_warning_tests {
    /// Helper: returns true when timeout warning should be shown.
    /// Warning is shown when timeout was explicitly provided AND workspace was already running.
    fn should_warn_timeout(timeout: Option<u64>, is_new: bool) -> bool {
        timeout.is_some() && !is_new
    }

    #[test]
    fn warns_when_timeout_provided_and_workspace_existing() {
        assert!(should_warn_timeout(Some(300), false));
    }

    #[test]
    fn no_warn_when_timeout_not_provided() {
        assert!(!should_warn_timeout(None, false));
    }

    #[test]
    fn no_warn_when_new_workspace_started() {
        assert!(!should_warn_timeout(Some(300), true));
    }

    #[test]
    fn no_warn_when_new_workspace_and_no_timeout() {
        assert!(!should_warn_timeout(None, true));
    }
}

/// Send an expression for evaluation and display the response.
///
/// Convenience wrapper used by several REPL command handlers.
fn eval_and_display(client: &mut ReplClient, expr: &str) {
    match client.eval(expr) {
        Ok(response) => display_eval_response(&response, client.raw_mfa()),
        Err(e) => errln!("Error: {e}"),
    }
}

/// Flush through the `flush` operation and show the result. A refused request
/// is an error; a flush that returned conflicts is reported on stderr as a
/// failure to write those files, not as a success with a footnote.
fn flush_and_display(
    client: &mut ReplClient,
    scope: beamtalk_repl_protocol::FlushScope<'_>,
    confirm_destructive: bool,
) {
    match client.flush(scope, confirm_destructive) {
        Ok(response) => display_flush_response(&response, client.raw_mfa()),
        Err(e) => errln!("Error: {e}"),
    }
}

/// Send a structural refactor meta-command's op (`remove-method`,
/// `remove-class`, `rename-class`, `rename-method`; BT-5802) and show the
/// result: a refused request as an error, a success as one summary line, and
/// any `ChangeLog` entry that could not be recorded as a warning on stderr.
/// Sent once (the op is not read-only): a resend after a dropped connection
/// could refuse a change that already landed.
fn refactor_and_display(
    client: &mut ReplClient,
    refactor: &beamtalk_cli::repl_meta_commands::ReplRefactor,
) {
    match client.send_request(&refactor.request()) {
        Ok(response) if response.is_error() => {
            display_eval_response(&response, client.raw_mfa());
        }
        Ok(response) => {
            let value = response.value.as_ref();
            outln!("{}", refactor.summary(value));
            for warning in beamtalk_repl_protocol::changelog_warnings(value) {
                errln!("Warning: {warning}");
            }
        }
        Err(e) => errln!("Error: {e}"),
    }
}

fn display_flush_response(response: &ReplResponse, raw_mfa: bool) {
    if response.is_error() {
        display_eval_response(response, raw_mfa);
        return;
    }
    let Some(value) = response.value.as_ref() else {
        outln!("Flushed 0 change(s) across 0 file(s)");
        return;
    };
    let report = beamtalk_repl_protocol::format::format_flush_result(value);
    if report.has_conflicts {
        errln!("{}", report.text);
    } else {
        outln!("{}", report.text);
    }
}

/// Evaluate with reconnect-on-failure logic.
///
/// Returns `true` if the REPL loop should break (fatal communication error).
fn eval_with_reconnect(
    client: &mut ReplClient,
    input: &LineSource,
    accumulated: &str,
    interrupted: &Arc<AtomicBool>,
) -> bool {
    interrupted.store(false, Ordering::SeqCst);
    match client.eval_interruptible(accumulated, interrupted) {
        Ok(response) => {
            display_eval_response(&response, client.raw_mfa());
            false
        }
        Err(e) => {
            errln!("Communication error: {e}");
            errln!("Attempting to reconnect to REPL backend...");
            attempt_reconnect_and_retry(client, input, accumulated, interrupted)
        }
    }
}

/// Try to reconnect and retry evaluation after a communication error.
///
/// Returns `true` if the REPL loop should break (fatal error).
fn attempt_reconnect_and_retry(
    client: &mut ReplClient,
    input: &LineSource,
    accumulated: &str,
    interrupted: &Arc<AtomicBool>,
) -> bool {
    match client.reconnect() {
        Ok(resumed) => {
            if resumed {
                errln!("Reconnected (session resumed). Retrying evaluation...");
            } else {
                errln!("Reconnected (new session). Retrying evaluation...");
                // Emit updated session line so external consumers
                // (e.g. VS Code) can track the new session ID.
                if let Some(session_id) = client.session_id() {
                    outln!("[beamtalk] session: {session_id}");
                }
            }
            // Keep the completion helper's session ID in sync
            input.update_session_id(client.session_id());
            // Reset interrupt flag for the retry attempt
            interrupted.store(false, Ordering::SeqCst);
            match client.eval_interruptible(accumulated, interrupted) {
                Ok(response) => {
                    display_eval_response(&response, client.raw_mfa());
                    false
                }
                Err(e2) => {
                    errln!("Communication error after reconnect: {e2}");
                    errln!("The REPL backend may have crashed. Exiting.");
                    true
                }
            }
        }
        Err(re) => {
            errln!("Reconnect failed: {re}");
            errln!("The REPL backend may have crashed. Exiting.");
            true
        }
    }
}

/// Whether an error reply answers an `interrupt`: printed as a plain line, not
/// as a diagnostic. The BT-5928 "edit landed despite the interrupt" notice is
/// one.
fn is_interrupt_notice(response: &ReplResponse) -> bool {
    response.error_message() == Some("Interrupted") || response.error_kind() == Some("interrupted")
}

/// Display the output, warnings, errors, and value from an eval response.
///
/// `raw_mfa` is the session's `:raw-mfa` render option (BT-4821): an error
/// reply is followed by its complete stack, each frame's display name beside
/// its raw MFA. Without it, a reply that carries frames names the switch.
fn display_eval_response(response: &ReplResponse, raw_mfa: bool) {
    // Print captured stdout before value/error
    if let Some(ref output) = response.output
        && !output.is_empty()
    {
        out!("{}", AsIs(output));
        if !output.ends_with('\n') {
            outln!();
        }
        let _ = std::io::Write::flush(&mut std::io::stdout());
    }
    // Display compilation warnings
    for warning in response.warning_entries() {
        errln!(
            "{}",
            beamtalk_repl_protocol::format::format_warning_entry(
                &warning,
                output_mode(),
                beamtalk_repl_protocol::format::WarningStyle::Bullet,
            )
        );
    }
    if response.is_error() {
        if let Some(msg) = response.error_message() {
            if is_interrupt_notice(response) {
                // Clean interrupt message, including the BT-5928 notice that
                // an install had already committed.
                errln!("{msg}");
            } else {
                errln!("{}", format_error(msg));
                if let Some(frames) = &response.frames {
                    for line in beamtalk_repl_protocol::render_repl_error_frames(frames, raw_mfa) {
                        errln!("{line}");
                    }
                }
            }
        }
    } else if let Some(ref value) = response.value {
        outln!(
            "{}",
            display::format_value_typed(value, response.value_type.as_deref())
        );
    }
}

/// The prompt for a new entry.
pub(super) const PROMPT: &str = "> ";
/// The prompt for the next line of an incomplete entry.
pub(super) const CONTINUATION_PROMPT: &str = "..> ";
/// The continuation prompt while the entry leaves a string literal open, so
/// a missing `"` is visible before it swallows the next lines (BT-5778).
/// Ctrl+C cancels the entry, as on any continuation.
pub(super) const STRING_CONTINUATION_PROMPT: &str = "..\"> ";

/// The prompt for the next line, given the lines of the entry so far.
fn prompt_for(line_buffer: &[String]) -> &'static str {
    if line_buffer.is_empty() {
        PROMPT
    } else if leaves_string_open(&line_buffer.join("\n")) {
        STRING_CONTINUATION_PROMPT
    } else {
        CONTINUATION_PROMPT
    }
}

/// Add the typed `line` to the entry's lines: trimmed, except for whitespace
/// inside an open string literal (BT-5836) and the character of a trailing
/// `$ ` literal (BT-5846); see [`entry_line`].
fn add_entry_line(line_buffer: &mut Vec<String>, line: &str) {
    let line = entry_line(&line_buffer.join("\n"), line).to_string();
    line_buffer.push(line);
}

/// Shared REPL loop used by both `beamtalk repl` and `beamtalk workspace attach`.
///
/// Reads lines from a [`LineSource`] (rustyline with tab completion and
/// history on a terminal, a plain line reader for piped stdin), registers the
/// SIGINT handler, then enters the read-eval-print loop. Returns when the user
/// types `:exit` / `:quit`, presses Ctrl-D (end of input), or a communication
/// error occurs.
pub(crate) fn repl_loop(
    paths: &BeamtalkPaths,
    env: &Env,
    client: &mut ReplClient,
    host: &str,
    port: u16,
    cookie: &str,
) -> Result<()> {
    let mut input = if std::io::IsTerminal::is_terminal(&std::io::stdin()) {
        LineSource::editor(
            ReplHelper::new(
                &paths.workspaces_base_dir()?,
                host,
                port,
                cookie,
                client.session_id(),
            ),
            history_path(paths, env)?,
        )?
    } else {
        LineSource::piped()
    };

    // Register SIGINT handler for interrupt during eval.
    // Uses signal-hook to non-destructively register alongside rustyline's handler.
    let interrupted = crate::commands::util::sigint_flag();

    // Main REPL loop
    let mut line_buffer: Vec<String> = Vec::new();
    loop {
        let prompt = prompt_for(&line_buffer);
        let readline = input.readline(prompt);

        // Handle readline errors (Ctrl+C, Ctrl+D, I/O errors)
        let line = match readline {
            Ok(line) => line,
            Err(ReadlineError::Interrupted) => {
                // Ctrl+C -- cancel multi-line input if buffering, otherwise just newline
                // Clear the interrupt flag (signal handler also fires)
                interrupted.store(false, Ordering::SeqCst);
                if !line_buffer.is_empty() {
                    line_buffer.clear();
                    errln!("Cancelled");
                }
                outln!();
                continue;
            }
            Err(ReadlineError::Eof) => {
                // Piped input that ends inside a multi-line entry (a class
                // definition with no blank line after it) is still evaluated.
                // On a terminal, Ctrl-D mid-entry abandons it, as before.
                if input.is_piped() && !line_buffer.is_empty() {
                    let accumulated = line_buffer.join("\n");
                    let _ = eval_with_reconnect(client, &input, &accumulated, &interrupted);
                }
                client.close_session();
                outln!("Goodbye!");
                break;
            }
            Err(e) => {
                errln!("Readline error: {e}");
                client.close_session();
                break;
            }
        };
        // The line as typed is kept for the entry (whitespace inside an open
        // string is part of it, BT-5836); commands and blank lines are
        // recognised on the trimmed line.
        let typed = line;
        let line = typed.trim();

        // Empty line at the top level — ignore it
        if line.is_empty() && line_buffer.is_empty() {
            continue;
        }

        // First line: check if it's a REPL command (only when not
        // already accumulating a multi-line expression)
        if line_buffer.is_empty() {
            // Add commands to history immediately. Expression history
            // is deferred until input is complete (avoids duplicates
            // for multi-line expressions).
            if line.starts_with(':') {
                input.add_history_entry(line);
            }

            match handle_repl_command(line, client) {
                CommandResult::Handled => {
                    // `:join` switches sessions; keep completion on the live one.
                    input.update_session_id(client.session_id());
                    continue;
                }
                CommandResult::Exit => {
                    client.close_session();
                    outln!("Goodbye!");
                    break;
                }
                CommandResult::NotACommand => {}
            }
        }

        // Accumulate input for multi-line expression detection
        add_entry_line(&mut line_buffer, &typed);
        let accumulated = line_buffer.join("\n");

        // A blank line submits a class or protocol definition; it adds to any
        // other unfinished input (an open bracket, a trailing operator).
        let Some(entry) = finished_input(&accumulated) else {
            continue;
        };

        // Input is complete -- add to history as single entry and evaluate
        input.add_history_entry(entry);

        // Evaluate expression (interruptible via Ctrl-C)
        if eval_with_reconnect(client, &input, entry, &interrupted) {
            break;
        }
        line_buffer.clear();
    }

    // Save history
    input.save_history();

    Ok(())
}

#[cfg(test)]
mod tests {
    //! Tests for REPL command logic: value formatting, node name resolution, and process management.
    use super::*;
    use color::ColorGuard;
    use process::DEFAULT_REPL_PORT;
    use serial_test::serial;

    #[test]
    fn interrupt_replies_print_plainly_including_the_edit_landed_notice() {
        let parse = |json: &str| -> ReplResponse { serde_json::from_str(json).unwrap() };
        assert!(is_interrupt_notice(&parse(
            r#"{"status":["done","error"],"error":"Interrupted","error_kind":"interrupted"}"#
        )));
        let landed = parse(
            r#"{"status":["done","error"],"error":"Interrupted, but the edit had already been installed and stays in place","error_kind":"interrupted","edit_landed":true}"#,
        );
        assert!(landed.edit_landed());
        assert!(is_interrupt_notice(&landed));
        assert!(!is_interrupt_notice(&parse(
            r#"{"status":["done","error"],"error":"boom","error_kind":"runtime_error"}"#
        )));
    }

    #[test]
    fn entry_lines_keep_indentation_inside_a_string() {
        let mut buffer = Vec::new();
        for line in ["  s := \"doc", "Object subclass: Foo", "  bar => 1", "\"  "] {
            add_entry_line(&mut buffer, line);
        }
        assert_eq!(
            buffer.join("\n"),
            "s := \"doc\nObject subclass: Foo\n  bar => 1\n\""
        );
        let mut buffer = Vec::new();
        for line in ["  x := (1 +", "    2)  "] {
            add_entry_line(&mut buffer, line);
        }
        assert_eq!(buffer.join("\n"), "x := (1 +\n2)");
        // The space of a trailing `$ ` character literal is kept (BT-5846).
        let mut buffer = Vec::new();
        add_entry_line(&mut buffer, "c := $   ");
        assert_eq!(buffer, ["c := $ "]);
        assert_eq!(finished_input(&buffer.join("\n")), Some("c := $ "));
    }

    /// A comment and an `@expect` typed above a method are sent with it (BT-7103).
    #[test]
    fn a_comment_and_an_expect_are_entered_with_their_method() {
        let mut buffer = Vec::new();
        for line in ["/// Doc.", "@expect unused"] {
            add_entry_line(&mut buffer, line);
            assert_eq!(finished_input(&buffer.join("\n")), None, "{buffer:?}");
        }
        add_entry_line(&mut buffer, "Cart >> one => 1");
        let entry = buffer.join("\n");
        assert_eq!(finished_input(&entry), Some(entry.as_str()));
    }

    /// A line of spaces is a blank one: it submits a class without methods, and
    /// is not part of what runs. Inside a bracket it is one more line (BT-7358).
    #[test]
    fn a_blank_line_submits_a_definition_and_nothing_else() {
        let mut buffer = Vec::new();
        for line in ["Object subclass: Cart", "   "] {
            add_entry_line(&mut buffer, line);
        }
        assert_eq!(
            finished_input(&buffer.join("\n")),
            Some("Object subclass: Cart")
        );
        let mut buffer = Vec::new();
        for line in ["#(1,", ""] {
            add_entry_line(&mut buffer, line);
        }
        assert_eq!(finished_input(&buffer.join("\n")), None);
    }

    #[test]
    fn prompt_shows_an_open_string() {
        let lines = |ls: &[&str]| ls.iter().map(ToString::to_string).collect::<Vec<_>>();
        assert_eq!(prompt_for(&[]), PROMPT);
        assert_eq!(prompt_for(&lines(&["x := (1 +"])), CONTINUATION_PROMPT);
        assert_eq!(
            prompt_for(&lines(&["s := \"doc"])),
            STRING_CONTINUATION_PROMPT
        );
        // A string holding class source stays open over the definition line.
        assert_eq!(
            prompt_for(&lines(&["s := \"doc", "Object subclass: Foo", "bar => 1"])),
            STRING_CONTINUATION_PROMPT
        );
        assert_eq!(
            prompt_for(&lines(&["Object subclass: Foo", "bar => \"a\""])),
            CONTINUATION_PROMPT
        );
    }

    #[test]
    #[serial(color)]
    fn format_value_string() {
        let _guard = ColorGuard::disabled();
        let value = serde_json::json!("hello");
        assert_eq!(format_value(&value), "hello");
    }

    #[test]
    #[serial(color)]
    fn format_value_number() {
        let _guard = ColorGuard::disabled();
        let value = serde_json::json!(42);
        assert_eq!(format_value(&value), "42");
    }

    #[test]
    #[serial(color)]
    fn format_value_bool() {
        let _guard = ColorGuard::disabled();
        let value = serde_json::json!(true);
        assert_eq!(format_value(&value), "true");
    }

    #[test]
    #[serial(color)]
    fn format_value_array() {
        let _guard = ColorGuard::disabled();
        let value = serde_json::json!([1, 2, 3]);
        assert_eq!(format_value(&value), "#(1, 2, 3)");
    }

    #[test]
    #[serial(color)]
    fn format_value_pid() {
        let _guard = ColorGuard::disabled();
        // Backend now pre-formats pids as "#Actor<pid>"
        let value = serde_json::json!("#Actor<0.123.0>");
        assert_eq!(format_value(&value), "#Actor<0.123.0>");
    }

    #[test]
    #[serial(color)]
    fn format_value_block() {
        let _guard = ColorGuard::disabled();
        // Blocks are formatted as "Block/N" by the backend
        let value = serde_json::json!("Block/1");
        assert_eq!(format_value(&value), "Block/1");

        let value2 = serde_json::json!("Block/2");
        assert_eq!(format_value(&value2), "Block/2");
    }

    #[test]
    #[serial(color)]
    fn format_value_tuple() {
        let _guard = ColorGuard::disabled();
        // Tuples are pre-formatted as strings by the backend
        let value = serde_json::json!("{1, hello}");
        assert_eq!(format_value(&value), "{1, hello}");
    }

    #[test]
    #[serial(color)]
    fn format_error_with_color_disabled() {
        let _guard = ColorGuard::disabled();
        assert_eq!(format_error("test error"), "Error: test error");
    }

    #[test]
    #[serial(color)]
    fn format_error_with_color_enabled() {
        let _guard = ColorGuard::enabled();
        let result = format_error("test error").to_string();
        assert!(result.contains("Error:"));
        assert!(result.contains("test error"));
        assert!(result.contains(color::RED));
        assert!(result.contains(color::RESET));
    }

    /// Uses `#[serial(env_var)]` because it modifies the `BEAMTALK_RUNTIME_DIR`
    /// environment variable, which is process-global state.
    #[test]
    // serial: sets BEAMTALK_RUNTIME_DIR, which `repl_startup::find_runtime_dir` (the lib, not yet on `Env`) reads from the process (BT-6056 follow-up)
    #[serial(env_var)]
    fn find_runtime_dir_respects_env_var() {
        // Create a temp directory with the expected structure (needs rebar.config)
        let temp_guard = tempfile::tempdir().unwrap();
        let temp_dir = temp_guard.path().to_path_buf();
        std::fs::write(temp_dir.join("rebar.config"), "{deps, []}.").unwrap();

        // SAFETY: This test runs single-threaded and we restore the env var after.
        // The set_var/remove_var pair is scoped to just around the find_runtime_dir call.
        unsafe { std::env::set_var("BEAMTALK_RUNTIME_DIR", &temp_dir) };
        let result = beamtalk_cli::repl_startup::find_runtime_dir();
        // SAFETY: Restoring env var set earlier in this test
        unsafe { std::env::remove_var("BEAMTALK_RUNTIME_DIR") };

        assert!(result.is_ok());
        assert_eq!(result.unwrap(), temp_dir);
    }

    /// Uses `#[serial(env_var)]` because it modifies the `BEAMTALK_RUNTIME_DIR`
    /// environment variable, which is process-global state.
    #[test]
    // serial: sets BEAMTALK_RUNTIME_DIR, which `repl_startup::find_runtime_dir` (the lib, not yet on `Env`) reads from the process (BT-6056 follow-up)
    #[serial(env_var)]
    fn find_runtime_dir_env_var_requires_rebar_config() {
        // Create a temp directory WITHOUT rebar.config
        let temp_guard = tempfile::tempdir().unwrap();
        let temp_dir = temp_guard.path().to_path_buf();

        // SAFETY: This test runs single-threaded and we restore the env var after.
        // The set_var/remove_var pair is scoped to just around the find_runtime_dir call.
        unsafe { std::env::set_var("BEAMTALK_RUNTIME_DIR", &temp_dir) };
        let result = beamtalk_cli::repl_startup::find_runtime_dir();
        // SAFETY: Restoring env var set earlier in this test
        unsafe { std::env::remove_var("BEAMTALK_RUNTIME_DIR") };

        // Should fail because rebar.config is missing
        assert!(result.is_err());
        let err_msg = result.unwrap_err().to_string();
        assert!(err_msg.contains("does not contain a valid runtime"));
    }

    #[test]
    fn beam_child_guard_kills_process_on_drop() {
        // Spawn a long-running process (cross-platform sleep using a simple program)
        // We'll use a BEAM process since that's what we actually manage
        #[cfg(windows)]
        let (child, tether) = beamtalk_process::tether::spawn_node(
            std::process::Command::new("timeout").args(["/t", "60", "/nobreak"]),
        )
        .expect("Failed to spawn timeout process");

        #[cfg(not(windows))]
        let (child, tether) =
            beamtalk_process::tether::spawn_node(std::process::Command::new("sleep").arg("60"))
                .expect("Failed to spawn sleep process");

        let pid = child.id();

        // Wrap in guard and drop it
        {
            let _guard = BeamChildGuard {
                child,
                _tether: tether,
            };
            // Guard is dropped here
        }

        // Give it a moment to clean up
        std::thread::sleep(std::time::Duration::from_millis(100));

        // Verify the process is no longer running using native OS liveness check
        #[cfg(unix)]
        {
            let pid_i = i32::try_from(pid).expect("pid should fit in i32");
            // SAFETY: kill(2) with signal 0 is a standard existence check.
            let alive = unsafe { libc::kill(pid_i, 0) } == 0;
            assert!(!alive, "Process should have been killed");
        }
        #[cfg(windows)]
        {
            use windows_sys::Win32::Foundation::{CloseHandle, FALSE, STILL_ACTIVE};
            use windows_sys::Win32::System::Threading::{
                GetExitCodeProcess, OpenProcess, PROCESS_QUERY_LIMITED_INFORMATION,
            };
            // SAFETY: Windows API call with documented parameters.
            let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid) };
            if !handle.is_null() {
                let mut exit_code: u32 = 0;
                // SAFETY: handle is valid, exit_code is a local variable.
                let ok = unsafe { GetExitCodeProcess(handle, &raw mut exit_code) };
                // Capture the OS error *before* CloseHandle, which may clobber GetLastError.
                let query_err = if ok == FALSE {
                    Some(std::io::Error::last_os_error())
                } else {
                    None
                };
                // SAFETY: handle is valid, obtained from OpenProcess above.
                unsafe { CloseHandle(handle) };
                assert!(
                    query_err.is_none(),
                    "GetExitCodeProcess failed: {}",
                    query_err.unwrap()
                );
                assert_ne!(
                    exit_code, STILL_ACTIVE as u32,
                    "Process should have been killed"
                );
            }
            // handle == 0 means OpenProcess failed → process no longer exists
        }
    }

    #[test]
    fn actor_info_deserializes_correctly() {
        let json = r#"{
            "pid": "<0.123.0>",
            "class": "Counter",
            "module": "counter",
            "spawned_at": 1234567890
        }"#;

        let info: ActorInfo = serde_json::from_str(json).expect("Failed to parse ActorInfo");
        assert_eq!(info.pid, "<0.123.0>");
        assert_eq!(info.class, "Counter");
        assert_eq!(info.module, "counter");
        assert_eq!(info.spawned_at, Some(1_234_567_890));
    }

    #[test]
    fn actors_response_deserializes_correctly() {
        let json = r#"{
            "type": "actors",
            "actors": [
                {
                    "pid": "<0.123.0>",
                    "class": "Counter",
                    "module": "beamtalk_repl_eval_42",
                    "spawned_at": 1234567890
                },
                {
                    "pid": "<0.124.0>",
                    "class": "Logger",
                    "module": "beamtalk_repl_eval_43",
                    "spawned_at": 1234567891
                }
            ]
        }"#;

        let response: ReplResponse =
            serde_json::from_str(json).expect("Failed to parse ReplResponse");
        assert_eq!(response.response_type, Some("actors".to_string()));

        let actors = response.actors.expect("actors field missing");
        assert_eq!(actors.len(), 2);

        assert_eq!(actors[0].pid, "<0.123.0>");
        assert_eq!(actors[0].class, "Counter");
        assert_eq!(actors[0].module, "beamtalk_repl_eval_42");

        assert_eq!(actors[1].pid, "<0.124.0>");
        assert_eq!(actors[1].class, "Logger");
    }

    #[test]
    fn actors_response_empty_list() {
        let json = r#"{
            "type": "actors",
            "actors": []
        }"#;

        let response: ReplResponse =
            serde_json::from_str(json).expect("Failed to parse ReplResponse");
        assert_eq!(response.response_type, Some("actors".to_string()));

        let actors = response.actors.expect("actors field missing");
        assert!(actors.is_empty());
    }

    #[test]
    fn kill_response_success() {
        let json = r#"{
            "type": "result",
            "value": "ok"
        }"#;

        let response: ReplResponse =
            serde_json::from_str(json).expect("Failed to parse ReplResponse");
        assert_eq!(response.response_type, Some("result".to_string()));
        assert!(response.value.is_some());
    }

    #[test]
    fn kill_response_not_found() {
        let json = r#"{
            "type": "error",
            "message": "not_found"
        }"#;

        let response: ReplResponse =
            serde_json::from_str(json).expect("Failed to parse ReplResponse");
        assert_eq!(response.response_type, Some("error".to_string()));
        assert_eq!(response.message, Some("not_found".to_string()));
    }

    #[test]
    fn kill_response_invalid_pid() {
        let json = r#"{
            "type": "error",
            "message": "invalid_pid"
        }"#;

        let response: ReplResponse =
            serde_json::from_str(json).expect("Failed to parse ReplResponse");
        assert_eq!(response.response_type, Some("error".to_string()));
        assert_eq!(response.message, Some("invalid_pid".to_string()));
    }

    // Tests for port/node resolution
    #[test]
    fn resolve_port_cli_flag_takes_priority() {
        // CLI flag should override everything
        let result = resolve_port(&Env::default(), Some(9999));
        assert_eq!(result.unwrap(), 9999);
    }

    #[test]
    fn resolve_port_cli_flag_default_still_takes_priority() {
        // Even if CLI flag is 0 (the default), it should be used
        let result = resolve_port(&Env::default(), Some(DEFAULT_REPL_PORT));
        assert_eq!(result.unwrap(), DEFAULT_REPL_PORT);
    }

    #[test]
    fn resolve_port_default_without_env() {
        // When no CLI flag and no env var, should return the default
        // (0 = OS-assigned). The environment is a value, so a developer's
        // own BEAMTALK_REPL_PORT cannot change the answer (BT-5034).
        let result = resolve_port(&Env::default(), None);
        assert_eq!(result.unwrap(), DEFAULT_REPL_PORT);
    }

    #[test]
    fn resolve_port_env_var_used_when_no_cli_flag() {
        // Set env var and verify it's used when no CLI flag
        let env = Env::from_pairs([("BEAMTALK_REPL_PORT", "9123")]);
        let result = resolve_port(&env, None);

        assert_eq!(result.unwrap(), 9123);
    }

    #[test]
    fn resolve_port_cli_flag_overrides_env_var() {
        // Even with env var set, CLI flag should win
        let env = Env::from_pairs([("BEAMTALK_REPL_PORT", "9123")]);
        let result = resolve_port(&env, Some(9456));

        assert_eq!(result.unwrap(), 9456);
    }

    #[test]
    fn resolve_port_invalid_env_var_returns_error() {
        // Invalid env var should return an error
        let env = Env::from_pairs([("BEAMTALK_REPL_PORT", "not_a_number")]);
        let result = resolve_port(&env, None);

        assert!(result.is_err());
        let err_msg = result.unwrap_err().to_string();
        assert!(err_msg.contains("Invalid BEAMTALK_REPL_PORT"));
    }

    #[test]
    fn resolve_node_name_cli_flag_takes_priority() {
        let result = resolve_node_name(&Env::default(), Some("mynode@localhost".to_string()));
        assert_eq!(result, Some("mynode@localhost".to_string()));
    }

    #[test]
    fn resolve_node_name_none_without_env() {
        // When no CLI flag and no env var, should return None
        let result = resolve_node_name(&Env::default(), None);
        assert!(result.is_none());
    }

    #[test]
    fn resolve_node_name_env_var_used_when_no_cli_flag() {
        let env = Env::from_pairs([("BEAMTALK_NODE_NAME", "envnode@localhost")]);
        let result = resolve_node_name(&env, None);

        assert_eq!(result, Some("envnode@localhost".to_string()));
    }

    #[test]
    fn resolve_node_name_cli_flag_overrides_env_var() {
        let env = Env::from_pairs([("BEAMTALK_NODE_NAME", "envnode@localhost")]);
        let result = resolve_node_name(&env, Some("clinode@localhost".to_string()));

        assert_eq!(result, Some("clinode@localhost".to_string()));
    }
}

#[cfg(test)]
mod error_with_causes_tests {
    use super::error_with_causes;
    use miette::WrapErr as _;

    #[test]
    fn names_the_underlying_cause() {
        let io = std::io::Error::from(std::io::ErrorKind::NotFound);
        let e = Err::<(), _>(io)
            .map_err(|e| miette::miette!("`erlc` was not found on PATH ({e})"))
            .wrap_err("Failed to compile dependency 'hpack' to BEAM bytecode")
            .unwrap_err();
        let m = error_with_causes(&e);
        assert!(m.starts_with("Failed to compile dependency 'hpack'"), "{m}");
        assert!(m.contains("`erlc` was not found"), "{m}");
    }
}
