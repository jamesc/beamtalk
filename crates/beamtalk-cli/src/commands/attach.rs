// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk workspace attach` — connect to a running workspace without starting one.
//!
//! **DDD Context:** CLI
//!
//! Unlike `beamtalk repl`, which auto-discovers or starts a workspace,
//! `beamtalk workspace attach` only connects to an already-running workspace.
//! This enables multiple REPLs sharing the same workspace and scripted
//! attach to pre-started workspaces.
//!
//! Each attached shell gets its own session, so `:=` bindings stay in the
//! shell that made them (ADR 0081). `Workspace bind:as:` shares a value
//! across shells. [`BINDING_SCOPE_NOTE`] says so on attach and in `--help`
//! (BT-5733).
//!
//! `--session <id>` (BT-5768) instead *joins* an existing session: the shell
//! shares that session's bindings and eval queue, and the session lives until
//! its last shell disconnects. [`JOIN_NOTE`] says so on attach.

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::outln;
use miette::{Result, miette};

use super::repl::client::ReplClient;
use super::repl::color;
use super::repl::display::output_mode;
use super::workspace::{self, get_node_info, read_workspace_cookie};

/// The binding scope of an attached shell (ADR 0081, BT-5733): printed when
/// `workspace attach` connects, and shown in `workspace attach --help`.
pub const BINDING_SCOPE_NOTE: &str = "Bindings: this shell has its own session, so `x := ...` stays here. \
     To share a value with other shells, use `Workspace bind: x as: #name`.";

/// Printed when `workspace attach --session <id>` joins a session (BT-5768),
/// in place of [`BINDING_SCOPE_NOTE`].
pub const JOIN_NOTE: &str = "Bindings: this shell joined session {id}, so `x := ...` is shared with its other shells \
     and evals from every shell run in arrival order. The session ends when its last shell disconnects.";

/// How a shell attaches: with a session of its own, or by joining one (BT-5768).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Join<'a> {
    /// Default: a fresh session of this shell's own.
    Own,
    /// `--session <id>`: share the live session `id`.
    Session(&'a str),
}

impl<'a> Join<'a> {
    fn from_flag(session: Option<&'a str>) -> Self {
        session.map_or(Join::Own, Join::Session)
    }
}

/// Run the `beamtalk workspace attach` command.
///
/// Resolves a workspace to connect to (by name/ID, by port, or by current
/// directory lookup), validates it is running, and enters the shared REPL loop.
pub fn run(
    paths: &BeamtalkPaths,
    env: &Env,
    name_or_id: Option<&str>,
    port: Option<u16>,
    cookie: Option<&str>,
    session: Option<&str>,
    no_color: bool,
) -> Result<()> {
    color::init(env, no_color);
    let join = Join::from_flag(session);

    if let Some(port) = port {
        // Explicit port mode: connect directly to localhost:port
        let connect_cookie = cookie.map(String::from).ok_or_else(|| {
            miette!(
                "When using --port, a --cookie is required.\n\
                 Hint: find the cookie in ~/.beamtalk/workspaces/<id>/cookie"
            )
        })?;

        connect_and_run(paths, env, "127.0.0.1", port, &connect_cookie, join)
    } else {
        // Resolve by name/ID or current directory (same as `workspace stop`/`status`)
        attach_by_workspace_id(paths, env, name_or_id, join)
    }
}

/// Attach to a workspace resolved by name/ID or current directory.
fn attach_by_workspace_id(
    paths: &BeamtalkPaths,
    env: &Env,
    name_or_id: Option<&str>,
    join: Join<'_>,
) -> Result<()> {
    let workspace_id = super::workspace::lifecycle::resolve_workspace_id_or_cwd(paths, name_or_id)?;

    if !workspace::workspace_exists(paths, &workspace_id)? {
        return Err(match name_or_id {
            Some(name) => miette!(
                "Workspace '{name}' does not exist. \
                 Create it with `beamtalk workspace create {name} --background` \
                 or start a new one with `beamtalk repl --workspace {name}`"
            ),
            None => miette!(
                "No workspace found for current directory. \
                 Specify a name: beamtalk workspace attach <name>"
            ),
        });
    }

    let node_info = get_node_info(paths, &workspace_id)?
        .ok_or_else(|| workspace_not_running(&workspace_id, name_or_id))?;

    if !workspace::is_node_running(paths, &node_info, Some(&workspace_id)) {
        if let Some(err) = workspace::unresponsive_node_error(paths, &workspace_id, &node_info) {
            return Err(err);
        }
        return Err(workspace_not_running(&workspace_id, name_or_id));
    }

    let cookie = read_workspace_cookie(paths, &workspace_id)?;

    let host = node_info.connect_host();

    outln!("Attaching to workspace: {workspace_id}");
    if let Ok(metadata) = workspace::get_workspace_metadata(paths, &workspace_id) {
        outln!("  Project: {}", metadata.project_path.display());
    }
    outln!("  Port:    {}", node_info.port);
    outln!();

    connect_and_run(paths, env, host, node_info.port, &cookie, join)
}

/// Error for when a workspace exists but is not running.
fn workspace_not_running(workspace_id: &str, name_or_id: Option<&str>) -> miette::Report {
    let label = name_or_id.unwrap_or(workspace_id);
    miette!(
        "Workspace '{label}' is not running. \
         Start it with `beamtalk repl --workspace {label}` \
         or `beamtalk workspace create {label} --background`"
    )
}

/// Connect to a REPL backend and enter the interactive loop.
fn connect_and_run(
    paths: &BeamtalkPaths,
    env: &Env,
    host: &str,
    port: u16,
    cookie: &str,
    join: Join<'_>,
) -> Result<()> {
    let mut client = match join {
        Join::Own => ReplClient::connect(&paths.workspaces_base_dir()?, host, port, cookie).map_err(|e| {
            miette!(
                "Failed to connect to {host}:{port}: {e}\nHint: is a workspace running on that port?"
            )
        })?,
        // A refused join (unknown, ended or malformed id) is the node's own
        // structured error, naming the id and pointing at `workspace status`.
        Join::Session(id) => ReplClient::connect_joined(&paths.workspaces_base_dir()?, host, port, cookie, id)?,
    };

    outln!("Connected to REPL backend on port {port}.");
    match join {
        Join::Own => outln!("{BINDING_SCOPE_NOTE}"),
        Join::Session(id) => outln!("{}", JOIN_NOTE.replace("{id}", id)),
    }

    // Show available actors
    match client.list_actors() {
        Ok(response) => {
            if let Some(actors) = response.actors
                && !actors.is_empty()
            {
                outln!("\nAvailable actors:");
                for actor in &actors {
                    outln!(
                        "  - {}",
                        beamtalk_repl_protocol::format::format_actor_summary(actor, output_mode(),)
                    );
                }
            }
        }
        Err(e) => {
            tracing::debug!("Could not list actors: {}", e);
        }
    }

    outln!();

    super::repl::repl_loop(paths, env, &mut client, host, port, cookie)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{WorkspaceFixture, closed_port};

    // --- run(): --port without --cookie ---

    #[test]
    fn run_with_port_requires_cookie() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let err = run(paths, env, None, Some(9999), None, None, false).unwrap_err();
        assert!(
            err.to_string()
                .contains("When using --port, a --cookie is required"),
            "got: {err}"
        );
    }

    #[test]
    fn run_with_port_and_unreachable_cookie_fails_to_connect() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // A cookie is provided, so we reach connect_and_run — but nothing is
        // listening on the port, so the connect itself fails.
        let port = closed_port();
        let err = run(paths, env, None, Some(port), Some("cookie"), None, false).unwrap_err();
        assert!(err.to_string().contains("Failed to connect"), "got: {err}");
    }

    // --- attach_by_workspace_id: workspace does not exist ---

    #[test]
    fn attach_by_workspace_id_missing_named_workspace() {
        let env = &Env::from_process();
        let tmp = std::env::temp_dir().join(format!(
            "bt3375-attach-missing-named-{}",
            std::process::id()
        ));
        std::fs::create_dir_all(&tmp).expect("create tempdir");
        let home_paths = BeamtalkPaths::for_root(&tmp);
        let paths = &home_paths;

        let err = attach_by_workspace_id(paths, env, Some("nope"), Join::Own).unwrap_err();
        assert!(
            err.to_string().contains("Workspace 'nope' does not exist"),
            "got: {err}"
        );

        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[test]
    fn attach_by_workspace_id_missing_cwd_workspace() {
        let env = &Env::from_process();
        let tmp =
            std::env::temp_dir().join(format!("bt3375-attach-missing-cwd-{}", std::process::id()));
        std::fs::create_dir_all(&tmp).expect("create tempdir");
        let home_paths = BeamtalkPaths::for_root(&tmp);
        let paths = &home_paths;

        let err = attach_by_workspace_id(paths, env, None, Join::Own).unwrap_err();
        assert!(
            err.to_string()
                .contains("No workspace found for current directory"),
            "got: {err}"
        );

        let _ = std::fs::remove_dir_all(&tmp);
    }

    // --- --session: explicit join (BT-5768) ---

    #[test]
    fn join_flag_selects_join_only_when_given() {
        assert_eq!(Join::from_flag(None), Join::Own);
        assert_eq!(
            Join::from_flag(Some("session_1_ab")),
            Join::Session("session_1_ab")
        );
    }

    #[test]
    fn join_note_names_the_session_and_its_lifetime() {
        let note = JOIN_NOTE.replace("{id}", "session_1_ab");
        assert!(note.contains("session_1_ab"), "{note}");
        assert!(note.contains("shared"), "{note}");
        assert!(note.contains("last shell disconnects"), "{note}");
        // The default note is untouched by the join feature.
        assert!(BINDING_SCOPE_NOTE.contains("has its own session"));
    }

    #[test]
    fn join_with_port_to_nothing_listening_fails_to_connect() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = closed_port();
        let err = run(
            paths,
            &Env::from_process(),
            None,
            Some(port),
            Some("cookie"),
            Some("session_1_ab"),
            false,
        )
        .unwrap_err();
        assert!(err.to_string().contains("Failed to connect"), "got: {err}");
    }

    #[test]
    fn join_on_a_missing_workspace_reports_the_workspace_first() {
        let env = &Env::from_process();
        let tmp = std::env::temp_dir().join(format!("bt5768-join-missing-{}", std::process::id()));
        std::fs::create_dir_all(&tmp).expect("create tempdir");
        let home_paths = BeamtalkPaths::for_root(&tmp);
        let paths = &home_paths;

        let err = attach_by_workspace_id(paths, env, Some("nope"), Join::Session("session_1_ab"))
            .unwrap_err();
        assert!(
            err.to_string().contains("Workspace 'nope' does not exist"),
            "got: {err}"
        );
        let _ = std::fs::remove_dir_all(&tmp);
    }

    // --- workspace_not_running: error message shape ---

    #[test]
    fn workspace_not_running_uses_provided_label() {
        let err = workspace_not_running("ws-id-123", Some("myname"));
        let msg = err.to_string();
        assert!(msg.contains("Workspace 'myname' is not running"), "{msg}");
        assert!(!msg.contains("ws-id-123"), "{msg}");
    }

    #[test]
    fn workspace_not_running_falls_back_to_workspace_id_label() {
        let err = workspace_not_running("ws-id-123", None);
        let msg = err.to_string();
        assert!(
            msg.contains("Workspace 'ws-id-123' is not running"),
            "{msg}"
        );
    }

    // --- attach_by_workspace_id: workspace exists but not running ---

    #[test]
    fn attach_by_workspace_id_reports_not_running() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = closed_port();
        let fixture = WorkspaceFixture::new(paths, "attach-not-running", port, 999_999);

        let err = attach_by_workspace_id(paths, env, Some(&fixture.id), Join::Own).unwrap_err();
        assert!(err.to_string().contains("is not running"), "got: {err}");
    }

    // --- connect_and_run: connection failure surfaces a hint ---

    #[test]
    fn connect_and_run_fails_with_hint_when_unreachable() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &Env::from_process();
        let port = closed_port();
        let err = connect_and_run(paths, env, "127.0.0.1", port, "cookie", Join::Own).unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("Failed to connect to"), "{msg}");
        assert!(msg.contains("is a workspace running"), "{msg}");
    }
}
