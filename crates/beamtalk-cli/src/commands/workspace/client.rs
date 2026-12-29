// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A short-lived hidden node that calls into a running workspace.
//!
//! **DDD Context:** Workspace Management
//!
//! For what the REPL protocol has no operation for: `beamtalk run .` asks
//! whether the application runs, and a command with `--env` hands variables
//! over.

use std::ffi::OsString;
use std::path::Path;
use std::process::Command;

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_cli::repl_startup::{self, BeamPaths};
use miette::{Result, miette};

use super::storage::read_workspace_cookie;
use crate::commands::cookie_env;

/// Where [`WorkspaceClient::eval`] runs, and against which workspace.
pub(crate) struct WorkspaceClient<'a> {
    pub env: &'a Env,
    pub paths: &'a BeamtalkPaths,
    pub beam_paths: &'a BeamPaths,
    pub project_root: &'a Path,
    pub workspace_id: &'a str,
}

impl WorkspaceClient<'_> {
    /// Run `eval_cmd`, which ends the node itself, in a node that has the
    /// workspace's cookie.
    ///
    /// # Errors
    ///
    /// If there is no cookie, or `erl` can't be started.
    pub(crate) fn eval(&self, eval_cmd: &str) -> Result<std::process::Output> {
        let cookie = read_workspace_cookie(self.paths, self.workspace_id)?;
        let client_node = format!("beamtalk_run_rpc_{}@localhost", std::process::id());
        let mut args = repl_startup::beam_pa_args(self.beam_paths);
        args.push(OsString::from(node_name_flag(&client_node)));
        args.push(OsString::from(&client_node));
        args.push(OsString::from("-eval"));
        args.push(OsString::from(cookie_env::restore_then(eval_cmd)));
        run_hidden_client(self.paths, self.env, &args, self.project_root, &cookie).map_err(|e| {
            miette!(
                "{}",
                beamtalk_process::erl::spawn_failure(self.env, "erl", &e)
            )
        })
    }
}

/// Choose `-sname` or `-name` based on the node name's host part.
///
/// Short hostnames (e.g. `localhost`) require `-sname`; fully qualified
/// hostnames (containing `.`) require `-name`. Using `-name` with `localhost`
/// causes Erlang to reject it as "illegal".
fn node_name_flag(node_name: &str) -> &'static str {
    if let Some((_local, host)) = node_name.split_once('@') {
        if host.contains('.') {
            "-name"
        } else {
            "-sname"
        }
    } else {
        "-sname"
    }
}

/// Run the `erl -noshell -hidden` command for a short-lived named client
/// node that RPCs into the workspace (`args` carries its `-sname`/`-name`
/// and an `-eval` that begins with `cookie_env::restore_then`), and wait for
/// it.
///
/// A named node starts epmd if none is running, so this goes through
/// `ErlCommand::node` (the resolved real `erl`, BT-5185), which pins
/// epmd's bind address (BT-3987).
fn run_hidden_client(
    paths: &BeamtalkPaths,
    env: &Env,
    args: &[OsString],
    project_root: &std::path::Path,
    cookie: &str,
) -> std::io::Result<std::process::Output> {
    // BT-5126 / BT-5185: the node boots its cookie from a private home, never
    // from argv; the guard outlives the node.
    let cookie_home = cookie_env::CookieHome::new(cookie)?;
    hidden_client_command(paths, env, args, project_root, &cookie_home).output()
}

/// The command [`run_hidden_client`] runs.
fn hidden_client_command(
    paths: &BeamtalkPaths,
    env: &Env,
    args: &[OsString],
    project_root: &std::path::Path,
    cookie_home: &cookie_env::CookieHome,
) -> Command {
    let mut cmd = beamtalk_process::erl::ErlCommand::node(env, paths.root().ok());
    cmd.arg("-noshell")
        .arg("-hidden")
        .args(args)
        // BT-5127: pin this client's distribution listener to loopback too.
        .args(beamtalk_process::erl::loopback_dist_args(env))
        // BT-5756: a named client starts epmd when none answers; spawned in
        // the project, that epmd would hold the project directory open on
        // Windows. The client only makes RPCs with absolute paths, so it
        // needs no project cwd of its own.
        .current_dir(repl_startup::ErlSpawnDir::for_project(env, project_root).cwd());
    cookie_home.apply(&mut cmd, env);
    cmd.into_command()
}

/// Erlang that ends the idle monitor of the workspace on `node`: one that
/// `beamtalk repl` or `workspace start` started stops when nobody uses it for
/// four hours, and a service in it with it. Its supervisor doesn't start a child
/// again that was ended through it. It works in a workspace of any version; one
/// without an idle monitor answers an error, which says nothing here.
pub(crate) fn keep_running_fragment(node: &str) -> String {
    format!(
        "rpc:call('{node}', supervisor, terminate_child, \
         [beamtalk_workspace_sup, beamtalk_idle_monitor], 30000)"
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_node_name_flag_short_hostname() {
        assert_eq!(node_name_flag("beamtalk_run_probe_1@localhost"), "-sname");
        assert_eq!(node_name_flag("beamtalk_workspace_abc@myhost"), "-sname");
    }

    #[test]
    fn test_node_name_flag_fqdn() {
        assert_eq!(node_name_flag("node@host.example.com"), "-name");
    }

    #[test]
    fn test_node_name_flag_no_host() {
        assert_eq!(node_name_flag("beamtalk_workspace_abc"), "-sname");
    }

    #[test]
    fn test_hidden_client_command_is_not_spawned_in_the_project_bt_5756() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let project = tempfile::TempDir::new().unwrap();
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &[], project.path(), &home);
        let cwd = cmd.get_current_dir().expect("the spawn sets a cwd");
        assert!(
            !cwd.starts_with(project.path()),
            "the hidden client must not be spawned inside the project: {}",
            cwd.display()
        );
    }

    #[test]
    fn test_hidden_client_command_pins_epmd_address() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        // BT-3987: the probe/RPC client is a named node, so it must hand erl
        // an explicit epmd address (the value rule is beamtalk_workspace's).
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        let epmd = cmd
            .get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new("ERL_EPMD_ADDRESS"))
            .and_then(|(_, v)| v);
        assert!(epmd.is_some(), "ERL_EPMD_ADDRESS must be set");
    }

    /// BT-5127: the client node's distribution listener is pinned to loopback
    /// (unless the operator opted out with a non-loopback `ERL_EPMD_ADDRESS`).
    #[test]
    fn test_hidden_client_command_pins_dist_interface() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("c").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        let cmd_argv: Vec<_> = cmd
            .get_args()
            .map(|a| a.to_string_lossy().into_owned())
            .collect();
        let pinned = cmd_argv.iter().any(|a| a == "inet_dist_use_interface");
        assert_eq!(
            pinned,
            beamtalk_process::erl::loopback_dist_args(env).contains(&"inet_dist_use_interface")
        );
    }

    /// BT-5126 / BT-5185: the probe/RPC client carries no cookie in argv
    /// (not even a placeholder) or the environment; it boots from the private
    /// cookie home.
    #[test]
    fn test_hidden_client_command_keeps_cookie_out_of_argv() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let env = &beamtalk_cli::env::Env::from_process();
        let args = [OsString::from("-sname"), OsString::from("probe@localhost")];
        let home = cookie_env::CookieHome::new("s3cr3t-cookie").unwrap();
        let cmd = hidden_client_command(paths, env, &args, std::path::Path::new("."), &home);
        assert!(
            cmd.get_args().all(|a| {
                let a = a.to_string_lossy();
                !a.contains("s3cr3t") && a != "-setcookie"
            }),
            "no cookie in argv"
        );
        assert!(
            cmd.get_envs()
                .all(|(_, v)| v.is_none_or(|v| !v.to_string_lossy().contains("s3cr3t"))),
            "no cookie in the environment"
        );
        let env = cmd
            .get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(cookie_env::COOKIE_HOME_ENV))
            .and_then(|(_, v)| v);
        assert_eq!(env, Some(home.path().as_os_str()));
    }
}
