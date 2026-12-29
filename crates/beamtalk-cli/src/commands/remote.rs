// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk repl ssh://…` and `beamtalk workspace attach ssh://…`: run the
//! same command on the remote host over `ssh` (ADR 0165, Decision §2).
//!
//! **DDD Context:** CLI
//!
//! This module only decides the remote arguments. Parsing the address,
//! building the `ssh` argument vector, running it and the exit hints are
//! `beamtalk_process::ssh_run`'s, shared with `beamtalk-mcp --remote`.

use beamtalk_cli::env::Env;
use beamtalk_process::ssh::{SshAddress, SshMode};
use beamtalk_process::ssh_run::{self, RemoteRun};

/// The remote program when `--remote-command` and `BEAMTALK_REMOTE_COMMAND`
/// name none.
const REMOTE_PROGRAM: &str = "beamtalk";

/// Whether a positional argument is an `ssh://` address rather than a local
/// name. Case-insensitive like the parser's scheme check.
#[must_use]
pub fn is_ssh_address(arg: &str) -> bool {
    arg.get(..6)
        .is_some_and(|scheme| scheme.eq_ignore_ascii_case("ssh://"))
}

/// The `beamtalk repl` options a remote REPL is started with: the ones the
/// user gave, passed on unchanged. A default left as it is (`--log-level
/// info`) is not sent, so the remote side applies its own default.
#[derive(Debug, Default, Clone)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "one field per `beamtalk repl` flag, passed through as given"
)]
pub struct ReplOptions {
    /// `--port`
    pub port: Option<u16>,
    /// `--node`
    pub node: Option<String>,
    /// `--foreground`
    pub foreground: bool,
    /// `--workspace`
    pub workspace: Option<String>,
    /// `--persistent`
    pub persistent: bool,
    /// `--ephemeral`
    pub ephemeral: bool,
    /// `--idle-timeout`
    pub idle_timeout: Option<u64>,
    /// `--no-color`
    pub no_color: bool,
    /// `--bind`
    pub bind: Option<String>,
    /// `--confirm-network`
    pub confirm_network: bool,
    /// `--log-level`, if not the default
    pub log_level: Option<String>,
    /// `--env`, whose values come from the remote shell, and `--no-application`
    pub application: super::workspace::application::ApplicationArgs,
}

impl ReplOptions {
    /// The options as `beamtalk repl` arguments.
    fn to_args(&self) -> Vec<String> {
        let mut args = Vec::new();
        let mut value = |flag: &str, v: Option<String>| {
            if let Some(v) = v {
                args.push(flag.to_string());
                args.push(v);
            }
        };
        value("--port", self.port.map(|p| p.to_string()));
        value("--node", self.node.clone());
        value("--workspace", self.workspace.clone());
        value("--idle-timeout", self.idle_timeout.map(|t| t.to_string()));
        value("--bind", self.bind.clone());
        value("--log-level", self.log_level.clone());
        for name in &self.application.pass_env {
            value("--env", Some(name.clone()));
        }
        for (flag, set) in [
            ("--foreground", self.foreground),
            ("--persistent", self.persistent),
            ("--ephemeral", self.ephemeral),
            ("--no-color", self.no_color),
            ("--confirm-network", self.confirm_network),
            ("--no-application", self.application.no_application),
        ] {
            if set {
                args.push(flag.to_string());
            }
        }
        args
    }
}

/// The remote arguments of `beamtalk repl ssh://h/<dir>`:
/// `-C '<dir>' repl [options]` (no `-C` for the home directory).
fn repl_args(address: &SshAddress, options: &ReplOptions) -> Vec<String> {
    let mut args = ssh_run::change_dir_args(address);
    args.push("repl".to_string());
    args.extend(options.to_args());
    args
}

/// The remote arguments of `beamtalk workspace attach ssh://h/<name-or-id>`:
/// `workspace attach [--session ID] [--no-color] -- '<name>'`. The path is a
/// workspace name or id, not a directory, so no `-C` is sent; the `--` keeps
/// a name that starts with `-` from being read as an option.
fn attach_args(
    address: &SshAddress,
    session: Option<&str>,
    no_color: bool,
) -> Result<Vec<String>, String> {
    let name = address.path().ok_or_else(|| {
        "an ssh:// address for `workspace attach` names a workspace: \
         ssh://host/<name-or-id>"
            .to_string()
    })?;
    let mut args = vec!["workspace".to_string(), "attach".to_string()];
    if let Some(session) = session {
        args.extend(["--session".to_string(), session.to_string()]);
    }
    if no_color {
        args.push("--no-color".to_string());
    }
    args.extend(["--".to_string(), name.to_string()]);
    Ok(args)
}

/// Run `beamtalk repl` at `address` and return the status to exit with.
#[must_use]
pub fn run_repl(
    env: &Env,
    address: &str,
    remote_command: Option<&str>,
    options: &ReplOptions,
) -> i32 {
    ssh_run::run_remote(
        env,
        RemoteRun {
            address,
            remote_command,
            default_program: REMOTE_PROGRAM,
            mode: SshMode::interactive_for_stdin(),
        },
        |a| Ok(repl_args(a, options)),
    )
}

/// Run `beamtalk workspace attach` at `address` and return the status to
/// exit with.
#[must_use]
pub fn run_attach(
    env: &Env,
    address: &str,
    remote_command: Option<&str>,
    session: Option<&str>,
    no_color: bool,
) -> i32 {
    ssh_run::run_remote(
        env,
        RemoteRun {
            address,
            remote_command,
            default_program: REMOTE_PROGRAM,
            mode: SshMode::interactive_for_stdin(),
        },
        |a| attach_args(a, session, no_color),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(address: &str) -> SshAddress {
        SshAddress::parse(address).unwrap()
    }

    #[test]
    fn recognises_ssh_addresses_only() {
        assert!(is_ssh_address("ssh://h/x"));
        assert!(is_ssh_address("SSH://h/x"));
        assert!(!is_ssh_address("my-workspace"));
        assert!(!is_ssh_address("ssh:/h"));
    }

    #[test]
    fn repl_sends_the_directory_then_repl_then_the_given_options() {
        let options = ReplOptions {
            workspace: Some("w".into()),
            persistent: true,
            no_color: true,
            ..ReplOptions::default()
        };
        assert_eq!(
            repl_args(&parse("ssh://h/src/sicp"), &options),
            [
                "-C",
                "src/sicp",
                "repl",
                "--workspace",
                "w",
                "--persistent",
                "--no-color"
            ]
        );
        assert_eq!(
            repl_args(&parse("ssh://h"), &ReplOptions::default()),
            ["repl"]
        );
    }

    #[test]
    fn attach_sends_the_name_after_a_double_dash_and_no_directory() {
        assert_eq!(
            attach_args(&parse("ssh://h/7f3a9c"), None, false).unwrap(),
            ["workspace", "attach", "--", "7f3a9c"]
        );
        assert_eq!(
            attach_args(&parse("ssh://h/-odd"), Some("s1"), true).unwrap(),
            [
                "workspace",
                "attach",
                "--session",
                "s1",
                "--no-color",
                "--",
                "-odd"
            ]
        );
        assert!(attach_args(&parse("ssh://h/"), None, false).is_err());
    }
}
