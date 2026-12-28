// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Create workspaces via the installed `beamtalk` CLI (ADR 0097 Broker §5,
//! ADR constraint 1).
//!
//! The desktop broker **never bundles or supervises** the Rust toolchain —
//! workspace lifecycle happens by shelling out to whatever `beamtalk` binary
//! the user already has installed (`workspace create … --background
//! --persistent` daemonizes it; no supervision follows). This module also
//! resolves *where* that binary is: GUI apps launched from a dock/Finder do
//! not inherit the user's shell `PATH` (ADR 0097 Broker §1a), so `PATH`
//! alone is not a reliable resolution strategy — an explicit override env
//! var, the login shell's `PATH` ([`crate::search_path`]) and a short list of
//! common install locations back it up.
//!
//! **DDD Context:** Desktop Shell

use std::ffi::OsStr;
use std::path::{Path, PathBuf};
use std::process::Command;

use crate::error::{BrokerError, Result};
use crate::search_path::usual_dirs;

/// Env var that overrides CLI path resolution entirely, for configurations
/// where neither `PATH` nor the standard install locations apply (ADR 0097
/// Broker §1a: "configurable, with sane defaults").
///
/// **Trusted, and honoured in release builds** (BT-5194): it is the
/// user-facing fix the picker's own "CLI not found" empty state tells the user
/// to apply, so it cannot be debug-only. It grants nothing `PATH` does not:
/// both come from the user's own environment, and the broker already runs
/// whichever `beamtalk` the user's `PATH` names, with the user's privileges.
/// Contrast the desktop app's `BEAMTALK_ATTACH_LAUNCHER`, a development-only
/// override that release builds ignore.
pub const CLI_PATH_OVERRIDE_ENV: &str = "BEAMTALK_CLI_PATH";

/// The CLI's executable name, including the platform's extension.
#[must_use]
pub fn exe_name() -> &'static str {
    if cfg!(windows) {
        "beamtalk.exe"
    } else {
        "beamtalk"
    }
}

/// Expand a `PATH`-style environment variable string into candidate full
/// paths to `exe_name` — one per directory, in order. Pure (no filesystem
/// access) so it's testable with a synthetic `PATH` string.
#[must_use]
fn search_path_var(path_var: &OsStr, exe_name: &str) -> Vec<PathBuf> {
    if path_var.is_empty() {
        // `std::env::split_paths("")` yields a single empty-string component
        // (there is one substring between zero separators), which would
        // otherwise produce a bogus `./<exe_name>`-relative candidate.
        return Vec::new();
    }
    std::env::split_paths(path_var)
        .map(|dir| dir.join(exe_name))
        .collect()
}

/// Resolve the installed `beamtalk` CLI's path.
///
/// Resolution order: [`CLI_PATH_OVERRIDE_ENV`] (if set, used as-is — an
/// explicit override is trusted without an existence check, so a
/// misconfigured override fails loudly at the point of use rather than
/// silently falling through) → `path` → the usual install locations
/// ([`usual_dirs`]).
///
/// `path` is the `PATH` to look on: [`crate::search_path::resolve`]'s in an
/// app, whose own is short when it is started from the Dock.
///
/// # Errors
///
/// Returns [`BrokerError::CliNotFound`] if the CLI can't be located by any
/// of the resolution steps above.
pub fn resolve_cli_path(path: &OsStr) -> Result<PathBuf> {
    resolve_cli_path_with(
        std::env::var(CLI_PATH_OVERRIDE_ENV).ok(),
        path,
        &usual_dirs(dirs::home_dir().as_deref()),
    )
}

/// [`resolve_cli_path`] with every environment input taken as a parameter, so
/// that no test changes the process environment (or depends on what is
/// installed on the computer it runs on).
fn resolve_cli_path_with(
    override_path: Option<String>,
    path: &OsStr,
    usual_dirs: &[PathBuf],
) -> Result<PathBuf> {
    if let Some(override_path) = override_path
        && !override_path.is_empty()
    {
        return Ok(PathBuf::from(override_path));
    }
    search_path_var(path, exe_name())
        .into_iter()
        .chain(usual_dirs.iter().map(|dir| dir.join(exe_name())))
        .find(|candidate| candidate.is_file())
        .ok_or(BrokerError::CliNotFound)
}

/// Args for `beamtalk workspace create <id> --background --persistent`
/// (ADR 0097 Broker §5) — daemonizes the workspace; no broker supervision
/// follows.
#[must_use]
pub fn create_workspace_args(workspace_id: &str) -> Vec<String> {
    vec![
        "workspace".to_string(),
        "create".to_string(),
        workspace_id.to_string(),
        "--background".to_string(),
        "--persistent".to_string(),
    ]
}

/// Run the installed CLI with `args`, waiting for it to exit.
///
/// Returns `Ok(())` on a zero exit status, or [`BrokerError::CliFailed`]
/// with stderr (falling back to stdout if stderr is empty) on a non-zero
/// exit — `workspace create --background` is a short-lived, synchronous
/// invocation (the daemonization happens inside the CLI process before it
/// exits), so waiting for completion is correct
/// here, unlike `spawn_front` in [`crate::spawn`], which intentionally does
/// not wait.
fn run_cli(cli_path: &Path, args: &[String], path: &OsStr) -> Result<()> {
    let output = Command::new(cli_path)
        .args(args)
        .env("PATH", path)
        .output()?;
    if output.status.success() {
        return Ok(());
    }
    let stderr = String::from_utf8_lossy(&output.stderr);
    let message = if stderr.trim().is_empty() {
        String::from_utf8_lossy(&output.stdout).into_owned()
    } else {
        stderr.into_owned()
    };
    Err(BrokerError::CliFailed(
        args.join(" "),
        output.status.code().unwrap_or(-1),
        message,
    ))
}

/// `beamtalk workspace create <id> --background --persistent`, with `path` as
/// its `PATH`: it needs `erl`, which the app's own may lack.
///
/// # Errors
///
/// Returns [`BrokerError::CliFailed`] if the CLI exits non-zero, or
/// [`BrokerError::Io`] if it can't be spawned at all.
pub fn create_workspace(cli_path: &Path, workspace_id: &str, path: &OsStr) -> Result<()> {
    run_cli(cli_path, &create_workspace_args(workspace_id), path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn create_workspace_args_shape() {
        assert_eq!(
            create_workspace_args("abc123"),
            vec![
                "workspace",
                "create",
                "abc123",
                "--background",
                "--persistent"
            ]
        );
    }

    #[test]
    fn search_path_var_expands_each_directory() {
        let sep = if cfg!(windows) { ";" } else { ":" };
        let path_var = format!("/usr/bin{sep}/usr/local/bin{sep}/opt/bin");
        let candidates = search_path_var(path_var.as_ref(), "beamtalk");
        assert_eq!(
            candidates,
            vec![
                PathBuf::from("/usr/bin/beamtalk"),
                PathBuf::from("/usr/local/bin/beamtalk"),
                PathBuf::from("/opt/bin/beamtalk"),
            ]
        );
    }

    #[test]
    fn search_path_var_handles_empty_path() {
        assert_eq!(
            search_path_var("".as_ref(), "beamtalk"),
            Vec::<PathBuf>::new()
        );
    }

    #[test]
    fn exe_name_matches_platform() {
        if cfg!(windows) {
            assert_eq!(exe_name(), "beamtalk.exe");
        } else {
            assert_eq!(exe_name(), "beamtalk");
        }
    }

    #[test]
    fn resolve_cli_path_prefers_the_override_env_var() {
        // No process-global env touched — the override is injected
        // directly into resolve_cli_path_with.
        let result = resolve_cli_path_with(
            Some("/custom/path/to/beamtalk".to_string()),
            "".as_ref(),
            &[],
        );

        assert_eq!(result.unwrap(), PathBuf::from("/custom/path/to/beamtalk"));
    }

    #[test]
    fn resolve_cli_path_finds_an_executable_on_path() {
        let tmp = tempfile::TempDir::new().unwrap();
        let fake_cli = tmp.path().join(exe_name());
        std::fs::write(&fake_cli, b"#!/bin/sh\n").unwrap();

        // The synthetic PATH is injected, not written to the real
        // process environment — no ENV_LOCK, no restore-on-drop guard, no
        // risk of leaking a clobbered PATH to any other test in this binary.
        let result = resolve_cli_path_with(None, tmp.path().as_os_str(), &[]);

        assert_eq!(result.unwrap(), fake_cli);
    }

    #[test]
    fn resolve_cli_path_errors_when_nothing_found() {
        // Every searched location is injected and empty: a real
        // `/usr/local/bin/beamtalk` on the test machine must not leak in.
        let tmp = tempfile::TempDir::new().unwrap(); // empty directory
        let system_dir = tempfile::TempDir::new().unwrap(); // empty directory
        let result = resolve_cli_path_with(
            None,
            tmp.path().as_os_str(),
            &[system_dir.path().to_path_buf()],
        );

        assert!(matches!(result, Err(BrokerError::CliNotFound)));
    }

    #[test]
    fn resolve_cli_path_finds_an_executable_in_a_system_dir() {
        let path_dir = tempfile::TempDir::new().unwrap(); // empty directory
        let system_dir = tempfile::TempDir::new().unwrap();
        let fake_cli = system_dir.path().join(exe_name());
        std::fs::write(&fake_cli, b"#!/bin/sh\n").unwrap();

        let result = resolve_cli_path_with(
            None,
            path_dir.path().as_os_str(),
            &[system_dir.path().to_path_buf()],
        );

        assert_eq!(result.unwrap(), fake_cli);
    }

    /// Smoke test for the thin `resolve_cli_path()` wrapper itself —
    /// everything above exercises the
    /// resolution *logic* via the injectable `resolve_cli_path_with` without
    /// touching process env at all; this proves the wrapper actually reads
    /// the real `CLI_PATH_OVERRIDE_ENV`/`PATH`/home-dir inputs and threads
    /// them through without panicking. Deliberately does not set/mutate any
    /// process-global env itself (that would reintroduce exactly the
    /// cross-test-flake risk this refactor removed) — so it can't assert on
    /// a specific resolved path, only that the call completes and returns
    /// one of its two documented outcome shapes for whatever this test
    /// machine's real environment happens to be.
    #[test]
    fn resolve_cli_path_wrapper_does_not_panic_and_threads_real_env() {
        let result = resolve_cli_path(&std::env::var_os("PATH").unwrap_or_default());
        assert!(
            result.is_ok() || matches!(result, Err(BrokerError::CliNotFound)),
            "resolve_cli_path() should either resolve a path or report CliNotFound, got {result:?}"
        );
    }

    #[test]
    fn run_cli_reports_failure_with_stderr() {
        // `false` (POSIX) always exits 1 with no output — exercise the
        // non-zero-exit path without depending on the real beamtalk binary.
        // /usr/bin/false, not /bin/false: macOS only ships the former (/bin
        // is a much smaller BSD set there); Linux has both (/bin is usually
        // a symlink into /usr/bin on merged-usr distros).
        if cfg!(unix) {
            let result = run_cli(Path::new("/usr/bin/false"), &[], "/usr/bin".as_ref());
            assert!(matches!(result, Err(BrokerError::CliFailed(_, code, _)) if code != 0));
        }
    }

    #[test]
    fn run_cli_succeeds_on_zero_exit() {
        if cfg!(unix) {
            let result = run_cli(Path::new("/usr/bin/true"), &[], "/usr/bin".as_ref());
            assert!(result.is_ok());
        }
    }
}
