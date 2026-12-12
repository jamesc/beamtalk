// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared path utilities for the Beamtalk CLI.
//!
//! This module provides common functions for locating Beamtalk state directories.

use std::path::PathBuf;

use beamtalk_cli::env::{BeamtalkPaths, Env};
use miette::Result;

/// Directory for beamtalk state files (session-based).
///
/// Returns a session-specific directory under `~/.beamtalk/sessions/`.
///
/// Priority order:
/// 1. `BEAMTALK_WORKSPACE` environment variable (explicit named session)
/// 2. Auto-session based on shell PPID: `shell-{ppid}`
///
/// # Examples
///
/// ```text
/// ~/.beamtalk/sessions/shell-1234/     # Auto session (terminal PPID 1234)
/// ~/.beamtalk/sessions/my-test/        # Named session (BEAMTALK_WORKSPACE=my-test)
/// ```
///
/// # Errors
///
/// Returns an error if the home directory cannot be determined.
pub fn beamtalk_dir(paths: &BeamtalkPaths, env: &Env) -> Result<PathBuf> {
    paths.session_dir(env, get_parent_pid())
}

/// Get the parent process ID (PPID).
///
/// Returns the PPID of the current process, which typically represents
/// the shell that launched this process.
#[cfg(unix)]
#[expect(
    clippy::cast_sign_loss,
    reason = "PPID is always positive; libc returns signed but semantically unsigned"
)]
fn get_parent_pid() -> u32 {
    // SAFETY: getppid is always safe to call and returns a valid pid_t
    unsafe { libc::getppid() as u32 }
}

/// Get the parent process ID (PPID) (Windows stub).
#[cfg(not(unix))]
fn get_parent_pid() -> u32 {
    // Windows: use process ID as fallback
    std::process::id()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dir_with(env: &Env) -> (BeamtalkPaths, PathBuf) {
        let paths = BeamtalkPaths::for_root("/hermetic/.beamtalk");
        let dir = beamtalk_dir(&paths, env).expect("Failed to get beamtalk_dir");
        (paths, dir)
    }

    #[test]
    fn beamtalk_dir_returns_session_subdirectory() {
        let (paths, dir) = dir_with(&Env::default());
        // Should be <beamtalk root>/sessions/shell-{ppid}.
        assert!(dir.starts_with(paths.root().unwrap()));
        assert!(dir.parent().unwrap().ends_with("sessions"));
        let dir_name = dir.file_name().unwrap().to_string_lossy();
        assert!(
            dir_name.starts_with("shell-"),
            "Dir name should start with shell-: {dir_name}"
        );
    }

    #[test]
    fn beamtalk_dir_respects_session_env_var() {
        let (paths, dir) = dir_with(&Env::from_pairs([(
            "BEAMTALK_WORKSPACE",
            "my-test-session",
        )]));
        assert_eq!(
            dir,
            paths
                .root()
                .unwrap()
                .join("sessions")
                .join("my-test-session")
        );
    }

    #[test]
    fn beamtalk_dir_sanitizes_session_names() {
        let (paths, dir) = dir_with(&Env::from_pairs([(
            "BEAMTALK_WORKSPACE",
            "my/test\\session:name",
        )]));
        // Slashes, backslashes and colons should be replaced with hyphens
        assert_eq!(
            dir,
            paths
                .root()
                .unwrap()
                .join("sessions")
                .join("my-test-session-name")
        );
    }

    #[test]
    fn beamtalk_dir_ignores_empty_session_env() {
        let (_paths, dir) = dir_with(&Env::from_pairs([("BEAMTALK_WORKSPACE", "")]));
        // Should fall back to PPID-based session
        assert!(dir.parent().unwrap().ends_with("sessions"));
        let dir_name = dir.file_name().unwrap().to_string_lossy();
        assert!(
            dir_name.starts_with("shell-"),
            "Should fall back to shell-: {dir_name}"
        );
    }
}
