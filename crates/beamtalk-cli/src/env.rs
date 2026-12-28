// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The process environment and the Beamtalk directories, resolved once.
//!
//! `main` builds one [`Env`] (a snapshot of the raw environment variables)
//! and one [`BeamtalkPaths`] (the home, `~/.beamtalk`, workspaces and session
//! directories derived from it) and hands them to the commands that need
//! them. Nothing under `commands/` reads `std::env` itself (the
//! `env-read-in-commands` banned pattern): a command that depends on a
//! variable takes an `&Env`, and one that depends on a directory takes
//! `&BeamtalkPaths`. Tests build both directly, from a temp directory or a
//! list of pairs, so they set no process environment variable and install no
//! global override (BT-6056).
//!
//! # Variables the CLI honours
//!
//! Every variable read through [`Env`], with its meaning and precedence. Names
//! and meanings are unchanged by BT-6056.
//!
//! | Variable | Meaning | Precedence |
//! |---|---|---|
//! | `BEAMTALK_HOME` | `~/.beamtalk` root override (empty = unset) | over `HOME`/`USERPROFILE`/OS home |
//! | `HOME`, `USERPROFILE` | the user's home (empty = unset) | `HOME`, then `USERPROFILE`, then the OS home directory |
//! | `BEAMTALK_WORKSPACE` | named session directory for `beamtalk_dir` | over the shell-PPID session |
//! | `BEAMTALK_REPL_PORT` | REPL port | `--port` flag, then this, then `0` |
//! | `BEAMTALK_IDE_DIR` | folder of a built IDE for `beamtalk ide` | `--ide-dir` flag, then this |
//! | `BEAMTALK_NODE_NAME` | REPL node name | `--node` flag, then this |
//! | `NO_COLOR`, `TERM=dumb` | disable colour | `--no-color` flag, then these, then tty detection |
//! | `BEAMTALK_PROPERTY_SEED` | base seed of the property tests, `N` or `random` (ADR 0163) | `--property-seed` flag, then this, then `0` |
//! | `BEAMTALK_PROPERTY_CASES` | case count that overrides every property's own (ADR 0163) | `--property-cases` flag, then this |
//! | `BEAMTALK_ALLOW_OLDER_TOOLCHAIN` | `1` turns the `min-beamtalk` error into a warning (BT-6837) | forwarded to a workspace node, which reads it when it starts |
//! | `RUST_LOG` | enable tracing | over `-v` |
//! | `BEAMTALK_SSH_COMMAND` | the local `ssh` program for an `ssh://` address, split into words (ADR 0165) | over `ssh` on `PATH`; read by `beamtalk_process::ssh` |
//! | `BEAMTALK_REMOTE_COMMAND` | the remote `beamtalk` for an `ssh://` address (ADR 0165) | `--remote-command`, then this, then `beamtalk`; read by `beamtalk_process::ssh` |
//! | `ERL_EPMD_ADDRESS`, `ERL_EPMD_PORT` | epmd bind address / port | read by `beamtalk_process::erl` |
//! | `PATH`, `HOME`, `LANG`, `LC_ALL`, `TERM`, `TMPDIR`/`TEMP`/`TMP` | forwarded to a detached node | `beamtalk_process::erl` |
//!
//! **DDD Context:** CLI

use std::ffi::OsStr;
use std::path::{Path, PathBuf};

use miette::{Result, miette};

pub use beamtalk_env::Env;

/// The directories the CLI keeps state in, resolved once from an [`Env`].
#[derive(Debug, Clone)]
pub struct BeamtalkPaths {
    home: Option<PathBuf>,
    /// The OS's own idea of the home directory (`dirs::home_dir`), which on
    /// Windows ignores `HOME`; `None` in tests.
    os_home: Option<PathBuf>,
    root: Option<PathBuf>,
}

impl BeamtalkPaths {
    /// Resolve the home directory and `~/.beamtalk` root from `env`: the one
    /// precedence rule in `beamtalk_env` (`BEAMTALK_HOME`, then `HOME`, then
    /// `USERPROFILE`, then the OS home directory).
    #[must_use]
    pub fn resolve(env: &Env) -> Self {
        let os_home = dirs::home_dir();
        let home = beamtalk_env::home_dir_from(
            env.var_os("HOME").map(OsStr::to_os_string),
            env.var_os("USERPROFILE").map(OsStr::to_os_string),
            || os_home.clone(),
        );
        let root = beamtalk_env::beamtalk_root_dir_from(
            env.var_os("BEAMTALK_HOME").map(OsStr::to_os_string),
            home.clone(),
        );
        Self {
            home,
            os_home,
            root,
        }
    }

    /// Paths rooted at `root` (a temp directory in tests), with `root`'s
    /// parent as the home.
    #[must_use]
    pub fn for_root(root: impl Into<PathBuf>) -> Self {
        let root = root.into();
        Self {
            home: root.parent().map(Path::to_path_buf),
            os_home: None,
            root: Some(root),
        }
    }

    /// Paths with no home at all, for the "cannot determine home" branches.
    #[must_use]
    pub fn without_home() -> Self {
        Self {
            home: None,
            os_home: None,
            root: None,
        }
    }

    /// The user's home directory, if resolvable.
    #[must_use]
    pub fn home(&self) -> Option<&Path> {
        self.home.as_deref()
    }

    /// The OS's own home directory (`dirs::home_dir`), which can differ from
    /// [`home`](Self::home) on Windows when `HOME` points elsewhere.
    #[must_use]
    pub fn os_home(&self) -> Option<&Path> {
        self.os_home.as_deref()
    }

    /// The `~/.beamtalk` root (`BEAMTALK_HOME` when set).
    ///
    /// # Errors
    ///
    /// Returns an error if the home directory cannot be determined.
    pub fn root(&self) -> Result<&Path> {
        self.root
            .as_deref()
            .ok_or_else(|| miette!("Could not determine home directory"))
    }

    /// `~/.beamtalk/workspaces/`.
    ///
    /// # Errors
    ///
    /// Returns an error if the home directory cannot be determined.
    pub fn workspaces_base_dir(&self) -> Result<PathBuf> {
        Ok(self.root()?.join("workspaces"))
    }

    /// The directory of workspace `workspace_id`, validated against path
    /// traversal.
    ///
    /// # Errors
    ///
    /// Returns an error if the home directory cannot be determined or the ID
    /// is empty or contains path components.
    pub fn workspace_dir(&self, workspace_id: &str) -> Result<PathBuf> {
        beamtalk_workspace::workspace_dir_in(&self.workspaces_base_dir()?, workspace_id)
    }

    /// The session directory: `~/.beamtalk/sessions/<name>` for an explicit
    /// `BEAMTALK_WORKSPACE`, else `shell-<ppid>`.
    ///
    /// # Errors
    ///
    /// Returns an error if the home directory cannot be determined.
    pub fn session_dir(&self, env: &Env, parent_pid: u32) -> Result<PathBuf> {
        let base = self.root()?;
        if let Some(session) = env.var("BEAMTALK_WORKSPACE")
            && !session.is_empty()
        {
            return Ok(base.join("sessions").join(sanitize_session_id(session)));
        }
        Ok(base.join("sessions").join(format!("shell-{parent_pid}")))
    }
}

/// Sanitize a session ID to be filesystem-safe: anything that isn't
/// alphanumeric, `-` or `_` becomes `-`.
fn sanitize_session_id(id: &str) -> String {
    id.chars()
        .map(|c| {
            if c.is_alphanumeric() || c == '-' || c == '_' {
                c
            } else {
                '-'
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn beamtalk_home_wins_and_empty_counts_as_unset() {
        let set =
            BeamtalkPaths::resolve(&Env::from_pairs([("BEAMTALK_HOME", "/bt"), ("HOME", "/h")]));
        assert_eq!(set.root().unwrap(), Path::new("/bt"));
        assert_eq!(set.home(), Some(Path::new("/h")));

        let empty =
            BeamtalkPaths::resolve(&Env::from_pairs([("BEAMTALK_HOME", ""), ("HOME", "/h")]));
        assert_eq!(empty.root().unwrap(), Path::new("/h/.beamtalk"));
    }

    #[test]
    fn home_prefers_home_then_userprofile() {
        let both =
            BeamtalkPaths::resolve(&Env::from_pairs([("HOME", "/h"), ("USERPROFILE", "/p")]));
        assert_eq!(both.home(), Some(Path::new("/h")));
        let profile =
            BeamtalkPaths::resolve(&Env::from_pairs([("HOME", ""), ("USERPROFILE", "/p")]));
        assert_eq!(profile.home(), Some(Path::new("/p")));
    }

    #[test]
    fn without_home_has_no_root() {
        let paths = BeamtalkPaths::without_home();
        assert!(paths.root().is_err());
        assert!(paths.workspaces_base_dir().is_err());
    }

    #[test]
    fn workspace_dir_is_under_the_workspaces_root_and_validated() {
        let paths = BeamtalkPaths::for_root("/r");
        assert_eq!(
            paths.workspace_dir("abc").unwrap(),
            Path::new("/r/workspaces/abc")
        );
        assert!(paths.workspace_dir("../x").is_err());
        assert!(paths.workspace_dir("").is_err());
    }

    #[test]
    fn session_dir_prefers_the_named_workspace_then_the_parent_pid() {
        let paths = BeamtalkPaths::for_root("/r");
        let named = Env::from_pairs([("BEAMTALK_WORKSPACE", "my test!")]);
        assert_eq!(
            paths.session_dir(&named, 7).unwrap(),
            Path::new("/r/sessions/my-test-")
        );
        let unnamed = Env::from_pairs([("BEAMTALK_WORKSPACE", "")]);
        assert_eq!(
            paths.session_dir(&unnamed, 7).unwrap(),
            Path::new("/r/sessions/shell-7")
        );
    }
}
