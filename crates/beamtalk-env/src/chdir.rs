// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `-C <dir>` option shared by `beamtalk` and `beamtalk-mcp` (ADR 0165).
//!
//! Like `git -C`: run as if started in `<dir>`. The tool changes directory
//! itself, before anything reads the current directory, so a remote command
//! keeps one fixed shape (`beamtalk -C 'dir' repl`) instead of `cd dir && …`.
//! A leading `~` or `~/` is expanded here because a remote shell does not
//! expand it inside quotes. `~user` is not supported and is rejected.

use std::path::{Path, PathBuf};

use crate::home::home_dir;

/// Why `-C <dir>` could not be applied. `Display` names the directory.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum ChdirError {
    /// The argument was empty.
    #[error("-C: directory is empty")]
    Empty,
    /// `~user` form: only the current user's `~` and `~/` are expanded.
    #[error("-C: cannot expand '{0}': only '~' and '~/…' are supported, not '~user'")]
    UnsupportedTildeUser(String),
    /// `~` was given but no home directory can be resolved.
    #[error("-C: cannot expand '{0}': the home directory is unknown")]
    NoHome(String),
    /// The directory does not exist, is not a directory, or is not accessible.
    #[error("-C: cannot change directory to '{dir}': {reason}")]
    Unreadable {
        /// The directory, after `~` expansion.
        dir: String,
        /// The operating system's reason.
        reason: String,
    },
}

/// Expand a leading `~` or `~/` against `home`. Anything else is returned
/// unchanged. `~user` (and `~x/…`) is an error.
///
/// # Errors
///
/// [`ChdirError::Empty`], [`ChdirError::UnsupportedTildeUser`], or
/// [`ChdirError::NoHome`] when `~` needs a home directory and there is none.
pub fn expand_tilde(raw: &str, home: Option<&Path>) -> Result<PathBuf, ChdirError> {
    if raw.is_empty() {
        return Err(ChdirError::Empty);
    }
    let rest = if raw == "~" {
        ""
    } else if let Some(rest) = raw
        .strip_prefix("~/")
        .or_else(|| raw.strip_prefix("~\\").filter(|_| cfg!(windows)))
    {
        rest
    } else if raw.starts_with('~') {
        return Err(ChdirError::UnsupportedTildeUser(raw.to_string()));
    } else {
        return Ok(PathBuf::from(raw));
    };
    let home = home.ok_or_else(|| ChdirError::NoHome(raw.to_string()))?;
    Ok(if rest.is_empty() {
        home.to_path_buf()
    } else {
        home.join(rest)
    })
}

/// Change the process's working directory to `raw` (after `~` expansion),
/// returning the directory entered. Call before anything reads the cwd.
///
/// # Errors
///
/// Any [`expand_tilde`] error, or [`ChdirError::Unreadable`] when the
/// directory is missing, not a directory, or not accessible.
pub fn change_dir(raw: &str) -> Result<PathBuf, ChdirError> {
    let dir = expand_tilde(raw, home_dir().as_deref())?;
    std::env::set_current_dir(&dir).map_err(|e| ChdirError::Unreadable {
        dir: dir.display().to_string(),
        reason: e.to_string(),
    })?;
    Ok(dir)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plain_path_is_unchanged() {
        assert_eq!(expand_tilde("src/app", None), Ok(PathBuf::from("src/app")));
    }

    #[test]
    fn tilde_and_tilde_slash_expand_to_home() {
        let home = Path::new("/h/u");
        assert_eq!(expand_tilde("~", Some(home)), Ok(PathBuf::from("/h/u")));
        assert_eq!(expand_tilde("~/", Some(home)), Ok(PathBuf::from("/h/u")));
        assert_eq!(
            expand_tilde("~/proj/x", Some(home)),
            Ok(PathBuf::from("/h/u/proj/x"))
        );
    }

    #[test]
    fn tilde_user_is_rejected() {
        let home = Path::new("/h/u");
        assert_eq!(
            expand_tilde("~bob/x", Some(home)),
            Err(ChdirError::UnsupportedTildeUser("~bob/x".into()))
        );
    }

    #[test]
    fn tilde_without_home_and_empty_are_errors() {
        assert_eq!(
            expand_tilde("~/x", None),
            Err(ChdirError::NoHome("~/x".into()))
        );
        assert_eq!(expand_tilde("", None), Err(ChdirError::Empty));
    }

    #[test]
    fn a_tilde_inside_a_path_is_literal() {
        assert_eq!(expand_tilde("a/~", None), Ok(PathBuf::from("a/~")));
    }
}
