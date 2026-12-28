// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which version a built IDE is, and what a person should know when it differs
//! from the Beamtalk it is used with. For `beamtalk ide` and the desktop app.
//!
//! **DDD Context:** Desktop Shell

use std::path::{Path, PathBuf};

/// The file in which the IDE built in `root` says what it is:
/// `<erts version> <version>`.
#[must_use]
pub fn version_file(root: &Path) -> PathBuf {
    root.join("releases").join("start_erl.data")
}

/// The version the IDE in `root` was built as; `None` if it doesn't say.
#[must_use]
pub fn embedded_version(root: &Path) -> Option<String> {
    let content = std::fs::read_to_string(version_file(root)).ok()?;
    content.split_whitespace().nth(1).map(str::to_string)
}

/// Whether an IDE of `ide_version` can be a local build of the same sources as
/// a Beamtalk of `version`. A local build of the IDE carries the bare version
/// (`0.12.0`), where Beamtalk adds the commit (`0.12.0-dev+abc1234`).
#[must_use]
pub fn same_build(ide_version: &str, version: &str) -> bool {
    ide_version == version
        || version
            .split_once("-dev")
            .is_some_and(|(base, _)| base == ide_version)
}

/// What to tell about the desktop app's IDE, started by `launcher`, in a
/// workspace that runs Beamtalk `runtime`; `None` if they fit.
#[must_use]
pub fn mismatch_note(launcher: &Path, runtime: &str, workspace_id: &str) -> Option<String> {
    let ide = launcher
        .parent()
        .and_then(Path::parent)
        .and_then(embedded_version);
    if ide.as_deref().is_some_and(|ide| same_build(ide, runtime)) {
        return None;
    }
    let ide = ide.unwrap_or_else(|| "of an unknown version".to_string());
    Some(format!(
        "Runs Beamtalk {runtime}, this app's IDE is {ide}: some things may not work. If so, \
         detach and use {}.",
        own_ide(workspace_id)
    ))
}

/// The way around an IDE that doesn't fit: this command takes the IDE of the
/// installed Beamtalk.
/// Only for a workspace this app is not attached to, as `beamtalk ide` opens an
/// IDE that runs already.
#[must_use]
pub fn own_ide(workspace_id: &str) -> String {
    format!("`beamtalk ide --workspace {workspace_id}`")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_local_build_carries_the_bare_version() {
        assert!(same_build("0.12.0", "0.12.0"));
        assert!(same_build("0.12.0", "0.12.0-dev+abc1234"));
        assert!(!same_build("0.11.0", "0.12.0-dev+abc1234"));
        assert!(!same_build("0.12.0", "0.12.0-nightly+abc1234"));
    }

    #[test]
    fn a_workspace_of_another_version_gets_a_note() {
        let root = tempfile::TempDir::new().unwrap();
        let launcher = root.path().join(crate::spawn::LAUNCHER_IN_RELEASE);
        let note = |runtime| mismatch_note(&launcher, runtime, "w1");
        assert!(note("0.12.0").unwrap().contains("unknown version"));

        std::fs::create_dir_all(root.path().join("releases")).unwrap();
        std::fs::write(version_file(root.path()), "15.2 0.12.0").unwrap();
        assert_eq!(note("0.12.0"), None);
        assert_eq!(note("0.12.0-dev+abc1234"), None);
        let other = note("0.11.0").unwrap();
        assert!(other.contains("0.11.0") && other.contains("0.12.0"));
        assert!(other.contains("`beamtalk ide --workspace w1`"));
    }
}
