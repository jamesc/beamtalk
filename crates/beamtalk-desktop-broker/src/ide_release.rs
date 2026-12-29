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

/// The version of the IDE that `launcher` starts; `None` if it doesn't say.
#[must_use]
pub fn launcher_version(launcher: &Path) -> Option<String> {
    embedded_version(launcher.parent()?.parent()?)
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
    fn a_launcher_belongs_to_an_ide_of_a_version() {
        let root = tempfile::TempDir::new().unwrap();
        let launcher = root.path().join(crate::spawn::LAUNCHER_IN_RELEASE);
        assert_eq!(launcher_version(&launcher), None);
        std::fs::create_dir_all(root.path().join("releases")).unwrap();
        std::fs::write(version_file(root.path()), "15.2 0.12.0").unwrap();
        assert_eq!(launcher_version(&launcher).as_deref(), Some("0.12.0"));
    }
}
