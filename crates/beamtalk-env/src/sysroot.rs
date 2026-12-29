// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk installation sysroot resolution from the running
//! executable path.
//!
//! Re-exported at the crate root.

use std::path::{Path, PathBuf};

/// Derives the installation sysroot from a (real or hypothetical) binary
/// path: `{sysroot}/bin/beamtalk` → `{sysroot}`.
///
/// Returns `None` when `exe` has no grandparent directory (e.g. a bare
/// filename, or a path with only one or two components) — callers decide
/// their own fallback behavior (a hard error, a warning with a default
/// prefix, or silently skipping the sysroot-relative lookup).
#[must_use]
pub fn sysroot_from_exe_path(exe: &Path) -> Option<PathBuf> {
    exe.parent()?.parent().map(Path::to_path_buf)
}

/// Convenience wrapper: derives the sysroot from the current process's own
/// executable path ([`std::env::current_exe`]).
///
/// Returns `None` if the executable path can't be read, or has no
/// grandparent directory (see [`sysroot_from_exe_path`]).
#[must_use]
pub fn current_sysroot() -> Option<PathBuf> {
    let exe = std::env::current_exe().ok()?;
    sysroot_from_exe_path(&exe)
}

/// The Beamtalk source tree that the binary at `exe` was built in
/// (`{tree}/target/debug/beamtalk`), if it is still in one.
#[must_use]
pub fn source_tree_from_exe_path(exe: &Path) -> Option<PathBuf> {
    let tree = sysroot_from_exe_path(exe)?.parent()?.to_path_buf();
    tree.join("runtime/rebar.config").is_file().then_some(tree)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sysroot_from_exe_path_returns_grandparent_of_binary() {
        let exe = PathBuf::from("/opt/beamtalk/bin/beamtalk");
        assert_eq!(
            sysroot_from_exe_path(&exe),
            Some(PathBuf::from("/opt/beamtalk"))
        );
    }

    #[test]
    fn a_source_tree_is_known_by_its_runtime() {
        let tmp = tempfile::TempDir::new().unwrap();
        let exe = tmp.path().join("target/debug/beamtalk");
        assert_eq!(source_tree_from_exe_path(&exe), None);
        std::fs::create_dir(tmp.path().join("runtime")).unwrap();
        std::fs::write(tmp.path().join("runtime/rebar.config"), "").unwrap();
        assert_eq!(source_tree_from_exe_path(&exe).as_deref(), Some(tmp.path()));
        // `just dist` puts a copy into the tree.
        let copy = tmp.path().join("dist/bin/beamtalk");
        assert_eq!(
            source_tree_from_exe_path(&copy).as_deref(),
            Some(tmp.path())
        );
    }

    #[test]
    fn sysroot_from_exe_path_none_for_bare_filename() {
        // A bare filename has no parent directories to walk up from.
        let exe = PathBuf::from("beamtalk");
        assert_eq!(sysroot_from_exe_path(&exe), None);
    }

    #[test]
    fn sysroot_from_exe_path_none_for_single_component_path() {
        // "/beamtalk" has a parent ("/") but that parent has no parent itself.
        let exe = PathBuf::from("/beamtalk");
        assert_eq!(sysroot_from_exe_path(&exe), None);
    }
}
