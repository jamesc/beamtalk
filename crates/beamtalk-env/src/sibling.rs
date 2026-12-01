// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Locating a sibling binary of the same install: the one in the running
//! executable's own directory.
//!
//! Re-exported at the crate root.
//!
//! A bundle's tools run each other from their own `bin/` directory, never
//! whatever `beamtalk` comes first on `PATH`: another install (or a planted
//! binary) earlier on `PATH` would otherwise be what runs (BT-5411).

use std::path::{Path, PathBuf};

/// The file name of the binary `name` on this platform: `name` plus the
/// platform's executable suffix (`.exe` on Windows).
#[must_use]
pub fn binary_file_name(name: &str) -> String {
    format!("{name}{}", std::env::consts::EXE_SUFFIX)
}

/// The binary `name` ([`binary_file_name`]) in `bin_dir`, if it is a file.
#[must_use]
pub fn binary_in(bin_dir: &Path, name: &str) -> Option<PathBuf> {
    let candidate = bin_dir.join(binary_file_name(name));
    candidate.is_file().then_some(candidate)
}

/// The binary `name` next to the current process's own executable
/// ([`std::env::current_exe`]), if there is one.
#[must_use]
pub fn sibling_binary(name: &str) -> Option<PathBuf> {
    let exe = std::env::current_exe().ok()?;
    binary_in(exe.parent()?, name)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary_in_finds_a_file_with_the_platform_suffix() {
        let dir = tempfile::tempdir().expect("tempdir");
        let file = dir.path().join(binary_file_name("beamtalk"));
        std::fs::write(&file, b"").expect("write");
        assert_eq!(binary_in(dir.path(), "beamtalk"), Some(file));
    }

    #[test]
    fn binary_in_is_none_when_absent_or_a_directory() {
        let dir = tempfile::tempdir().expect("tempdir");
        assert_eq!(binary_in(dir.path(), "beamtalk"), None);
        std::fs::create_dir(dir.path().join(binary_file_name("beamtalk"))).expect("mkdir");
        assert_eq!(binary_in(dir.path(), "beamtalk"), None);
    }
}
