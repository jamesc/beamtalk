// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Move one file over another in one step. The `replace` command of
//! `beamtalk-exec` and the CLI's move of a built `.beam` (BT-7325) use it.
//!
//! **DDD Context:** Shared Infrastructure
//!
//! OTP's `file:rename/2` over an existing file takes three steps on Windows: it
//! moves the old file to `erl-<pid>-<n>.tmp` beside it, moves the new one in,
//! then deletes the first. A process killed in between leaves that file in the
//! user's `src/` (BT-6379), and a reader in between finds no file (BT-7325). [`std::fs::rename`] asks Windows to replace the
//! file, so there is no third file, whatever characters the names have.

use std::io;
use std::path::Path;

/// Move `from` over `to`, which may exist. Never copies: files on two volumes
/// are an error.
///
/// # Errors
///
/// The file cannot be moved.
pub fn replace(from: &Path, to: &Path) -> io::Result<()> {
    let result = std::fs::rename(from, to);
    #[cfg(windows)]
    if matches!(&result, Err(e) if e.kind() == io::ErrorKind::PermissionDenied) {
        return replace_read_only(from, to).unwrap_or(result);
    }
    result
}

/// Windows refuses to replace a read-only file, which POSIX and `file:rename/2`
/// both do. `None` when `to` is not read-only, so that was not the reason.
#[cfg(windows)]
fn replace_read_only(from: &Path, to: &Path) -> Option<io::Result<()>> {
    let read_only = std::fs::metadata(to).ok()?.permissions();
    if !read_only.readonly() {
        return None;
    }
    let mut writable = read_only.clone();
    #[allow(
        clippy::permissions_set_readonly_false,
        reason = "Windows only: it clears the read-only attribute and no more"
    )]
    writable.set_readonly(false);
    std::fs::set_permissions(to, writable).ok()?;
    let result = std::fs::rename(from, to);
    if result.is_err() {
        let _ = std::fs::set_permissions(to, read_only);
    }
    Some(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    fn names(dir: &Path) -> Vec<String> {
        let mut names: Vec<String> = fs::read_dir(dir)
            .expect("read_dir")
            .map(|e| e.expect("entry").file_name().into_string().expect("name"))
            .collect();
        names.sort();
        names
    }

    #[test]
    fn replaces_the_file_whatever_its_name_and_leaves_no_other() {
        for name in ["a.bt", "a b%PATH%&^!.bt", "caf\u{e9}\u{65e5}.bt"] {
            let dir = tempfile::tempdir().expect("tempdir");
            // As the runtime builds a path: forward slashes on Windows too.
            let root = dir.path().to_str().expect("path").replace('\\', "/");
            let (from, to) = (format!("{root}/new.tmp"), format!("{root}/{name}"));
            fs::write(&from, "new").expect("write");
            fs::write(&to, "old").expect("write");
            replace(Path::new(&from), Path::new(&to)).expect("replace");
            assert_eq!(fs::read_to_string(&to).expect("read"), "new");
            assert_eq!(names(dir.path()), [name]);
        }
    }

    #[test]
    fn replaces_a_read_only_file() {
        let dir = tempfile::tempdir().expect("tempdir");
        let (from, to) = (dir.path().join("new"), dir.path().join("old"));
        fs::write(&from, "new").expect("write");
        fs::write(&to, "old").expect("write");
        let mut permissions = fs::metadata(&to).expect("metadata").permissions();
        permissions.set_readonly(true);
        fs::set_permissions(&to, permissions).expect("set_permissions");
        replace(&from, &to).expect("replace");
        assert_eq!(fs::read_to_string(&to).expect("read"), "new");
        assert_eq!(names(dir.path()), ["old"]);
    }
}
