// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `--replace-from FROM --replace-to TO` mode: move one file over another in
//! one step.
//!
//! **DDD Context:** Runtime
//!
//! OTP's `file:rename/2` over an existing file takes three steps on Windows: it
//! moves the old file to `erl-<pid>-<n>.tmp` beside it, moves the new one in,
//! then deletes the first. A process killed in between leaves that file in the
//! user's `src/` (BT-6379). [`std::fs::rename`] asks Windows to replace the
//! file, so there is no third file, whatever characters the names have.
//!
//! The exit status is 0 on success. On failure it is 1, both files are as they
//! were, and stdout holds the name of the POSIX error, as `file:rename/2`
//! answers it.

use std::io::{self, Write};
use std::path::Path;

/// Move `from` over `to`, which may exist. Never copies: files on two volumes
/// are an error.
///
/// # Errors
///
/// The file cannot be moved.
pub(crate) fn replace(from: &Path, to: &Path) -> io::Result<()> {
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

/// The POSIX name of `error`, one of the few that a caller tells apart.
fn posix_name(error: &io::Error) -> &'static str {
    /// `ERROR_SHARING_VIOLATION` and `ERROR_LOCK_VIOLATION`: another program
    /// has the file open. OTP calls both `eacces`.
    const IN_USE: [i32; 2] = [32, 33];
    match error.kind() {
        io::ErrorKind::CrossesDevices => "exdev",
        io::ErrorKind::NotFound => "enoent",
        io::ErrorKind::PermissionDenied => "eacces",
        _ if cfg!(windows) && error.raw_os_error().is_some_and(|c| IN_USE.contains(&c)) => "eacces",
        _ => "eio",
    }
}

/// Run the mode, then exit.
pub(crate) fn run(from: &Path, to: &Path) -> ! {
    let code = match replace(from, to) {
        Ok(()) => 0,
        Err(error) => {
            let _ = io::stdout().write_all(posix_name(&error).as_bytes());
            1
        }
    };
    std::process::exit(code);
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

    #[test]
    fn a_failure_keeps_the_old_file_and_has_a_posix_name() {
        let dir = tempfile::tempdir().expect("tempdir");
        let to = dir.path().join("old");
        fs::write(&to, "old").expect("write");
        let error = replace(&dir.path().join("missing"), &to).expect_err("no source");
        assert_eq!(posix_name(&error), "enoent");
        assert_eq!(fs::read_to_string(&to).expect("read"), "old");
    }

    /// Another program holds the file open and does not share it for deletion.
    #[cfg(windows)]
    #[test]
    fn a_file_in_use_is_eacces_and_is_kept() {
        use std::os::windows::fs::OpenOptionsExt;
        let dir = tempfile::tempdir().expect("tempdir");
        let (from, to) = (dir.path().join("new"), dir.path().join("old"));
        fs::write(&from, "new").expect("write");
        fs::write(&to, "old").expect("write");
        // FILE_SHARE_READ
        let held = fs::OpenOptions::new().read(true).share_mode(1).open(&to);
        let error = replace(&from, &to).expect_err("in use");
        assert_eq!(posix_name(&error), "eacces");
        drop(held);
        assert_eq!(fs::read_to_string(&to).expect("read"), "old");
        assert_eq!(names(dir.path()), ["new", "old"]);
    }
}
