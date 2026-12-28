// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! How the `replace` command reports a failure of
//! [`beamtalk_process::replace::replace`].
//!
//! **DDD Context:** Runtime

use std::io;

/// The POSIX name of `error`, one of the few that a caller tells apart.
pub(crate) fn posix_name(error: &io::Error) -> &'static str {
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

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_process::replace::replace;
    use std::fs;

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
        assert!(from.exists());
    }
}
