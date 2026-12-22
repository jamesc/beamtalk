// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `--read-link PATH` mode: write the target stored in a symbolic link.
//!
//! **DDD Context:** Runtime
//!
//! OTP cannot read a link on Windows: `file:read_link/1` opens what the link
//! points at and answers that file's final path, so a broken link is `enoent`
//! and a relative target is never seen (BT-6821). `File readLink:` runs this
//! mode there instead.
//!
//! On success the target's bytes are on stdout, with no newline added, and the
//! exit status is 0. They are the platform's own encoding of the name: raw
//! bytes on Unix, UTF-8 on Windows (WTF-8 for an unpaired surrogate). On
//! failure stdout is empty and the exit status is 1.

use std::io::{self, Write};
use std::path::Path;

/// Write the target stored in the link `path` to `output`.
///
/// # Errors
///
/// `path` is missing, is not a link or cannot be read, or writing fails.
pub(crate) fn write_target(path: &Path, mut output: impl Write) -> io::Result<()> {
    let target = std::fs::read_link(path)?;
    output.write_all(target.as_os_str().as_encoded_bytes())?;
    output.flush()
}

/// Run `--read-link` mode on the process's stdout, then exit.
pub(crate) fn run(path: &Path) -> ! {
    let code = match write_target(path, io::stdout().lock()) {
        Ok(()) => 0,
        Err(_) => 1,
    };
    std::process::exit(code);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    fn symlink(target: &str, link: &Path) -> bool {
        std::os::unix::fs::symlink(target, link).expect("symlink");
        true
    }

    /// Windows needs a privilege to create links; CI's runners have it.
    #[cfg(windows)]
    fn symlink(target: &str, link: &Path) -> bool {
        std::os::windows::fs::symlink_file(target, link).is_ok()
    }

    #[test]
    fn answers_the_stored_target_of_a_live_and_a_broken_link() {
        let dir = tempfile::tempdir().expect("tempdir");
        std::fs::write(dir.path().join("file.txt"), "data").expect("write");
        for target in ["file.txt", "no_such_target", "caf\u{e9}\u{65e5}"] {
            let link = dir.path().join(format!("to_{target}"));
            if !symlink(target, &link) {
                return;
            }
            let mut out = Vec::new();
            write_target(&link, &mut out).expect("read link");
            assert_eq!(out, target.as_bytes());
        }
    }

    #[test]
    fn a_plain_file_and_a_missing_path_are_errors() {
        let dir = tempfile::tempdir().expect("tempdir");
        let file = dir.path().join("file.txt");
        std::fs::write(&file, "data").expect("write");
        for path in [file, dir.path().join("missing")] {
            let mut out = Vec::new();
            write_target(&path, &mut out).expect_err("not a link");
            assert!(out.is_empty());
        }
    }
}
