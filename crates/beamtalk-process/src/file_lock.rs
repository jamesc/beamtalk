// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! An exclusive advisory lock on a file, shared by the `beamtalk` commands and
//! the desktop app: whoever writes a place that another beamtalk process may
//! write at the same time holds one meanwhile. The kernel frees it if the
//! process dies.

use std::error::Error;
use std::fmt;
use std::fs::File;
use std::io;
use std::path::{Path, PathBuf};
use std::time::Duration;

use beamtalk_env::Env;
use fs2::FileExt;

use crate::fs_retry::retry_transient;

/// Environment variable that turns every beamtalk file lock off (BT-5133,
/// BT-5186), for filesystems without advisory-lock support (some NFS/FUSE
/// mounts). With it set, concurrent beamtalk processes are not serialised.
pub const NO_BUILD_LOCK_ENV: &str = "BEAMTALK_NO_BUILD_LOCK";

/// How long [`open_and_lock`] retries an open of the lock file that fails
/// only while `clean --all` deletes it (Windows): a sharing violation (its
/// unshared handle is open), access denied or `ERROR_DELETE_PENDING` (the
/// file is delete-pending).
const LOCK_OPEN_RETRY_FOR: Duration = Duration::from_secs(5);

/// Whether this process runs without beamtalk's file locks
/// ([`NO_BUILD_LOCK_ENV`]). What only a lock keeps consistent must not be used
/// then.
#[must_use]
pub fn locking_disabled(env: &Env) -> bool {
    env.var_os(NO_BUILD_LOCK_ENV)
        .is_some_and(|v| !v.is_empty() && v != "0")
}

/// An open file this process holds an exclusive lock on, unlocked when dropped.
///
/// Closing the file is not enough on Unix: the lock belongs to the open file,
/// which a process being started by another thread also has open between its
/// `fork` and its `exec`. The lock would stay held until then (BT-7013).
#[derive(Debug)]
#[must_use = "the lock is released as soon as this is dropped"]
pub struct LockedFile(File);

impl LockedFile {
    /// The open file that holds the lock.
    #[must_use]
    pub fn file(&self) -> &File {
        &self.0
    }
}

impl Drop for LockedFile {
    fn drop(&mut self) {
        if let Err(e) = FileExt::unlock(&self.0) {
            tracing::debug!(error = %e, "could not unlock a lock file; closing it instead");
        }
    }
}

/// What [`open_and_lock`] could not do.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LockStep {
    CreateDirectory,
    Open,
    /// The filesystem may have no such locks.
    Take,
    Wait,
}

/// Why there is no lock. Its text leaves the cause to [`Error::source`].
#[derive(Debug)]
pub struct LockError {
    pub step: LockStep,
    /// What the lock is for, in messages (`"build"`).
    pub what: String,
    /// The lock file, or the directory that could not be created.
    pub path: PathBuf,
    pub cause: io::Error,
}

impl fmt::Display for LockError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (what, path) = (&self.what, self.path.display());
        match self.step {
            LockStep::CreateDirectory => {
                write!(f, "Failed to create {what} lock directory '{path}'")
            }
            LockStep::Open => write!(f, "Failed to open {what} lock file '{path}'"),
            LockStep::Take => write!(
                f,
                "Failed to take the {what} lock '{path}': {}\n\
                 The filesystem may not support advisory file locks.\n\
                 Set {NO_BUILD_LOCK_ENV}=1 to run without beamtalk's file locks \
                 (concurrent beamtalk processes are then not serialised).",
                self.cause
            ),
            LockStep::Wait => write!(f, "Failed to acquire {what} lock '{path}'"),
        }
    }
}

impl Error for LockError {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        // `Take` names it in its text.
        (self.step != LockStep::Take).then_some(&self.cause)
    }
}

/// Whether a `try_lock_exclusive` failure means another holder has the lock
/// (as opposed to the filesystem not supporting locks, or an I/O error).
fn is_contention(e: &io::Error) -> bool {
    let contended = fs2::lock_contended_error();
    e.kind() == io::ErrorKind::WouldBlock
        || (e.raw_os_error().is_some() && e.raw_os_error() == contended.raw_os_error())
}

/// Open `lock_path` (creating it) and take an exclusive lock: try without
/// blocking first so the uncontended case costs one syscall, then announce and
/// block. `announce` runs once, only when the lock is contended. `what` names
/// the lock in messages.
///
/// # Errors
///
/// If the file or its directory can't be created, or not be locked.
pub fn open_and_lock(
    lock_path: &Path,
    what: &str,
    announce: impl FnOnce(),
) -> Result<LockedFile, LockError> {
    const MAX_REPLACED: u32 = 16;
    let failed = |step, path: &Path, cause| LockError {
        step,
        what: what.to_string(),
        path: path.to_path_buf(),
        cause,
    };
    let mut announce = Some(announce);
    let mut directory_vanished = 0;
    let mut replaced = 0;
    loop {
        // `clean --all` may have removed `_build/` itself since the last pass.
        if let Some(parent) = lock_path.parent() {
            std::fs::create_dir_all(parent)
                .map_err(|e| failed(LockStep::CreateDirectory, parent, e))?;
        }
        // Windows: `clean --all` holds the lock file open unshared for the
        // moment it takes to delete it (`remove_unopened_lock_file`), and the
        // file is then delete-pending until every last handle (even an
        // access-0 one, such as `canonicalize`'s) closes. Bounded, so a real
        // permission problem is still reported, after ~5 s.
        let open = || {
            std::fs::OpenOptions::new()
                .create(true)
                .write(true)
                .truncate(false)
                .open(lock_path)
        };
        let file = match retry_transient(LOCK_OPEN_RETRY_FOR, open) {
            Ok(file) => file,
            // `clean --all` removed the (empty) directory between the
            // `create_dir_all` above and this open: recreate it and retry.
            Err(e) if e.kind() == io::ErrorKind::NotFound && directory_vanished < 8 => {
                directory_vanished += 1;
                continue;
            }
            Err(e) => return Err(failed(LockStep::Open, lock_path, e)),
        };
        if let Err(e) = file.try_lock_exclusive() {
            // Only `WouldBlock` is contention. Anything else (e.g. an NFS mount
            // without lock support) would never clear by waiting, so report it
            // as what it is rather than printing "waiting…" and then failing.
            if !is_contention(&e) {
                return Err(failed(LockStep::Take, lock_path, e));
            }
            tracing::debug!(error = %e, "{what} lock contended, waiting: {}", lock_path.display());
            if let Some(announce) = announce.take() {
                announce();
            }
            file.lock_exclusive()
                .map_err(|e| failed(LockStep::Wait, lock_path, e))?;
        }
        // `clean --all` unlinks the lock file while it holds the lock (Unix
        // only). A waiter that was blocked on the old inode now holds a lock
        // nobody else will ever contend, so it must retry on the file the path
        // names now. (On Windows `clean --all` deletes the lock file only when
        // no other handle has it open, so the path cannot change under a
        // holder there.)
        // Bounded: on a filesystem whose path and descriptor stats never
        // agree (some FUSE/overlay mounts), the check cannot succeed, and the
        // lock we hold is then the best there is.
        let file = LockedFile(file);
        replaced += 1;
        if still_names_locked_file(lock_path, &file) {
            return Ok(file);
        }
        if replaced > MAX_REPLACED {
            tracing::warn!(
                "{what} lock '{}' kept changing under us; proceeding with a lock that \
                 may not exclude other beamtalk processes",
                lock_path.display()
            );
            return Ok(file);
        }
    }
}

/// Whether `path` still names the file `locked` was opened from.
#[cfg(unix)]
#[must_use]
pub fn still_names_locked_file(path: &Path, locked: &LockedFile) -> bool {
    use std::os::unix::fs::MetadataExt as _;
    match (std::fs::metadata(path), locked.0.metadata()) {
        (Ok(on_disk), Ok(held)) => on_disk.dev() == held.dev() && on_disk.ino() == held.ino(),
        _ => false,
    }
}

/// Whether `path` still names the file `locked` was opened from.
#[cfg(not(unix))]
#[must_use]
pub fn still_names_locked_file(_path: &Path, _locked: &LockedFile) -> bool {
    true
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contention_is_would_block_only() {
        assert!(is_contention(&fs2::lock_contended_error()));
        for other in [io::ErrorKind::Unsupported, io::ErrorKind::PermissionDenied] {
            assert!(!is_contention(&io::Error::from(other)));
        }
    }
}
