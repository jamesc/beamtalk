// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Filesystem operations that ride out Windows' transient sharing errors.
//!
//! On Windows a file or directory that another process has open — a
//! concurrent beamtalk reading the registry cache, `git` finishing up, an
//! antivirus or search indexer scanning files just written — cannot be
//! renamed (nor can a directory holding it) until that handle closes. The
//! operation fails at once with `ERROR_ACCESS_DENIED` or
//! `ERROR_SHARING_VIOLATION` instead of waiting. Those handles close within
//! moments, so the operations here retry for a bounded time before
//! reporting the error. On other platforms they act exactly once.
//!
//! **DDD Context:** CLI

use std::path::Path;
use std::time::{Duration, Instant};

/// How long [`rename_retrying`] keeps retrying a transient failure. Long
/// enough for an antivirus scan of a freshly cloned registry index; short
/// enough that a real permission problem (which Windows also reports as
/// `ERROR_ACCESS_DENIED`, indistinguishable from an open handle) is still
/// reported well inside a client's start-up timeout.
const RETRY_FOR: Duration = Duration::from_secs(10);

/// The pause between attempts.
const RETRY_EVERY: Duration = Duration::from_millis(25);

/// Whether `e` is a Windows error that clears once another process closes
/// its handle: `ERROR_ACCESS_DENIED` (5, also what a rename of a directory
/// with an open file inside reports), `ERROR_SHARING_VIOLATION` (32) or
/// `ERROR_DELETE_PENDING` (303). Always `false` elsewhere.
pub(crate) fn is_transient_windows_error(e: &std::io::Error) -> bool {
    cfg!(windows) && matches!(e.raw_os_error(), Some(5 | 32 | 303))
}

/// [`std::fs::rename`], retried for up to [`RETRY_FOR`] while it fails with
/// a [transient Windows error](is_transient_windows_error).
///
/// # Errors
///
/// The last rename error: a non-transient one at once, a transient one once
/// [`RETRY_FOR`] has passed.
pub(crate) fn rename_retrying(from: &Path, to: &Path) -> std::io::Result<()> {
    retry_transient(RETRY_FOR, || std::fs::rename(from, to))
}

/// [`beamtalk_process::replace::replace`], retried like [`rename_retrying`]:
/// for a file that others may read, or that may be read-only.
///
/// # Errors
///
/// The last error, as for [`rename_retrying`].
pub(crate) fn replace_retrying(from: &Path, to: &Path) -> std::io::Result<()> {
    retry_transient(RETRY_FOR, || beamtalk_process::replace::replace(from, to))
}

/// [`std::fs::remove_dir_all`], retried like [`rename_retrying`]. A retry
/// carries on from what the last attempt already removed.
///
/// # Errors
///
/// The last removal error, as for [`rename_retrying`] (a missing directory
/// is `NotFound`, at once).
pub(crate) fn remove_dir_all_retrying(dir: &Path) -> std::io::Result<()> {
    retry_transient(RETRY_FOR, || std::fs::remove_dir_all(dir))
}

/// Run `op` until it succeeds, fails with a non-transient error, or `budget`
/// has passed: the one retry loop for [transient Windows
/// errors](is_transient_windows_error).
///
/// # Errors
///
/// `op`'s last error.
pub(crate) fn retry_transient<T>(
    budget: Duration,
    mut op: impl FnMut() -> std::io::Result<T>,
) -> std::io::Result<T> {
    let deadline = Instant::now() + budget;
    loop {
        match op() {
            Err(e) if is_transient_windows_error(&e) && Instant::now() < deadline => {
                tracing::debug!(error = %e, "transient filesystem error, retrying");
                // sleep: the other process's handle closes within moments
                std::thread::sleep(RETRY_EVERY);
            }
            result => return result,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_non_transient_error_is_not_retried() {
        let mut calls = 0;
        let result: std::io::Result<()> = retry_transient(RETRY_FOR, || {
            calls += 1;
            Err(std::io::Error::from(std::io::ErrorKind::NotFound))
        });
        assert!(result.is_err());
        assert_eq!(calls, 1);
    }

    #[test]
    fn a_transient_error_is_retried_on_windows_only() {
        let mut calls = 0;
        let result = retry_transient(RETRY_FOR, || {
            calls += 1;
            if calls < 3 {
                Err(std::io::Error::from_raw_os_error(32))
            } else {
                Ok(calls)
            }
        });
        if cfg!(windows) {
            assert_eq!(result.unwrap(), 3);
        } else {
            assert!(result.is_err());
            assert_eq!(calls, 1);
        }
    }

    #[test]
    fn a_transient_error_is_returned_once_the_budget_is_spent() {
        let result: std::io::Result<()> =
            retry_transient(Duration::ZERO, || Err(std::io::Error::from_raw_os_error(5)));
        assert_eq!(result.unwrap_err().raw_os_error(), Some(5));
    }
}
