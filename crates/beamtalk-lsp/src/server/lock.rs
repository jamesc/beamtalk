// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Poison-tolerant locking for the LSP server (BT-5078).
//!
//! A handler that panics while holding one of the server's mutexes poisons
//! it. With a plain `.lock().unwrap()` every later request would then
//! panic too, so one compiler bug reachable from a half-typed buffer would
//! take the whole server down. The state behind these locks is plain data
//! (maps, caches, the analysis service) that is re-derived from the editor's
//! buffers, so recovering the guard and carrying on is correct; the panic
//! itself is reported to the offending request by [`super::guard`].

use std::sync::{Arc, Mutex, MutexGuard, PoisonError, RwLock, RwLockReadGuard, RwLockWriteGuard};

use beamtalk_language_service::SimpleLanguageService;

/// `Mutex::lock` that recovers the guard from a poisoned lock.
pub(in crate::server) trait LockRecover<T> {
    fn lock_recover(&self) -> MutexGuard<'_, T>;
}

impl<T> LockRecover<T> for Mutex<T> {
    fn lock_recover(&self) -> MutexGuard<'_, T> {
        self.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// `RwLock` read/write that recover the guard from a poisoned lock (BT-6042).
///
/// The analysis service sits behind a `RwLock` so read-only queries run
/// concurrently. `std::sync::RwLock` is poisoned only when a *write* guard
/// unwinds; a panic under a read guard leaves it healthy, so a panicking
/// query cannot take later queries down. Recovery is correct for the same
/// reason as [`LockRecover`]: the state is re-derived from editor buffers.
pub(in crate::server) trait RwLockRecover<T> {
    fn read_recover(&self) -> RwLockReadGuard<'_, T>;
    fn write_recover(&self) -> RwLockWriteGuard<'_, T>;
}

impl<T> RwLockRecover<T> for RwLock<T> {
    fn read_recover(&self) -> RwLockReadGuard<'_, T> {
        self.read().unwrap_or_else(PoisonError::into_inner)
    }

    fn write_recover(&self) -> RwLockWriteGuard<'_, T> {
        self.write().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Runs `f` against the analysis service on the blocking pool, under a *read*
/// lock taken on that thread (BT-6042).
///
/// Full analyses are CPU-bound; running them on a tokio worker would stall
/// every other task scheduled there, and holding the lock across an `.await`
/// would block writers. Here the guard lives and dies inside the blocking
/// closure, so no service lock is ever held across an `.await`.
///
/// A panic in `f` is re-raised on the awaiting task (not swallowed into an
/// empty answer), so [`super::guard`] still turns it into an internal error
/// for this request only.
pub(in crate::server) async fn read_service<R: Send + 'static>(
    service: &Arc<RwLock<SimpleLanguageService>>,
    f: impl FnOnce(&SimpleLanguageService) -> R + Send + 'static,
) -> R {
    let service = Arc::clone(service);
    let joined = tokio::task::spawn_blocking(move || f(&service.read_recover())).await;
    match joined {
        Ok(value) => value,
        Err(err) if err.is_panic() => std::panic::resume_unwind(err.into_panic()),
        Err(err) => panic!("analysis task was cancelled: {err}"),
    }
}
