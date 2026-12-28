// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Orphan reaping (ADR 0097 Broker §4 / Implementation §6g).
//!
//! If the broker dies uncleanly (`SIGKILL`, logout, crash), the fronts it
//! spawned are orphaned — cookie-bearing BEAM processes with nothing left to
//! detach them. The spike (`docs/research/desktop-shell-spike.md`, criterion
//! (g)) prototyped and validated **PID-file sweep** over process-group kill
//! or a parent-death watch (`PR_SET_PDEATHSIG`): the only one of the three
//! portable to Windows, which the ADR's packaging phase targets alongside
//! macOS/Linux.
//!
//! The spike also flagged a real gap in that mechanism, to harden here: a
//! naive PID-file sweep kills whatever process currently holds the recorded
//! PID with no check that it's still the *same* process — if the orphan
//! already died and the OS recycled its PID before the next sweep, sweeping
//! kills an unrelated process. This module closes that gap by recording each
//! front's process start time at spawn time (the same technique
//! `beamtalk-cli`'s `NodeInfo.start_time` already uses for its own PID-reuse
//! detection) and refusing to signal a PID whose *current* start time
//! doesn't match what was recorded. `proc_start_time` (from
//! `beamtalk_workspace::pid_liveness`) reads a real value on Linux
//! (`/proc`), macOS (`proc_pidinfo`) and Windows (`GetProcessTimes`).
//!
//! A record with **no** start time (`start_time: None`: an old record, or a
//! platform where `proc_start_time` has no arm) is never signalled
//! (BT-5194): with nothing to compare, the live process at that PID cannot
//! be told apart from an unrelated one that was handed the recycled PID, so
//! [`classify_record`] maps it to [`Disposition::SkipUnverifiable`] and the
//! sweep leaves both the process and the record alone (the record is cleared
//! by a later sweep once nothing runs at that PID). A real orphan therefore
//! outlives a broker crash until the user stops it, but stays recorded; that
//! is the deliberate price of never killing an unrelated process.
//!
//! **A narrower race: `sweep` calls `is_process_alive` and
//! `proc_start_time` as two separate syscalls** — if the process exits in
//! that exact window, `proc_start_time` returns `None` even though a
//! `start_time` *was* recorded for it (`record.start_time: Some(_)`).
//! Treating that as "unknown, trust liveness" would classify it as
//! [`Disposition::Reap`], and if a third, unrelated process grabs the
//! recycled PID before `terminate_process` runs, it gets killed. Telling
//! "genuinely can't read start time" apart from "raced a process exit" needs
//! no platform `cfg`: a record only ever has `start_time: Some(_)` if *this*
//! platform's own `proc_start_time` produced a real value when the record
//! was saved, so a `Some(_)`-recorded, `None`-observed pairing can only mean
//! the observation itself failed this one time — it is never a
//! platform-incapability signal, which is `start_time: None` instead (see
//! [`start_time_matches`]'s doc comment for the exact contract).
//! `classify_record` maps that specific pairing to
//! [`Disposition::SkipPidReused`] rather than [`Disposition::Reap`].
//!
//! **Trade-off, deliberate and worth stating plainly:** [`sweep`] clears a record's on-disk file
//! for `SkipPidReused` too — so this fix's
//! failure mode is "silently stop tracking a front this sweep couldn't
//! prove was safe to kill," not just "skip killing it this one time." A
//! `None` observation isn't always the exit-race above; it can also come
//! from something more persistent — a permissions restriction, a sandboxed/
//! namespaced process this broker can no longer introspect, or a record
//! whose `Some(_)` start time was captured on a different machine sharing
//! this `state_dir` over a network filesystem. In every one of those cases
//! this still fails *safe* (no wrong-process kill), but a front that
//! genuinely was the intended orphan escapes reaping for good, since
//! [`sweep`] only runs once at broker startup with no later retry of a
//! cleared record. That is judged the correct trade for this module's stated
//! goal (never kill an unrelated process, even at the cost of occasionally
//! leaving a real orphan for the user to notice and clean up by hand) — but
//! it does depend on an invariant this file cannot enforce at compile time:
//! every `proc_start_time` platform arm must be "all-or-nothing" for a
//! given PID — either it reliably produces a real value for a process this
//! broker can see, or it never does (`None` unconditionally). A future arm
//! that succeeds for *some* still-alive, still-visible processes but not
//! others would quietly widen this gap without any test here catching it.
//!
//! **What "the recorded PID" means on Windows:** the caller
//! persists `Child::id()` after `spawn_front`, which per [`crate::winjob`]'s
//! doc comment is `cmd.exe`'s PID, not `erl.exe`'s (`.bat` launches can only
//! run via a console-subsystem wrapper). A `Reap` here terminates that
//! `cmd.exe` — usually enough on its own, since Windows tears down a process
//! whose parent has already exited, though not synchronously or
//! unconditionally the way [`crate::winjob::JobHandle`]'s kill-on-close
//! guarantees the whole tree dies. This module's PID-reuse hardening is
//! still real and worth having (it stops a *different*, unrelated process
//! from being killed), but a stale record reaching this sweep at all should
//! be rare in the crash scenario it exists for: `JobHandle`'s kill-on-close
//! already tears down the entire `cmd.exe`/`erl.exe` tree the moment a live
//! broker dies, before any future broker's sweep would ever run. This
//! module is the fallback net for what that misses (e.g. a broker that dies
//! between `spawn()` and the job assignment) — see `crate::winjob`'s doc
//! comment.
//!
//! **DDD Context:** Desktop Shell

use std::io::ErrorKind;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, MutexGuard, OnceLock, PoisonError};
use std::time::Duration;

use serde::{Deserialize, Serialize};

pub use beamtalk_workspace::pid_liveness::proc_start_time;
use beamtalk_workspace::pid_liveness::{is_process_alive, kill_process};
use beamtalk_workspace::pid_liveness::{start_time_matches, still_same_process, wait_until_ended};

use crate::error::Result;

/// Serializes every read-modify-write or delete of a [`FrontRecord`] file
/// ([`save_record`], [`update_record_node_name`], [`remove_record`]) so two
/// of those operations racing the same `(workspace_id, port)` key can never
/// interleave. Without this, `update_record_node_name`'s
/// read-check-write had a window in which a concurrent `remove_record` (a
/// racing `detach`/`quit`/failed-attach cleanup, per `kill_and_untrack`)
/// could delete the file between the read and the write — the write would
/// then silently *recreate* it, resurrecting a record for a front this
/// broker already killed. See `update_record_node_name`'s doc comment for
/// the full race description this closes.
///
/// One process-wide lock, not a per-key table: every operation it guards is
/// a single fast file read/write, and record mutations across *different*
/// keys are rare enough (one attach/detach at a time is the common case)
/// that briefly serializing unrelated keys is a better trade than a per-key
/// lock table's unbounded growth over a long-lived broker process's
/// lifetime. Cross-process contention (e.g. this broker racing a *second*
/// broker instance) is out of scope — ADR 0097 assumes one broker per user
/// session — so a plain in-process [`Mutex`], not a cross-process file lock,
/// is sufficient to close the specific same-process race this exists for.
fn record_ops_lock() -> &'static Mutex<()> {
    static LOCK: OnceLock<Mutex<()>> = OnceLock::new();
    LOCK.get_or_init(|| Mutex::new(()))
}

/// Lock [`record_ops_lock`], recovering from a poisoned mutex rather than
/// propagating the panic to every future record operation for the rest of
/// the process's life — matches `desktop/src-tauri/src/commands.rs`'s own
/// `locked()` helper's reasoning for `state.attach`/`state.children`: a
/// panic mid-mutation doesn't guarantee the record file itself was left
/// inconsistent, and this is the one lock standing between a stuck broker
/// and every future attach/detach silently failing to update its bookkeeping.
fn locked_record_ops() -> MutexGuard<'static, ()> {
    record_ops_lock()
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
}

/// Bookkeeping for one spawned front, persisted so a future broker process
/// (after a crash) can find and reap it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FrontRecord {
    pub workspace_id: String,
    pub port: u16,
    pub pid: u32,
    pub node_name: String,
    /// Process start time at record time (Linux: `/proc/{pid}/stat` field 22
    /// clock ticks since boot; `None` on platforms without a cheap
    /// equivalent, or if it couldn't be read). Used to detect PID reuse —
    /// see the module docs.
    pub start_time: Option<u64>,
    /// The front's spawn instance id ([`crate::spawn::SpawnedFront::instance_id`]),
    /// which keys its per-front `RELEASE_TMP` directory on Windows —
    /// [`remove_record`] reads it back to find that directory. Defaults to
    /// empty for records written before it existed, which then skip that
    /// cleanup.
    #[serde(default)]
    pub instance_id: String,
    /// The process that started this front and stops it when it ends:
    /// `beamtalk ide` (BT-7276) or the desktop app, whose one broker sweeps
    /// every record when it starts. `None` for an app from before BT-7348.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner: Option<FrontOwner>,
}

/// The process that a front belongs to: once it has ended without stopping the
/// front (it was killed), the front is an orphan. See [`sweep_unowned`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FrontOwner {
    pub pid: u32,
    /// The owner's start time, to tell it from another process that got its PID.
    pub start_time: Option<u64>,
    /// The version of the IDE that the owner started.
    pub ide_version: String,
}

impl FrontOwner {
    /// This process as the owner of an IDE of `ide_version`.
    #[must_use]
    pub fn this_process(ide_version: impl Into<String>) -> Self {
        let pid = std::process::id();
        Self {
            pid,
            start_time: proc_start_time(pid),
            ide_version: ide_version.into(),
        }
    }

    /// Whether the owner still runs.
    #[must_use]
    pub fn is_running(&self) -> bool {
        is_process_alive(self.pid) && still_same_process(self.pid, self.start_time)
    }
}

/// Directory the broker keeps its own state in — deliberately separate from
/// `~/.beamtalk/workspaces/` (owned by the Rust CLI; the spike's `broker.sh`
/// established this same separation with its own `STATE_DIR`).
///
/// # Errors
///
/// Returns an error if the home directory cannot be determined.
pub fn state_dir() -> Result<PathBuf> {
    let root = beamtalk_workspace::beamtalk_root_dir().map_err(|_| {
        crate::error::BrokerError::Io(std::io::Error::new(
            ErrorKind::NotFound,
            "could not determine home directory",
        ))
    })?;
    Ok(state_dir_in(&root))
}

/// [`state_dir`] of the Beamtalk home `root`.
#[must_use]
pub fn state_dir_in(root: &Path) -> PathBuf {
    root.join("desktop-broker")
}

fn record_path(dir: &Path, workspace_id: &str, port: u16) -> PathBuf {
    dir.join(format!("{workspace_id}.{port}.json"))
}

/// Persist a front record so a future broker start can find it if this
/// broker dies before detaching it cleanly.
///
/// # Errors
///
/// Returns an error if `dir` can't be created or the record can't be written.
pub fn save_record(dir: &Path, record: &FrontRecord) -> Result<()> {
    std::fs::create_dir_all(dir)?;
    let path = record_path(dir, &record.workspace_id, record.port);
    let json = serde_json::to_string_pretty(record)?;
    let _guard = locked_record_ops();
    std::fs::write(path, json)?;
    Ok(())
}

/// Correct a front record's `node_name` after the fact — used on
/// the Windows attach path, where [`save_record`]'s initial write (via
/// `desktop/src-tauri/src/commands.rs`'s `persist_front_record`) cannot yet
/// know the front's real epmd registration name (`sname::predict_node_name`'s
/// pid guess is wrong there — see that module's doc comment — and
/// `sname::resolve_registered_node_name`'s epmd query only has an answer once
/// the front has actually distributed, which happens lazily on the first
/// `/readiness` call, after the initial record write). Once readiness
/// confirms `Ready` and a real epmd-resolved name is available, this
/// overwrites the placeholder in place. The caller
/// (`desktop/src-tauri/src/commands.rs`'s `attach_and_open_window`) runs this
/// on a detached background thread rather than inline (`node_name` has no
/// reader today, so nothing should block on it) — which widens, not just
/// tolerates, the window for the race `expected_pid` exists to close below.
///
/// Compare-and-swap on `expected_pid`, not a blind overwrite: without it, a
/// record removed by a concurrent `detach`/`quit`/failed-attach cleanup
/// (`kill_and_untrack`) between this function's read and write would be
/// silently *recreated* by the write — describing a process this broker
/// already killed as if it were still the live front. Checking the pid also
/// guards the (currently unlikely, since ports are freshly OS-allocated per
/// spawn — see `crate::port`'s module docs — but not impossible) case where
/// the same `(workspace_id, port)` key got reused by an entirely different,
/// newer front in between: this must never stamp a stale epmd-resolved name
/// onto a record that isn't the one this call was resolving it for.
///
/// **The resurrection window itself** — the compare-and-swap above
/// only ever protected against a *different* front's record being mutated;
/// it did nothing about the file being deleted by a racing `remove_record`
/// strictly between this function's read and its write, which would recreate
/// the very file that call just deleted. [`locked_record_ops`] now wraps the
/// whole read-check-write below in the same process-wide lock
/// [`remove_record`] takes around its own delete, so the two can never
/// interleave: either the delete completes first (this call then reads
/// `NotFound` and no-ops, per the paragraph below) or this call's write
/// completes first (and the delete, running after, removes the corrected
/// file as intended) — never the read-delete-write ordering that used to
/// resurrect it.
///
/// No-op (not an error) if the record no longer exists, or if it exists but
/// its `pid` no longer matches `expected_pid` — either way there's nothing
/// left for *this* call to correct, not a failure of this function's own job.
///
/// # Errors
///
/// Returns an error if the record exists but can't be read/parsed/rewritten.
pub fn update_record_node_name(
    dir: &Path,
    workspace_id: &str,
    port: u16,
    expected_pid: u32,
    node_name: &str,
) -> Result<()> {
    let path = record_path(dir, workspace_id, port);
    let _guard = locked_record_ops();
    let content = match std::fs::read_to_string(&path) {
        Ok(c) => c,
        Err(e) if e.kind() == ErrorKind::NotFound => return Ok(()),
        Err(e) => return Err(e.into()),
    };
    let mut record: FrontRecord = serde_json::from_str(&content)?;
    if record.pid != expected_pid {
        return Ok(());
    }
    node_name.clone_into(&mut record.node_name);
    let json = serde_json::to_string_pretty(&record)?;
    std::fs::write(path, json)?;
    Ok(())
}

/// Remove a front record — called on clean detach, so a graceful stop
/// doesn't leave a stale record for the next sweep to trip over. Also
/// removes that front's per-front `RELEASE_TMP` directory on Windows
/// that directory holds the boot's
/// resolved `sys.config`, embedding `SECRET_KEY_BASE` and the workspace
/// cookie, which are meant to be ephemeral per-boot secrets — left behind,
/// they'd accumulate one live-secret directory per spawn/retry, forever.
/// Every path that clears a front record (this sweep, and both detach call
/// sites in `desktop/src-tauri/src/commands.rs`) goes through here, so this
/// one hook covers all of them.
///
/// The `RELEASE_TMP` removal runs on a detached background thread
/// rather than inline: `remove_release_tmp_dir_with_retry` can legitimately
/// retry for up to ~1s absorbing `JobHandle`'s asynchronous kill-on-close,
/// but this function sits on latency-sensitive *synchronous* callers — the
/// Tauri `.setup()` hook's `sweep` runs before the picker window is created
/// (up to `N`×1s of app-startup stall after a crash left `N` workspaces
/// attached), and `detach_internal`/`detach_all` call this inline per
/// workspace on "Quit" (up to `N`×1s of added quit latency). This cleanup is
/// already best-effort — it only ever logs a `tracing::warn!` and moves on,
/// never a hard error surfaced to the caller — so nothing here depended on
/// it finishing before this function returns; the on-disk record-file
/// removal below (the part sweep/detach actually need to observe
/// synchronously — see [`load_all_records`]) is unaffected and still
/// happens inline.
///
/// The record-file delete below still takes [`locked_record_ops`];
/// the backgrounded `RELEASE_TMP` removal deliberately does not, matching
/// its previous inline reasoning — it doesn't touch the record file itself,
/// so there's no reason to hold up an unrelated [`update_record_node_name`]
/// call for up to ~1s over a resource it never touches.
///
/// # Errors
///
/// Returns an error if the record file exists but can't be removed
/// (anything other than "already gone").
pub fn remove_record(dir: &Path, workspace_id: &str, port: u16) -> Result<()> {
    let path = record_path(dir, workspace_id, port);
    let _guard = locked_record_ops();

    // The `RELEASE_TMP` directory is keyed by the record's instance id (the
    // port isn't known until after `RELEASE_TMP` must be set — see
    // `crate::spawn::release_tmp_dir`), so read it back before deleting.
    #[cfg(windows)]
    if let Some(instance_id) = std::fs::read_to_string(&path)
        .ok()
        .and_then(|content| serde_json::from_str::<FrontRecord>(&content).ok())
        .map(|record| record.instance_id)
        .filter(|instance_id| !instance_id.is_empty())
    {
        let workspace_id = workspace_id.to_string();
        let handle = std::thread::spawn(move || {
            remove_release_tmp_dir_with_retry(&workspace_id, &instance_id);
        });
        let mut pending = pending_release_tmp_cleanups()
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        // Opportunistic prune (adversarial-review follow-up): this Vec is
        // only otherwise drained by `wait_for_release_tmp_cleanup` on app
        // exit, so over a long-running session with many attach/detach
        // cycles it would otherwise grow monotonically, never freeing
        // already-finished handles' small allocations.
        pending.retain(|h| !h.is_finished());
        pending.push(handle);
    }

    match std::fs::remove_file(path) {
        Ok(()) => Ok(()),
        Err(e) if e.kind() == ErrorKind::NotFound => Ok(()),
        Err(e) => Err(e.into()),
    }
}

/// Registry of [`remove_record`]'s in-flight background `RELEASE_TMP`
/// cleanup threads, so [`wait_for_release_tmp_cleanup`] can find
/// and join them. Windows-only, since the cleanup itself only exists there —
/// see [`remove_record`]'s doc comment.
///
/// One process-wide `Vec`, not per-call bookkeeping: the only reader
/// ([`wait_for_release_tmp_cleanup`]) exists specifically for the app's exit
/// paths, which want to wait for *every* cleanup still in flight regardless
/// of which `remove_record` call started it.
#[cfg(windows)]
fn pending_release_tmp_cleanups() -> &'static Mutex<Vec<std::thread::JoinHandle<()>>> {
    static PENDING: OnceLock<Mutex<Vec<std::thread::JoinHandle<()>>>> = OnceLock::new();
    PENDING.get_or_init(|| Mutex::new(Vec::new()))
}

/// Total wall-clock budget [`wait_for_release_tmp_cleanup`] gives pending
/// cleanup threads — the same ~1s cap [`remove_release_tmp_dir_with_retry`]'s
/// own retry loop is bounded by (`RELEASE_TMP_REMOVE_ATTEMPTS` ×
/// `RELEASE_TMP_REMOVE_RETRY_DELAY`), plus headroom for thread-scheduling
/// jitter under load.
#[cfg(windows)]
const RELEASE_TMP_CLEANUP_WAIT: Duration = Duration::from_millis(1500);

/// Best-effort wait for [`remove_record`]'s backgrounded `RELEASE_TMP`
/// cleanup threads to finish, up to [`RELEASE_TMP_CLEANUP_WAIT`]
/// **total** — not per-thread, since every registered thread already runs
/// concurrently, so this bounds the slowest one, not their sum.
///
/// Backgrounding that cleanup off `remove_record` fixed the latency problem
/// (up to `N`×1s blocking `sweep`/`detach_internal`/`detach_all`) but opened
/// a correctness gap on the app's actual exit paths: `desktop/src-tauri`'s
/// `quit` command calls `app.exit(0)` right after its `detach_all`, and
/// `main.rs`'s `RunEvent::ExitRequested` handler lets Tauri's normal
/// post-handler teardown terminate the process just as promptly — both end
/// the OS process itself almost immediately, abandoning any cleanup thread
/// still mid-retry rather than letting it run to completion. Since that
/// retry exists to remove a `SECRET_KEY_BASE`/workspace-cookie-bearing
/// directory, silently abandoning it on every ordinary quit that
/// raced `erl.exe`'s asynchronous kill-on-close — precisely the case the
/// retry was added for — would defeat the whole point of retrying. Calling
/// this after `detach_all`'s loop and before the process actually exits
/// restores that guarantee for the common case without reintroducing the
/// `N`×1s sequential block: every registered thread already started
/// concurrently, so this call's own wall-clock cost is bounded by
/// [`RELEASE_TMP_CLEANUP_WAIT`] regardless of how many fronts were detached.
///
/// A no-op on non-Windows (nothing is ever registered there — the
/// `RELEASE_TMP` cleanup this waits for is Windows-only).
///
/// Not required for correctness of the exit itself: a handle still running
/// when the deadline elapses is simply abandoned (dropping a
/// `std::thread::JoinHandle` detaches the thread rather than joining it) —
/// matching the retry loop's own best-effort, log-and-move-on stance.
pub fn wait_for_release_tmp_cleanup() {
    #[cfg(windows)]
    {
        let handles: Vec<_> = std::mem::take(
            &mut *pending_release_tmp_cleanups()
                .lock()
                .unwrap_or_else(PoisonError::into_inner),
        );
        let deadline = std::time::Instant::now() + RELEASE_TMP_CLEANUP_WAIT;
        for handle in handles {
            while !handle.is_finished() && std::time::Instant::now() < deadline {
                std::thread::sleep(Duration::from_millis(20));
            }
            if handle.is_finished() {
                let _ = handle.join();
            }
            // else: still running past the deadline — abandon it (dropping
            // `handle` here detaches the thread), matching remove_record's
            // own best-effort stance.
        }
    }
}

/// How long to retry [`remove_dir_all`] on the per-front `RELEASE_TMP`
/// directory before giving up and logging (10 attempts, 100ms apart — up to
/// ~1s total).
#[cfg(windows)]
const RELEASE_TMP_REMOVE_ATTEMPTS: u32 = 10;
#[cfg(windows)]
const RELEASE_TMP_REMOVE_RETRY_DELAY: Duration = Duration::from_millis(100);

/// Best-effort removal of a front's `RELEASE_TMP` directory, retrying briefly
/// on failure.
///
/// The caller (`remove_record`) spawns this on a detached background thread
/// immediately after the front's `SpawnedFront` is dropped, which
/// closes its `JobHandle` (`crate::winjob`) —
/// `JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE` then kills `erl.exe` (the process
/// actually holding files open under `RELEASE_TMP`; `Child::kill()`/`.wait()`
/// upstream only ever touched `cmd.exe`, see `winjob.rs`'s doc comment), but
/// that kill-on-close is fire-and-forget — there is no handle to `erl.exe`
/// available here to wait on directly. A single immediate `remove_dir_all`
/// attempt can therefore plausibly race `erl.exe` still exiting and lose with
/// a sharing violation, on an entirely ordinary detach. Retrying briefly
/// absorbs that race without needing to discover `erl.exe`'s pid and poll it
/// separately — backgrounding this (rather than the retry loop itself) is
/// what keeps that up-to-~1s cost off `remove_record`'s synchronous callers.
#[cfg(windows)]
fn remove_release_tmp_dir_with_retry(workspace_id: &str, instance_id: &str) {
    let release_tmp = crate::spawn::release_tmp_dir(workspace_id, instance_id);
    let mut last_err = None;
    for attempt in 0..RELEASE_TMP_REMOVE_ATTEMPTS {
        match std::fs::remove_dir_all(&release_tmp) {
            Ok(()) => return,
            Err(e) if e.kind() == ErrorKind::NotFound => return,
            Err(e) => {
                last_err = Some(e);
                if attempt + 1 < RELEASE_TMP_REMOVE_ATTEMPTS {
                    std::thread::sleep(RELEASE_TMP_REMOVE_RETRY_DELAY);
                }
            }
        }
    }
    if let Some(e) = last_err {
        tracing::warn!(
            workspace = %workspace_id,
            instance_id,
            path = %release_tmp.display(),
            error = %e,
            "remove_record: failed to remove per-front RELEASE_TMP directory after retrying"
        );
    }
}

/// Load every front record currently on disk. Corrupt/unparsable record
/// files are skipped (logged) rather than failing the whole sweep — one bad
/// file must not hide every other orphan.
///
/// # Errors
///
/// Returns an error if listing `dir` fails for a reason other than "does
/// not exist".
pub fn load_all_records(dir: &Path) -> Result<Vec<FrontRecord>> {
    Ok(load_records(dir)?.0)
}

/// Every front record on disk that can be read, and whether that is all of them.
/// For a caller to whom a front it doesn't know of matters.
///
/// # Errors
///
/// As [`load_all_records`].
pub fn load_records(dir: &Path) -> Result<(Vec<FrontRecord>, bool)> {
    let entries = match std::fs::read_dir(dir) {
        Ok(e) => e,
        Err(e) if e.kind() == ErrorKind::NotFound => return Ok((Vec::new(), true)),
        Err(e) => return Err(e.into()),
    };
    let mut records = Vec::new();
    let mut complete = true;
    for entry in entries {
        let Ok(entry) = entry else {
            complete = false;
            continue;
        };
        let path = entry.path();
        if path.extension().and_then(|e| e.to_str()) != Some("json") {
            continue;
        }
        let Ok(content) = std::fs::read_to_string(&path) else {
            complete = false;
            continue;
        };
        match serde_json::from_str::<FrontRecord>(&content) {
            Ok(record) => records.push(record),
            Err(e) => {
                complete = false;
                tracing::warn!(path = %path.display(), error = %e, "skipping unparsable front record");
            }
        }
    }
    Ok((records, complete))
}

/// Disposition of one record, decided *before* any signal is sent — pure so
/// it's unit-testable without spawning real processes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Disposition {
    /// Process alive and confirmed to be the same one that was recorded —
    /// safe to reap.
    Reap,
    /// No live process at that PID — just a stale record to clear.
    ClearStale,
    /// A process is alive at that PID, but its start time doesn't match the
    /// recorded one — the OS recycled the PID for something unrelated.
    /// Clear the stale record but do **not** signal the process.
    SkipPidReused,
    /// A process is alive at that PID, but the record has no start time to
    /// match it against (BT-5194), so it may be an unrelated process holding
    /// a recycled PID. Do **not** signal the process, and keep the record:
    /// it may still be a real orphan, and a later sweep clears the record once
    /// the PID is dead.
    SkipUnverifiable,
}

/// Decide what to do with a record, given what's actually true about its PID
/// right now (`is_alive`, `actual_start_time` — obtained via
/// `is_process_alive`/`proc_start_time`, injected here so the decision
/// logic itself needs no process I/O to test).
///
/// When the *recorded* start time is unavailable (a platform without the
/// read, or an old record predating this field), the live process cannot be
/// matched to the record at all, so it is [`Disposition::SkipUnverifiable`]:
/// never signalled (BT-5194). Liveness alone proves only that *some* process
/// holds the PID.
///
/// A recorded start time with no matching *observed* value (`record.start_time:
/// Some(_)`, `actual_start_time: None`) is treated differently,
/// **not** as "unknown, trust liveness": see [`start_time_matches`]'s doc
/// comment for why that pairing unambiguously means the observation raced a
/// process exit, not a platform limitation, and lands in
/// [`Disposition::SkipPidReused`] instead.
#[must_use]
pub fn classify_record(
    record: &FrontRecord,
    is_alive: bool,
    actual_start_time: Option<u64>,
) -> Disposition {
    if !is_alive {
        return Disposition::ClearStale;
    }
    if record.start_time.is_none() {
        return Disposition::SkipUnverifiable;
    }
    if start_time_matches(record.start_time, actual_start_time) {
        Disposition::Reap
    } else {
        Disposition::SkipPidReused
    }
}

/// Result of a full sweep.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct SweepReport {
    pub reaped: Vec<FrontRecord>,
    pub stale_cleared: Vec<FrontRecord>,
    pub pid_reused_skipped: Vec<FrontRecord>,
    /// Alive, but with no recorded start time to match: not signalled, and
    /// the record kept.
    pub unverifiable_skipped: Vec<FrontRecord>,
    /// Records whose file could not be removed (logged; the sweep carries on
    /// with the rest, BT-5194).
    pub remove_failed: Vec<FrontRecord>,
    /// Still running after the kill: logged, and the record kept, for a later sweep
    /// (BT-6908).
    pub still_running: Vec<FrontRecord>,
}

/// Grace period between `SIGTERM` and a forced `SIGKILL` (ignored on Windows —
/// `TerminateProcess` has no graceful-signal equivalent to wait on).
const TERMINATE_GRACE: Duration = Duration::from_millis(300);

/// How long a killed front may take to end.
const EXIT_WAIT: Duration = Duration::from_secs(2);

/// Sweep `dir` for orphaned fronts, killing (with a `SIGTERM` → `SIGKILL`
/// grace period) any record that [`classify_record`] says to [`Disposition::Reap`],
/// and clearing the record's file (a
/// `SkipPidReused` record is just as stale as a dead one from this broker's
/// point of view — the PID it named is no longer "our" front either way). The record
/// of a process that is still running, or may be, stays: nothing else knows of it.
///
/// Intended to run once at broker startup — a full broker restart means any
/// prior in-memory "what's attached" state is gone, so there is no
/// legitimate reason for a pre-existing front to still be tracked.
///
/// A record whose file cannot be removed is logged and listed in
/// [`SweepReport::remove_failed`]; the sweep carries on with the remaining
/// records rather than leaving every later orphan running (BT-5194).
///
/// # Errors
///
/// Returns an error if the records in `dir` cannot be listed.
pub fn sweep(dir: &Path) -> Result<SweepReport> {
    sweep_with(dir, |_| true, terminate_process, remove_record)
}

/// [`sweep`], but only of the fronts whose [`FrontRecord::owner`] has ended (or
/// was never recorded). For a directory that several processes keep their
/// fronts in at once, as every running `beamtalk ide` does.
///
/// # Errors
///
/// Returns an error if the records in `dir` cannot be listed.
pub fn sweep_unowned(dir: &Path) -> Result<SweepReport> {
    let unowned = |record: &FrontRecord| !record.owner.as_ref().is_some_and(FrontOwner::is_running);
    sweep_with(dir, unowned, terminate_process, remove_record)
}

/// The front that `dir` records for `workspace_id`, if its process still runs
/// (the process that was recorded, not another one with its PID).
///
/// # Errors
///
/// Returns an error if the records in `dir` cannot be listed.
pub fn running_front(dir: &Path, workspace_id: &str) -> Result<Option<FrontRecord>> {
    Ok(load_all_records(dir)?.into_iter().find(|record| {
        record.workspace_id == workspace_id
            && is_process_alive(record.pid)
            && classify_record(record, true, proc_start_time(record.pid)) == Disposition::Reap
    }))
}

/// [`sweep`] with the choice of records, the kill and the record removal
/// injected, so a test can make them fail.
fn sweep_with(
    dir: &Path,
    selected: impl Fn(&FrontRecord) -> bool,
    terminate: impl Fn(u32, Option<u64>) -> std::io::Result<()>,
    mut remove: impl FnMut(&Path, &str, u16) -> Result<()>,
) -> Result<SweepReport> {
    let mut report = SweepReport::default();
    for record in load_all_records(dir)?.into_iter().filter(selected) {
        let alive = is_process_alive(record.pid);
        let actual_start_time = if alive {
            proc_start_time(record.pid)
        } else {
            None
        };
        match classify_record(&record, alive, actual_start_time) {
            Disposition::Reap => {
                tracing::info!(
                    workspace = %record.workspace_id,
                    pid = record.pid,
                    "sweep: reaping orphaned front"
                );
                let killed = terminate(record.pid, record.start_time);
                if !wait_until_ended(record.pid, record.start_time, EXIT_WAIT) {
                    tracing::warn!(
                        workspace = %record.workspace_id,
                        pid = record.pid,
                        error = killed.err().map(tracing::field::display),
                        "sweep: the orphaned front is still running after the kill; its \
                         record stays"
                    );
                    report.still_running.push(record);
                    continue;
                }
                report.reaped.push(record.clone());
            }
            Disposition::ClearStale => {
                report.stale_cleared.push(record.clone());
            }
            Disposition::SkipPidReused => {
                tracing::warn!(
                    workspace = %record.workspace_id,
                    pid = record.pid,
                    "sweep: PID reused by an unrelated process — clearing the stale \
                     record without signaling it"
                );
                report.pid_reused_skipped.push(record.clone());
            }
            Disposition::SkipUnverifiable => {
                tracing::warn!(
                    workspace = %record.workspace_id,
                    pid = record.pid,
                    "sweep: no recorded start time to match the live process at this PID \
                     against — leaving it and its record alone (stop it by hand if it is \
                     an orphaned front)"
                );
                report.unverifiable_skipped.push(record);
                continue;
            }
        }
        // `remove_record` below backgrounds its Windows RELEASE_TMP retry
        // removal onto its own thread rather than retrying inline,
        // so it no longer delays this loop — but the retrying itself
        // still matters: it absorbs
        // `TerminateProcess`'s documented asynchronicity, since a `Reap`
        // disposition's target may not have fully exited (and released files
        // it held open under RELEASE_TMP) by the time that call returns
        // above.
        if let Err(err) = remove(dir, &record.workspace_id, record.port) {
            tracing::warn!(
                workspace = %record.workspace_id,
                port = record.port,
                %err,
                "sweep: could not remove the front record; continuing with the rest"
            );
            report.remove_failed.push(record);
        }
    }
    Ok(report)
}

/// `SIGTERM`, wait [`TERMINATE_GRACE`], then `SIGKILL` if still alive (Unix).
/// `TerminateProcess` (Windows, no graceful-signal equivalent for an
/// arbitrary external process). "Already gone by the time we got here" is no error: it
/// is a successful outcome for a reap (the goal, the process not running, is achieved
/// either way).
///
/// `expected_start_time` re-closes the exact PID-reuse gap [`classify_record`]
/// exists to close, on the kill path itself: `sweep` only calls this after
/// `classify_record` has already confirmed the PID is alive and (best-effort)
/// still the recorded process — but that confirmation is a snapshot from
/// *before* the kill signal. On Unix, the process could exit and the OS
/// could recycle its PID for something unrelated during [`TERMINATE_GRACE`];
/// on Windows, that same window exists (just smaller, with no grace-period
/// sleep) between `classify_record`'s check and `OpenProcess` here. Both
/// arms re-verify via [`still_same_process`] immediately before the actual
/// kill call, closing the window rather than just narrowing it.
fn terminate_process(pid: u32, expected_start_time: Option<u64>) -> std::io::Result<()> {
    // The identity re-check runs immediately before the kill signal.
    kill_process(pid, Some(TERMINATE_GRACE), || {
        still_same_process(pid, expected_start_time)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn record(pid: u32, start_time: Option<u64>) -> FrontRecord {
        FrontRecord {
            workspace_id: "abc123".to_string(),
            port: 4567,
            pid,
            node_name: "bt_attach_abc123_4242@localhost".to_string(),
            start_time,
            instance_id: "test-instance".to_string(),
            owner: None,
        }
    }

    /// Records written before `instance_id` existed must still load (and be
    /// swept) rather than be skipped as corrupt.
    #[test]
    fn a_record_without_an_instance_id_still_loads() {
        let tmp = tempfile::TempDir::new().unwrap();
        std::fs::write(
            tmp.path().join("abc123.4567.json"),
            r#"{"workspace_id":"abc123","port":4567,"pid":4242,
                "node_name":"bt_attach_abc123_4242@localhost","start_time":null}"#,
        )
        .unwrap();
        let loaded = load_all_records(tmp.path()).unwrap();
        assert_eq!(loaded.len(), 1);
        assert_eq!(loaded[0].instance_id, "");
    }

    // ── pure classification ─────────────────────────────────────────────

    #[test]
    fn dead_process_is_cleared_as_stale() {
        let disposition = classify_record(&record(1234, Some(100)), false, None);
        assert_eq!(disposition, Disposition::ClearStale);
    }

    #[test]
    fn alive_matching_start_time_is_reaped() {
        let disposition = classify_record(&record(1234, Some(100)), true, Some(100));
        assert_eq!(disposition, Disposition::Reap);
    }

    #[test]
    fn alive_mismatched_start_time_is_pid_reused_not_reaped() {
        // The exact gap the spike flagged: PID recycled by an unrelated
        // process between the orphan dying and the sweep running.
        let disposition = classify_record(&record(1234, Some(100)), true, Some(999));
        assert_eq!(disposition, Disposition::SkipPidReused);
    }

    /// BT-5194: an older record with no `start_time`, or one written on a
    /// platform without the read, cannot be matched to the live process at
    /// its PID, which may be an unrelated process holding a recycled PID.
    /// It used to be reaped on liveness alone (`SIGTERM` then `SIGKILL`).
    #[test]
    fn alive_with_no_recorded_start_time_is_never_reaped() {
        for observed in [Some(100), None] {
            let disposition = classify_record(&record(1234, None), true, observed);
            assert_eq!(disposition, Disposition::SkipUnverifiable);
        }
    }

    #[test]
    fn dead_with_no_recorded_start_time_is_cleared_as_stale() {
        let disposition = classify_record(&record(1234, None), false, None);
        assert_eq!(disposition, Disposition::ClearStale);
    }

    /// This used to fall back to trusting liveness (`Reap`), the
    /// same as `alive_with_no_recorded_start_time_falls_back_to_reap` above —
    /// but the two cases aren't actually equivalent. Here a start time *was*
    /// recorded (`Some(100)`), so this platform's `proc_start_time`
    /// definitely produced a real value once for this PID; an observed
    /// `None` now can only mean the read raced the process exiting (see
    /// `start_time_matches`'s doc comment), not a platform limitation. That
    /// must not be trusted as "still the same process" — `SkipPidReused`
    /// clears the record without signaling anything, closing the exact gap
    /// the spike flagged: a third, unrelated process could otherwise grab
    /// the just-vacated PID before `terminate_process` runs.
    #[test]
    fn alive_with_no_observed_start_time_is_pid_reused_not_reaped() {
        let disposition = classify_record(&record(1234, Some(100)), true, None);
        assert_eq!(disposition, Disposition::SkipPidReused);
    }

    #[test]
    fn alive_matching_zero_start_times_is_reaped() {
        // Boundary: 0 is a valid (if unlikely) start-time tick count, must
        // not be confused with "unavailable" (None).
        let disposition = classify_record(&record(1234, Some(0)), true, Some(0));
        assert_eq!(disposition, Disposition::Reap);
    }

    // ── record persistence round-trip ───────────────────────────────────

    #[test]
    fn save_and_load_round_trips_a_record() {
        let tmp = tempfile::TempDir::new().unwrap();
        let rec = record(4242, Some(555));
        save_record(tmp.path(), &rec).unwrap();

        let loaded = load_all_records(tmp.path()).unwrap();
        assert_eq!(loaded, vec![rec]);
    }

    #[test]
    fn remove_record_clears_it() {
        let tmp = tempfile::TempDir::new().unwrap();
        let rec = record(4242, Some(555));
        save_record(tmp.path(), &rec).unwrap();
        remove_record(tmp.path(), &rec.workspace_id, rec.port).unwrap();

        let loaded = load_all_records(tmp.path()).unwrap();
        assert!(loaded.is_empty());
    }

    #[test]
    fn remove_record_is_idempotent_when_already_gone() {
        let tmp = tempfile::TempDir::new().unwrap();
        // Removing a record that was never saved must not error.
        remove_record(tmp.path(), "nonexistent", 1).unwrap();
    }

    // ── update_record_node_name ─────────────────────────────────────────

    #[test]
    fn update_record_node_name_corrects_the_persisted_value() {
        let tmp = tempfile::TempDir::new().unwrap();
        let rec = record(4242, Some(555));
        save_record(tmp.path(), &rec).unwrap();

        update_record_node_name(
            tmp.path(),
            &rec.workspace_id,
            rec.port,
            rec.pid,
            "bt_attach_abc123_9999@localhost",
        )
        .unwrap();

        let loaded = load_all_records(tmp.path()).unwrap();
        assert_eq!(loaded.len(), 1);
        assert_eq!(loaded[0].node_name, "bt_attach_abc123_9999@localhost");
        // Every other field must survive untouched — this only corrects
        // node_name, not a full re-save of caller-supplied data.
        assert_eq!(loaded[0].pid, rec.pid);
        assert_eq!(loaded[0].port, rec.port);
        assert_eq!(loaded[0].workspace_id, rec.workspace_id);
        assert_eq!(loaded[0].start_time, rec.start_time);
    }

    #[test]
    fn update_record_node_name_is_a_noop_when_the_record_is_already_gone() {
        let tmp = tempfile::TempDir::new().unwrap();
        // A concurrent detach/quit could have already cleared the record —
        // must not error, there's simply nothing left to correct.
        update_record_node_name(
            tmp.path(),
            "nonexistent",
            1,
            4242,
            "bt_attach_x_1@localhost",
        )
        .unwrap();
    }

    /// Regression test (adversarial-review follow-up): without the
    /// `expected_pid` compare-and-swap check, this call would have
    /// unconditionally overwritten `node_name`, which — combined with the
    /// caller now running this on a background thread (see
    /// `update_record_node_name`'s doc comment) — could resurrect/mutate a
    /// record for a process that's no longer the one this correction was
    /// actually resolving a name for (e.g. a concurrent detach recreated the
    /// same `(workspace_id, port)` key for a genuinely different, newer
    /// front in between this call being scheduled and running).
    #[test]
    fn update_record_node_name_is_a_noop_when_the_recorded_pid_no_longer_matches() {
        let tmp = tempfile::TempDir::new().unwrap();
        let rec = record(4242, Some(555));
        save_record(tmp.path(), &rec).unwrap();

        // A stale correction for the *old* pid arrives after a new front
        // record (same workspace_id/port, different pid) has replaced it.
        update_record_node_name(
            tmp.path(),
            &rec.workspace_id,
            rec.port,
            9999, // not rec.pid
            "bt_attach_abc123_9999@localhost",
        )
        .unwrap();

        let loaded = load_all_records(tmp.path()).unwrap();
        assert_eq!(
            loaded,
            vec![rec],
            "record must be left completely untouched when expected_pid doesn't match"
        );
    }

    /// Regression test: `update_record_node_name`'s read-check-write
    /// and `remove_record`'s delete must never interleave, closing the
    /// resurrection window described in `update_record_node_name`'s doc
    /// comment (a racing `remove_record` landing strictly between the read
    /// and the write would otherwise recreate the file it just deleted).
    /// Rather than trying to force that exact interleaving from a test
    /// (inherently racy to arrange), this proves the mechanism that prevents
    /// it: both functions contend on the same [`record_ops_lock`], so a
    /// `remove_record` that starts while that lock is held blocks until it's
    /// released, rather than running concurrently.
    ///
    /// Trade-off, noted rather than avoided (adversarial-review follow-up):
    /// `record_ops_lock` is one process-wide `static`, not scoped per test,
    /// so holding it for this test's 200ms window incidentally blocks any
    /// other test in this binary that concurrently calls
    /// `save_record`/`update_record_node_name`/`remove_record` on its own
    /// unrelated tmp dir under default parallel `cargo test` execution. No
    /// tight timeouts exist elsewhere in this suite, so this doesn't cause
    /// failures — just up to 200ms of incidental cross-test latency.
    #[test]
    fn update_and_remove_are_mutually_exclusive_on_the_record_lock() {
        let tmp = tempfile::TempDir::new().unwrap();
        let rec = record(4242, Some(555));
        save_record(tmp.path(), &rec).unwrap();

        // Stand in for `update_record_node_name`'s own critical section
        // being "mid-flight" between its read and its write.
        let guard = locked_record_ops();

        let dir = tmp.path().to_path_buf();
        let workspace_id = rec.workspace_id.clone();
        let port = rec.port;
        let handle = std::thread::spawn(move || {
            remove_record(&dir, &workspace_id, port).unwrap();
        });

        // Give the spawned remove_record ample time to have run if it were
        // (wrongly) unsynchronized, then confirm it's still blocked and the
        // record file is still present.
        std::thread::sleep(Duration::from_millis(200));
        assert!(
            !handle.is_finished(),
            "remove_record should still be blocked on record_ops_lock"
        );
        assert_eq!(
            load_all_records(tmp.path()).unwrap(),
            vec![rec.clone()],
            "record must still be on disk while the lock is held"
        );

        drop(guard);
        handle.join().unwrap();

        assert!(
            load_all_records(tmp.path()).unwrap().is_empty(),
            "remove_record should complete once the lock is released"
        );
    }

    #[cfg(windows)]
    #[test]
    fn remove_record_also_removes_the_release_tmp_directory() {
        let tmp = tempfile::TempDir::new().unwrap();
        // A workspace_id/port exclusive to this test, deliberately
        // *not* `record()`'s shared "abc123"/4567 pair every other test in
        // this module uses. That sharing is harmless for the FrontRecord
        // JSON file (isolated per test via its own `tmp` TempDir), but
        // `crate::spawn::release_tmp_dir` is a real, absolute path keyed
        // only on `(workspace_id, instance_id)` — not scoped to `tmp` at all. Now
        // that `remove_record` backgrounds a *retrying* (up to ~1s)
        // `remove_dir_all` against that path on every call, reusing the
        // shared pair here would race this test's own create/write below
        // against every other parallel test's cleanup thread contending for
        // the same real directory — reproduced as a flake (`NotFound` on the
        // `write` below) before this was made exclusive.
        let mut rec = record(4242, Some(555));
        "bt3059_release_tmp_test".clone_into(&mut rec.workspace_id);
        rec.port = 32100;
        "bt3059_release_tmp_instance".clone_into(&mut rec.instance_id);
        let release_tmp = crate::spawn::release_tmp_dir(&rec.workspace_id, &rec.instance_id);
        std::fs::create_dir_all(&release_tmp).unwrap();
        std::fs::write(release_tmp.join("sys.config"), b"secrets").unwrap();

        save_record(tmp.path(), &rec).unwrap();
        remove_record(tmp.path(), &rec.workspace_id, rec.port).unwrap();

        // The RELEASE_TMP removal now runs on a detached background thread
        // rather than blocking `remove_record`, so its return no
        // longer proves the directory is gone — bounded-poll instead of
        // asserting synchronously. The retry loop itself caps at ~1s
        // (`RELEASE_TMP_REMOVE_ATTEMPTS` * `RELEASE_TMP_REMOVE_RETRY_DELAY`);
        // give it generous headroom above that for thread-scheduling jitter.
        let deadline = std::time::Instant::now() + Duration::from_secs(5);
        while release_tmp.exists() && std::time::Instant::now() < deadline {
            std::thread::sleep(Duration::from_millis(50));
        }

        assert!(
            !release_tmp.exists(),
            "RELEASE_TMP directory should be removed along with the front record"
        );
    }

    /// Regression test for the exit-path gap [`wait_for_release_tmp_cleanup`]
    /// fixes: without it,
    /// `remove_record`'s backgrounded `RELEASE_TMP` cleanup thread is purely
    /// best-effort with no way for a caller to know it finished — exactly
    /// the situation `desktop/src-tauri`'s `quit` command is in right before
    /// `app.exit(0)` terminates the process and abandons any thread still
    /// mid-retry. Unlike `remove_record_also_removes_the_release_tmp_directory`
    /// above (which has to bounded-poll because it asserts with no such
    /// wait), this asserts **immediately** and synchronously after
    /// `wait_for_release_tmp_cleanup()` returns — proving it actually joins
    /// the backgrounded thread rather than merely sleeping a fixed amount
    /// and hoping.
    ///
    /// Shared-state caveat (adversarial-review follow-up, not fixed): both
    /// this test and `remove_record_also_removes_the_release_tmp_directory`
    /// register handles in the same process-wide `pending_release_tmp_cleanups`
    /// Vec, so under default parallel `cargo test` execution this test's own
    /// `wait_for_release_tmp_cleanup()` call could drain and join the
    /// *other* test's handle instead of (or in addition to) this one's. The
    /// assertion below still checks this test's own `release_tmp` directory,
    /// not which handle got joined, so it doesn't produce a false failure —
    /// but it means a passing run doesn't strictly guarantee *this* call
    /// waited on *this* test's handle, only that the directory was gone by
    /// the time it checked.
    #[cfg(windows)]
    #[test]
    fn wait_for_release_tmp_cleanup_blocks_until_pending_cleanup_finishes() {
        let tmp = tempfile::TempDir::new().unwrap();
        // Exclusive workspace_id/port — see the comment on
        // `remove_record_also_removes_the_release_tmp_directory` above for
        // why sharing `record()`'s default pair would race sibling tests.
        let mut rec = record(4243, Some(556));
        "bt3059_wait_test".clone_into(&mut rec.workspace_id);
        rec.port = 32101;
        "bt3059_wait_instance".clone_into(&mut rec.instance_id);
        let release_tmp = crate::spawn::release_tmp_dir(&rec.workspace_id, &rec.instance_id);
        std::fs::create_dir_all(&release_tmp).unwrap();
        std::fs::write(release_tmp.join("sys.config"), b"secrets").unwrap();

        save_record(tmp.path(), &rec).unwrap();
        remove_record(tmp.path(), &rec.workspace_id, rec.port).unwrap();
        wait_for_release_tmp_cleanup();

        assert!(
            !release_tmp.exists(),
            "wait_for_release_tmp_cleanup should block until remove_record's \
             backgrounded RELEASE_TMP removal has actually finished, not just \
             return immediately"
        );
    }

    #[test]
    fn load_all_records_returns_empty_for_missing_dir() {
        let tmp = tempfile::TempDir::new().unwrap();
        let missing = tmp.path().join("does-not-exist");
        let loaded = load_all_records(&missing).unwrap();
        assert!(loaded.is_empty());
    }

    #[test]
    fn load_all_records_skips_unparsable_files_but_keeps_the_rest() {
        let tmp = tempfile::TempDir::new().unwrap();
        let good = record(4242, Some(555));
        save_record(tmp.path(), &good).unwrap();
        std::fs::write(tmp.path().join("garbage.json"), b"not json").unwrap();

        let loaded = load_all_records(tmp.path()).unwrap();
        assert_eq!(loaded, vec![good]);
    }

    #[test]
    fn load_all_records_ignores_non_json_files() {
        let tmp = tempfile::TempDir::new().unwrap();
        std::fs::write(tmp.path().join("notes.txt"), b"hello").unwrap();
        let loaded = load_all_records(tmp.path()).unwrap();
        assert!(loaded.is_empty());
    }

    // ── full sweep, using this test process's own PID as a live target ──

    #[test]
    fn sweep_clears_a_stale_record_for_a_pid_that_does_not_exist() {
        let tmp = tempfile::TempDir::new().unwrap();
        // A PID essentially guaranteed not to exist.
        let rec = record(u32::MAX, Some(1));
        save_record(tmp.path(), &rec).unwrap();

        let report = sweep(tmp.path()).unwrap();
        assert_eq!(report.stale_cleared, vec![rec]);
        assert!(report.reaped.is_empty());
        assert!(load_all_records(tmp.path()).unwrap().is_empty());
    }

    /// BT-5194: the full sweep, against this test process's own live PID with
    /// no recorded start time — it must survive, and the record is kept (it
    /// may be a real orphan; a later sweep clears it once the PID is dead).
    #[test]
    fn sweep_never_signals_a_live_pid_it_cannot_match_by_start_time() {
        let tmp = tempfile::TempDir::new().unwrap();
        let own_pid = std::process::id();
        let rec = record(own_pid, None);
        save_record(tmp.path(), &rec).unwrap();

        let report = sweep(tmp.path()).unwrap();
        assert!(report.reaped.is_empty(), "must never reap the test process");
        assert_eq!(report.unverifiable_skipped, vec![rec.clone()]);
        assert_eq!(load_all_records(tmp.path()).unwrap(), vec![rec]);
        assert!(is_process_alive(own_pid));
    }

    /// BT-6908: only the record knows of a front that outlived the kill. The next sweep
    /// ends it.
    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    #[test]
    fn sweep_keeps_the_record_of_a_front_it_could_not_end() {
        let tmp = tempfile::TempDir::new().unwrap();
        let mut child = if cfg!(windows) {
            std::process::Command::new("ping")
                .args(["-n", "60", "127.0.0.1"])
                .stdout(std::process::Stdio::null())
                .spawn()
        } else {
            std::process::Command::new("sleep").arg("60").spawn()
        }
        .unwrap();
        let rec = record(child.id(), proc_start_time(child.id()));
        save_record(tmp.path(), &rec).unwrap();

        let refused = |_, _| Err(std::io::Error::from(ErrorKind::PermissionDenied));
        let report = sweep_with(tmp.path(), |_| true, refused, remove_record).unwrap();
        assert_eq!(report.still_running, vec![rec.clone()]);
        assert!(report.reaped.is_empty());
        assert_eq!(load_all_records(tmp.path()).unwrap(), vec![rec.clone()]);

        let report = sweep(tmp.path()).unwrap();
        assert_eq!(report.reaped, vec![rec]);
        assert!(load_all_records(tmp.path()).unwrap().is_empty());
        let _ = child.wait();
    }

    /// BT-7276: `sweep_unowned` ends only the front whose owner is gone, and
    /// `running_front` finds the other one.
    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn sweep_unowned_spares_the_front_of_a_running_owner() {
        let tmp = tempfile::TempDir::new().unwrap();
        let sleeper = || {
            std::process::Command::new("sleep")
                .arg("60")
                .spawn()
                .unwrap()
        };
        let (mut owned, mut orphan) = (sleeper(), sleeper());
        let front = |id: &str, child: &std::process::Child, owner: FrontOwner| FrontRecord {
            workspace_id: id.to_string(),
            owner: Some(owner),
            ..record(child.id(), proc_start_time(child.id()))
        };
        let this = FrontOwner::this_process("1.2.3");
        // This process's PID with another start time: a recycled PID.
        let gone = FrontOwner {
            start_time: Some(1),
            ..this.clone()
        };
        let owned_record = front("owned", &owned, this);
        let orphan_record = front("orphan", &orphan, gone);
        save_record(tmp.path(), &owned_record).unwrap();
        save_record(tmp.path(), &orphan_record).unwrap();
        assert_eq!(
            running_front(tmp.path(), "orphan").unwrap().as_ref(),
            Some(&orphan_record)
        );

        let report = sweep_unowned(tmp.path()).unwrap();

        assert_eq!(report.reaped, vec![orphan_record]);
        assert_eq!(running_front(tmp.path(), "orphan").unwrap(), None);
        assert_eq!(
            running_front(tmp.path(), "owned").unwrap(),
            Some(owned_record)
        );
        assert!(owned.try_wait().unwrap().is_none(), "still running");
        for child in [&mut owned, &mut orphan] {
            let _ = child.kill();
            let _ = child.wait();
        }
    }

    /// BT-5194: one record whose file cannot be removed must not stop the
    /// sweep from handling the others (it used to `?` out of the loop).
    #[test]
    fn a_failed_record_removal_does_not_abort_the_sweep() {
        let tmp = tempfile::TempDir::new().unwrap();
        let first = FrontRecord {
            workspace_id: "first".to_string(),
            ..record(u32::MAX, Some(1))
        };
        let second = FrontRecord {
            workspace_id: "second".to_string(),
            ..record(u32::MAX - 1, Some(1))
        };
        save_record(tmp.path(), &first).unwrap();
        save_record(tmp.path(), &second).unwrap();

        let mut attempted = Vec::new();
        let report = sweep_with(
            tmp.path(),
            |_| true,
            terminate_process,
            |dir, workspace_id, port| {
                attempted.push(workspace_id.to_string());
                if attempted.len() == 1 {
                    Err(std::io::Error::other("simulated removal failure").into())
                } else {
                    remove_record(dir, workspace_id, port)
                }
            },
        )
        .expect("a removal failure must not fail the whole sweep");

        assert_eq!(attempted.len(), 2, "every record must be processed");
        assert_eq!(report.stale_cleared.len(), 2);
        assert_eq!(report.remove_failed.len(), 1);
        assert_eq!(load_all_records(tmp.path()).unwrap().len(), 1);
    }

    // Gated to the platforms where `proc_start_time` returns a real value
    // (Linux, macOS, Windows): elsewhere the observed start time is `None`,
    // which this record (`Some(1)`) also refuses to reap, but the test would
    // then not be exercising the mismatch it is named for.
    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    #[test]
    fn sweep_skips_and_clears_a_pid_reused_record_without_reaping() {
        let tmp = tempfile::TempDir::new().unwrap();
        // This test process's own PID is alive, but its recorded start_time
        // is deliberately wrong — simulates PID reuse. `is_process_alive`
        // will report true; the actual observed start time (`/proc` on
        // Linux, `GetProcessTimes` on Windows) won't equal `Some(1)`, so
        // this must land in SkipPidReused rather than Reap (which would
        // SIGTERM/TerminateProcess this very test process — catastrophic if
        // this assertion is wrong).
        let own_pid = std::process::id();
        let rec = record(own_pid, Some(1));
        save_record(tmp.path(), &rec).unwrap();

        let report = sweep(tmp.path()).unwrap();
        assert!(
            report.reaped.is_empty(),
            "must never reap the test process itself"
        );
        assert_eq!(report.pid_reused_skipped, vec![rec]);
        assert!(
            is_process_alive(own_pid),
            "the test process must survive sweep"
        );
    }

    // ── terminate_process: PID-reuse re-check before SIGKILL ────────────
    //
    // Regression tests for the adversarial-review finding: `classify_record`
    // verifies start_time before `sweep` calls `terminate_process`, but the
    // SIGTERM→TERMINATE_GRACE→SIGKILL sequence has its own window in which
    // the PID could (in principle) be reused. `terminate_process` now
    // re-verifies immediately before SIGKILL — proven here against a real
    // spawned process rather than only the pure `start_time_matches` logic.

    #[cfg(target_os = "linux")]
    #[test]
    fn terminate_process_kills_when_start_time_matches() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("failed to spawn `sleep 30` — is coreutils installed?");
        let pid = child.id();
        // Give /proc a moment to have a stable stat entry before reading it.
        std::thread::sleep(Duration::from_millis(50));
        let real_start_time = proc_start_time(pid);
        assert!(
            real_start_time.is_some(),
            "should be able to read the freshly-spawned child's start time"
        );

        terminate_process(pid, real_start_time).unwrap();

        // wait() reaps the zombie and blocks until the process is actually gone.
        let status = child.wait().expect("wait on killed child should succeed");
        assert!(
            !status.success(),
            "child should have been signaled, not exit(0)"
        );
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn terminate_process_does_not_kill_on_start_time_mismatch() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("failed to spawn `sleep 30` — is coreutils installed?");
        let pid = child.id();

        // A deliberately wrong expected start time — simulates the PID
        // having been reused by an unrelated process since the record was made.
        terminate_process(pid, Some(1)).unwrap();

        assert!(
            is_process_alive(pid),
            "must not signal a process whose start time doesn't match"
        );

        // Cleanup: the test owns this child and must not leak it regardless
        // of the assertion above.
        let _ = child.kill();
        let _ = child.wait();
    }

    // Windows counterparts of the two Linux `terminate_process` tests above
    // Exercise the real `GetProcessTimes`/`TerminateProcess`
    // path rather than only `start_time_matches`'s pure logic. `ping` (not
    // `sleep`, which doesn't exist on Windows) gives a real, long-running
    // `.exe` to target — no `cmd.exe` wrapper involved, since `ping.exe` is
    // a real Win32 executable `Command::new` can exec directly. Windows now
    // re-verifies before `TerminateProcess` too (adversarial-review
    // follow-up during this same issue — `still_same_process` is no longer
    // Unix-only), so both cases apply here symmetrically with the Linux arm.

    #[cfg(windows)]
    #[test]
    fn terminate_process_kills_when_start_time_matches_windows() {
        let mut child = std::process::Command::new("ping")
            .args(["-n", "30", "127.0.0.1"])
            .spawn()
            .expect("failed to spawn `ping -n 30 127.0.0.1` — is ping.exe on PATH?");
        let pid = child.id();
        // Give the process a moment to be fully queryable before reading it.
        std::thread::sleep(Duration::from_millis(50));
        let real_start_time = proc_start_time(pid);
        assert!(
            real_start_time.is_some(),
            "should be able to read the freshly-spawned child's start time"
        );

        terminate_process(pid, real_start_time).unwrap();

        // wait() blocks until the process is actually gone.
        let status = child.wait().expect("wait on killed child should succeed");
        assert!(
            !status.success(),
            "child should have been terminated, not exit(0)"
        );
    }

    #[cfg(windows)]
    #[test]
    fn terminate_process_does_not_kill_on_start_time_mismatch_windows() {
        let mut child = std::process::Command::new("ping")
            .args(["-n", "30", "127.0.0.1"])
            .spawn()
            .expect("failed to spawn `ping -n 30 127.0.0.1` — is ping.exe on PATH?");
        let pid = child.id();

        // A deliberately wrong expected start time — simulates the PID
        // having been reused by an unrelated process since the record was made.
        terminate_process(pid, Some(1)).unwrap();

        assert!(
            is_process_alive(pid),
            "must not signal a process whose start time doesn't match"
        );

        // Cleanup: the test owns this child and must not leak it regardless
        // of the assertion above.
        let _ = child.kill();
        let _ = child.wait();
    }

    // ── proc_start_time: sanity checks ──────────────────────────────────

    #[cfg(windows)]
    #[test]
    fn proc_start_time_returns_some_for_a_live_process() {
        let mut child = std::process::Command::new("ping")
            .args(["-n", "5", "127.0.0.1"])
            .spawn()
            .expect("failed to spawn `ping -n 5 127.0.0.1` — is ping.exe on PATH?");
        let pid = child.id();
        std::thread::sleep(Duration::from_millis(50));

        assert!(
            proc_start_time(pid).is_some(),
            "GetProcessTimes should succeed for a live, queryable process"
        );

        let _ = child.kill();
        let _ = child.wait();
    }

    /// Regression test for a mis-ordered `GetProcessTimes` out-param:
    /// the call takes four `*mut FILETIME`
    /// slots (creation, exit, kernel, user) and it's easy to read the wrong
    /// one back. `proc_start_time_returns_some_for_a_live_process` above only
    /// asserts `.is_some()`, which a swapped-in `exit`/`kernel`/`user` read
    /// would still satisfy — `lpExitTime` is specifically documented to stay
    /// the zero `FILETIME` for a process that hasn't exited yet, so a
    /// same-process repeated read that's stable *and* non-zero is a much
    /// stronger signal that `dwLowDateTime`/`dwHighDateTime` came from the
    /// right (creation) slot.
    #[cfg(windows)]
    #[test]
    fn proc_start_time_is_stable_and_nonzero_for_a_live_process() {
        let mut child = std::process::Command::new("ping")
            .args(["-n", "10", "127.0.0.1"])
            .spawn()
            .expect("failed to spawn `ping -n 10 127.0.0.1` — is ping.exe on PATH?");
        let pid = child.id();
        std::thread::sleep(Duration::from_millis(50));

        let first = proc_start_time(pid);
        std::thread::sleep(Duration::from_millis(50));
        let second = proc_start_time(pid);

        assert_ne!(
            first,
            Some(0),
            "a live process's creation time should never be the zero FILETIME \
             sentinel — Some(0) would indicate the wrong out-param (e.g. the \
             still-running process's zeroed lpExitTime) was read instead of \
             lpCreationTime"
        );
        assert_eq!(
            first, second,
            "repeated reads of the same live process's creation time must be stable"
        );

        let _ = child.kill();
        let _ = child.wait();
    }

    #[cfg(windows)]
    #[test]
    fn proc_start_time_returns_none_for_a_nonexistent_pid() {
        assert_eq!(
            proc_start_time(u32::MAX),
            None,
            "OpenProcess should fail for a PID essentially guaranteed not to exist"
        );
    }
}
