// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Cross-platform process-liveness primitives.
//!
//! Shared leaf module: `beamtalk-cli` (workspace node-state polling, stale
//! cache-dir sweep) and `beamtalk-desktop-broker` (orphan-reaping sweep) both
//! need the same OS-specific PID checks. Neither can import from the other;
//! `beamtalk-workspace` sits below both in the dependency graph and is the
//! correct home for this logic (see `docs/development/architecture-principles.md`
//! § Duplication & the Shared-Leaf-Module Pattern).

/// Check whether a process is alive by PID.
///
/// On Unix: uses `kill(pid, 0)` — signal 0 tests process existence without
/// sending a signal. On Linux and macOS a zombie (exited, not yet reaped by
/// its parent) counts as dead, although `kill` succeeds for it: it runs no code and holds no sockets or
/// epmd registration. A detached BEAM node is re-parented to PID 1, and in
/// a container whose PID 1 does not reap orphans a killed or stopped node
/// stays a zombie for good, which made a crashed workspace look alive
/// (BT-5401) and `workspace stop` wait out its timeout (BT-5398).
/// On Windows: uses `OpenProcess` + `GetExitCodeProcess` to check for
/// `STILL_ACTIVE`.
/// On other platforms: returns `false` unconditionally (safe default).
#[must_use]
pub fn is_process_alive(pid: u32) -> bool {
    #[cfg(unix)]
    {
        let Ok(pid_i) = i32::try_from(pid) else {
            return false;
        };
        // SAFETY: kill(2) with signal 0 is a standard existence check.
        let ret = unsafe { libc::kill(pid_i, 0) };
        // EPERM means the process exists but we lack permission to signal it.
        let exists =
            ret == 0 || std::io::Error::last_os_error().raw_os_error() == Some(libc::EPERM);
        exists && !is_zombie(pid)
    }

    #[cfg(windows)]
    {
        use windows_sys::Win32::Foundation::{CloseHandle, FALSE, STILL_ACTIVE};
        use windows_sys::Win32::System::Threading::{
            GetExitCodeProcess, OpenProcess, PROCESS_QUERY_LIMITED_INFORMATION,
        };

        // SAFETY: Windows API call with documented parameters.
        let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid) };
        if handle.is_null() {
            return false;
        }
        let mut exit_code: u32 = 0;
        // SAFETY: handle is valid, exit_code is a local variable.
        let ok = unsafe { GetExitCodeProcess(handle, &raw mut exit_code) };
        // SAFETY: handle is valid, obtained from OpenProcess above.
        unsafe { CloseHandle(handle) };
        ok != FALSE && exit_code == STILL_ACTIVE as u32
    }

    #[cfg(not(any(unix, windows)))]
    {
        let _ = pid;
        false
    }
}

/// Whether a `/proc/<pid>/stat` line describes a process that is dead or
/// past the point of running user code: state `Z` (zombie) or `X` (dead), or
/// a virtual size of 0 (field 23).
///
/// The size check closes the window after `kill -9`: `do_exit` releases the
/// address space before the file table, so by the time a killed node's
/// listening socket is closed its `vsize` is already 0, yet the task is not a
/// zombie until a moment later. A `list` run in that window saw a closed port
/// and a process that still looked alive, so it reported `unresponsive` with
/// the dead pid (BT-6202). Every user process has a non-zero `vsize` while it
/// runs; only kernel threads have 0, and no recorded node is one.
// Only `is_zombie`'s Linux arm calls this outside tests; on other Unixes it
// would be dead code, so it is built on Linux and for the unit test below.
#[cfg(any(target_os = "linux", all(unix, test)))]
fn stat_is_dead(stat: &str) -> bool {
    use beamtalk_process::proc_stat::field;
    matches!(field(stat, 3), Some("Z" | "X")) || field(stat, 23) == Some("0")
}

/// Whether the process has ended with all its threads, so that its ports and
/// files are free. That can be a moment after [`is_process_alive`] is false:
/// Linux shows `Z` once the first thread has ended, and the others may still
/// be ending. The other systems have no such moment.
#[must_use]
pub fn has_ended(pid: u32) -> bool {
    #[cfg(target_os = "linux")]
    if let Ok(stat) = std::fs::read_to_string(format!("/proc/{pid}/stat")) {
        return stat_has_ended(&stat);
    }
    !is_process_alive(pid)
}

/// The rule of [`has_ended`] for a `/proc/<pid>/stat` line, pinned with the one
/// of a release's `stop` (`beamtalk_os_process`) by
/// `tests/conformance/proc_stat_conformance.json`.
#[cfg(any(target_os = "linux", all(unix, test)))]
fn stat_has_ended(stat: &str) -> bool {
    use beamtalk_process::proc_stat::field;
    match field(stat, 3) {
        Some("X") => true,
        Some("Z") => field(stat, 20).is_some_and(|threads| matches!(threads, "0" | "1")),
        _ => false,
    }
}

/// Whether `pid`, which `kill(pid, 0)` found, is a zombie, dead or exiting
/// task. `false` when the state cannot be read, and always on Unixes other
/// than Linux and macOS.
///
/// On Linux, per [`stat_is_dead`]. On macOS, `proc_pidinfo` finds no process
/// (`ESRCH`) once it has begun to exit, while `kill` still succeeds for the
/// zombie. [`proc_start_time`] reads the same call, so a process never looks
/// alive here and gone there (BT-6944).
#[cfg(unix)]
fn is_zombie(pid: u32) -> bool {
    #[cfg(target_os = "linux")]
    {
        std::fs::read_to_string(format!("/proc/{pid}/stat")).is_ok_and(|stat| stat_is_dead(&stat))
    }
    #[cfg(target_os = "macos")]
    {
        macos_bsdinfo(pid).is_err_and(|err| err.raw_os_error() == Some(libc::ESRCH))
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    {
        let _ = pid;
        false
    }
}

/// `proc_pidinfo(PROC_PIDTBSDINFO)` of a running process. A zombie is not
/// found (`ESRCH`): only a non-zero `arg` would look those up.
#[cfg(target_os = "macos")]
fn macos_bsdinfo(pid: u32) -> std::io::Result<libc::proc_bsdinfo> {
    use std::io::{Error, ErrorKind};

    let pid = i32::try_from(pid).map_err(|err| Error::new(ErrorKind::InvalidInput, err))?;
    // SAFETY: `proc_bsdinfo` is a plain C struct of integers and byte
    // arrays, for which all-zero is a valid value.
    let mut info: libc::proc_bsdinfo = unsafe { std::mem::zeroed() };
    let size = i32::try_from(std::mem::size_of::<libc::proc_bsdinfo>())
        .map_err(|err| Error::new(ErrorKind::InvalidInput, err))?;
    // SAFETY: `info` is a valid, writable `proc_bsdinfo` of `size` bytes,
    // the buffer `PROC_PIDTBSDINFO` fills.
    let written = unsafe {
        libc::proc_pidinfo(
            pid,
            libc::PROC_PIDTBSDINFO,
            0,
            (&raw mut info).cast::<libc::c_void>(),
            size,
        )
    };
    if written <= 0 {
        return Err(Error::last_os_error());
    }
    if written != size {
        return Err(ErrorKind::InvalidData.into());
    }
    Ok(info)
}

/// Read the process start time for the given PID.
///
/// Returns `None` if the process doesn't exist, the start time can't be read,
/// or the platform doesn't support this primitive.
///
/// On Linux: reads field 22 of `/proc/{pid}/stat` (the `starttime` field per
/// `proc(5)`), which is monotonically unique per PID within a boot — two
/// processes that hold the same PID at different times will have different
/// start times.
/// On Windows: reads `GetProcessTimes` `lpCreationTime` as a 64-bit
/// 100-nanosecond tick count. Windows recycles PIDs more aggressively than
/// Linux, so this value is important for the PID-reuse guard in
/// `beamtalk-desktop-broker`'s orphan-reaping sweep.
/// On macOS: `proc_pidinfo(PROC_PIDTBSDINFO)`'s `pbi_start_tvsec`/
/// `pbi_start_tvusec`, as microseconds since the epoch (BT-5194: without it
/// the broker's sweep, which never signals a PID it cannot match by start
/// time, could never reap a macOS orphan).
/// On other platforms: always returns `None`.
#[must_use]
pub fn proc_start_time(pid: u32) -> Option<u64> {
    #[cfg(target_os = "linux")]
    {
        let stat_path = format!("/proc/{pid}/stat");
        let content = std::fs::read_to_string(stat_path).ok()?;
        // starttime is field 22 (1-indexed, per proc(5)).
        let starttime_str = beamtalk_process::proc_stat::field(&content, 22)?;
        starttime_str.parse::<u64>().ok()
    }

    #[cfg(windows)]
    {
        use windows_sys::Win32::Foundation::{CloseHandle, FALSE, FILETIME};
        use windows_sys::Win32::System::Threading::{
            GetProcessTimes, OpenProcess, PROCESS_QUERY_LIMITED_INFORMATION,
        };

        // SAFETY: Windows API call with documented parameters; handle is
        // checked for null before use and closed afterward.
        // PROCESS_QUERY_LIMITED_INFORMATION is sufficient per GetProcessTimes'
        // documented access-right requirement.
        let handle = unsafe { OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid) };
        if handle.is_null() {
            return None;
        }

        let mut creation = FILETIME {
            dwLowDateTime: 0,
            dwHighDateTime: 0,
        };
        let mut exit = FILETIME {
            dwLowDateTime: 0,
            dwHighDateTime: 0,
        };
        let mut kernel = FILETIME {
            dwLowDateTime: 0,
            dwHighDateTime: 0,
        };
        let mut user = FILETIME {
            dwLowDateTime: 0,
            dwHighDateTime: 0,
        };
        // SAFETY: handle is valid (checked above); the four out-params are
        // valid, local, correctly-typed FILETIME buffers for this call.
        let ok = unsafe {
            GetProcessTimes(
                handle,
                &raw mut creation,
                &raw mut exit,
                &raw mut kernel,
                &raw mut user,
            )
        };
        // SAFETY: handle is valid, obtained from OpenProcess above.
        unsafe { CloseHandle(handle) };

        if ok == FALSE {
            return None;
        }
        Some((u64::from(creation.dwHighDateTime) << 32) | u64::from(creation.dwLowDateTime))
    }

    #[cfg(target_os = "macos")]
    {
        let info = macos_bsdinfo(pid).ok()?;
        info.pbi_start_tvsec
            .checked_mul(1_000_000)?
            .checked_add(info.pbi_start_tvusec)
    }

    #[cfg(not(any(target_os = "linux", target_os = "macos", windows)))]
    {
        let _ = pid;
        None
    }
}

/// Whether the process that runs as `pid` now is the one that had this PID at `then`:
/// it had started by then. For a PID written to a file by its own process, without a
/// start time: one that got the PID later started after the file was written.
///
/// `false` when it can't be told: no such process, or its start time is unknown.
#[must_use]
pub fn was_running_at(pid: u32, then: std::time::SystemTime) -> bool {
    is_process_alive(pid) && proc_started_at(pid).is_some_and(|started| started <= then)
}

/// [`proc_start_time`] as wall-clock time.
fn proc_started_at(pid: u32) -> Option<std::time::SystemTime> {
    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    use std::time::{Duration, SystemTime};

    #[cfg(target_os = "linux")]
    {
        // Clock ticks since boot, including suspend.
        let ticks = proc_start_time(pid)?;
        // SAFETY: sysconf(3) with a standard name.
        let per_second = u64::try_from(unsafe { libc::sysconf(libc::_SC_CLK_TCK) }).ok()?;
        let after_boot = Duration::from_millis(ticks.checked_mul(1000)?.checked_div(per_second)?);
        // SAFETY: all-zero is a valid `timespec`, which clock_gettime(2) fills.
        let mut now: libc::timespec = unsafe { std::mem::zeroed() };
        // SAFETY: `now` is a valid, writable `timespec`.
        if unsafe { libc::clock_gettime(libc::CLOCK_BOOTTIME, &raw mut now) } != 0 {
            return None;
        }
        let since_boot = Duration::new(
            u64::try_from(now.tv_sec).ok()?,
            u32::try_from(now.tv_nsec).ok()?,
        );
        SystemTime::now().checked_sub(since_boot.checked_sub(after_boot)?)
    }

    #[cfg(target_os = "macos")]
    {
        SystemTime::UNIX_EPOCH.checked_add(Duration::from_micros(proc_start_time(pid)?))
    }

    #[cfg(windows)]
    {
        // 100 ns units since 1601; the Unix epoch is this many later.
        const UNIX_EPOCH: u64 = 116_444_736_000_000_000;
        let since_epoch = proc_start_time(pid)?.checked_sub(UNIX_EPOCH)?;
        SystemTime::UNIX_EPOCH.checked_add(Duration::from_micros(since_epoch / 10))
    }

    #[cfg(not(any(target_os = "linux", target_os = "macos", windows)))]
    {
        let _ = pid;
        None
    }
}

/// Wait until the process `pid`, started at `start_time`, has ended
/// ([`has_ended`]); `false` when it is still running after `timeout`.
#[must_use]
pub fn wait_until_ended(pid: u32, start_time: Option<u64>, timeout: std::time::Duration) -> bool {
    let deadline = std::time::Instant::now() + timeout;
    while !has_ended(pid) && still_same_process(pid, start_time) {
        if std::time::Instant::now() >= deadline {
            return false;
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
    true
}

/// Pure comparison shared by the desktop broker's orphan sweep and every kill path's
/// pre-kill identity re-check: is `actual` consistent with `expected`?
///
/// - `(None, _)` — no recorded start time (old record predating this field,
///   or a platform `proc_start_time` never returns a real value on) —
///   treated as a match, the same best-effort stance `beamtalk-cli`'s own
///   `NodeInfo.start_time` handling takes when start time isn't available.
/// - `(Some(_), None)` — a start time *was* recorded, but this observation
///   came back empty. Unlike the case above, this is **not**
///   ambiguous: `expected` can only be `Some(_)` if this exact platform's
///   `proc_start_time` already produced a real value once, for this same
///   PID, when the record was saved — so a platform that genuinely can't
///   read start time would have recorded `None` to begin with, never
///   `Some(_)`. The only way to reach `Some(_)` here paired with an observed
///   `None` is `proc_start_time` racing the process actually exiting between
///   `sweep`'s `is_process_alive` check and its own call (see this module's
///   doc comment) — treated as a **mismatch**, so the caller skips signaling
///   rather than trusting a liveness snapshot that may already be stale.
/// - `(Some(e), Some(a))` — compared directly.
pub fn start_time_matches(expected: Option<u64>, actual: Option<u64>) -> bool {
    match (expected, actual) {
        (Some(e), Some(a)) => e == a,
        (Some(_), None) => false,
        (None, _) => true,
    }
}

/// Re-read `pid`'s *current* start time and check it against
/// `expected_start_time` — the same [`start_time_matches`] comparison
/// the broker's `classify_record` uses, applied again immediately before killing to
/// close the PID-reuse window between `classify_record`'s check and the
/// actual kill call (see the broker's `terminate_process`). Available
/// wherever `proc_start_time` returns a real value (Linux, macOS, Windows).
pub fn still_same_process(pid: u32, expected_start_time: Option<u64>) -> bool {
    start_time_matches(expected_start_time, proc_start_time(pid))
}

/// Terminate a process by PID. The one implementation behind
/// `beamtalk workspace stop --force` and the desktop broker's orphan reaper.
///
/// - **Unix:** nothing is signalled unless `is_target()` holds. With
///   `grace = None`, `SIGKILL` at once. With `Some(grace)`, `SIGTERM`, wait
///   up to `grace` for it to exit (the
///   shared `beamtalk_process::escalate` policy, BT-5195), then `SIGKILL` if
///   the process is still alive and `is_target()` still holds (the `SIGTERM`
///   result is ignored; a failure of the final kill is what is reported).
/// - **Windows:** a single `TerminateProcess` (there is no graceful signal for
///   an arbitrary external process, so `grace` is ignored). `is_target()` is
///   checked *after* the handle is open, which closes the PID-reuse window.
///
/// `is_target` is a last-moment identity check (e.g. "its start time is still
/// the one recorded"); pass `|| true` to skip it. Returns `Ok(())` when the
/// process is already gone (`ESRCH` on Unix, `ERROR_INVALID_PARAMETER` or
/// `ERROR_ACCESS_DENIED` after the handle opened on Windows) — the goal, the
/// process not running, is achieved either way.
///
/// # Errors
///
/// Returns an error for PID 0 (the "unknown PID" sentinel; signalling it would
/// hit the caller's process group), a PID the platform cannot represent, or
/// when the OS refuses the kill.
pub fn kill_process(
    pid: u32,
    grace: Option<std::time::Duration>,
    is_target: impl Fn() -> bool,
) -> std::io::Result<()> {
    use std::io::{Error, ErrorKind};

    if pid == 0 {
        return Err(Error::new(
            ErrorKind::InvalidInput,
            "process ID unavailable (0)",
        ));
    }

    #[cfg(unix)]
    {
        let pid_i = i32::try_from(pid).map_err(|_| {
            Error::new(
                ErrorKind::InvalidInput,
                format!("PID {pid} too large for platform"),
            )
        })?;
        // Identity check before any signal: a recycled PID must receive
        // neither the SIGTERM nor the SIGKILL. (Checking only before the
        // SIGKILL let the grace path SIGTERM an unrelated process; a test
        // hid it because the signalled child, left unreaped, still looked
        // alive until zombies counted as dead.)
        if !is_target() {
            return Ok(());
        }
        if let Some(grace) = grace {
            let outcome = beamtalk_process::escalate::terminate_and_wait(
                grace,
                std::time::Duration::from_millis(50),
                std::thread::sleep,
                || {
                    // SAFETY: kill(2) with a valid pid and standard signal number.
                    unsafe { libc::kill(pid_i, libc::SIGTERM) };
                },
                || !is_process_alive(pid),
            );
            if outcome == beamtalk_process::escalate::Outcome::Exited {
                return Ok(());
            }
        }
        // Last-moment identity check, with or without a grace period: a
        // recycled PID must never receive the SIGKILL.
        if !is_target() {
            return Ok(());
        }
        // SAFETY: kill(2) with a valid pid and standard signal number.
        let ret = unsafe { libc::kill(pid_i, libc::SIGKILL) };
        if ret == 0 {
            return Ok(());
        }
        let err = Error::last_os_error();
        if err.raw_os_error() == Some(libc::ESRCH) {
            // Already exited — e.g. a graceful shutdown that finished just
            // after a wait timeout.
            return Ok(());
        }
        Err(err)
    }

    #[cfg(windows)]
    {
        use windows_sys::Win32::Foundation::{CloseHandle, FALSE};
        use windows_sys::Win32::System::Threading::{
            OpenProcess, PROCESS_TERMINATE, TerminateProcess,
        };

        let _ = grace;
        // SAFETY: Windows API call with documented parameters.
        let handle = unsafe { OpenProcess(PROCESS_TERMINATE, FALSE, pid) };
        if handle.is_null() {
            let err = Error::last_os_error();
            // ERROR_INVALID_PARAMETER (87): the process no longer exists.
            if err.raw_os_error() == Some(87) {
                return Ok(());
            }
            return Err(err);
        }
        let mut result = Ok(());
        if is_target() {
            // SAFETY: handle is valid, obtained from OpenProcess above.
            let ret = unsafe { TerminateProcess(handle, 1) };
            if ret == FALSE {
                // Capture the error *before* CloseHandle, which may clobber it.
                let err = Error::last_os_error();
                // ERROR_ACCESS_DENIED (5): the process exited between
                // OpenProcess and TerminateProcess — analogous to ESRCH.
                if err.raw_os_error() != Some(5) {
                    result = Err(err);
                }
            }
        }
        // SAFETY: handle is valid, obtained from OpenProcess above.
        unsafe { CloseHandle(handle) };
        result
    }

    #[cfg(not(any(unix, windows)))]
    {
        let _ = (grace, is_target);
        Err(Error::new(
            ErrorKind::Unsupported,
            "terminating a process is not supported on this platform",
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn a_process_has_ended_as_the_shared_conformance_fixture_says() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/proc_stat_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let line = case["line"].as_str().unwrap();
            assert_eq!(
                Some(stat_has_ended(line)),
                case["ended"].as_bool(),
                "{line}"
            );
        }
    }

    #[test]
    fn current_process_is_alive() {
        // The current process is always alive — exercises kill(pid,0)==0 → true branch.
        assert!(is_process_alive(std::process::id()));
    }

    #[test]
    fn nonexistent_pid_is_not_alive() {
        // PID 4_194_304 (4M) fits in i32 but no system ever has this many processes.
        // kill(pid, 0) returns ESRCH, so the EPERM fallback returns false.
        assert!(!is_process_alive(4_194_304));
    }

    #[test]
    fn pid_u32_overflow_is_not_alive() {
        // u32::MAX cannot be converted to i32, so the early `return false` on the
        // i32::try_from branch fires before any syscall.
        assert!(!is_process_alive(u32::MAX));
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn an_unreaped_exited_child_is_not_alive() {
        // BT-5401/BT-5398/BT-6944: an exited process its parent has not reaped is a
        // zombie, and `kill(pid, 0)` still succeeds for it.
        let mut child = std::process::Command::new("true").spawn().unwrap();
        let pid = child.id();
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(10);
        while !is_zombie(pid) {
            assert!(std::time::Instant::now() < deadline, "child never exited");
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
        assert!(!is_process_alive(pid), "a zombie must not count as alive");
        child.wait().unwrap();
    }

    /// BT-6202: a killed node whose address space is gone but which is not yet
    /// a zombie is dead. The fixture is a `/proc/<pid>/stat` line from a
    /// killed `beam.smp` in that window (state `R`, `vsize` 0).
    #[cfg(unix)]
    #[test]
    fn stat_of_an_exiting_process_is_dead() {
        let exiting = "31048 (beam.smp) R 1 31048 31048 0 -1 4194560 100 0 0 0 5 2 0 0 20 0 30 0 \
                       84813 0 0 18446744073709551615 0 0 0 0 0 0 0 0 0 0 0 0 17 1 0 0 0 0 0";
        assert!(
            stat_is_dead(exiting),
            "vsize 0 means the process is exiting"
        );
        let zombie = exiting.replace(") R ", ") Z ");
        assert!(stat_is_dead(&zombie));
        let running = "31048 (beam.smp) S 1 31048 31048 0 -1 4194560 100 0 0 0 5 2 0 0 20 0 30 0 \
                       84813 5368709120 4096 18446744073709551615 0 0 0 0 0 0 0 0 0 0 0 0 17 1 0 0 0 0 0";
        assert!(
            !stat_is_dead(running),
            "a live process has a non-zero vsize"
        );
        assert!(!stat_is_dead("garbage"));
    }

    #[test]
    fn kill_process_rejects_pid_zero() {
        let err = kill_process(0, None, || true).unwrap_err();
        assert_eq!(err.kind(), std::io::ErrorKind::InvalidInput);
    }

    #[cfg(unix)]
    #[test]
    fn kill_process_kills_a_running_child_and_tolerates_it_being_gone() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .unwrap();
        let pid = child.id();
        kill_process(pid, None, || true).unwrap();
        child.wait().unwrap();
        // Reaped: the PID no longer exists, which is still a success.
        kill_process(pid, None, || true).unwrap();
    }

    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    #[test]
    fn current_process_has_a_start_time() {
        assert!(proc_start_time(std::process::id()).is_some());
    }

    /// The value identifies the process: stable across reads of one process,
    /// and a child started later reads a different value.
    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    #[test]
    fn start_time_is_stable_per_process_and_differs_between_processes() {
        let own = proc_start_time(std::process::id());
        assert_eq!(own, proc_start_time(std::process::id()));
        // sleep: start the child at a measurably later time than this process.
        std::thread::sleep(std::time::Duration::from_millis(50));
        #[cfg(unix)]
        let mut child = std::process::Command::new("sleep")
            .arg("5")
            .spawn()
            .unwrap();
        #[cfg(windows)]
        let mut child = std::process::Command::new("ping")
            .args(["-n", "6", "127.0.0.1"])
            .stdout(std::process::Stdio::null())
            .spawn()
            .unwrap();
        let theirs = proc_start_time(child.id());
        let _ = child.kill();
        let _ = child.wait();
        assert!(theirs.is_some());
        assert_ne!(own, theirs);
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    /// BT-6908
    #[cfg(any(target_os = "linux", target_os = "macos", windows))]
    #[test]
    fn a_process_was_running_only_since_its_start() {
        let own = std::process::id();
        let now = std::time::SystemTime::now();
        assert!(was_running_at(own, now));
        assert!(!was_running_at(
            own,
            now - std::time::Duration::from_hours(24)
        ));
        assert!(!was_running_at(u32::MAX, now));
    }

    #[test]
    fn nonexistent_pid_has_no_start_time() {
        assert!(proc_start_time(4_194_304).is_none());
    }
}
