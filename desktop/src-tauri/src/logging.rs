// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Launcher-side structured logging (BT-3225): every real stage of the
//! attach/spawn/readiness flow gets a `tracing` event, written to
//! `~/.beamtalk/launcher.log.<date>` (persisted across restarts, `tail
//! -f`-able, rotated daily and pruned after a week — BT-3229 — mirrors
//! `~/.beamtalk/workspaces/<id>/workspace.log`'s own convention on the
//! workspace-node side otherwise).
//!
//! Without this, `beamtalk-desktop-broker`'s own `tracing::info!/warn!`
//! calls (`discovery.rs`, `reap.rs`) went nowhere — no subscriber was ever
//! installed, and a packaged build has no attached terminal to inherit
//! stdio from even if one had been (`windows_subsystem = "windows"` on
//! Windows; macOS/Linux app bundles have none either — see
//! `beamtalk_desktop_broker::spawn`'s `redirect_front_stdio`, the same gap
//! on the *spawned front's* side, fixed alongside this).

use std::io;
use std::path::{Path, PathBuf};

use tracing_subscriber::layer::SubscriberExt;
use tracing_subscriber::util::SubscriberInitExt;

/// File prefix under `~/.beamtalk/`.
/// With `Rotation::DAILY` (see [`init_logging`]), the file actually written
/// to on a given day is `{LOG_FILE_NAME}.<date>`, not this bare name — a
/// bare `launcher.log` only exists as a leftover from before rotation
/// shipped (BT-3229). [`list_rotated_log_files`] is what resolves this
/// prefix to the current set of on-disk files.
const LOG_FILE_NAME: &str = "launcher.log";

/// How many daily rollovers [`init_logging`]'s appender keeps
/// (`tracing_appender::rolling::Builder::max_log_files`) before pruning the
/// oldest — one week, the retention window settled on for BT-3229.
///
/// This pruning is `tracing-appender`'s own, and — unlike
/// [`list_rotated_log_files`]'s stricter `YYYY-MM-DD`-shaped match — it
/// deletes anything on disk that merely starts with `LOG_FILE_NAME` once
/// there are more than [`MAX_LOG_FILES`] such names (internal to that
/// crate's `Inner::prune_old_logs`, keyed only on the prefix/suffix passed
/// to `Builder`, no date-shape check when a prefix is set). In practice
/// that's only ever this module's own rotated files plus, for a while, the
/// bare pre-BT-3229 `launcher.log` this module also still reads — but a
/// stray same-prefixed file dropped into `~/.beamtalk/` by hand (a manual
/// `launcher.log.bak`, say) is fair game for that pruning too. Accepted
/// tradeoff of using the crate's built-in rotation rather than reason to
/// avoid it.
const MAX_LOG_FILES: usize = 7;

/// Keeps `tracing-appender`'s background flush thread alive; dropping this
/// stops file writes. `None` means file logging is disabled — either
/// `launcher.log` couldn't be opened (see [`init_logging`]'s doc comment),
/// or nothing was ever configured (a fresh [`LoggingGuard`] outside this
/// module, which does not happen in practice — [`init_logging`] is the only
/// constructor).
pub struct LoggingGuard {
    file_guard: Option<tracing_appender::non_blocking::WorkerGuard>,
}

impl LoggingGuard {
    /// Force any buffered log lines to flush *now*, by dropping the
    /// underlying file guard in place, rather than waiting for this
    /// `LoggingGuard` itself to be dropped.
    ///
    /// Exists because `main()`'s own scope-end drop may never run:
    /// `tauri::App::run` hands control to `tao`'s event loop, which on some
    /// platforms exits the OS process from *inside* that call rather than
    /// returning — so a plain `let _logging_guard = ...;` binding in
    /// `main()` provides no actual flush-on-quit guarantee. `main.rs` calls
    /// this from its `RunEvent::ExitRequested` handler instead, at the one
    /// point it reliably knows shutdown is starting.
    pub fn flush(&mut self) {
        self.file_guard.take();
    }
}

/// Chmod every file already on disk under `root_dir` that belongs to the
/// launcher log (matched via [`list_rotated_log_files`]'s prefix rule) to
/// `0600` (owner-only) on Unix — matching every other security-relevant
/// file already under `~/.beamtalk/` (`workspace.log`, `cookie`, `vm.args`,
/// `attach.log` — see `beamtalk_desktop_broker::spawn::open_front_log`'s
/// doc comment for the same reasoning). `launcher.log` isn't as sensitive
/// as a workspace's own cookie, but it does record project paths,
/// workspace ids, and ports — enough to match the same posture rather than
/// the world-readable default.
///
/// Runs *after* [`init_logging`] opens today's file rather than
/// pre-creating it at the right mode: `tracing-appender`'s `DAILY`
/// rotation names that file by today's date
/// (`Rotation::date_format`/`join_date`, internal to the crate), so unlike
/// the old `Rotation::NEVER` single fixed path there's no name to
/// pre-create ahead of `tracing-appender`'s own open. Best-effort, and
/// applied to every matching file (not just today's) so a restart
/// self-heals any file `tracing-appender` created at the process umask's
/// default mode on a run before this existed, or before a given day's file
/// happened to get chmod'd.
///
/// Opens each path with `O_NOFOLLOW` and chmods the resulting file
/// descriptor (`File::set_permissions` uses `fchmod`, not a second path
/// lookup) rather than chmodding by path directly — closes the TOCTOU
/// window between [`list_rotated_log_files`]'s directory listing (which
/// excludes symlinks via `DirEntry::metadata`, an `lstat`) and this call:
/// under [`init_logging`]'s `std::env::temp_dir()` fallback (world-writable
/// on Unix), a listed entry could otherwise be swapped for a symlink in
/// between, and a path-based chmod follows symlinks. `O_NOFOLLOW` makes
/// that open fail (`ELOOP`) instead of following it.
#[cfg(unix)]
fn ensure_owner_only(root_dir: &Path) {
    for path in list_rotated_log_files(root_dir) {
        let _ = chmod_owner_only_no_follow(&path);
    }
}

#[cfg(not(unix))]
fn ensure_owner_only(_root_dir: &Path) {}

/// Opens `path` with `O_NOFOLLOW` and chmods the resulting file descriptor
/// to `0600` (`File::set_permissions` is `fchmod`, not a second path
/// lookup) — see [`ensure_owner_only`]'s doc comment for the TOCTOU this
/// guards against. Split out from `ensure_owner_only` so the open-then-fchmod
/// mechanism itself is directly testable against a symlink, independent of
/// [`list_rotated_log_files`]'s own symlink filtering (which would
/// otherwise mean a symlink never reaches this function in the first place
/// during a normal, non-racing test).
#[cfg(unix)]
fn chmod_owner_only_no_follow(path: &Path) -> io::Result<()> {
    use std::os::unix::fs::{OpenOptionsExt, PermissionsExt};
    let file = std::fs::OpenOptions::new()
        .read(true)
        .custom_flags(libc::O_NOFOLLOW)
        .open(path)?;
    file.set_permissions(std::fs::Permissions::from_mode(0o600))
}

/// Wraps the rolling file appender so a UTC day boundary crossed *while the
/// process keeps running* also gets [`ensure_owner_only`] applied, not just
/// the file that existed when [`init_logging`] started.
///
/// `tracing-appender`'s own rollover (`RollingFileAppender::write`,
/// internal to that crate) opens the new day's file with plain
/// `OpenOptions::new().append(true).create(true)` — no mode — so a
/// long-lived launcher left running across midnight would otherwise start
/// appending to a file at the process' default umask (typically
/// world-readable) until the next restart happened to call
/// `ensure_owner_only` again. A one-off call from [`init_logging`] alone
/// only covers the file that exists at startup.
///
/// Tracks "day" as a plain count of days since the Unix epoch rather than
/// reproducing `tracing-appender`'s own `Rotation::date_format`/`join_date`
/// logic (internal to that crate) — this only needs to detect *that* the
/// day changed, not compute the exact filename, so it stays independent of
/// that crate's internal date formatting. The check itself
/// (`SystemTime::now` + an `AtomicI64` compare-and-swap) is cheap enough to
/// run on every write; the actual directory sweep only runs on the write
/// that first observes a new day, so a chatty logger doesn't turn this into
/// a per-line filesystem scan.
struct RechmodOnRollover<W> {
    inner: W,
    root_dir: PathBuf,
    last_chmod_day: std::sync::atomic::AtomicI64,
}

impl<W> RechmodOnRollover<W> {
    fn new(inner: W, root_dir: PathBuf) -> Self {
        // Chmod immediately, matching the old pre-creation behavior's
        // "always 0600 before anything can read from the file", then seed
        // `last_chmod_day` so the *first* write doesn't immediately re-sweep
        // the directory it was just handed.
        ensure_owner_only(&root_dir);
        Self {
            inner,
            root_dir,
            last_chmod_day: std::sync::atomic::AtomicI64::new(days_since_unix_epoch()),
        }
    }
}

impl<W: io::Write> io::Write for RechmodOnRollover<W> {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        // Write through *first*: `RollingFileAppender::write` (internal to
        // `tracing-appender`) is what actually detects and performs the
        // rollover — opening the new day's file, at the process' default
        // umask, only happens inside this call. Sweeping before this point
        // (the original, buggy ordering) chmods only files that already
        // existed, then marks the day as already swept — so the file the
        // rollover is about to create never gets chmod'd at all, for the
        // rest of that day.
        let result = self.inner.write(buf);

        let today = days_since_unix_epoch();
        if self
            .last_chmod_day
            .swap(today, std::sync::atomic::Ordering::Relaxed)
            != today
        {
            ensure_owner_only(&self.root_dir);
        }

        result
    }

    fn flush(&mut self) -> io::Result<()> {
        self.inner.flush()
    }
}

/// Days since the Unix epoch, UTC — matches the day boundary
/// `tracing_appender::rolling::Rotation::DAILY` rotates on
/// (`OffsetDateTime::now_utc()`, internal to that crate). `0` on a clock
/// that reports before 1970 (never in practice) rather than panicking —
/// [`RechmodOnRollover`] only needs *some* value that changes once per real
/// day, not a historically accurate one.
fn days_since_unix_epoch() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| {
            i64::try_from(d.as_secs() / 86_400).unwrap_or(i64::MAX)
        })
}

/// Initialize the launcher's `tracing` subscriber: a file layer rotating
/// daily under `~/.beamtalk/` (append, across restarts, [`MAX_LOG_FILES`]
/// days kept — BT-3229). Falls back to the OS temp dir if
/// `~/.beamtalk` can't be resolved, and logs nothing (no crash) if today's log file itself can't be opened — e.g.
/// `~/.beamtalk` owned by another user from a prior `sudo` invocation, or a
/// full/read-only home directory. This function runs as the very first
/// thing in `main()`, before any window exists; a hard `.expect()` here
/// (which `tracing_appender::rolling::never` — the convenience constructor
/// this used before the BT-3225 fix — has internally) would silently kill
/// the app on launch with no visible error in a packaged build.
///
/// Defaults to `info` (not the CLI's `warn`, see
/// `beamtalk-cli/src/main.rs`'s own `EnvFilter` setup) — this subscriber
/// exists specifically to make the attach/spawn/readiness stage events
/// (`crate::commands`) visible without requiring `RUST_LOG` to be set by
/// hand; `RUST_LOG` still overrides it exactly as the CLI's does.
///
/// Must be called exactly once, before any `tracing::` call this process
/// makes — including `beamtalk-desktop-broker`'s `discovery`/`reap` calls
/// `main()`'s own `.setup()` triggers.
#[must_use]
pub fn init_logging() -> LoggingGuard {
    let root_dir = beamtalk_workspace::beamtalk_root_dir().unwrap_or_else(|_| std::env::temp_dir());

    let file_appender = tracing_appender::rolling::Builder::new()
        .rotation(tracing_appender::rolling::Rotation::DAILY)
        .filename_prefix(LOG_FILE_NAME)
        .max_log_files(MAX_LOG_FILES)
        .build(&root_dir)
        .map_err(|err| {
            eprintln!(
                "beamtalk-desktop: could not open a {LOG_FILE_NAME} file under {}: {err} — \
                 file logging disabled",
                root_dir.display()
            );
        })
        .ok();

    let (file_layer, file_guard) = match file_appender {
        Some(appender) => {
            // `RechmodOnRollover` chmods today's file immediately (after,
            // not before, opening it: unlike the old `Rotation::NEVER`
            // fixed path, `tracing-appender` names today's file by today's
            // date, so there's nothing to pre-create ahead of its own
            // open — see its doc comment), and again on the first write
            // after any later UTC day boundary the process lives past.
            let appender = RechmodOnRollover::new(appender, root_dir.clone());
            let (non_blocking, guard) = tracing_appender::non_blocking(appender);
            (
                Some(
                    tracing_subscriber::fmt::layer()
                        .with_writer(non_blocking)
                        .with_ansi(false),
                ),
                Some(guard),
            )
        }
        None => (None, None),
    };

    let filter = tracing_subscriber::EnvFilter::try_from_default_env()
        .unwrap_or_else(|_| tracing_subscriber::EnvFilter::new("info"));

    tracing_subscriber::registry()
        .with(filter)
        .with(file_layer)
        .init();

    LoggingGuard { file_guard }
}

/// Every on-disk file belonging to the launcher log under `root_dir`,
/// newest first: each `{LOG_FILE_NAME}.<date>` written by
/// [`init_logging`]'s `Rotation::DAILY` appender, plus a bare
/// `{LOG_FILE_NAME}` if one is still around from before BT-3229 added
/// rotation. `tracing-appender` names *today's* file by today's date
/// rather than a fixed name, so callers that want "the current log" have
/// to discover it this way instead of hardcoding a path.
///
/// Sorts by filename, descending, rather than parsing out and comparing
/// dates: `{LOG_FILE_NAME}.<date>` sorts chronologically because the date
/// suffix is ISO-8601 (`YYYY-MM-DD`, lexicographic == chronological), and
/// the bare `{LOG_FILE_NAME}` — being a strict prefix of every dated name —
/// sorts before all of them ascending, i.e. last descending, which is
/// exactly where a file that predates rotation belongs relative to any
/// dated one.
#[cfg(any(unix, test))]
fn list_rotated_log_files(root_dir: &Path) -> Vec<PathBuf> {
    let Ok(entries) = std::fs::read_dir(root_dir) else {
        return Vec::new();
    };

    let mut files: Vec<(String, PathBuf)> = entries
        .filter_map(|entry| {
            let entry = entry.ok()?;
            // `DirEntry::metadata` is an `lstat`, not a `stat` — it does not
            // follow symlinks — so this excludes both directories and
            // symlinks, not just directories. Matters because
            // [`ensure_owner_only`] must never chmod through a symlink onto
            // an arbitrary target file (relevant mainly under
            // [`init_logging`]'s `std::env::temp_dir()` fallback, a
            // world-writable directory on Unix).
            if !entry.metadata().ok()?.is_file() {
                return None;
            }
            let name = entry.file_name().to_str()?.to_string();
            let matches = name == LOG_FILE_NAME
                || name
                    .strip_prefix(&format!("{LOG_FILE_NAME}."))
                    .is_some_and(is_daily_rotation_date_suffix);
            matches.then_some((name, entry.path()))
        })
        .collect();

    files.sort_by(|(a, _), (b, _)| b.cmp(a));
    files.into_iter().map(|(_, path)| path).collect()
}

/// True if `suffix` has the exact `YYYY-MM-DD` shape
/// `tracing_appender::rolling::Rotation::DAILY` names files with
/// (`Rotation::date_format`, internal to that crate — `[year]-[month]-[day]`
/// zero-padded). Guards [`list_rotated_log_files`]'s prefix match against
/// picking up an unrelated file that merely starts with
/// `"{LOG_FILE_NAME}."`, e.g. a stray `launcher.log.bak`.
#[cfg(any(unix, test))]
fn is_daily_rotation_date_suffix(suffix: &str) -> bool {
    let bytes = suffix.as_bytes();
    bytes.len() == 10
        && bytes[4] == b'-'
        && bytes[7] == b'-'
        && bytes
            .iter()
            .enumerate()
            .all(|(i, b)| i == 4 || i == 7 || b.is_ascii_digit())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn list_rotated_log_files_sorts_dated_files_newest_first() {
        let tmp = tempfile::TempDir::new().unwrap();
        for name in [
            "launcher.log.2026-08-20",
            "launcher.log.2026-08-22",
            "launcher.log.2026-08-21",
        ] {
            std::fs::write(tmp.path().join(name), "").unwrap();
        }

        let files = list_rotated_log_files(tmp.path());
        let names: Vec<_> = files
            .iter()
            .map(|p| p.file_name().unwrap().to_str().unwrap())
            .collect();
        assert_eq!(
            names,
            vec![
                "launcher.log.2026-08-22",
                "launcher.log.2026-08-21",
                "launcher.log.2026-08-20",
            ]
        );
    }

    #[test]
    fn list_rotated_log_files_puts_the_undated_legacy_file_last() {
        let tmp = tempfile::TempDir::new().unwrap();
        std::fs::write(tmp.path().join("launcher.log"), "").unwrap();
        std::fs::write(tmp.path().join("launcher.log.2026-08-22"), "").unwrap();
        // Unrelated file sharing a prefix character-wise but not on a `.`
        // boundary — must not be picked up.
        std::fs::write(tmp.path().join("launcher.log.old.bak"), "").unwrap();

        let files = list_rotated_log_files(tmp.path());
        let names: Vec<_> = files
            .iter()
            .map(|p| p.file_name().unwrap().to_str().unwrap())
            .collect();
        assert_eq!(names, vec!["launcher.log.2026-08-22", "launcher.log"]);
    }

    #[test]
    fn list_rotated_log_files_returns_empty_for_a_missing_directory() {
        let tmp = tempfile::TempDir::new().unwrap();
        assert_eq!(
            list_rotated_log_files(&tmp.path().join("does-not-exist")),
            Vec::<PathBuf>::new()
        );
    }

    #[test]
    fn list_rotated_log_files_finds_a_real_tracing_appender_daily_file() {
        // End-to-end guard against a `tracing-appender` version bump
        // silently changing `Rotation::DAILY`'s file-naming contract
        // (`join_date`/`date_format`, internal to that crate) out from
        // under `list_rotated_log_files`'s own prefix/date-shape matching
        // — every other test in this module exercises
        // `list_rotated_log_files` against hand-written filenames, which
        // would stay green even if the two diverged.
        use std::io::Write as _;

        let tmp = tempfile::TempDir::new().unwrap();
        let mut appender = tracing_appender::rolling::Builder::new()
            .rotation(tracing_appender::rolling::Rotation::DAILY)
            .filename_prefix(LOG_FILE_NAME)
            .build(tmp.path())
            .unwrap();
        appender.write_all(b"hello\n").unwrap();
        appender.flush().unwrap();

        let files = list_rotated_log_files(tmp.path());
        assert_eq!(files.len(), 1, "expected exactly one file, found {files:?}");
        let name = files[0].file_name().unwrap().to_str().unwrap();
        assert!(
            name.starts_with("launcher.log."),
            "unexpected file name from a real Builder: {name}"
        );
        assert_eq!(std::fs::read_to_string(&files[0]).unwrap(), "hello\n");
    }

    #[test]
    fn list_rotated_log_files_excludes_a_same_prefixed_directory() {
        let tmp = tempfile::TempDir::new().unwrap();
        std::fs::create_dir(tmp.path().join("launcher.log.2026-08-22")).unwrap();
        std::fs::write(tmp.path().join("launcher.log.2026-08-21"), "").unwrap();

        let files = list_rotated_log_files(tmp.path());
        let names: Vec<_> = files
            .iter()
            .map(|p| p.file_name().unwrap().to_str().unwrap())
            .collect();
        assert_eq!(names, vec!["launcher.log.2026-08-21"]);
    }

    #[cfg(unix)]
    #[test]
    fn list_rotated_log_files_excludes_a_same_prefixed_symlink() {
        let tmp = tempfile::TempDir::new().unwrap();
        let target = tmp.path().join("real-target.log");
        std::fs::write(&target, "secret").unwrap();
        std::os::unix::fs::symlink(&target, tmp.path().join("launcher.log.2026-08-22")).unwrap();
        std::fs::write(tmp.path().join("launcher.log.2026-08-21"), "").unwrap();

        let files = list_rotated_log_files(tmp.path());
        let names: Vec<_> = files
            .iter()
            .map(|p| p.file_name().unwrap().to_str().unwrap())
            .collect();
        assert_eq!(
            names,
            vec!["launcher.log.2026-08-21"],
            "a symlink must not be chmod'd through to an arbitrary target"
        );
    }

    #[cfg(unix)]
    #[test]
    fn ensure_owner_only_chmods_matching_files_to_0600() {
        use std::os::unix::fs::PermissionsExt;

        let tmp = tempfile::TempDir::new().unwrap();
        let path = tmp.path().join("launcher.log.2026-08-22");
        std::fs::write(&path, "").unwrap();
        // Start from a permissive mode so the assertion below proves the
        // call actually changed something, not that the file happened to
        // already be 0600 (e.g. from a restrictive umask).
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o644)).unwrap();

        ensure_owner_only(tmp.path());

        let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
        assert_eq!(mode, 0o600);
    }

    #[cfg(unix)]
    #[test]
    fn chmod_owner_only_no_follow_refuses_to_follow_a_symlink() {
        use std::os::unix::fs::PermissionsExt;

        let tmp = tempfile::TempDir::new().unwrap();
        let target = tmp.path().join("real-target");
        std::fs::write(&target, "secret").unwrap();
        std::fs::set_permissions(&target, std::fs::Permissions::from_mode(0o644)).unwrap();
        let link = tmp.path().join("link");
        std::os::unix::fs::symlink(&target, &link).unwrap();

        let result = chmod_owner_only_no_follow(&link);

        assert!(
            result.is_err(),
            "must refuse to open through a symlink (O_NOFOLLOW / ELOOP), not chmod its target"
        );
        let target_mode = std::fs::metadata(&target).unwrap().permissions().mode() & 0o777;
        assert_eq!(
            target_mode, 0o644,
            "the symlink target's permissions must be untouched by the refused attempt"
        );
    }

    /// Stand-in for `tracing-appender`'s real rolling writer: creates its
    /// target file (plain `OpenOptions::new().create(true).append(true)`,
    /// no mode — matching that crate's own `create_writer`, internal to
    /// it) *during* `write`, not before. Real rollover works the same way:
    /// the new day's file does not exist until the write that triggers it.
    #[cfg(unix)]
    struct FileCreatingWriter {
        path: PathBuf,
    }

    #[cfg(unix)]
    impl io::Write for FileCreatingWriter {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            let mut file = std::fs::OpenOptions::new()
                .create(true)
                .append(true)
                .open(&self.path)?;
            io::Write::write(&mut file, buf)
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    #[cfg(unix)]
    #[test]
    fn rechmod_on_rollover_chmods_a_file_the_inner_writer_creates_during_the_write() {
        use std::os::unix::fs::PermissionsExt;

        let tmp = tempfile::TempDir::new().unwrap();
        let path = tmp.path().join("launcher.log.2026-08-22");
        // Deliberately does NOT pre-create `path` — the point is to
        // exercise the real ordering, where the inner writer creates the
        // file *during* this wrapper's `write`, not before it. The bug
        // this test would have caught: sweeping before delegating to
        // `inner.write` chmods only files that already exist, then marks
        // the day as already swept — so the file the rollover is about to
        // create never gets chmod'd, for the rest of that day.
        let mut wrapper = RechmodOnRollover::new(
            FileCreatingWriter { path: path.clone() },
            tmp.path().to_path_buf(),
        );
        // Force the write below to look like a day-boundary rollover.
        wrapper
            .last_chmod_day
            .store(0, std::sync::atomic::Ordering::Relaxed);

        std::io::Write::write_all(&mut wrapper, b"line\n").unwrap();

        let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
        assert_eq!(
            mode, 0o600,
            "a file created by the inner writer during a rollover write must still end up owner-only"
        );
    }

    #[cfg(unix)]
    #[test]
    fn rechmod_on_rollover_skips_the_sweep_within_the_same_day() {
        use std::os::unix::fs::PermissionsExt;

        let tmp = tempfile::TempDir::new().unwrap();
        let path = tmp.path().join("launcher.log.2026-08-22");
        std::fs::write(&path, "").unwrap();

        let mut wrapper = RechmodOnRollover::new(Vec::new(), tmp.path().to_path_buf());
        // Loosen the mode *after* construction's own initial chmod, and
        // leave `last_chmod_day` alone (still "today") — the write below
        // must see no day change and skip the sweep, leaving the loosened
        // mode in place.
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o644)).unwrap();

        std::io::Write::write_all(&mut wrapper, b"line\n").unwrap();

        let mode = std::fs::metadata(&path).unwrap().permissions().mode() & 0o777;
        assert_eq!(
            mode, 0o644,
            "a same-day write must not re-sweep the directory"
        );
    }
}
