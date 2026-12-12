// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Home directory and Beamtalk global config directory (`~/.beamtalk`)
//! resolution.
//!
//! Re-exported at the crate root. The Erlang counterpart is
//! `beamtalk_platform:home_dir/0` / `beamtalk_root_dir/0`; both follow the
//! same order, pinned by the shared fixture
//! `runtime/apps/beamtalk_runtime/test/fixtures/beamtalk_root_dir_conformance.json`.

use std::ffi::OsString;
use std::path::PathBuf;

/// Returns the user's home directory as Beamtalk sees it, if resolvable.
///
/// Resolution, in priority order (empty values count as unset):
/// 1. `HOME` — on every platform, Windows included, so Git Bash, MSYS and
///    isolated test or CI environments that point `HOME` elsewhere are
///    honoured.
/// 2. `USERPROFILE` — the native Windows profile folder.
/// 3. The OS home directory ([`dirs::home_dir`]: the Windows known-folder
///    profile, or the passwd entry on Unix). The Erlang side has no such
///    step and resolves to nothing instead; it is only reached when neither
///    variable is set, and the CLI hands every node it starts its root as
///    `BEAMTALK_HOME` anyway (`cookie_env::pin_beamtalk_root`).
///
/// Use this, never [`dirs::home_dir`], for anything under `~/.beamtalk`, or
/// the CLI and the runtime disagree on Windows.
pub fn home_dir() -> Option<PathBuf> {
    home_dir_from(
        std::env::var_os("HOME"),
        std::env::var_os("USERPROFILE"),
        dirs::home_dir,
    )
}

/// [`home_dir`] for values the caller already read: the `HOME` and
/// `USERPROFILE` variables, and the OS home directory consulted last. The
/// one copy of the precedence rule (BT-6056): `beamtalk-cli` resolves the
/// environment once in `main` and calls this, rather than reading the
/// process environment from deep inside a command.
pub fn home_dir_from(
    home: Option<OsString>,
    profile: Option<OsString>,
    os_home: impl FnOnce() -> Option<PathBuf>,
) -> Option<PathBuf> {
    let non_empty = |v: Option<OsString>| v.filter(|v| !v.is_empty()).map(PathBuf::from);
    non_empty(home)
        .or_else(|| non_empty(profile))
        .or_else(os_home)
}

/// Returns the Beamtalk global config directory (`~/.beamtalk`), if resolvable.
///
/// Resolution, in priority order:
/// 1. `BEAMTALK_HOME` environment variable (explicit override) — used to
///    redirect every `~/.beamtalk/*` consumer (workspace storage, project
///    discovery's global-config-dir skip, ...) into a hermetic tempdir for
///    tests, the same pattern as `BEAMTALK_CACHE_DIR` for the FFI type-spec
///    cache and `BEAMTALK_WORKSPACE` for the session directory. An empty
///    value is treated as unset so `BEAMTALK_HOME=` in an inherited
///    environment doesn't silently resolve to the process's current
///    directory.
/// 2. [`home_dir`] joined with `.beamtalk`.
///
/// Callers that need a `Result` (e.g. `beamtalk-workspace`) should wrap the
/// `None` case with their preferred error type.
pub fn beamtalk_root_dir() -> Option<PathBuf> {
    beamtalk_root_dir_from(std::env::var_os("BEAMTALK_HOME"), home_dir())
}

/// [`beamtalk_root_dir`] for values the caller already read: the
/// `BEAMTALK_HOME` override (empty, or not valid Unicode, counts as unset) and
/// the resolved [`home_dir`].
pub fn beamtalk_root_dir_from(
    beamtalk_home: Option<OsString>,
    home: Option<PathBuf>,
) -> Option<PathBuf> {
    if let Some(override_dir) = beamtalk_home.and_then(|v| v.into_string().ok())
        && !override_dir.is_empty()
    {
        return Some(PathBuf::from(override_dir));
    }
    home.map(|h| h.join(".beamtalk"))
}

#[cfg(test)]
mod tests {
    use super::*;

    // Guards every test below that reads/mutates `BEAMTALK_HOME` — Rust runs
    // tests in this binary concurrently by default, and
    // `std::env::set_var`/`remove_var` racing a concurrent `env::var` read in
    // another thread is a real hazard, not a theoretical one (mirrors
    // `beamtalk-workspace`'s `EPMD_ENV_LOCK` discipline for the same reason).
    static ENV_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    fn os(s: &str) -> OsString {
        OsString::from(s)
    }

    #[test]
    fn home_dir_prefers_home_over_profile() {
        let got = home_dir_from(Some(os("/h")), Some(os("/p")), || {
            Some(PathBuf::from("/os"))
        });
        assert_eq!(got, Some(PathBuf::from("/h")));
    }

    #[test]
    fn home_dir_falls_back_to_profile_when_home_unset_or_empty() {
        let os_home = || Some(PathBuf::from("/os"));
        assert_eq!(
            home_dir_from(None, Some(os("/p")), os_home),
            Some(PathBuf::from("/p"))
        );
        assert_eq!(
            home_dir_from(Some(os("")), Some(os("/p")), os_home),
            Some(PathBuf::from("/p"))
        );
    }

    #[test]
    fn home_dir_falls_back_to_os_home_last() {
        let got = home_dir_from(Some(os("")), Some(os("")), || Some(PathBuf::from("/os")));
        assert_eq!(got, Some(PathBuf::from("/os")));
        assert_eq!(home_dir_from(None, None, || None), None);
    }

    #[test]
    fn beamtalk_root_dir_defaults_to_home_dot_beamtalk() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by ENV_LOCK above.
        unsafe { std::env::remove_var("BEAMTALK_HOME") };
        let dir = beamtalk_root_dir().expect("home dir should resolve");
        assert_eq!(dir, home_dir().unwrap().join(".beamtalk"));
    }

    #[test]
    fn beamtalk_root_dir_respects_override() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by ENV_LOCK above.
        unsafe { std::env::set_var("BEAMTALK_HOME", "/tmp/some-hermetic-beamtalk-home") };
        let dir = beamtalk_root_dir();
        // SAFETY: guarded by ENV_LOCK above.
        unsafe { std::env::remove_var("BEAMTALK_HOME") };
        assert_eq!(dir, Some(PathBuf::from("/tmp/some-hermetic-beamtalk-home")));
    }

    #[test]
    fn beamtalk_root_dir_ignores_empty_override() {
        let _guard = ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by ENV_LOCK above.
        unsafe { std::env::set_var("BEAMTALK_HOME", "") };
        let dir = beamtalk_root_dir();
        // SAFETY: guarded by ENV_LOCK above.
        unsafe { std::env::remove_var("BEAMTALK_HOME") };
        assert_eq!(dir, home_dir().map(|h| h.join(".beamtalk")));
    }

    #[test]
    fn beamtalk_root_dir_from_prefers_a_non_empty_override() {
        let home = Some(PathBuf::from("/h"));
        assert_eq!(
            beamtalk_root_dir_from(Some(os("/over")), home.clone()),
            Some(PathBuf::from("/over"))
        );
        assert_eq!(
            beamtalk_root_dir_from(Some(os("")), home.clone()),
            Some(PathBuf::from("/h/.beamtalk"))
        );
        assert_eq!(
            beamtalk_root_dir_from(None, home),
            Some(PathBuf::from("/h/.beamtalk"))
        );
        assert_eq!(beamtalk_root_dir_from(None, None), None);
    }
}
