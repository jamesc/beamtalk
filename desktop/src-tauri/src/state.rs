// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tauri-managed application state (ADR 0097, BT-2986).

use std::collections::{HashMap, HashSet};
use std::ffi::{OsStr, OsString};
use std::path::PathBuf;
use std::sync::{Condvar, Mutex, OnceLock, PoisonError};
use std::time::{Duration, Instant};

use beamtalk_desktop_broker::cancel::Cancel;
use beamtalk_desktop_broker::cli_ops::BrowserIde;
use beamtalk_desktop_broker::projects::Projects;
use beamtalk_desktop_broker::search_path;
use beamtalk_desktop_broker::spawn::SpawnedFront;
use beamtalk_desktop_shell::attach::AttachManager;
use beamtalk_process::erl::Env;

use crate::launcher::Launcher;

/// Shared state behind `app.manage(...)`.
pub struct AppState {
    /// Attach-twice / focus-existing decisions and window-per-workspace
    /// bookkeeping (`beamtalk-desktop-shell`).
    pub attach: Mutex<AttachManager>,
    /// The OS child handle for each attached front, keyed by workspace id —
    /// kept separately from `AttachManager` so that crate stays free of
    /// `std::process` (see its module docs on why it's pure).
    ///
    /// `SpawnedFront`, not a bare `std::process::Child`: on Windows it also
    /// carries the Job Object handle tying the front's *entire* process tree
    /// to this map entry's lifetime (BT-2988, adversarial-review follow-up —
    /// see `beamtalk_desktop_broker::winjob`'s module doc). Dropping an
    /// entry (removed by `kill_and_untrack`/`detach_internal`, or all of
    /// them by a broker crash tearing down its handle table) kills
    /// `erl.exe` there too, not just the `cmd.exe`/wrapper `Child::kill()`
    /// alone would reach.
    pub children: Mutex<HashMap<String, SpawnedFront>>,
    /// Fronts taken out of `children` and still being stopped (BT-5194):
    /// stopping happens outside the `children` lock, so quit waits on this
    /// rather than on the lock for a stop another thread started.
    pub stops_in_flight: InFlight,
    /// Fronts and IDEs in the browser being started, until `children` or
    /// `browser_ides` has them (BT-7349).
    pub starting: InFlight,
    /// Said once the app quits: ends what is `starting`.
    pub quitting: Cancel,
    /// What a person asked for and is being done with a project: the app doesn't
    /// end meanwhile ([`crate::list_window`]).
    pub work: InFlight,
    /// Questions and dialogs on the screen.
    pub asking: InFlight,
    /// The app's own IDE, resolved once at startup. What a project opens with
    /// is up to [`crate::ide`].
    pub launcher: Launcher,
    /// The versions of Beamtalk whose IDE the person did not want to download
    /// since the app started.
    pub declined: Mutex<HashSet<String>>,
    /// The version of Beamtalk that a workspace runs, by workspace id, once
    /// this app has reached it: one too old doesn't write it down.
    pub versions: Mutex<HashMap<String, String>>,
    /// Folders of projects chosen here whose workspace was not created yet.
    pub chosen: Mutex<HashMap<String, PathBuf>>,
    /// The runs of `beamtalk ide` this app started, by workspace id: several if
    /// one was opened again, of which all but the first have ended.
    pub browser_ides: Mutex<HashMap<String, Vec<BrowserIde>>>,
    /// When projects were last open and which are off the list.
    pub projects: Mutex<Projects>,
    /// Where `projects` is written down.
    pub projects_file: Option<PathBuf>,
    /// The windows a person is being asked about ([`crate::commands::QUIT`] for the
    /// app), so that a second click doesn't ask again.
    pub closing: Mutex<HashSet<String>>,
    search_path: OnceLock<OsString>,
}

impl AppState {
    #[must_use]
    pub fn new(launcher: Launcher) -> Self {
        Self {
            attach: Mutex::new(AttachManager::new()),
            children: Mutex::new(HashMap::new()),
            stops_in_flight: InFlight::default(),
            starting: InFlight::default(),
            quitting: Cancel::default(),
            work: InFlight::default(),
            asking: InFlight::default(),
            launcher,
            declined: Mutex::default(),
            versions: Mutex::default(),
            chosen: Mutex::default(),
            browser_ides: Mutex::default(),
            projects: Mutex::default(),
            projects_file: None,
            closing: Mutex::default(),
            search_path: OnceLock::new(),
        }
    }

    /// Remember in `file` when projects were last open, and what it says already.
    #[must_use]
    pub fn remembering(mut self, file: PathBuf) -> Self {
        self.projects = Mutex::new(Projects::load(&file));
        self.projects_file = Some(file);
        self
    }

    /// The `PATH` for the person's programs. The first call finds it out, which
    /// can take seconds; others wait for it.
    pub fn search_path(&self) -> &OsStr {
        self.search_path
            .get_or_init(|| search_path::resolve(&Env::from_process(), dirs::home_dir().as_deref()))
    }

    /// [`Self::search_path`] if it is known already.
    pub fn known_search_path(&self) -> Option<&OsStr> {
        self.search_path.get().map(OsString::as_os_str)
    }
}

/// A count of what is in progress, which [`InFlight::wait_idle`] can
/// wait to reach zero.
#[derive(Debug, Default)]
pub struct InFlight {
    count: Mutex<usize>,
    idle: Condvar,
}

impl InFlight {
    /// Count one more until the returned guard drops (also on unwind).
    pub fn begin(&self) -> InFlightGuard<'_> {
        *self.count.lock().unwrap_or_else(PoisonError::into_inner) += 1;
        InFlightGuard(self)
    }

    /// Whether nothing is in progress.
    pub fn is_idle(&self) -> bool {
        self.wait_idle(Duration::ZERO)
    }

    /// Wait until none is in progress, or `timeout` passes. Returns
    /// whether it reached idle.
    pub fn wait_idle(&self, timeout: Duration) -> bool {
        let deadline = Instant::now() + timeout;
        let mut count = self.count.lock().unwrap_or_else(PoisonError::into_inner);
        while *count > 0 {
            let Some(left) = deadline.checked_duration_since(Instant::now()) else {
                return false;
            };
            count = self
                .idle
                .wait_timeout(count, left)
                .unwrap_or_else(PoisonError::into_inner)
                .0;
        }
        true
    }
}

/// Ends one of what is counted on drop; see [`InFlight::begin`].
#[derive(Debug)]
pub struct InFlightGuard<'a>(&'a InFlight);

impl Drop for InFlightGuard<'_> {
    fn drop(&mut self) {
        let mut count = self.0.count.lock().unwrap_or_else(PoisonError::into_inner);
        *count -= 1;
        if *count == 0 {
            self.0.idle.notify_all();
        }
    }
}
