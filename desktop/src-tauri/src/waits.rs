// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A sign on the Dock or the taskbar while an agent waits for an answer in a project's
//! window that is in the background (BT-7346).
//!
//! The page has no way to ask for it (ADR 0097). It changes its own title, as it does in
//! a browser, and the app reads that. So whatever runs in a page can at most bring up the
//! sign of its own window.

use std::collections::BTreeSet;
use std::sync::Mutex;

use tauri::{Manager, UserAttentionType, WebviewWindow};

use crate::commands::locked;
use crate::list_window;

/// How the title of such a page begins (`agent_waits.js` of the IDE).
const WAITS: &str = "● Waiting for you · ";

/// The windows, by label, in which an agent waits.
struct Waits(Mutex<BTreeSet<String>>);

static WAITS_NOW: Waits = Waits::none();

impl Waits {
    const fn none() -> Self {
        Self(Mutex::new(BTreeSet::new()))
    }

    /// How many windows wait now, if `label` has begun or ended to.
    fn set(&self, label: &str, waits: bool) -> Option<usize> {
        let mut windows = locked(&self.0);
        let changed = if waits {
            windows.insert(label.to_string())
        } else {
            windows.remove(label)
        };
        changed.then(|| windows.len())
    }
}

/// The page of `window` has another title.
pub fn title_changed(window: &WebviewWindow, title: &str) {
    show(window, title.starts_with(WAITS));
}

/// The page of `window` is gone or loads anew, with whatever waited in it.
pub fn gone(window: &WebviewWindow) {
    show(window, false);
}

fn show(window: &WebviewWindow, waits: bool) {
    let Some(count) = WAITS_NOW.set(window.label(), waits) else {
        return;
    };
    let shown = if cfg!(target_os = "macos") {
        // The Dock has one sign for the app: how many windows wait. It is there until they are
        // answered or looked at, makes no sound and needs no permission. A window that is gone
        // can't set it any more, and that of the list never goes.
        let count = (count > 0).then_some(i64::try_from(count).unwrap_or(1));
        let list = window.app_handle().get_webview_window(list_window::LABEL);
        list.as_ref().unwrap_or(window).set_badge_count(count)
    } else {
        // The taskbar has one for each window. The system takes it away with the focus, too.
        window.request_user_attention(waits.then_some(UserAttentionType::Informational))
    };
    if let Err(err) = shown {
        tracing::warn!(%err, "the sign of a waiting agent could not be changed");
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_window_counts_once_until_it_no_longer_waits() {
        let waits = Waits::none();
        assert_eq!(waits.set("a", false), None);
        assert_eq!(waits.set("a", true), Some(1));
        assert_eq!(waits.set("a", true), None);
        assert_eq!(waits.set("b", true), Some(2));
        assert_eq!(waits.set("a", false), Some(1));
        assert_eq!(waits.set("b", false), Some(0));
    }

    #[test]
    fn the_ide_begins_its_title_with_the_same_text() {
        let hook = include_str!("../../../editors/liveview/assets/js/hooks/agent_waits.js");
        assert!(hook.contains(&format!("const WAITS = \"{WAITS}\"\n")));
    }
}
