// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Links that lead out of the IDE, such as one in a class comment, open in the
//! person's browser. A workspace window has no address bar and no way back, and
//! what it shows can reach the workspace's page, so it stays on that page.

use beamtalk_desktop_broker::browser::open_browser;
use beamtalk_process::erl::Env;
use tauri::Url;

/// What the project's name in the IDE links to (`BtAttachWeb.NextLive`): the list of
/// projects. The app shows the list and goes nowhere. The address is compared as a
/// whole, so that a page can ask for nothing else (ADR 0097).
pub fn is_to_the_list(to: &Url) -> bool {
    to.as_str() == "beamtalk-app:projects"
}

/// Whether the window whose page is `home` may go to `to` itself. If not, it is
/// opened outside.
pub fn stays_or_opens_outside(home: &Url, to: &Url) -> bool {
    let stays = to.origin() == home.origin();
    if !stays {
        open_outside(to);
    }
    stays
}

/// Open `to` in the browser or, for a mail address, in the mail program.
pub fn open_outside(to: &Url) {
    if !may_open(to) {
        tracing::warn!(scheme = to.scheme(), "a link was not opened");
        return;
    }
    if let Err(e) = open_browser(&Env::from_process(), to.as_str()) {
        tracing::warn!(error = %e, "could not open a link in the browser");
    }
}

/// The addresses the IDE makes links of (`BtAttach.DocFormat.Inline`). The
/// operating system would start a program for others, a `file:` one included,
/// and the text of a link is whatever a workspace shows.
fn may_open(to: &Url) -> bool {
    matches!(to.scheme(), "http" | "https" | "mailto")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn url(text: &str) -> Url {
        text.parse().unwrap()
    }

    #[test]
    fn only_web_and_mail_addresses_are_opened() {
        for yes in [
            "https://beamtalk.dev/",
            "http://a.example/",
            "mailto:a@b.example",
        ] {
            assert!(may_open(&url(yes)), "{yes}");
        }
        for no in [
            "file:///etc/passwd",
            "ssh://host/",
            "javascript:alert(1)",
            "x-app://y",
        ] {
            assert!(!may_open(&url(no)), "{no}");
        }
    }

    #[test]
    fn the_link_to_the_list_carries_nothing() {
        assert!(is_to_the_list(&url("beamtalk-app:projects")));
        for no in [
            "beamtalk-app:projects?id=a",
            "beamtalk-app:projects#a",
            "beamtalk-app:projects/a",
            "beamtalk-app://projects",
            "http://localhost:4000/beamtalk-app:projects",
        ] {
            assert!(!is_to_the_list(&url(no)), "{no}");
        }
        // Where it is not caught, it is refused like any other.
        assert!(!may_open(&url("beamtalk-app:projects")));
    }

    #[test]
    fn the_window_stays_on_its_own_front() {
        let home = url("http://localhost:4000/next");
        assert!(stays_or_opens_outside(
            &home,
            &url("http://localhost:4000/")
        ));
        // Refused, and of a kind that is not opened either.
        assert!(!stays_or_opens_outside(&home, &url("file:///etc/passwd")));
        assert!(!stays_or_opens_outside(&home, &url("about:blank")));
    }
}
