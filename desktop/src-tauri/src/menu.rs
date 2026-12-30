// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! App-wide menu (BT-3244): identical in shape to Tauri v2's own
//! `Menu::default()` (`tauri-2.11.5/src/menu/menu.rs`), except every native
//! "Close Window" item is replaced with [`close_window_item`], a plain menu
//! item bound to ⇧⌘W instead of ⌘W.
//!
//! Why: a project of 0.11 opens with the IDE of 0.11 (`ide.rs`), and its screens
//! bind `mod+w` (Cmd/Ctrl+W) to closing the focused editor tab. On macOS,
//! Tauri's default menu claims ⌘W in the OS menu bar for
//! `PredefinedMenuItem::close_window`, a *native* menu item — the OS handles
//! it before `WKWebView` ever sees a keydown, so the page's own binding
//! never fires and ⌘W closes the whole window instead of just the tab.
//! [`PredefinedMenuItem`] has no accelerator-override API (only its label is
//! customizable), so the only way to free ⌘W is to not use it at all: build
//! a plain [`MenuItemBuilder`] item instead, bound to ⇧⌘W, and handle its
//! click in `main.rs`'s `on_menu_event` by closing the focused window
//! ourselves. With the native binding gone, ⌘W reaches the page and the
//! page's `mod+w` handler takes it from there — no new JS
//! plumbing needed (see the issue's Context for this reasoning).
//!
//! Only those old screens need that, so in every other window ⌘W closes the window
//! like in any other app, and ⌘P (*Print it* there) shows the list of projects
//! ([`Keys`]): the accelerators follow the window that has the focus and the page
//! it shows.
//!
//! The traffic-light button closes a window too, and ⌘Q ([`QUIT_ITEM_ID`]) quits
//! the app.
//!
//! Windows/Linux: `PredefinedMenuItem::close_window` binds Ctrl+W there too,
//! so the same swap applies uniformly by construction — *if* this menu ever
//! gets built there at all: `main.rs` only calls [`build`] under
//! `#[cfg(target_os = "macos")]`, since Tauri itself only auto-installs a
//! default menu on macOS — see that cfg block's own comment for why
//! unconditionally applying this on Windows/Linux would be a scope-creeping
//! regression (a menu bar those platforms never had before), not a fix.
//! Whether WebView2/WebKitGTK would even deliver a freed Ctrl+W keydown
//! through to the page the way `WKWebView` does is separately **unverified**
//! either way — this crate has never been run on a real Windows or Linux
//! desktop (see `../README.md`'s "What was and wasn't verified").
//!
//! Drift risk: this is a hand-copied replica of `Menu::default()`'s exact
//! shape as of `tauri 2.11.5` (`Cargo.lock`-pinned; `Cargo.toml` itself only
//! requires `"2"`). A `cargo update` that bumps `tauri` and changes
//! `Menu::default()`'s own shape (a new submenu, a reordered item, a new
//! predefined item) won't fail any build or test here — this file will just
//! silently stop matching upstream's shape. Re-diff this function against
//! `~/.cargo/registry/.../tauri-<new-version>/src/menu/menu.rs`'s
//! `Menu::default` after any `tauri` version bump.

use std::collections::HashSet;
use std::sync::{Mutex, PoisonError};

use tauri::menu::{
    AboutMetadata, HELP_SUBMENU_ID, Menu, MenuItem, MenuItemBuilder, MenuItemKind,
    PredefinedMenuItem, Submenu, WINDOW_SUBMENU_ID,
};
use tauri::{AppHandle, Manager, Runtime};

/// Id of the custom "Close Window" item that stands in for
/// `PredefinedMenuItem::close_window` everywhere in [`build`] — matched in
/// `main.rs`'s `on_menu_event` handler to close the focused window.
pub const CLOSE_WINDOW_ITEM_ID: &str = "beamtalk-close-window";

/// Id of the app menu's "Quit" (⌘Q), which `main.rs` handles.
pub const QUIT_ITEM_ID: &str = "beamtalk-quit";

/// Id of "Open a Folder…" (⌘O), which `main.rs` handles.
pub const OPEN_FOLDER_ITEM_ID: &str = "beamtalk-open-folder";

/// Id of "Projects…", the list of projects, which `main.rs` handles.
pub const PROJECTS_ITEM_ID: &str = "beamtalk-projects";

/// Ids of "Back" (⌘[) and "Forward" (⌘]), which [`handle_event`] hands to the page.
pub const BACK_ITEM_ID: &str = "beamtalk-back";
pub const FORWARD_ITEM_ID: &str = "beamtalk-forward";

/// The keys of the custom items while the focused window shows an old screen, which
/// uses ⌘W and ⌘P itself (see this module's doc comment), and the usual ones.
const KEYS: [(&str, KeyPair); 2] = [
    (
        CLOSE_WINDOW_ITEM_ID,
        KeyPair {
            old_screen: "CmdOrCtrl+Shift+W",
            usual: "CmdOrCtrl+W",
        },
    ),
    (
        PROJECTS_ITEM_ID,
        KeyPair {
            old_screen: "CmdOrCtrl+Shift+P",
            usual: "CmdOrCtrl+P",
        },
    ),
];

struct KeyPair {
    old_screen: &'static str,
    usual: &'static str,
}

/// Which windows of projects are open, and which of them show an old screen.
#[derive(Debug, Default)]
pub struct Keys {
    focused: Option<String>,
    old_screens: HashSet<String>,
}

impl Keys {
    fn focus(&mut self, label: &str, focused: bool) {
        if focused {
            self.focused = Some(label.to_string());
        } else if self.focused.as_deref() == Some(label) {
            self.focused = None;
        }
    }

    fn page(&mut self, label: &str, path: &str) {
        if path == "/next" || path.starts_with("/next/") {
            self.old_screens.remove(label);
        } else {
            self.old_screens.insert(label.to_string());
        }
    }

    fn at_old_screen(&self) -> bool {
        self.focused
            .as_ref()
            .is_some_and(|label| self.old_screens.contains(label))
    }
}

/// The window `label` got the focus or lost it.
pub fn focus_changed<R: Runtime>(app_handle: &AppHandle<R>, label: &str, focused: bool) {
    change_keys(app_handle, |keys| keys.focus(label, focused));
}

/// The window `label` shows the page at `path` now.
pub fn page_shown<R: Runtime>(app_handle: &AppHandle<R>, label: &str, path: &str) {
    change_keys(app_handle, |keys| keys.page(label, path));
}

fn change_keys<R: Runtime>(app_handle: &AppHandle<R>, change: impl FnOnce(&mut Keys)) {
    // Only macOS has a menu, see `main.rs`.
    let (Some(state), Some(menu)) = (app_handle.try_state::<Mutex<Keys>>(), app_handle.menu())
    else {
        return;
    };
    let (before, after) = {
        let mut keys = state.lock().unwrap_or_else(PoisonError::into_inner);
        let before = keys.at_old_screen();
        change(&mut keys);
        (before, keys.at_old_screen())
    };
    if before != after
        && let Err(e) = set_keys(&menu, after)
    {
        tracing::warn!(error = %e, "could not change the keys of the menu");
    }
}

/// Give the items of `menu` their keys, for an old screen or not. Always one for
/// another: on macOS an item can't lose its key (muda ignores `None`).
pub fn set_keys<R: Runtime>(menu: &Menu<R>, old_screen: bool) -> tauri::Result<()> {
    for submenu in menu.items()? {
        let Some(submenu) = submenu.as_submenu() else {
            continue;
        };
        for (id, keys) in &KEYS {
            if let Some(MenuItemKind::MenuItem(item)) = submenu.get(*id) {
                item.set_accelerator(Some(if old_screen {
                    keys.old_screen
                } else {
                    keys.usual
                }))?;
            }
        }
    }
    Ok(())
}

/// "Back" and "Forward". `workspace_window.js` leaves their keys to the menu on macOS,
/// so that one press is one step.
pub fn step_items<R: Runtime>(app_handle: &AppHandle<R>) -> tauri::Result<[MenuItem<R>; 2]> {
    let item = |id, name, key| {
        MenuItemBuilder::with_id(id, name)
            .accelerator(key)
            .build(app_handle)
    };
    Ok([
        item(BACK_ITEM_ID, "Back", "CmdOrCtrl+[")?,
        item(FORWARD_ITEM_ID, "Forward", "CmdOrCtrl+]")?,
    ])
}

/// A fresh "Close Window" item; [`set_keys`] gives it its key. Called
/// once per submenu that needs one (below), not shared — same pattern
/// Tauri's own `Menu::default()` uses for `PredefinedMenuItem::close_window`,
/// since a native menu item can't be attached to two submenus at once. On
/// macOS both the "File" and "Window" submenus get one, each a distinct
/// native item but deliberately sharing [`CLOSE_WINDOW_ITEM_ID`] — unlike
/// upstream's two `PredefinedMenuItem::close_window` calls, which get two
/// different auto-generated ids. That's intentional here, not an oversight:
/// [`handle_event`] treats every click on this id identically (close the
/// focused window), so there's nothing a per-submenu id would let it do
/// differently; sharing the id only matters if something later needs to
/// look one of these two items up individually (`Menu::get`/`Submenu::get`
/// only ever return the first match for a given id) — there is no such
/// caller today.
fn close_window_item<R: Runtime>(
    app_handle: &AppHandle<R>,
) -> tauri::Result<impl tauri::menu::IsMenuItem<R>> {
    MenuItemBuilder::with_id(CLOSE_WINDOW_ITEM_ID, "Close Window").build(app_handle)
}

fn edit_menu<R: Runtime>(app_handle: &AppHandle<R>) -> tauri::Result<Submenu<R>> {
    Submenu::with_items(
        app_handle,
        "Edit",
        true,
        &[
            &PredefinedMenuItem::undo(app_handle, None)?,
            &PredefinedMenuItem::redo(app_handle, None)?,
            &PredefinedMenuItem::separator(app_handle)?,
            &PredefinedMenuItem::cut(app_handle, None)?,
            &PredefinedMenuItem::copy(app_handle, None)?,
            &PredefinedMenuItem::paste(app_handle, None)?,
            &PredefinedMenuItem::select_all(app_handle, None)?,
        ],
    )
}

/// Build the app-wide menu. Passed to `tauri::Builder::menu` in `main.rs` in
/// place of Tauri's own default-menu generation, so ⌘W is never claimed in
/// the first place — see this module's doc comment for why.
pub fn build<R: Runtime>(app_handle: &AppHandle<R>) -> tauri::Result<Menu<R>> {
    let pkg_info = app_handle.package_info();
    let config = app_handle.config();
    let about_metadata = AboutMetadata {
        name: Some(pkg_info.name.clone()),
        version: Some(pkg_info.version.to_string()),
        copyright: config.bundle.copyright.clone(),
        authors: config.bundle.publisher.clone().map(|p| vec![p]),
        ..Default::default()
    };

    let window_menu = Submenu::with_id_and_items(
        app_handle,
        WINDOW_SUBMENU_ID,
        "Window",
        true,
        &[
            &PredefinedMenuItem::minimize(app_handle, None)?,
            &PredefinedMenuItem::maximize(app_handle, None)?,
            #[cfg(target_os = "macos")]
            &PredefinedMenuItem::separator(app_handle)?,
            &close_window_item(app_handle)?,
        ],
    )?;

    let help_menu = Submenu::with_id_and_items(
        app_handle,
        HELP_SUBMENU_ID,
        "Help",
        true,
        &[
            #[cfg(not(target_os = "macos"))]
            &PredefinedMenuItem::about(app_handle, None, Some(about_metadata.clone()))?,
        ],
    )?;

    #[cfg(target_os = "macos")]
    let [back, forward] = step_items(app_handle)?;

    let menu = Menu::with_items(
        app_handle,
        &[
            #[cfg(target_os = "macos")]
            &Submenu::with_items(
                app_handle,
                pkg_info.name.clone(),
                true,
                &[
                    &PredefinedMenuItem::about(app_handle, None, Some(about_metadata))?,
                    &PredefinedMenuItem::separator(app_handle)?,
                    &PredefinedMenuItem::services(app_handle, None)?,
                    &PredefinedMenuItem::separator(app_handle)?,
                    &PredefinedMenuItem::hide(app_handle, None)?,
                    &PredefinedMenuItem::hide_others(app_handle, None)?,
                    &PredefinedMenuItem::separator(app_handle)?,
                    // Not the predefined item: that one ends the app without
                    // asking it, and so without stopping the fronts (BT-7338).
                    &MenuItemBuilder::with_id(QUIT_ITEM_ID, format!("Quit {}", pkg_info.name))
                        .accelerator("CmdOrCtrl+Q")
                        .build(app_handle)?,
                ],
            )?,
            #[cfg(not(any(
                target_os = "linux",
                target_os = "dragonfly",
                target_os = "freebsd",
                target_os = "netbsd",
                target_os = "openbsd"
            )))]
            &Submenu::with_items(
                app_handle,
                "File",
                true,
                &[
                    &MenuItemBuilder::with_id(PROJECTS_ITEM_ID, "Projects…").build(app_handle)?,
                    &MenuItemBuilder::with_id(OPEN_FOLDER_ITEM_ID, "Open a Folder…")
                        .accelerator("CmdOrCtrl+O")
                        .build(app_handle)?,
                    &PredefinedMenuItem::separator(app_handle)?,
                    &close_window_item(app_handle)?,
                    #[cfg(not(target_os = "macos"))]
                    &PredefinedMenuItem::quit(app_handle, None)?,
                ],
            )?,
            &edit_menu(app_handle)?,
            #[cfg(target_os = "macos")]
            &Submenu::with_items(
                app_handle,
                "View",
                true,
                &[
                    &back,
                    &forward,
                    &PredefinedMenuItem::separator(app_handle)?,
                    &PredefinedMenuItem::fullscreen(app_handle, None)?,
                ],
            )?,
            &window_menu,
            &help_menu,
        ],
    )?;
    set_keys(&menu, false)?;
    Ok(menu)
}

/// Handle the custom items that are left to this module.
///
/// [`BACK_ITEM_ID`] and [`FORWARD_ITEM_ID`]: the page in the focused window goes there
/// (`workspace_window.js`). The list of projects has no such script, and stays.
///
/// [`CLOSE_WINDOW_ITEM_ID`]: close whichever window currently has focus —
/// the same target the native "Close Window" item it replaces would have
/// acted on. Uses [`tauri::WebviewWindow::close`], not `.destroy()`: `close()`
/// goes through the normal `WindowEvent::CloseRequested` path, so a
/// workspace window's existing close handler (`commands::attach_and_open_window`'s
/// `on_window_event` — detach the front, kill its process) still runs, same
/// as clicking the titlebar close button.
///
/// Finds the focused window via `Manager::webview_windows` +
/// `WebviewWindow::is_focused`, both stable APIs — deliberately *not*
/// `Manager::get_focused_window` (adversarial-review follow-up, BT-3244):
/// that one method is gated behind Tauri's `unstable` cargo feature only as
/// a docs/API-stability marker on its own signature, but the feature flag
/// itself is not scoped that narrowly — enabling it flips
/// `tauri-runtime-wry`'s webview creation strategy for *every* window in the
/// app (`WebviewKind::WindowChild` instead of `WindowContent`, plus
/// manual bounds tracking) and turns on the `create_webview` IPC command.
/// None of that is a tradeoff this one menu handler should be making on the
/// whole app's behalf, and it isn't necessary: this loop is exactly what
/// `AppManager::get_focused_window` itself does internally, just via the
/// stable webview-level accessor instead of the unstable window-level one.
/// No window reporting focused (all minimized, or the app is active with no
/// key window) is a real, if rare, state — logged rather than silently
/// swallowed so a "clicked Close Window but nothing happened" report has a
/// trail.
pub fn handle_event<R: Runtime>(app_handle: &AppHandle<R>, event: &tauri::menu::MenuEvent) {
    let steps = match event.id().as_ref() {
        CLOSE_WINDOW_ITEM_ID => None,
        BACK_ITEM_ID => Some(-1),
        FORWARD_ITEM_ID => Some(1),
        _ => return,
    };
    let focused = app_handle
        .webview_windows()
        .into_values()
        .find(|window| window.is_focused().unwrap_or(false));
    match (focused, steps) {
        (Some(window), None) => {
            let _ = window.close();
        }
        (Some(window), Some(steps)) => {
            if let Err(e) = window.eval(go_script(steps, command_held())) {
                tracing::warn!(error = %e, "could not go back or forward");
            }
        }
        (None, _) => tracing::debug!(id = ?event.id(), "a menu item with no focused window"),
    }
}

/// What tells the page to go. `key`: the menu's key was pressed, not its item clicked.
fn go_script(steps: i32, key: bool) -> String {
    format!(
        "dispatchEvent(new CustomEvent('beamtalk:go', {{ detail: {{ steps: {steps}, key: {key} }} }}))"
    )
}

/// Whether ⌘ is held now. A menu's event doesn't say whether a key chose the item.
#[cfg(target_os = "macos")]
fn command_held() -> bool {
    use objc2_app_kit::{NSEvent, NSEventModifierFlags};
    NSEvent::modifierFlags_class().contains(NSEventModifierFlags::Command)
}

#[cfg(not(target_os = "macos"))]
fn command_held() -> bool {
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use tauri::menu::{MenuEvent, MenuId};

    // `build`'s own success isn't covered by a `#[test]` *here*: constructing
    // it (even against `tauri::test::mock_app`'s headless `MockRuntime`)
    // still creates real native `muda` menu items on macOS, and `muda`
    // enforces AppKit's rule that `NSMenuItem`s can only be created on the
    // process's actual main thread — confirmed by hand, not assumed: Rust's
    // default test harness runs every `#[test]` on its own worker thread, so
    // a `build(app.handle())` call here panics with `` `muda::MenuChild` can
    // only be created on the main thread `` every time, regardless of what
    // `build` itself does. That coverage lives in `../tests/menu_main_thread.rs`
    // instead — a `harness = false` integration test whose `fn main` *is*
    // the process main thread, `#[path]`-including this file to reach
    // `build` and its constants without making this bin-only crate a
    // library. See that file's doc comment for the full reasoning.

    #[test]
    fn the_keys_follow_the_focused_windows_page() {
        let mut keys = Keys::default();
        assert!(!keys.at_old_screen(), "no window at all");
        keys.focus("ws-a", true);
        keys.page("ws-a", "/next/code/Counter");
        assert!(!keys.at_old_screen());
        keys.page("ws-a", "/classic");
        assert!(keys.at_old_screen());
        // The order in which two windows report the change doesn't matter.
        keys.focus("picker", true);
        keys.focus("ws-a", false);
        assert!(!keys.at_old_screen(), "the list uses neither key itself");
        keys.focus("ws-a", true);
        keys.focus("picker", false);
        assert!(keys.at_old_screen());
        keys.page("ws-a", "/next");
        assert!(!keys.at_old_screen());
    }

    #[test]
    fn the_page_is_told_where_to_go_and_whether_a_key_said_so() {
        assert_eq!(
            go_script(-1, true),
            "dispatchEvent(new CustomEvent('beamtalk:go', { detail: { steps: -1, key: true } }))"
        );
    }

    #[test]
    fn handle_event_ignores_ids_other_than_the_close_window_item() {
        let app = tauri::test::mock_app();
        // No window is open in this mock app, so `webview_windows()` is
        // empty and no window can report `is_focused()` — this test's
        // purpose is confirming `handle_event` doesn't panic or act on an
        // unrelated menu id, not exercising the close path itself (which
        // needs a real, focusable window that this crate's dev sandboxes
        // can't create — see `../README.md`).
        let event = MenuEvent {
            id: MenuId::new("some-other-menu-item"),
        };
        handle_event(app.handle(), &event);
    }
}
